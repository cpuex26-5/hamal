module Hamal (Inspect (..), Phase (..), Stage (..), phase, compile, CompileError (..), phaseName) where

import Backend.Riscv.Asm qualified as A
import Backend.Riscv.Emit (emit)
import Backend.Riscv.Lint.Asm (liftToProgram, matchingArity, noCriticalEdges, noEntryPreds, ssaNormal)
import Backend.Riscv.Lint.RegAlloc (noBlockParams)
import Backend.Riscv.RegAlloc (regAlloc)
import Backend.Riscv.Virtual (virtualify)
import Control.Monad (foldM)
import Data.Bool (bool)
import Data.ByteString.Builder (Builder)
import Data.ByteString.Lazy.Char8 (ByteString)
import Effectful (Dispatch (..), DispatchOf, Eff, Effect, (:>))
import Effectful.Dispatch.Dynamic (send)
import Effectful.Error.Static (Error, runErrorNoCallStackWith, throwError)
import Frontend.Lexer (runAlex)
import Frontend.Parser (parse)
import Frontend.Syntax (Parsed, Typed)
import Frontend.Typing (TypeError, typing)
import Lint (Lint, Violation)
import Log (Log, logMsg)
import Middleend.Closure (closureConvert)
import Middleend.Closure qualified as C
import Middleend.KNormal (kNormal)
import Middleend.KNormal qualified as K
import Middleend.Lint.Closure (closedFunDef, closedMain)
import Middleend.Lint.KNormal (assocNormal, betaNormal, uniqueBinding, wellScoped)
import Middleend.Opt.Assoc (assocLet)
import Middleend.Opt.Beta (betaConvert)
import Middleend.Opt.ConstFold (constFold)
import Middleend.Opt.Elim (elimDeadCode)
import Middleend.Opt.Rematerialize (constRemat)
import Name (Fresh, Id, runFresh)
import Prettyprinter (Pretty (..), line, viaShow, vsep, (<+>))

data Phase
  = Parsed
  | Typed
  | KNormal
  | TupleFlatten
  | Beta
  | Assoc
  | ConstRemat
  | ConstFold
  | Elim
  | Optimized
  | Closure
  | Virtual
  | RegAlloc
  deriving stock (Show, Eq, Ord, Enum, Bounded)

data Stage a where
  SParsed :: Stage Parsed
  STyped :: Stage Typed
  SKNormal :: Stage K.Exp
  STupleFlatten :: Int -> Stage K.Exp
  SBeta :: Int -> Stage K.Exp
  SAssoc :: Int -> Stage K.Exp
  SConstRemat :: Int -> Stage K.Exp
  SConstFold :: Int -> Stage K.Exp
  SElim :: Int -> Stage K.Exp
  SOptimized :: Stage K.Exp
  SClosure :: Stage C.Program
  SVirtual :: Stage (A.Program Id Id)
  SRegAlloc :: Stage (A.Program A.XReg A.FReg)

phase :: Stage a -> Phase
phase = \case
  SParsed -> Parsed
  STyped -> Typed
  SKNormal -> KNormal
  STupleFlatten {} -> TupleFlatten
  SBeta {} -> Beta
  SAssoc {} -> Assoc
  SConstRemat {} -> ConstRemat
  SConstFold {} -> ConstFold
  SElim {} -> Elim
  SOptimized -> Optimized
  SClosure -> Closure
  SVirtual -> Virtual
  SRegAlloc -> RegAlloc

phaseName :: Phase -> String
phaseName = \case
  Parsed -> "parsed"
  Typed -> "typed"
  KNormal -> "knormal"
  TupleFlatten -> "flatten"
  Beta -> "beta"
  Assoc -> "assoc"
  ConstRemat -> "constremat"
  ConstFold -> "constfold"
  Elim -> "elim"
  Optimized -> "optimized"
  Closure -> "closure"
  Virtual -> "virtual"
  RegAlloc -> "regalloc"

data Inspect :: Effect where
  Inspect :: (Show a) => Stage a -> a -> Inspect m ()

type instance DispatchOf Inspect = Dynamic

data CompileError = ParseError String | TypeError TypeError | LintError Phase [Violation]
  deriving stock (Show)

instance Pretty CompileError where
  pretty = \case
    ParseError msg -> pretty msg
    TypeError err -> viaShow err
    LintError p vs -> "lint failed after" <+> pretty (phaseName p) <> line <> vsep (pretty <$> vs)

lints :: Stage a -> [Lint a]
lints s = invariants s <> postconditions s

invariants :: Stage a -> [Lint a]
invariants = \case
  SParsed -> []
  STyped -> []
  SKNormal -> kInvariants
  STupleFlatten _ -> kInvariants
  SBeta _ -> kInvariants
  SAssoc _ -> kInvariants
  SConstRemat _ -> kInvariants
  SConstFold _ -> kInvariants
  SElim _ -> kInvariants
  SOptimized -> kInvariants
  SClosure -> cInvariants
  SVirtual -> bInvariants
  SRegAlloc -> bInvariants
  where
    kInvariants = [uniqueBinding, wellScoped]
    cInvariants = [closedFunDef, closedMain]
    bInvariants = liftToProgram <$> [noEntryPreds, noCriticalEdges, matchingArity]

postconditions :: Stage a -> [Lint a]
postconditions = \case
  SBeta _ -> [betaNormal]
  SAssoc _ -> [assocNormal]
  SVirtual -> [liftToProgram ssaNormal]
  SRegAlloc -> [liftToProgram noBlockParams]
  _ -> []

compile :: (Error CompileError :> es, Inspect :> es, Log :> es) => Bool -> Int -> ByteString -> Eff es Builder
compile enableLint limit input = runFresh do
  syntax <- stage SParsed . either (throwError . ParseError) pure $ runAlex input parse
  typed <- stage STyped . runErrorNoCallStackWith (throwError . TypeError) $ typing syntax
  knorm <- stage SKNormal . kNormal $ typed
  middle <- stage SOptimized $ optimize knorm
  closure <- stage SClosure . closureConvert $ middle
  virtual <- stage SVirtual . virtualify $ closure
  regalloc <- stage SRegAlloc . pure . regAlloc $ virtual
  emit regalloc
  where
    stage :: (Show a, Inspect :> es, Error CompileError :> es) => Stage a -> Eff es a -> Eff es a
    stage s m = do
      x <- m
      send (Inspect s x)
      case foldMap ($ x) (bool [] (lints s) enableLint) of
        [] -> pure x
        vs -> throwError (LintError (phase s) vs)

    optimize :: (Error CompileError :> es, Fresh :> es, Inspect :> es, Log :> es) => K.Exp -> Eff es K.Exp
    optimize = go 1
      where
        go iter knorm
          | iter > limit = pure knorm
          | otherwise = do
              logMsg $ "iteration #" <> show iter
              next <- foldM (\e (stg, pass) -> stage (stg iter) $ pass e) knorm passes
              if knorm == next then pure next else go (iter + 1) next
        passes =
          [ -- (STupleFlatten, fmap flattenLetTuple . flattenArgs)
            (SBeta, betaConvert)
          , (SAssoc, pure . assocLet)
          , (SConstRemat, constRemat)
          , (SConstFold, constFold)
          , (SElim, elimDeadCode)
          ]
