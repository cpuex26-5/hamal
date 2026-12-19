module Hamal (Inspect (..), Stage (..), compile, CompileError (..), stageName) where

import Backend.Asm qualified as A
import Backend.Color (color)
import Backend.Emit (emit)
import Backend.Lint.Asm (consistentNextUse, liftToProgram, matchingArity, noCriticalEdges, noEntryPreds, noSpillReload, ssaNormal)
import Backend.Lint.Color (callingConvention, consistentAssignment)
import Backend.Opt.Combine (combine)
import Backend.Opt.DDE (deadDefElim)
import Backend.Opt.FuseCmpBranch (fuseCmpBranch)
import Backend.Spill (spill)
import Backend.Virtual (virtualify)
import Control.Monad (foldM)
import Data.Bifunctor (bimap)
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
import Middleend.Lint.KNormal (assocNormal, betaNormal, joinScoped, uniqueBinding, wellScoped)
import Middleend.Opt.Assoc (assocLet)
import Middleend.Opt.Beta (betaConvert)
import Middleend.Opt.CSE (commonSubexprElim)
import Middleend.Opt.ConstFold (constFold)
import Middleend.Opt.DCE (deadCodeElim)
import Middleend.Opt.Inline (inlining)
import Middleend.Opt.KnownCon (knownConstructor)
-- import Middleend.Opt.Loopify (loopify)
import Middleend.Opt.Rematerialize (constRemat)
import Name (Fresh, Id, runFresh)
import Prettyprinter (Pretty (..), line, viaShow, vsep, (<+>))

data Stage a where
  Parsed :: Stage Parsed
  Typed :: Stage Typed
  KNormal :: Stage K.Exp
  TupleFlatten :: Int -> Stage K.Exp
  Loopify :: Int -> Stage K.Exp
  Inline :: Int -> Stage K.Exp
  Beta :: Int -> Stage K.Exp
  Assoc :: Int -> Stage K.Exp
  KnownCon :: Int -> Stage K.Exp
  CSE :: Int -> Stage K.Exp
  ConstRemat :: Int -> Stage K.Exp
  ConstFold :: Int -> Stage K.Exp
  DCE :: Int -> Stage K.Exp
  MOptimized :: Stage K.Exp
  Closure :: Stage C.Program
  Virtual :: Stage (A.Program Id Id)
  FuseBranch :: Stage (A.Program Id Id)
  Combine :: Stage (A.Program Id Id)
  DDE :: Stage (A.Program Id Id)
  BOptimized :: Stage (A.Program Id Id)
  Spill :: Stage (A.Program Id Id)
  Color :: Stage (A.Program (Id, A.XReg) (Id, A.FReg))

stageName :: Stage a -> String
stageName = \case
  Parsed -> "parsed"
  Typed -> "typed"
  KNormal -> "knormal"
  TupleFlatten {} -> "flatten"
  Loopify {} -> "loopify"
  Inline {} -> "inline"
  Beta {} -> "beta"
  Assoc {} -> "assoc"
  KnownCon {} -> "knowncon"
  CSE {} -> "cse"
  ConstRemat {} -> "constremat"
  ConstFold {} -> "constfold"
  DCE {} -> "dce"
  MOptimized -> "middle-optimized"
  Closure -> "closure"
  Virtual -> "virtual"
  FuseBranch {} -> "fusebranch"
  Combine {} -> "combine"
  DDE {} -> "dde"
  BOptimized -> "back-optimized"
  Spill -> "spill"
  Color -> "color"

data Inspect :: Effect where
  Inspect :: (Show a) => Stage a -> a -> Inspect m ()

type instance DispatchOf Inspect = Dynamic

data CompileError = ParseError String | TypeError TypeError | LintError String [Violation]
  deriving stock (Show)

instance Pretty CompileError where
  pretty = \case
    ParseError msg -> pretty msg
    TypeError err -> viaShow err
    LintError p vs -> "lint failed after" <+> pretty p <> line <> vsep (pretty <$> vs)

lints :: Stage a -> [Lint a]
lints s = invariants s <> postconditions s

invariants :: Stage a -> [Lint a]
invariants = \case
  Parsed -> []
  Typed -> []
  KNormal -> kInvariants
  TupleFlatten _ -> kInvariants
  Loopify _ -> kInvariants
  Inline _ -> kInvariants
  Beta _ -> kInvariants
  Assoc _ -> kInvariants
  KnownCon _ -> kInvariants
  CSE _ -> kInvariants
  ConstRemat _ -> kInvariants
  ConstFold _ -> kInvariants
  DCE _ -> kInvariants
  MOptimized -> kInvariants
  Closure -> cInvariants
  Virtual -> bInvariants
  FuseBranch -> bInvariants
  Combine -> bInvariants
  DDE -> bInvariants
  BOptimized -> bInvariants
  Spill -> bInvariants
  Color -> bInvariants
  where
    kInvariants = [uniqueBinding, wellScoped, joinScoped]
    cInvariants = [closedFunDef, closedMain]
    bInvariants = liftToProgram <$> [noEntryPreds, noCriticalEdges, matchingArity]

postconditions :: Stage a -> [Lint a]
postconditions = \case
  Beta _ -> [betaNormal]
  Assoc _ -> [assocNormal]
  Virtual -> liftToProgram <$> [ssaNormal, noSpillReload, consistentNextUse]
  Spill -> liftToProgram <$> [ssaNormal, consistentNextUse]
  Color -> liftToProgram <$> [callingConvention . bimap snd snd, consistentAssignment]
  _ -> []

compile :: (Error CompileError :> es, Inspect :> es, Log :> es) => Bool -> Int -> Int -> ByteString -> Eff es Builder
compile enableLint iterLimit inlineLimit input = runFresh do
  syntax <- stage Parsed $ either (throwError . ParseError) pure (runAlex input parse)
  typed <- stage Typed $ runErrorNoCallStackWith (throwError . TypeError) (typing syntax)
  knorm <- stage KNormal $ kNormal typed
  middle <- stage MOptimized $ mOptimize knorm
  closure <- stage Closure $ closureConvert middle
  virtual <- stage Virtual $ virtualify closure
  back <- stage BOptimized $ bOptimize virtual
  spilled <- stage Spill $ spill back
  colored <- stage Color . pure $ color spilled
  emit . bimap snd snd $ colored
  where
    stage :: (Show a, Inspect :> es, Error CompileError :> es) => Stage a -> Eff es a -> Eff es a
    stage s m = do
      x <- m
      send (Inspect s x)
      case foldMap ($ x) (bool [] (lints s) enableLint) of
        [] -> pure x
        vs -> throwError (LintError (stageName s) vs)

    mOptimize :: (Error CompileError :> es, Fresh :> es, Inspect :> es, Log :> es) => K.Exp -> Eff es K.Exp
    mOptimize = go 1
      where
        go iter knorm
          | iter > iterLimit = pure knorm
          | otherwise = do
              logMsg $ "iteration #" <> show iter
              next <- foldM (\e (stg, pass) -> stage (stg iter) $ pass e) knorm passes
              if knorm == next then pure next else go (iter + 1) next
        passes =
          [ -- (TupleFlatten, flattenArgs)
            (Inline, inlining inlineLimit)
          , -- , (Loopify, loopify)
            (Beta, betaConvert)
          , (Assoc, pure . assocLet)
          , (KnownCon, knownConstructor)
          , (CSE, commonSubexprElim)
          , (ConstRemat, constRemat)
          , (ConstFold, constFold)
          , (DCE, deadCodeElim)
          ]
    bOptimize virtual = foldM (\e (stg, pass) -> stage stg (pass e)) virtual passes
      where
        passes =
          [ (FuseBranch, pure . fuseCmpBranch)
          , (Combine, combine)
          , (DDE, pure . deadDefElim)
          ]
