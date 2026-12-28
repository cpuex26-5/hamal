module Hamal (Inspect (..), Config (..), compile, CompileError (..)) where

import Backend.Color (color)
import Backend.Emit (emit)
import Backend.Lint.Asm (consistentNextUse, liftToProgram, matchingArity, noCriticalEdges, noEntryPreds, noSpillReload, ssaNormal)
import Backend.Lint.Color (callingConvention, consistentAssignment)
import Backend.Opt.Combine (combine)
import Backend.Opt.DDE (deadDefElim)
import Backend.Opt.FuseCmpBranch (fuseCmpBranch)
import Backend.Spill (spill)
import Backend.Ssa (reconstruct)
import Backend.Virtual (virtualify)
import Control.Monad (foldM)
import Data.Bifunctor (bimap)
import Data.ByteString.Builder (Builder)
import Data.ByteString.Lazy.Char8 (ByteString)
import Effectful (Dispatch (..), DispatchOf, Eff, Effect, (:>))
import Effectful.Dispatch.Dynamic (send)
import Effectful.Error.Static (Error, runErrorNoCallStackWith, throwError)
import Frontend.Lexer (runAlex)
import Frontend.Parser (parse)
import Frontend.Typing (TypeError, typing)
import Lint (Violation)
import Log (Log, logMsg)
import Middleend.Closure (closureConvert)
import Middleend.KNormal (kNormal)
import Middleend.Lint.Closure (closedFunDef, closedMain)
import Middleend.Lint.KNormal (assocNormal, betaNormal, joinScoped, uniqueBinding, wellScoped)
import Middleend.Opt.Assoc (assocLet)
import Middleend.Opt.CSE (commonSubexprElim)
import Middleend.Opt.ConstFold (constFold)
import Middleend.Opt.CopyPropagate (copyPropagate)
import Middleend.Opt.DCE (deadCodeElim)
import Middleend.Opt.Inline (inlining)
import Middleend.Opt.KnownCon (knownConstructor)
import Middleend.Opt.Localize (localizeConsts)
import Middleend.Opt.Loopify (loopify)
import Name (runFresh)
import Prettyprinter (Pretty (..), line, viaShow, vsep, (<+>))

data Inspect :: Effect where
  Inspect :: (Pretty a) => String -> a -> ~[Violation] -> Inspect m ()

type instance DispatchOf Inspect = Dynamic

data CompileError = ParseError String | TypeError TypeError | LintError String [Violation]
  deriving stock (Show)

instance Pretty CompileError where
  pretty = \case
    ParseError msg -> pretty msg
    TypeError err -> viaShow err
    LintError p vs -> "lint failed after" <+> pretty p <> line <> vsep (pretty <$> vs)

data Config = Config {iterLimit :: Int, inlineLimit :: Int}

compile :: (Error CompileError :> es, Inspect :> es, Log :> es) => Config -> ByteString -> Eff es Builder
compile Config {iterLimit, inlineLimit} input = runFresh do
  syntax <- stage "parsed" [] $ either (throwError . ParseError) pure (runAlex input parse)
  typed <- stage "typed" [] $ runErrorNoCallStackWith (throwError . TypeError) (typing syntax)
  knorm <- middle "knormal" [] $ kNormal typed
  optimized <- middle "middle-optimized" [] $ mOptimize 1 knorm
  closure <- stage "closure" [closedFunDef, closedMain] $ closureConvert optimized
  virtual <- back "virtual" [ssaNormal, noSpillReload, consistentNextUse] $ virtualify closure
  lowered <- back "back-optimized" [] $ bOptimize virtual
  spilled <- back "spill" [] . pure $ spill lowered
  reconstructed <- back "reconstruct" [ssaNormal, consistentNextUse] $ reconstruct spilled
  colored <- back "color" [callingConvention . bimap snd snd, consistentAssignment] . pure $ color reconstructed
  emit . bimap snd snd $ colored
  where
    stage name lints m = do
      x <- m
      send $ Inspect name x (foldMap ($ x) lints)
      pure x
    middle name posts = stage name ([uniqueBinding, wellScoped, joinScoped] <> posts)
    back name posts = stage name (liftToProgram <$> [noEntryPreds, noCriticalEdges, matchingArity] <> posts)

    mOptimize iter knorm
      | iter > iterLimit = pure knorm
      | otherwise = do
          logMsg $ "iteration #" <> show iter
          next <- foldM (\e (name, posts, pass) -> middle (name <> "-" <> show iter) posts (pass e)) knorm passes
          if knorm == next then pure next else mOptimize (iter + 1) next
      where
        passes =
          [ -- ("flatten", [], flattenArgs)
            ("inline", [], inlining inlineLimit)
          , ("loopify", [], loopify)
          , ("beta", [betaNormal], copyPropagate)
          , ("assoc", [assocNormal], pure . assocLet)
          , ("knowncon", [], knownConstructor)
          , ("cse", [], commonSubexprElim)
          , ("constremat", [], localizeConsts)
          , ("constfold", [], constFold)
          , ("dce", [], deadCodeElim)
          ]

    bOptimize virtual = foldM (\e (name, pass) -> back name [] (pass e)) virtual passes
      where
        passes =
          [ ("fusebranch", pure . fuseCmpBranch)
          , ("combine", combine)
          , ("dde", pure . deadDefElim)
          ]
