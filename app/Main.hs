module Main (main) where

import Control.Applicative ((<**>))
import Control.Monad (when)
import Data.ByteString.Builder (hPutBuilder)
import Data.ByteString.Lazy.Char8 qualified as BS
import Effectful (Eff, IOE, MonadIO (..), runEff, (:>))
import Effectful.Dispatch.Dynamic (interpret_)
import Effectful.Error.Static (Error, runErrorNoCallStack, throwError)
import Hamal (CompileError (..), Config (Config), Inspect (..), Stage (..), compile, stageName)
import Log (runLog)
import Options (Options (..), optionsP)
import Options.Applicative (execParser, fullDesc, helper, info, progDesc)
import Options.Applicative.Help (LayoutOptions (LayoutOptions), PageWidth (AvailablePerLine), Pretty (pretty), hardline, layoutPretty, renderIO)
import System.Directory (createDirectoryIfMissing, removePathForcibly)
import System.Exit (exitFailure)
import System.FilePath ((<.>), (</>))
import System.IO (Handle, IOMode (WriteMode), stderr, stdout, withFile)
import Text.Pretty.Simple qualified as P

pSimple :: (MonadIO m, Show a) => Handle -> a -> m ()
pSimple = P.pHPrintOpt P.CheckColorTty P.defaultOutputOptionsDarkBg {P.outputOptionsCompact = True}

pCustom :: (MonadIO m, Pretty a) => Handle -> a -> m ()
pCustom h d = liftIO . renderIO h . layoutPretty (LayoutOptions (AvailablePerLine 100 1)) $ pretty d <> hardline

dumpDir :: FilePath
dumpDir = "dist-newstyle" </> "dump"

dumpName :: Stage a -> FilePath
dumpName s = maybe name (\i -> name <> "-" <> show i) (iteration s) <.> "txt"
  where
    name = stageName s
    iteration = \case
      Parsed -> Nothing
      Typed -> Nothing
      KNormal -> Nothing
      TupleFlatten i -> Just i
      Loopify i -> Just i
      Inline i -> Just i
      Beta i -> Just i
      Assoc i -> Just i
      KnownCon i -> Just i
      CSE i -> Just i
      ConstRemat i -> Just i
      ConstFold i -> Just i
      DCE i -> Just i
      MOptimized -> Nothing
      Closure -> Nothing
      Virtual -> Nothing
      FuseBranch -> Nothing
      Combine -> Nothing
      DDE -> Nothing
      BOptimized -> Nothing
      Spill -> Nothing
      Color -> Nothing

runInspect :: (IOE :> es, Error CompileError :> es) => Options -> Eff (Inspect : es) a -> Eff es a
runInspect opts = interpret_ \(Inspect s x violations) -> do
  when opts.dump . liftIO . withFile (dumpDir </> dumpName s) WriteMode $ \h -> case s of
    Parsed -> pSimple h x
    Typed -> pSimple h x
    KNormal -> pCustom h x
    TupleFlatten {} -> pCustom h x
    Loopify {} -> pCustom h x
    Inline {} -> pCustom h x
    Beta {} -> pCustom h x
    Assoc {} -> pCustom h x
    KnownCon {} -> pCustom h x
    CSE {} -> pCustom h x
    ConstRemat {} -> pCustom h x
    ConstFold {} -> pCustom h x
    DCE {} -> pCustom h x
    MOptimized -> pCustom h x
    Closure -> pCustom h x
    Virtual -> pCustom h x
    FuseBranch -> pCustom h x
    Combine -> pCustom h x
    DDE -> pCustom h x
    BOptimized -> pCustom h x
    Spill -> pCustom h x
    Color -> pCustom h x
  when (opts.lint && not (null violations)) $ throwError (LintError (stageName s) violations)

main :: IO ()
main = do
  opts <- execParser $ info (optionsP <**> helper) (fullDesc <> progDesc "Hamal: A MinCaml compiler written in Haskell.")
  when opts.dump $ removePathForcibly dumpDir *> createDirectoryIfMissing True dumpDir
  input <- BS.getContents
  let config = Config opts.iter opts.inline
  m <- runEff . runErrorNoCallStack @CompileError . runInspect opts . runLog opts.verbose . compile config $ input
  case m of
    Left err -> pCustom stderr err >> exitFailure
    Right bb -> when opts.dump (withFile (dumpDir </> "emit.s") WriteMode (`hPutBuilder` bb)) *> hPutBuilder stdout bb
