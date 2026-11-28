module Main (main) where

import Control.Applicative ((<**>))
import Control.Monad (when)
import Data.ByteString.Builder (hPutBuilder)
import Data.ByteString.Lazy.Char8 qualified as BS
import Effectful (Eff, IOE, MonadIO (..), runEff, (:>))
import Effectful.Dispatch.Dynamic (interpret_)
import Effectful.Error.Static (runErrorNoCallStack)
import GHC.IO.StdHandles (stderr, stdout, withFile)
import Hamal (CompileError (..), Inspect (..), Stage (..), compile, phase, phaseName)
import Log (runLog)
import Options (Options (..), optionsP)
import Options.Applicative (execParser, fullDesc, helper, info, progDesc)
import Options.Applicative.Help (LayoutOptions (LayoutOptions), PageWidth (AvailablePerLine), Pretty (pretty), hardline, layoutPretty, renderIO)
import System.Directory (createDirectoryIfMissing, removePathForcibly)
import System.Exit (exitFailure)
import System.FilePath ((<.>), (</>))
import System.IO (Handle, IOMode (WriteMode))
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
    name = phaseName (phase s)
    iteration = \case
      SParsed -> Nothing
      STyped -> Nothing
      SKNormal -> Nothing
      STupleFlatten i -> Just i
      SBeta i -> Just i
      SAssoc i -> Just i
      SConstRemat i -> Just i
      SConstFold i -> Just i
      SElim i -> Just i
      SOptimized -> Nothing
      SClosure -> Nothing
      SVirtual -> Nothing
      SRegAlloc -> Nothing

runInspect :: (IOE :> es) => Options -> Eff (Inspect : es) a -> Eff es a
runInspect opts = interpret_ \(Inspect s x) ->
  when opts.dump . liftIO . withFile (dumpDir </> dumpName s) WriteMode $ \h -> case s of
    SParsed -> pSimple h x
    STyped -> pSimple h x
    SKNormal -> pCustom h x
    STupleFlatten {} -> pCustom h x
    SBeta {} -> pCustom h x
    SAssoc {} -> pCustom h x
    SConstRemat {} -> pCustom h x
    SConstFold {} -> pCustom h x
    SElim {} -> pCustom h x
    SOptimized -> pCustom h x
    SClosure -> pCustom h x
    SVirtual -> pCustom h x
    SRegAlloc -> pCustom h x

main :: IO ()
main = do
  opts <- execParser $ info (optionsP <**> helper) (fullDesc <> progDesc "Hamal: A MinCaml compiler written in Haskell.")
  when opts.dump $ removePathForcibly dumpDir *> createDirectoryIfMissing True dumpDir
  input <- BS.getContents
  m <- runEff . runErrorNoCallStack @CompileError . runInspect opts . runLog opts.verbose . compile opts.lint opts.iter $ input
  case m of
    Left err -> pCustom stderr err >> exitFailure
    Right bb -> when opts.dump (withFile (dumpDir </> "emit.s") WriteMode (`hPutBuilder` bb)) *> hPutBuilder stdout bb
