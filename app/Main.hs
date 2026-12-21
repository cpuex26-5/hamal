module Main (main) where

import Control.Applicative ((<**>))
import Control.Monad (when)
import Data.ByteString.Builder (hPutBuilder)
import Data.ByteString.Lazy.Char8 qualified as BS
import Effectful (Eff, IOE, MonadIO (..), runEff, (:>))
import Effectful.Dispatch.Dynamic (interpret_)
import Effectful.Error.Static (Error, runErrorNoCallStack, throwError)
import Hamal (CompileError (..), Config (Config), Inspect (..), compile)
import Log (runLog)
import Options (Options (..), optionsP)
import Options.Applicative (execParser, fullDesc, helper, info, progDesc)
import Options.Applicative.Help (LayoutOptions (LayoutOptions), PageWidth (AvailablePerLine), Pretty (pretty), hardline, layoutPretty, renderIO)
import System.Directory (createDirectoryIfMissing, removePathForcibly)
import System.Exit (exitFailure)
import System.FilePath ((<.>), (</>))
import System.IO (Handle, IOMode (WriteMode), stderr, stdout, withFile)

pCustom :: (MonadIO m, Pretty a) => Handle -> a -> m ()
pCustom h d = liftIO . renderIO h . layoutPretty (LayoutOptions (AvailablePerLine 100 1)) $ pretty d <> hardline

dumpDir :: FilePath
dumpDir = "dist-newstyle" </> "dump"

runInspect :: (IOE :> es, Error CompileError :> es) => Options -> Eff (Inspect : es) a -> Eff es a
runInspect opts = interpret_ \(Inspect name x violations) -> do
  when opts.dump . liftIO . withFile (dumpDir </> name <.> "txt") WriteMode $ \h -> pCustom h x
  when (opts.lint && not (null violations)) $ throwError (LintError name violations)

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
