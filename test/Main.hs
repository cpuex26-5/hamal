module Main (main) where

import Control.Monad (filterM)
import Data.ByteString.Lazy qualified as BL
import Data.ByteString.Lazy.Char8 qualified as BLC
import Data.Maybe (listToMaybe)
import Data.Proxy (Proxy (Proxy))
import System.Directory (doesFileExist)
import System.Exit (ExitCode (..))
import System.FilePath (takeBaseName, (-<.>), (</>))
import System.IO.Temp (withSystemTempDirectory)
import System.Process.Typed (byteStringInput, proc, readProcess, setStdin)
import Test.Tasty (TestTree, askOption, defaultIngredients, defaultMainWithIngredients, includingOptions, testGroup, withResource)
import Test.Tasty.Golden (findByExtension, goldenVsString)
import Test.Tasty.Options (IsOption (..), OptionDescription (..), flagCLParser, safeReadBool)

newtype Heavy = Heavy Bool

newtype Sim = Sim FilePath

instance IsOption Heavy where
  defaultValue = Heavy False
  parseValue = fmap Heavy . safeReadBool
  optionName = pure "heavy"
  optionHelp = pure "Also run heavy tests (minrt128)"
  optionCLParser = flagCLParser Nothing (Heavy True)

instance IsOption Sim where
  defaultValue = Sim "../simulator/sim"
  parseValue = Just . Sim
  optionName = pure "sim"
  optionHelp = pure "path of the simulator"

main :: IO ()
main = do
  runs <- findByExtension [".ml"] "test/run"
  defaultMainWithIngredients (includingOptions [Option (Proxy @Heavy), Option (Proxy @Sim)] : defaultIngredients) $ askOption \(Heavy heavy) -> askOption \(Sim sim) ->
    testGroup
      "hamal"
      $ [ testGroup "run" [goldenVsString (takeBaseName ml) (ml -<.> "out") ((.uart) <$> (execute sim [ml] =<< inputOf ml)) | ml <- runs]
        , minrt sim 8
        ]
        <> [minrt sim 128 | heavy]
  where
    inputOf ml = listToMaybe <$> filterM doesFileExist [ml -<.> "in", ml -<.> "sld"]

minrt :: FilePath -> Int -> TestTree
minrt sim n =
  withResource (execute sim ["test/minrt/minrt.ml", "test/minrt/minrt" <> show n <> ".ml"] (Just "test/minrt/contest.sld")) (const (pure ())) \getRun ->
    testGroup ("minrt" <> show n) [goldenVsString "ppm" ("test/minrt/minrt" <> show n <> ".ppm") ((.uart) <$> getRun)]

newtype Run = Run {uart :: BL.ByteString}

execute :: FilePath -> [FilePath] -> Maybe FilePath -> IO Run
execute sim mls input = withSystemTempDirectory "hamal" \dir -> do
  let file ext = dir </> "prog" <> ext
  src <- BL.intercalate "\n" <$> traverse BL.readFile ("runtime/prelude.ml" : mls)
  BL.writeFile (file ".s") =<< invoke "hamal" ["--lint"] src
  _ <- invoke "isa" ["asm", file ".s"] ""
  uart <- invoke sim (foldMap (\i -> ["-i", i]) input <> [file ".bin"]) ""
  pure Run {uart}

invoke :: FilePath -> [String] -> BL.ByteString -> IO BL.ByteString
invoke exe args stdin = do
  (code, out, err) <- readProcess (setStdin (byteStringInput stdin) (proc exe args))
  case code of
    ExitSuccess -> pure out
    ExitFailure n -> fail (unwords (exe : args) <> ": exit " <> show n <> "\n" <> BLC.unpack err)
