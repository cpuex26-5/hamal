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

instance IsOption Heavy where
  defaultValue = Heavy False
  parseValue = fmap Heavy . safeReadBool
  optionName = pure "heavy"
  optionHelp = pure "Also run heavy tests (minrt128)"
  optionCLParser = flagCLParser Nothing (Heavy True)

main :: IO ()
main = do
  runs <- findByExtension [".ml"] "test/run"
  defaultMainWithIngredients (includingOptions [Option (Proxy @Heavy)] : defaultIngredients) $ askOption \(Heavy heavy) ->
    testGroup
      "hamal"
      $ [ testGroup "run" [goldenVsString (takeBaseName ml) (ml -<.> "out") ((.uart) <$> (execute [ml] =<< inputOf ml)) | ml <- runs]
        , minrt 8
        ]
        <> [minrt 128 | heavy]
  where
    inputOf ml = listToMaybe <$> filterM doesFileExist [ml -<.> "in", ml -<.> "sld"]

minrt :: Int -> TestTree
minrt n =
  withResource (execute ["test/minrt/minrt.ml", "test/minrt/minrt" <> show n <> ".ml"] (Just "test/minrt/contest.sld")) (const (pure ())) \getRun ->
    testGroup ("minrt" <> show n) [goldenVsString "ppm" ("test/minrt/minrt" <> show n <> ".ppm") ((.uart) <$> getRun)]

newtype Run = Run {uart :: BL.ByteString}

execute :: [FilePath] -> Maybe FilePath -> IO Run
execute mls input = withSystemTempDirectory "hamal" \dir -> do
  let file ext = dir </> "prog" <> ext
  src <- BL.intercalate "\n" <$> traverse BL.readFile ("runtime/prelude.ml" : mls)
  BL.writeFile (file ".s") =<< invoke "hamal" ["--lint"] src
  -- TODO: original asm
  _ <- invoke "riscv64-unknown-elf-as" ["-march=rv32if", "-mabi=ilp32", file ".s", "-o", file ".o"] ""
  _ <- invoke "riscv64-unknown-elf-ld" ["-m", "elf32lriscv", "-Ttext=0", "-e", "0", file ".o", "-o", file ".elf"] ""
  _ <- invoke "riscv64-unknown-elf-objcopy" ["-O", "binary", file ".elf", file ".bin"] ""
  -- TODO: submodule
  uart <- invoke "../simulator/sim" (foldMap (\i -> ["-i", i]) input <> [file ".bin"]) ""
  pure Run {uart}

invoke :: FilePath -> [String] -> BL.ByteString -> IO BL.ByteString
invoke exe args stdin = do
  (code, out, err) <- readProcess (setStdin (byteStringInput stdin) (proc exe args))
  case code of
    ExitSuccess -> pure out
    ExitFailure n -> fail (unwords (exe : args) <> ": exit " <> show n <> "\n" <> BLC.unpack err)
