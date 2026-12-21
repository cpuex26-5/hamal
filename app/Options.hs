{-# LANGUAGE ApplicativeDo #-}

module Options (Options (..), optionsP) where

import Options.Applicative (Parser, auto, help, long, metavar, option, short, showDefault, switch, value)

data Options = Options
  { verbose :: Bool
  , lint :: Bool
  , iter :: Int
  , inline :: Int
  , dump :: Bool
  }

optionsP :: Parser Options
optionsP = do
  verbose <- switch $ short 'v' <> long "verbose" <> help "show log"
  lint <- switch $ short 'l' <> long "lint" <> help "enable dynamic linter in the pass"
  iter <- option auto (short 'i' <> long "iter" <> help "# of optimizing iterations" <> showDefault <> value 1000 <> metavar "n")
  inline <- option auto (long "inline" <> help "upper bound for inlining" <> showDefault <> value 1000 <> metavar "n")
  dump <- switch $ short 'd' <> long "dump" <> help "dump each ASTs to dist-newstyle/dump/"
  pure $ Options {..}
