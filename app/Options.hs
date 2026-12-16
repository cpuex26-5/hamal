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
optionsP = Options <$> verboseP <*> lintP <*> iterP <*> inlineP <*> dumpP

verboseP :: Parser Bool
verboseP = switch $ short 'v' <> long "verbose" <> help "show log"

lintP :: Parser Bool
lintP = switch $ short 'l' <> long "lint" <> help "enable dynamic linter in the pass"

iterP :: Parser Int
iterP = option auto (short 'i' <> long "iter" <> help "# of optimizing iterations" <> showDefault <> value 1000 <> metavar "n")

inlineP :: Parser Int
inlineP = option auto (long "inline" <> help "upper bound for inlining" <> showDefault <> value 1000 <> metavar "n")

dumpP :: Parser Bool
dumpP = switch $ short 'd' <> long "dump" <> help "dump each ASTs to dist-newstyle/dump/"
