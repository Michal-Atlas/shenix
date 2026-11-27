module Main (main) where

import Data.List (intercalate)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import Options.Applicative
import Shenix.Config (loadConfig)
import Shenix.Repl (runCommand, runInteractive, runScript)
import Shenix.Verbosity
import System.Environment (getArgs)
import System.Exit (exitWith)
import System.IO (hIsTerminalDevice, stdin)

data Options = Options
    { optLevel :: Int
    , optFlags :: [Set VerboseFlag]
    , optCommand :: Maybe String
    }

optionsP :: Parser Options
optionsP =
    Options
        <$> verboseCountP
        <*> many (option (eitherReader parseFlags) (long "verbose" <> metavar "FLAGS" <> help flagsHelp))
        <*> optional (strOption (short 'c' <> metavar "LINE" <> help "Run one line and exit"))

-- | How many times @-v@ was given.
verboseCountP :: Parser Int
verboseCountP = length <$> many (flag' () (short 'v' <> help "More output; repeat for more (-vvvv)"))

flagsHelp :: String
flagsHelp = "Comma-separated, any of: " <> intercalate ", " (map flagName [minBound .. maxBound])

verbosityOf :: Options -> Verbosity
verbosityOf opts = Verbosity (Set.unions (flagsForLevel (optLevel opts) : optFlags opts))

main :: IO ()
main = do
    args <- normaliseArgs <$> getArgs
    opts <- handleParseResult (execParserPure defaultPrefs parserInfo args)
    cfg <- loadConfig (verbosityOf opts)
    interactive <- hIsTerminalDevice stdin
    exitWith =<< case optCommand opts of
        Just line -> runCommand cfg (T.pack line)
        Nothing
            | interactive -> runInteractive cfg
            | otherwise -> runScript cfg . T.lines =<< TIO.getContents

parserInfo :: ParserInfo Options
parserInfo =
    info (optionsP <**> helper) (fullDesc <> progDesc "A shell where every pipeline step is a Nix derivation")
