module Main (main) where

import Data.List (intercalate)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import GHC.IO.Encoding (setFileSystemEncoding, setForeignEncoding, setLocaleEncoding, utf8)
import Options.Applicative
import Shenix.Config (Config (..), loadConfig)
import Shenix.Repl (runInteractive, runScript)
import Shenix.Verbosity
import System.Environment (getArgs)
import System.Exit (exitWith)
import System.IO (hIsTerminalDevice, hSetEncoding, stderr, stdin, stdout)

data Options = Options
    { optLevel :: Int
    , optFlags :: [Set VerboseFlag]
    , optDryRun :: Bool
    , optCommand :: Maybe String
    , optScript :: Maybe FilePath
    }

optionsP :: Parser Options
optionsP =
    Options
        <$> verboseCountP
        <*> many (option (eitherReader parseFlags) (long "verbose" <> metavar "FLAGS" <> help flagsHelp))
        <*> switch (long "dry-run" <> short 'n' <> help "Show the dependency tree of what would run, without building anything")
        <*> optional (strOption (short 'c' <> metavar "SCRIPT" <> help "Run a script given inline and exit"))
        <*> optional (strArgument (metavar "FILE" <> help "Run a script file"))

-- | How many times @-v@ was given.
verboseCountP :: Parser Int
verboseCountP = length <$> many (flag' () (short 'v' <> help "More output; repeat for more (-vvvv)"))

flagsHelp :: String
flagsHelp = "Comma-separated, any of: " <> intercalate ", " (map flagName [minBound .. maxBound])

verbosityOf :: Options -> Verbosity
verbosityOf opts = Verbosity (Set.unions (flagsForLevel (optLevel opts) : optFlags opts))

main :: IO ()
main = do
    useUtf8
    args <- normaliseArgs <$> getArgs
    opts <- handleParseResult (execParserPure defaultPrefs parserInfo args)
    cfg <- (\c -> c{configDryRun = optDryRun opts}) <$> loadConfig (verbosityOf opts)
    interactive <- hIsTerminalDevice stdin
    exitWith =<< case (optCommand opts, optScript opts) of
        (Just script, _) -> runScript cfg (T.pack script)
        (Nothing, Just file) -> runScript cfg =<< TIO.readFile file
        (Nothing, Nothing)
            | interactive -> runInteractive cfg
            | otherwise -> runScript cfg =<< TIO.getContents

{- | shenix's own text (tree drawing, messages, scripts, arguments, file
names) is UTF-8 whatever the
locale says; with @LANG=C@ the default encoding cannot even write @├@.
Command output is passed through as raw bytes and is unaffected.
-}
useUtf8 :: IO ()
useUtf8 = do
    setLocaleEncoding utf8
    setFileSystemEncoding utf8 -- command-line arguments and file names
    setForeignEncoding utf8
    mapM_ (`hSetEncoding` utf8) [stdin, stdout, stderr]

parserInfo :: ParserInfo Options
parserInfo =
    info (optionsP <**> helper) (fullDesc <> progDesc "A shell where every pipeline step is a Nix derivation")
