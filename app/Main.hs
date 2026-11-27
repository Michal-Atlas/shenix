module Main (main) where

import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import Options.Applicative
import Shenix.Config (Verbosity (..), loadConfig)
import Shenix.Repl (runCommand, runInteractive, runScript)
import System.Exit (exitWith)
import System.IO (hIsTerminalDevice, stdin)

data Options = Options
    { optVerbosity :: Verbosity
    , optCommand :: Maybe String
    }

optionsP :: Parser Options
optionsP =
    Options
        <$> flag Quiet Verbose (long "verbose" <> short 'v' <> help "Report each step and whether it was cached")
        <*> optional (strOption (short 'c' <> metavar "LINE" <> help "Run one line and exit"))

main :: IO ()
main = do
    opts <- execParser (info (optionsP <**> helper) (fullDesc <> progDesc "A shell where every pipeline step is a Nix derivation"))
    cfg <- loadConfig (optVerbosity opts)
    interactive <- hIsTerminalDevice stdin
    exitWith =<< case optCommand opts of
        Just line -> runCommand cfg (T.pack line)
        Nothing
            | interactive -> runInteractive cfg
            | otherwise -> runScript cfg . T.lines =<< TIO.getContents
