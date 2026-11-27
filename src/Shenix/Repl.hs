-- | The interactive loop and non-interactive script execution.
module Shenix.Repl (
    runInteractive,
    runScript,
    runCommand,
) where

import Control.Monad.IO.Class (liftIO)
import Data.Text (Text)
import Data.Text qualified as T
import Shenix.Config (Config)
import Shenix.Run (Outcome (..), runLine)
import System.Console.Haskeline
import System.Exit (ExitCode (..))

-- | Run a single line, as for @shenix -c@.
runCommand :: Config -> Text -> IO ExitCode
runCommand cfg src = outcomeCode <$> runLine cfg src

-- | Run lines in order; stop at @exit@. Returns the last exit code.
runScript :: Config -> [Text] -> IO ExitCode
runScript cfg = go ExitSuccess
  where
    go code [] = pure code
    go _ (l : ls) =
        runLine cfg l >>= \case
            Stop code -> pure code
            Continue code -> go code ls

runInteractive :: Config -> IO ExitCode
runInteractive cfg = runInputT defaultSettings (loop ExitSuccess)
  where
    loop code =
        getInputLine "shenix> " >>= \case
            Nothing -> pure code
            Just l ->
                liftIO (runLine cfg (T.pack l)) >>= \case
                    Stop c -> pure c
                    Continue c -> loop c

outcomeCode :: Outcome -> ExitCode
outcomeCode = \case
    Stop c -> c
    Continue c -> c
