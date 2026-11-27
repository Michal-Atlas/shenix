-- | Running scripts (one build at the end) and the interactive loop.
module Shenix.Repl (
    runScript,
    runInteractive,
) where

import Control.Monad.IO.Class (liftIO)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import Shenix.Config (Config)
import Shenix.Error (ShenixError (..), renderError)
import Shenix.Expand (expandScript)
import Shenix.Interp (Flow (..), finish, interpretLines, runInterp)
import Shenix.Parser (parseScript)
import Shenix.Syntax (Line)
import Shenix.World (World, emptyWorld)
import System.Console.Haskeline
import System.Directory (getCurrentDirectory)
import System.Exit (ExitCode (..))
import System.IO (stderr)

parseLines :: Text -> Either ShenixError [Line]
parseLines src = parseScript src >>= expandScript

-- | Parse the whole script, interpret every line, then build once.
runScript :: Config -> Text -> IO ExitCode
runScript cfg src = case parseLines src of
    Left err -> failWith err
    Right ls -> do
        world <- emptyWorld <$> getCurrentDirectory
        result <- runInterp world (interpretLines cfg ls <* finish cfg)
        either failWith (pure . flowCode . fst) result

-- | Each entry builds right away; the world carries over between entries.
runInteractive :: Config -> IO ExitCode
runInteractive cfg = do
    world <- emptyWorld <$> getCurrentDirectory
    runInputT defaultSettings (loop world ExitSuccess)
  where
    loop world code =
        readEntry >>= \case
            Nothing -> pure code
            Just src -> case parseLines src of
                Left err -> liftIO (failWith err) >>= loop world
                Right ls ->
                    liftIO (runEntry cfg world ls) >>= \case
                        (_, code', True) -> pure code'
                        (world', code', False) -> loop world' code'

{- | Run one entry; returns the new world, its exit code, and whether @exit@
was reached. On failure the previous world is kept.
-}
runEntry :: Config -> World -> [Line] -> IO (World, ExitCode, Bool)
runEntry cfg world ls =
    runInterp world (interpretLines cfg ls <* finish cfg) >>= \case
        Left err -> (world,,False) <$> failWith err
        Right (flow, world') -> pure (world', flowCode flow, flow /= Proceed)

-- | Read lines until they form a complete entry (e.g. a @for@ with its @done@).
readEntry :: InputT IO (Maybe Text)
readEntry = getInputLine "shenix> " >>= traverse (continue . T.pack)
  where
    continue acc = case parseScript acc of
        Left (ParseIncomplete _) ->
            getInputLine "> " >>= \case
                Nothing -> pure acc
                Just more -> continue (acc <> "\n" <> T.pack more)
        _ -> pure acc

flowCode :: Flow -> ExitCode
flowCode = \case
    Proceed -> ExitSuccess
    ExitWith 0 -> ExitSuccess
    ExitWith n -> ExitFailure n

failWith :: ShenixError -> IO ExitCode
failWith err = TIO.hPutStrLn stderr (renderError err) >> pure (ExitFailure 1)
