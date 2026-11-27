-- | Diagnostic lines selected by the verbose flags.
module Shenix.Progress (
    ImportKind (..),
    StepStatus (..),
    Event (..),
    eventFlag,
    renderEvent,
    shortPath,
    emit,
) where

import Control.Monad (when)
import Control.Monad.IO.Class (MonadIO, liftIO)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import Shenix.Config (Config (..))
import Shenix.StorePath (StorePath (..))
import Shenix.Syntax (Command, renderCommand)
import Shenix.Verbosity (VerboseFlag (..), Verbosity, has)
import System.IO (stderr)

data ImportKind = AlreadyInStore | AddedToStore
    deriving stock (Eq, Show)

-- | A step's state before the build starts.
data StepStatus = StepCached | StepTodo
    deriving stock (Eq, Show)

data Event
    = EvResolved Text FilePath
    | EvImported FilePath StorePath ImportKind
    | EvReused FilePath Command
    | EvStep Command StepStatus StorePath
    | EvLinked FilePath FilePath
    deriving stock (Eq, Show)

-- | The verbose flag that enables an event.
eventFlag :: Event -> VerboseFlag
eventFlag = \case
    EvResolved{} -> ShowResolve
    EvImported{} -> ShowInputs
    EvReused{} -> ShowInputs
    EvStep{} -> ShowSteps
    EvLinked{} -> ShowLinks

renderEvent :: Verbosity -> Event -> Text
renderEvent v = \case
    EvResolved cmd bin -> "resolve " <> cmd <> " -> " <> path v bin
    EvImported p sp kind -> "input " <> T.pack p <> " (" <> importLabel kind <> ") " <> path v (unStorePath sp)
    EvReused p cmd -> "input " <> T.pack p <> " (written by: " <> renderCommand cmd <> ")"
    EvStep cmd st out -> statusLabel st <> " " <> renderCommand cmd <> suffix (unStorePath out)
    EvLinked from to -> "link " <> T.pack from <> " -> " <> path v to
  where
    suffix p = if has ShowPaths v then "  " <> T.pack p else ""

statusLabel :: StepStatus -> Text
statusLabel = \case
    StepCached -> "[cached]"
    StepTodo -> "[todo]"

importLabel :: ImportKind -> Text
importLabel = \case
    AlreadyInStore -> "already in store"
    AddedToStore -> "added"

-- | Full paths with the @paths@ flag, otherwise 'shortPath'.
path :: Verbosity -> FilePath -> Text
path v p = if has ShowPaths v then T.pack p else shortPath p

-- | A store path without the store directory and hash: @jq-1.8/bin/jq@.
shortPath :: FilePath -> Text
shortPath p = case T.breakOn "/nix/store/" (T.pack p) of
    (_, rest) | not (T.null rest) -> T.drop 1 (T.dropWhile (/= '-') (T.drop 11 rest))
    _ -> T.pack p

-- | Print an event to stderr when its flag is enabled.
emit :: (MonadIO m) => Config -> Event -> m ()
emit cfg ev =
    when (has (eventFlag ev) v) $ liftIO (TIO.hPutStrLn stderr (renderEvent v ev))
  where
    v = configVerbosity cfg
