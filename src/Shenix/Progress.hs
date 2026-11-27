-- | Progress reporting for @--verbose@.
module Shenix.Progress (
    ImportKind (..),
    StepStatus (..),
    Event (..),
    renderEvent,
    emit,
) where

import Control.Monad (when)
import Control.Monad.IO.Class (MonadIO, liftIO)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import Shenix.Config (Config (..), Verbosity (..))
import Shenix.StorePath (StorePath (..))
import Shenix.Syntax (Command (..), Pipeline (..), renderCommand)
import System.IO (stderr)

data ImportKind = AlreadyInStore | AddedToStore
    deriving stock (Eq, Show)

data StepStatus = StepCached | StepBuilding
    deriving stock (Eq, Show)

data Event
    = EvPipeline Pipeline
    | EvResolved Text FilePath
    | EvImported FilePath StorePath ImportKind
    | EvRegistered Int StorePath
    | EvStep Int Int Command StepStatus StorePath
    | EvLinked FilePath FilePath
    deriving stock (Eq, Show)

renderEvent :: Event -> Text
renderEvent = \case
    EvPipeline pl -> "pipeline: " <> T.intercalate " | " (map renderCommand (stepsOf pl))
    EvResolved cmd bin -> "resolve " <> cmd <> " -> " <> T.pack bin
    EvImported p sp kind -> "input " <> T.pack p <> " " <> importLabel kind <> " " <> path sp
    EvRegistered i drv -> "[" <> showT i <> "] derivation " <> path drv
    EvStep i n cmd st out -> stepLine i n cmd st out
    EvLinked from to -> "link " <> T.pack from <> " -> " <> T.pack to

stepLine :: Int -> Int -> Command -> StepStatus -> StorePath -> Text
stepLine i n cmd st out =
    "[" <> showT i <> "/" <> showT n <> "] " <> renderCommand cmd <> "  " <> statusLabel st <> "  " <> path out

statusLabel :: StepStatus -> Text
statusLabel = \case
    StepCached -> "cached"
    StepBuilding -> "building"

importLabel :: ImportKind -> Text
importLabel = \case
    AlreadyInStore -> "already in store"
    AddedToStore -> "added"

stepsOf :: Pipeline -> [Command]
stepsOf = foldr (:) [] . pipelineSteps

path :: StorePath -> Text
path = T.pack . unStorePath

showT :: Int -> Text
showT = T.pack . show

-- | Print an event to stderr when running verbosely.
emit :: (MonadIO m) => Config -> Event -> m ()
emit cfg ev = when (configVerbosity cfg == Verbose) $ liftIO (TIO.hPutStrLn stderr (renderEvent ev))
