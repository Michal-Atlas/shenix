{- | Splitting a pipeline into one build step per command, deciding where
each step reads stdin from and which files it stages or produces.
-}
module Shenix.Plan (
    StdinFrom (..),
    StageSource (..),
    Staged (..),
    StepPlan (..),
    Plan (..),
    HostView (..),
    planPipeline,
    cwdInputs,
    rewriteArgs,
) where

import Data.List (mapAccumL)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NE
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (mapMaybe)
import Data.Text qualified as T
import Shenix.Outputs (absolutePathArgs, pathArgs)
import Shenix.Syntax (Command (..), Pipeline (..))

data StdinFrom
    = -- | Read from @/dev/null@.
      StdinNone
    | -- | Read a file from the working directory (@<@).
      StdinInput FilePath
    | -- | Read the stdout of the previous step.
      StdinPrevious
    deriving stock (Eq, Show)

data StageSource
    = -- | The file exists in the working directory.
      FromCwd
    | -- | The file may be produced by an earlier step (1-based index).
      FromStep Int
    deriving stock (Eq, Show)

-- | A file copied into the step's work directory before it runs.
data Staged = Staged
    { stagedPath :: FilePath
    , stagedSource :: StageSource
    }
    deriving stock (Eq, Show)

data StepPlan = StepPlan
    { stepIndex :: Int
    , stepCommand :: Command
    , stepStdin :: StdinFrom
    , stepStaged :: [Staged]
    , stepOutputs :: [FilePath]
    -- ^ Paths collected into the step's output if the command creates them.
    , stepHostFiles :: [FilePath]
    -- ^ Absolute arguments naming host files; imported and rewritten to store paths.
    }
    deriving stock (Eq, Show)

data Plan = Plan
    { planSteps :: NonEmpty StepPlan
    , planStdout :: Maybe FilePath
    }
    deriving stock (Eq, Show)

-- | What planning needs to know about the host's files.
data HostView = HostView
    { cwdHas :: FilePath -> Bool
    -- ^ Does this relative path exist in the working directory?
    , isHostFile :: FilePath -> Bool
    -- ^ Is this absolute path a regular file on the host?
    }

planPipeline :: HostView -> Pipeline -> Plan
planPipeline host pl = Plan steps (pipelineStdout pl)
  where
    numbered = NE.zip (1 :| [2 ..]) (pipelineSteps pl)
    steps = snd (mapAccumL (planStep host firstStdin) Map.empty numbered)
    firstStdin = maybe StdinNone StdinInput (pipelineStdin pl)

-- | Plan one step; the map records which step last declared each output.
planStep :: HostView -> StdinFrom -> Map FilePath Int -> (Int, Command) -> (Map FilePath Int, StepPlan)
planStep host firstStdin produced (i, cmd) = (produced', StepPlan i cmd stdin staged outputs hostFiles)
  where
    exists = cwdHas host
    hostFiles = filter (isHostFile host) (absolutePathArgs cmd)
    paths = pathArgs cmd
    staged = mapMaybe (stageFor exists produced) paths
    outputs = filter (not . exists) paths
    produced' = Map.union (Map.fromList [(p, i) | p <- outputs]) produced
    stdin = if i == 1 then firstStdin else StdinPrevious

stageFor :: (FilePath -> Bool) -> Map FilePath Int -> FilePath -> Maybe Staged
stageFor exists produced p
    | exists p = Just (Staged p FromCwd)
    | otherwise = Staged p . FromStep <$> Map.lookup p produced

-- | Every host file (working directory or absolute) the plan imports into the store.
cwdInputs :: Plan -> [FilePath]
cwdInputs plan = concatMap stepInputs (NE.toList (planSteps plan))
  where
    stepInputs s =
        stdinInput (stepStdin s)
            ++ [stagedPath st | st <- stepStaged s, stagedSource st == FromCwd]
            ++ stepHostFiles s
    stdinInput = \case
        StdinInput f -> [f]
        _ -> []

-- | Replace arguments that exactly match a key, e.g. host files by store paths.
rewriteArgs :: Map FilePath FilePath -> Command -> Command
rewriteArgs replacements (Command name args) = Command name (map replace args)
  where
    replace arg = maybe arg T.pack (Map.lookup (T.unpack arg) replacements)
