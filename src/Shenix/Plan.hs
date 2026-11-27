{- | Splitting a pipeline into one build step per command, with the files
each step reads and writes taken from its marked arguments.
-}
module Shenix.Plan (
    StdinFrom (..),
    StepPlan (..),
    Plan (..),
    planPipeline,
    stepArgv,
) where

import Data.List (nub)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NE
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Shenix.Error (ShenixError (..))
import Shenix.Syntax
import System.FilePath (isAbsolute, normalise, splitDirectories)

data StdinFrom
    = -- | Read from @/dev/null@.
      StdinNone
    | -- | Read a tracked file (@<@).
      StdinFile FilePath
    | -- | Read the stdout of the previous step.
      StdinPrevious
    deriving stock (Eq, Show)

data StepPlan = StepPlan
    { stepIndex :: Int
    , stepCommand :: Command
    , stepStdin :: StdinFrom
    , stepReads :: [FilePath]
    -- ^ @<*@ and @<*>@ paths, staged before the command runs.
    , stepWrites :: [FilePath]
    -- ^ @>*@ and @<*>@ paths (relative), collected after it runs.
    }
    deriving stock (Eq, Show)

data Plan = Plan
    { planSteps :: NonEmpty StepPlan
    , planStdout :: Maybe Redirect
    }
    deriving stock (Eq, Show)

planPipeline :: Pipeline -> Either ShenixError Plan
planPipeline pl = do
    mapM_ (mapM_ validateArg . commandArgs) (pipelineSteps pl)
    Right (Plan (NE.zipWith planStep (1 :| [2 ..]) (pipelineSteps pl)) (pipelineStdout pl))
  where
    firstStdin = maybe StdinNone StdinFile (pipelineStdin pl)
    planStep i cmd = StepPlan i cmd (if i == 1 then firstStdin else StdinPrevious) (readsOf cmd) (writesOf cmd)
    readsOf cmd = nub [p | ArgFile m p <- commandArgs cmd, m /= MarkOut]
    writesOf cmd = nub [p | ArgFile m p <- commandArgs cmd, m /= MarkIn]

-- | Marked paths must be usable inside the step's work directory.
validateArg :: Argument -> Either ShenixError ()
validateArg = \case
    ArgText _ -> Right ()
    ArgFile _ "" -> Left (InvalidPath "" "empty path")
    ArgFile m p
        | m /= MarkIn && isAbsolute p -> Left (InvalidPath p "outputs must be relative paths")
        | not (isAbsolute p) && ".." `elem` splitDirectories p ->
            Left (InvalidPath p "relative paths may not leave the working directory")
        | not (isAbsolute p) && normalise p == "." -> Left (InvalidPath p "not a file")
        | otherwise -> Right ()

{- | The argv the step runs, markers removed. Absolute inputs are replaced
by their store paths; relative ones are staged at the same relative path.
-}
stepArgv :: Map FilePath FilePath -> Command -> [Text]
stepArgv storePaths (Command name args) = name : map render args
  where
    render = \case
        ArgText t -> t
        ArgFile _ p -> T.pack (Map.findWithDefault p p storePaths)
