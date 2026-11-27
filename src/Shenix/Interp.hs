{- | Interpreting lines as a state transformer over the 'World': every line
registers derivations and records what it writes; 'finish' builds them all
with one @nix build@.
-}
module Shenix.Interp (
    Interp,
    Flow (..),
    interpretLines,
    finish,
    runInterp,
) where

import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Except (ExceptT (..), except, runExceptT, throwE)
import Control.Monad.Trans.State.Strict (StateT, get, gets, modify, runStateT)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NE
import Shenix.Config (Config)
import Shenix.Error (ShenixError (..))
import Shenix.Import (Imported (..), importPath)
import Shenix.Plan (Plan (..), StdinFrom (..), StepPlan (..), planPipeline)
import Shenix.Progress (Event (..), emit)
import Shenix.Run (App, StepInputs (..), buildBatch, deliver, registerStep)
import Shenix.Syntax
import Shenix.World
import System.Directory (doesDirectoryExist, doesPathExist, getHomeDirectory, setCurrentDirectory)

type Interp = StateT World App

-- | Whether interpretation continues after a line.
data Flow = Proceed | ExitWith Int
    deriving stock (Eq, Show)

runInterp :: World -> Interp a -> IO (Either ShenixError (a, World))
runInterp world action = runExceptT (runStateT action world)

-- | Interpret lines in order until one of them is @exit@.
interpretLines :: Config -> [Line] -> Interp Flow
interpretLines cfg = \case
    [] -> pure Proceed
    line : rest ->
        interpretLine cfg line >>= \case
            Proceed -> interpretLines cfg rest
            flow -> pure flow

interpretLine :: Config -> Line -> Interp Flow
interpretLine cfg = \case
    LineBuiltin (BuiltinExit n) -> pure (ExitWith n)
    LineBuiltin (BuiltinCd dir) -> Proceed <$ changeDirectory dir
    LinePipeline pl -> Proceed <$ interpretPipeline cfg pl

changeDirectory :: Maybe FilePath -> Interp ()
changeDirectory dir = do
    target <- liftIO (maybe getHomeDirectory pure dir)
    path <- gets (`worldKey` target)
    exists <- liftIO (doesDirectoryExist path)
    if exists
        then liftIO (setCurrentDirectory path) >> modify (\w -> w{worldCwd = path})
        else lift (throwE (CdFailed target))

interpretPipeline :: Config -> Pipeline -> Interp ()
interpretPipeline cfg pl = do
    plan <- lift (except (planPipeline pl))
    stdin <- traverse (readTracked cfg) (stdinFile (NE.head (planSteps plan)))
    regs <- interpretSteps cfg stdin (planSteps plan)
    modify (recordStdout (NE.last regs) (planStdout plan))
  where
    stdinFile step = case stepStdin step of
        StdinFile f -> Just f
        _ -> Nothing

-- | Steps run in order; each one's stdout feeds the next.
interpretSteps :: Config -> Maybe Source -> NonEmpty StepPlan -> Interp (NonEmpty Registered)
interpretSteps cfg stdin (step :| rest) = do
    reg <- interpretStep cfg stdin step
    case rest of
        [] -> pure (reg :| [])
        next : more -> NE.cons reg <$> interpretSteps cfg (Just (stdoutSource reg)) (next :| more)

interpretStep :: Config -> Maybe Source -> StepPlan -> Interp Registered
interpretStep cfg stdin step = do
    reads' <- traverse (\p -> (p,) <$> readTracked cfg p) (stepReads step)
    reg <- lift (registerStep cfg step (StepInputs stdin reads'))
    modify (recordStep reg (stepWrites step))
    pure reg

-- | The last writer's version of a file, or else the file on disk.
readTracked :: Config -> FilePath -> Interp Source
readTracked cfg path =
    gets (`lookupWriter` path) >>= \case
        Just src -> src <$ reportReuse src
        Nothing -> gets (`worldKey` path) >>= lift . importFromDisk cfg path
  where
    reportReuse src = case sourceOrigin src of
        FromStep r -> emit cfg (EvReused path (registeredCommand r))
        FromDisk _ -> pure ()

importFromDisk :: Config -> FilePath -> FilePath -> App Source
importFromDisk cfg shown key = do
    exists <- liftIO (doesPathExist key)
    if not exists
        then throwE (MissingInput shown)
        else do
            imp <- ExceptT (importPath cfg key)
            emit cfg (EvImported shown (importedRoot imp) (importedKind imp))
            pure (Source (importedPath imp) (FromDisk (importedRoot imp)))

-- | Build everything registered since the last build, then deliver it.
finish :: Config -> Interp ()
finish cfg = do
    world <- get
    case batchSteps world of
        [] -> pure ()
        steps -> lift (buildBatch cfg steps >> deliver cfg world)
    modify startBatch
