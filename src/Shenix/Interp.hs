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
import Data.Maybe (isJust)
import Shenix.Config (Config (..))
import Shenix.Error (ShenixError (..))
import Shenix.Import (Imported (..), importPath)
import Shenix.Plan (Plan (..), StdinFrom (..), StepPlan (..), planPipeline)
import Shenix.Progress (Event (..), emit)
import Shenix.Run (App, StepInputs (..), buildBatch, deliver, dryRun, registerGroup, registerStep)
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
    LinePipeline pl -> Proceed <$ interpretPipeline cfg Nothing pl
    LineGroup body ToStdout -> interpretLines cfg body
    LineGroup body output -> interpretGroup cfg body output

{- | A redirected or piped group: its lines run as usual, but the stdout they
do not redirect is captured into one group derivation instead of printed.
An @exit@ inside still completes the redirection, then propagates.
-}
interpretGroup :: Config -> [Line] -> GroupOutput -> Interp Flow
interpretGroup cfg body output = do
    outer <- get
    modify (\w -> w{worldPrints = [], worldCapturing = True})
    flow <- interpretLines cfg body
    captured <- gets batchPrints
    modify (\w -> w{worldPrints = worldPrints outer, worldCapturing = worldCapturing outer})
    previous <- appendedTo cfg (groupRedirect output)
    use <- stdoutUse (groupRedirect output) (case output of ToPipeline _ -> True; _ -> False)
    reg <- lift (registerGroup cfg captured previous use)
    modify (recordStep reg [])
    case output of
        ToFile r -> modify (recordStdout reg (Just (redirectPath r)))
        ToPipeline pl -> interpretPipeline cfg (Just (stdoutSource reg)) pl
        ToStdout -> modify (recordStdout reg Nothing)
    pure flow
  where
    groupRedirect = \case
        ToFile r -> Just r
        _ -> Nothing

changeDirectory :: Maybe FilePath -> Interp ()
changeDirectory dir = do
    target <- liftIO (maybe getHomeDirectory pure dir)
    path <- gets (`worldKey` target)
    exists <- liftIO (doesDirectoryExist path)
    if exists
        then liftIO (setCurrentDirectory path) >> modify (\w -> w{worldCwd = path})
        else lift (throwE (CdFailed target))

-- | Interpret a pipeline; a given source overrides its @<@ as the first stdin.
interpretPipeline :: Config -> Maybe Source -> Pipeline -> Interp ()
interpretPipeline cfg given pl = do
    plan <- lift (except (planPipeline pl))
    stdin <- maybe (traverse (readTracked cfg) (stdinFile (NE.head (planSteps plan)))) (pure . Just) given
    previous <- appendedTo cfg (planStdout plan)
    lastUse <- stdoutUse (planStdout plan) False
    regs <- interpretSteps cfg stdin (previous, lastUse) (planSteps plan)
    modify (recordStdout (NE.last regs) (redirectPath <$> planStdout plan))
  where
    stdinFile step = case stepStdin step of
        StdinFile f -> Just f
        _ -> Nothing

{- | For @>>@: the file's current content (last writer, else disk). A file
that does not exist yet is simply created, as in bash.
-}
appendedTo :: Config -> Maybe Redirect -> Interp (Maybe Source)
appendedTo cfg = \case
    Just (Redirect Append path) -> do
        known <- gets (`lookupWriter` path)
        onDisk <- gets (`worldKey` path) >>= liftIO . doesPathExist
        if isJust known || onDisk then Just <$> readTracked cfg path else pure Nothing
    _ -> pure Nothing

-- | Where the stdout of a line's last step (or of a group) goes.
stdoutUse :: Maybe Redirect -> Bool -> Interp StdoutUse
stdoutUse redirect piped = case redirect of
    Just (Redirect mode f) -> pure (StdoutToFile mode f)
    Nothing | piped -> pure StdoutPiped
    Nothing -> gets (\w -> if worldCapturing w then StdoutGrouped else StdoutPrinted)

{- | Steps run in order; each one's stdout feeds the next. The last step's
stdout goes where @lastOut@ says, appended to its source when given.
-}
interpretSteps :: Config -> Maybe Source -> (Maybe Source, StdoutUse) -> NonEmpty StepPlan -> Interp (NonEmpty Registered)
interpretSteps cfg stdin lastOut (step :| rest) = case rest of
    [] -> pure <$> interpretStep cfg stdin lastOut step
    next : more -> do
        reg <- interpretStep cfg stdin (Nothing, StdoutPiped) step
        NE.cons reg <$> interpretSteps cfg (Just (stdoutSource reg)) lastOut (next :| more)

interpretStep :: Config -> Maybe Source -> (Maybe Source, StdoutUse) -> StepPlan -> Interp Registered
interpretStep cfg stdin (previous, use) step = do
    reads' <- traverse (\p -> (p,) <$> readTracked cfg p) (stepReads step)
    reg <- lift (registerStep cfg step (StepInputs stdin reads' previous use))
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
        _ | configDryRun cfg -> lift (dryRun cfg world)
        _ -> lift (buildBatch cfg world >>= deliver cfg world)
    modify startBatch
