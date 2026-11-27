-- | Registering derivations for steps, building the batch, delivering results.
module Shenix.Run (
    App,
    StepInputs (..),
    registerStep,
    buildBatch,
    deliver,
) where

import Control.Monad (forM_, when)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans.Except (ExceptT (..), except)
import Data.Aeson (encode)
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as LBS
import Data.List (nub)
import Data.Map.Strict qualified as Map
import Data.Maybe (maybeToList)
import Data.Text qualified as T
import Shenix.Builder (StepEnv (..), builderScript)
import Shenix.Config (Config (..), physicalPath)
import Shenix.Derivation (DrvSpec (..), derivationJson, drvNameFor)
import Shenix.Error (ShenixError (..))
import Shenix.Import (ensureInStore)
import Shenix.Link (Link (..), applyLink)
import Shenix.Nix (NixCmd (..), isValidPath, outPathFromShow, runNix, runNixBuild)
import Shenix.Plan (StepPlan (..), stepArgv)
import Shenix.Progress (Event (..), StepStatus (..), emit)
import Shenix.Quote (bashQuote)
import Shenix.Resolve (Toolchain (..), resolveToolchain)
import Shenix.StorePath (StorePath (..), storeRootOf)
import Shenix.Syntax (Command (..))
import Shenix.Verbosity (VerboseFlag (..), has)
import Shenix.World
import System.Directory (doesPathExist)
import System.FilePath (isAbsolute, makeRelative, (</>))
import System.IO (hFlush, stdout)

type App = ExceptT ShenixError IO

-- | What a step reads, already resolved against the world.
data StepInputs = StepInputs
    { inputStdin :: Maybe Source
    , inputReads :: [(FilePath, Source)]
    -- ^ Marked paths as written, with their content.
    }

registerStep :: Config -> StepPlan -> StepInputs -> App Registered
registerStep cfg step inputs = do
    let cmd = stepCommand step
    tc <- ExceptT (resolveToolchain cfg [commandName cmd])
    forM_ (toolchainResolved tc) $ \(c, bin) ->
        when (c == commandName cmd) (emit cfg (EvResolved c bin))
    let spec = stepSpec cfg tc step inputs
    ExceptT (ensureInStore cfg (drvSrcs spec))
    drv <- addDerivation cfg spec
    out <- ExceptT (runNix cfg (NixDerivationShow drv) "") >>= except . outPathFromShow
    pure (Registered cmd drv out)

stepSpec :: Config -> Toolchain -> StepPlan -> StepInputs -> DrvSpec
stepSpec cfg tc step inputs =
    DrvSpec
        { drvName = drvNameFor (commandName (stepCommand step))
        , drvSystem = configSystem cfg
        , drvBuilder = toolchainBash tc
        , drvArgs = ["-c", builderScript env]
        , drvSrcs = nub (toolchainSrcs tc ++ concatMap sourceSrcs sources)
        , drvInputDrvs = nub (concatMap sourceDrvs sources)
        }
  where
    reads' = inputReads inputs
    sources = maybeToList (inputStdin inputs) ++ map snd reads'
    absolute = Map.fromList [(p, sourcePath s) | (p, s) <- reads', isAbsolute p]
    staged = [(p, sourcePath s) | (p, s) <- reads', not (isAbsolute p)]
    argv = stepArgv absolute (stepCommand step)
    env = StepEnv (toolchainBinDirs tc) argv (sourcePath <$> inputStdin inputs) staged (stepWrites step)

addDerivation :: Config -> DrvSpec -> App StorePath
addDerivation cfg spec = do
    out <- ExceptT (runNix cfg NixDerivationAdd (LBS.toStrict (encode (derivationJson spec))))
    except (storeRootOf (T.unpack out))

{- | Register the root derivation, which depends on every step of the batch,
and realise it with a single @nix build@.
-}
buildBatch :: Config -> [Registered] -> App ()
buildBatch cfg steps = do
    reportCache cfg steps
    tc <- ExceptT (resolveToolchain cfg [])
    root <- addDerivation cfg (rootSpec cfg tc steps)
    _ <- ExceptT (runNixBuild cfg root)
    pure ()

-- | A manifest of all step outputs; it only uses bash builtins.
rootSpec :: Config -> Toolchain -> [Registered] -> DrvSpec
rootSpec cfg tc steps =
    DrvSpec
        { drvName = "shenix-script"
        , drvSystem = configSystem cfg
        , drvBuilder = toolchainBash tc
        , drvArgs = ["-c", "printf '%s\\n' " <> outs <> " > \"$out\""]
        , drvSrcs = toolchainSrcs tc
        , drvInputDrvs = nub (map registeredDrv steps)
        }
  where
    outs = T.unwords (map (bashQuote . T.pack . unStorePath . registeredOut) steps)

-- | With the @steps@ flag, say which steps are cached before building.
reportCache :: Config -> [Registered] -> App ()
reportCache cfg steps = when (has ShowSteps (configVerbosity cfg)) $ forM_ steps $ \r -> do
    valid <- liftIO (isValidPath cfg (registeredOut r))
    let status = if valid then StepCached else StepTodo
    emit cfg (EvStep (registeredCommand r) status (registeredOut r))

-- | After a successful build: print stdout in order, then link written files.
deliver :: Config -> World -> App ()
deliver cfg world = do
    liftIO (mapM_ (printStdout . onDisk . unStorePath) (batchPrints world))
    forM_ (pendingLinks world) $ \(path, file) -> linkIfPresent cfg world (Link path (onDisk file))
  where
    onDisk = physicalPath cfg

linkIfPresent :: Config -> World -> Link -> App ()
linkIfPresent cfg world link = do
    present <- liftIO (doesPathExist (linkTarget link))
    when present $ do
        ExceptT (applyLink link)
        emit cfg (EvLinked (makeRelative (worldCwd world) (linkPath link)) (linkTarget link))

printStdout :: FilePath -> IO ()
printStdout out = BS.readFile (out </> "stdout") >>= BS.putStr >> hFlush stdout
