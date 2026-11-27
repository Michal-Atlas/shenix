-- | Registering derivations for steps, building the batch, delivering results.
module Shenix.Run (
    App,
    StepInputs (..),
    registerStep,
    buildBatch,
    rootSpec,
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
    , inputAppendTo :: Maybe Source
    -- ^ For @>>@: the content the step's stdout is appended to.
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
    sources = maybeToList (inputStdin inputs) ++ maybeToList (inputAppendTo inputs) ++ map snd reads'
    absolute = Map.fromList [(p, sourcePath s) | (p, s) <- reads', isAbsolute p]
    staged = [(p, sourcePath s) | (p, s) <- reads', not (isAbsolute p)]
    argv = stepArgv absolute (stepCommand step)
    env =
        StepEnv
            { envBinDirs = toolchainBinDirs tc
            , envArgv = argv
            , envStdin = sourcePath <$> inputStdin inputs
            , envAppendTo = sourcePath <$> inputAppendTo inputs
            , envStaged = staged
            , envOutputs = stepWrites step
            }

addDerivation :: Config -> DrvSpec -> App StorePath
addDerivation cfg spec = do
    out <- ExceptT (runNix cfg NixDerivationAdd (LBS.toStrict (encode (derivationJson spec))))
    except (storeRootOf (T.unpack out))

{- | Register the root derivation and realise it with a single @nix build@.
Its output is the script's stdout; it depends on every step of the batch,
so the written files are built too. Returns the root's output path.
-}
buildBatch :: Config -> World -> App StorePath
buildBatch cfg world = do
    let steps = batchSteps world
    reportCache cfg steps
    tc <- ExceptT (resolveToolchain cfg ["cat"])
    root <- addDerivation cfg (rootSpec cfg tc steps (batchPrints world))
    ExceptT (runNixBuild cfg root)

{- | The concatenation of every unredirected stdout, in order, like the
output of a classic shell script.
-}
rootSpec :: Config -> Toolchain -> [Registered] -> [StorePath] -> DrvSpec
rootSpec cfg tc steps prints =
    DrvSpec
        { drvName = "shenix-script"
        , drvSystem = configSystem cfg
        , drvBuilder = toolchainBash tc
        , drvArgs = ["-c", "set -euo pipefail; export PATH=" <> path <> "; " <> concatenation]
        , drvSrcs = toolchainSrcs tc
        , drvInputDrvs = nub (map registeredDrv steps)
        }
  where
    path = bashQuote (T.intercalate ":" (map T.pack (toolchainBinDirs tc)))
    stdouts = [bashQuote (T.pack (unStorePath out </> "stdout")) | out <- prints]
    concatenation
        | null stdouts = ": > \"$out\""
        | otherwise = "cat -- " <> T.unwords stdouts <> " > \"$out\""

-- | With the @steps@ flag, say which steps are cached before building.
reportCache :: Config -> [Registered] -> App ()
reportCache cfg steps = when (has ShowSteps (configVerbosity cfg)) $ forM_ steps $ \r -> do
    valid <- liftIO (isValidPath cfg (registeredOut r))
    let status = if valid then StepCached else StepTodo
    emit cfg (EvStep (registeredCommand r) status (registeredOut r))

-- | After a successful build: print the script's stdout, then link written files.
deliver :: Config -> World -> StorePath -> App ()
deliver cfg world (StorePath root) = do
    liftIO (printStdout (onDisk root))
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
printStdout file = BS.readFile file >>= BS.putStr >> hFlush stdout
