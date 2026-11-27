-- | Registering derivations for steps, building the batch, delivering results.
module Shenix.Run (
    App,
    StepInputs (..),
    registerStep,
    buildBatch,
    dryRun,
    rootSpec,
    registerGroup,
    groupSpec,
    deliver,
) where

import Control.Monad (filterM, forM_, when)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans.Except (ExceptT (..), except)
import Data.Aeson (encode)
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as LBS
import Data.List (nub)
import Data.Map.Strict qualified as Map
import Data.Maybe (maybeToList)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import Shenix.Builder (StepEnv (..), builderScript)
import Shenix.Config (Config (..), physicalPath)
import Shenix.Derivation (DrvSpec (..), derivationJson, drvNameFor)
import Shenix.DryRun (reachable, renderDryRun)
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
    , inputStdoutUse :: StdoutUse
    }

-- | The inputs of a step, as recorded for explaining it.
describeInputs :: StepInputs -> [Input]
describeInputs i =
    [Input ReadsStdin s | Just s <- [inputStdin i]]
        ++ [Input (ReadsFile p) s | (p, s) <- inputReads i]
        ++ [Input (AppendsTo f) s | Just s <- [inputAppendTo i], StdoutToFile _ f <- [inputStdoutUse i]]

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
    pure (Registered cmd drv out (describeInputs inputs) (stepWrites step) (inputStdoutUse inputs))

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
rootSpec :: Config -> Toolchain -> [Registered] -> [Registered] -> DrvSpec
rootSpec cfg tc steps prints =
    DrvSpec
        { drvName = "shenix-script"
        , drvSystem = configSystem cfg
        , drvBuilder = toolchainBash tc
        , drvArgs = ["-c", catScript tc [] "\"$out\"" (map stdoutOf prints)]
        , drvSrcs = toolchainSrcs tc
        , drvInputDrvs = nub (map registeredDrv steps)
        }

{- | A group's derivation: @$out/stdout@ is the previous content of a @>>@
target (if any) followed by the stdout its lines did not redirect.
-}
registerGroup :: Config -> [Registered] -> Maybe Source -> StdoutUse -> App Registered
registerGroup cfg captured previous use = do
    tc <- ExceptT (resolveToolchain cfg ["cat"])
    let spec = groupSpec cfg tc captured previous
    ExceptT (ensureInStore cfg (drvSrcs spec))
    drv <- addDerivation cfg spec
    out <- ExceptT (runNix cfg (NixDerivationShow drv) "") >>= except . outPathFromShow
    pure (Registered (Command "{...}" []) drv out inputs [] use)
  where
    inputs =
        [Input (AppendsTo f) s | Just s <- [previous], StdoutToFile _ f <- [use]]
            ++ [Input Collects (stdoutSource r) | r <- captured]

groupSpec :: Config -> Toolchain -> [Registered] -> Maybe Source -> DrvSpec
groupSpec cfg tc captured previous =
    DrvSpec
        { drvName = "shenix-group"
        , drvSystem = configSystem cfg
        , drvBuilder = toolchainBash tc
        , drvArgs = ["-c", catScript tc ["mkdir -p \"$out/files\""] "\"$out/stdout\"" files]
        , drvSrcs = nub (toolchainSrcs tc ++ concatMap sourceSrcs (maybeToList previous))
        , drvInputDrvs = nub (map registeredDrv captured ++ concatMap sourceDrvs (maybeToList previous))
        }
  where
    files = map sourcePath (maybeToList previous) ++ map stdoutOf captured

stdoutOf :: Registered -> FilePath
stdoutOf r = unStorePath (registeredOut r) </> "stdout"

-- | A bash script concatenating files into @dest@ (empty when there are none).
catScript :: Toolchain -> [Text] -> Text -> [FilePath] -> Text
catScript tc prelude dest files =
    T.intercalate "; " (["set -euo pipefail", "export PATH=" <> path] ++ prelude ++ [concatenation])
  where
    path = bashQuote (T.intercalate ":" (map T.pack (toolchainBinDirs tc)))
    concatenation
        | null files = ": > " <> dest
        | otherwise = "cat -- " <> T.unwords (map (bashQuote . T.pack) files) <> " > " <> dest

-- | Print what the batch would do, without building anything.
dryRun :: Config -> World -> App ()
dryRun cfg world = do
    let steps = reachable (batchSteps world)
    valid <- liftIO (filterM (isValidPath cfg . registeredOut) steps)
    let cached r = registeredDrv r `elem` map registeredDrv valid
    liftIO (TIO.putStr (renderDryRun (configVerbosity cfg) cached world))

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
