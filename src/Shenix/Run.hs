{- | Registering derivations for steps (in the background), building the
batch, delivering results.
-}
module Shenix.Run (
    App,
    StepInputs (..),
    registerStep,
    registerGroup,
    buildBatch,
    dryRun,
    rootSpec,
    groupSpec,
    deliver,
) where

import Control.Monad (forM_, when)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans.Except (ExceptT (..), except, runExceptT)
import Data.Aeson (encode)
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as LBS
import Data.List (nub)
import Data.Map.Strict qualified as Map
import Data.Maybe (maybeToList)
import Data.Set qualified as Set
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
import Shenix.Pending (forConcurrently, spawn)
import Shenix.Plan (StepPlan (..), stepArgv)
import Shenix.Progress (Event (..), StepStatus (..), emit)
import Shenix.Quote (bashQuote)
import Shenix.Resolve (Toolchain (..))
import Shenix.StorePath (StorePath (..), storeRootOf)
import Shenix.Syntax (Command (..))
import Shenix.Verbosity (VerboseFlag (..), has)
import Shenix.World
import System.Directory (doesPathExist)
import System.FilePath (isAbsolute, makeRelative, (</>))
import System.IO (hFlush, stdout)

type App = ExceptT ShenixError IO

-- | What a step reads, as tracked by the world.
data StepInputs = StepInputs
    { inputStdin :: Maybe Source
    , inputReads :: [(FilePath, Source)]
    -- ^ Marked paths as written, with their content.
    , inputAppendTo :: Maybe Source
    -- ^ For @>>@: the content the step's stdout is appended to.
    , inputStdoutUse :: StdoutUse
    }

-- | A step's inputs once their writers have been registered.
data ResolvedInputs = ResolvedInputs
    { resolvedStdin :: Maybe ResolvedSource
    , resolvedReads :: [(FilePath, ResolvedSource)]
    , resolvedAppendTo :: Maybe ResolvedSource
    }

-- | The inputs of a step, as recorded for explaining it.
describeInputs :: StepInputs -> [Input]
describeInputs i =
    [Input ReadsStdin s | Just s <- [inputStdin i]]
        ++ [Input (ReadsFile p) s | (p, s) <- inputReads i]
        ++ [Input (AppendsTo f) s | Just s <- [inputAppendTo i], StdoutToFile _ f <- [inputStdoutUse i]]

{- | Start registering a step and return at once. The background job waits
for the steps it reads from, then asks Nix to add the derivation.
-}
registerStep :: Config -> Toolchain -> Int -> StepPlan -> StepInputs -> IO Registered
registerStep cfg tc rid step inputs = do
    paths <- spawn (configJobs cfg) (resolveInputs inputs) (runExceptT . addStep cfg . stepSpec cfg tc step)
    pure (Registered rid (stepCommand step) paths (describeInputs inputs) (stepWrites step) (inputStdoutUse inputs))

resolveInputs :: StepInputs -> IO (Either ShenixError ResolvedInputs)
resolveInputs i =
    runExceptT $
        ResolvedInputs
            <$> traverse resolve (inputStdin i)
            <*> traverse (traverse resolve) (inputReads i)
            <*> traverse resolve (inputAppendTo i)
  where
    resolve = ExceptT . resolveSource

-- | Add a derivation and ask Nix for its output path.
addStep :: Config -> DrvSpec -> App StepPaths
addStep cfg spec = do
    ExceptT (ensureInStore cfg (drvSrcs spec))
    drv <- addDerivation cfg spec
    out <- ExceptT (runNix cfg (NixDerivationShow drv) "") >>= except . outPathFromShow
    pure (StepPaths drv out)

addDerivation :: Config -> DrvSpec -> App StorePath
addDerivation cfg spec = do
    out <- ExceptT (runNix cfg NixDerivationAdd (LBS.toStrict (encode (derivationJson spec))))
    except (storeRootOf (T.unpack out))

stepSpec :: Config -> Toolchain -> StepPlan -> ResolvedInputs -> DrvSpec
stepSpec cfg tc step inputs =
    DrvSpec
        { drvName = drvNameFor (commandName (stepCommand step))
        , drvSystem = configSystem cfg
        , drvBuilder = toolchainBash tc
        , drvArgs = ["-c", builderScript env]
        , drvSrcs = nub (toolchainSrcs tc ++ concatMap resolvedSrcs sources)
        , drvInputDrvs = nub (concatMap resolvedDrvs sources)
        }
  where
    reads' = resolvedReads inputs
    sources = maybeToList (resolvedStdin inputs) ++ maybeToList (resolvedAppendTo inputs) ++ map snd reads'
    absolute = Map.fromList [(p, resolvedPath s) | (p, s) <- reads', isAbsolute p]
    staged = [(p, resolvedPath s) | (p, s) <- reads', not (isAbsolute p)]
    env =
        StepEnv
            { envBinDirs = toolchainBinDirs tc
            , envArgv = stepArgv absolute (stepCommand step)
            , envStdin = resolvedPath <$> resolvedStdin inputs
            , envAppendTo = resolvedPath <$> resolvedAppendTo inputs
            , envStaged = staged
            , envOutputs = stepWrites step
            }

{- | Start registering a group's derivation: @$out/stdout@ is the previous
content of a @>>@ target (if any) followed by the captured stdout.
-}
registerGroup :: Config -> Toolchain -> Int -> [Registered] -> Maybe Source -> StdoutUse -> IO Registered
registerGroup cfg tc rid captured previous use = do
    paths <- spawn (configJobs cfg) prepare (runExceptT . addStep cfg . uncurry (groupSpec cfg tc))
    pure (Registered rid (Command "{...}" []) paths inputs [] use)
  where
    prepare = runExceptT ((,) <$> traverse resolve previous <*> traverse (resolve . stdoutSource) captured)
    resolve = ExceptT . resolveSource
    inputs =
        [Input (AppendsTo f) s | Just s <- [previous], StdoutToFile _ f <- [use]]
            ++ [Input Collects (stdoutSource r) | r <- captured]

groupSpec :: Config -> Toolchain -> Maybe ResolvedSource -> [ResolvedSource] -> DrvSpec
groupSpec cfg tc previous captured =
    DrvSpec
        { drvName = "shenix-group"
        , drvSystem = configSystem cfg
        , drvBuilder = toolchainBash tc
        , drvArgs = ["-c", catScript tc ["mkdir -p \"$out/files\""] "\"$out/stdout\"" (map resolvedPath sources)]
        , drvSrcs = nub (toolchainSrcs tc ++ concatMap resolvedSrcs sources)
        , drvInputDrvs = nub (concatMap resolvedDrvs sources)
        }
  where
    sources = maybeToList previous ++ captured

-- | Nix's answers for steps, in order; the first failure in script order wins.
awaitAll :: [Registered] -> App [StepPaths]
awaitAll = traverse (ExceptT . awaitPaths)

{- | Register the root derivation and realise it with a single @nix build@.
Its output is the script's stdout; it depends on every step of the batch,
so the written files are built too. Returns the root's output path.
-}
buildBatch :: Config -> Toolchain -> World -> App StorePath
buildBatch cfg tc world = do
    paths <- awaitAll (batchSteps world)
    prints <- awaitAll (batchPrints world)
    reportCache cfg (zip (batchSteps world) paths)
    root <- addDerivation cfg (rootSpec cfg tc (map pathsDrv paths) (map pathsOut prints))
    ExceptT (runNixBuild cfg root)

{- | The concatenation of every unredirected stdout, in order, like the
output of a classic shell script. It depends on every step's derivation.
-}
rootSpec :: Config -> Toolchain -> [StorePath] -> [StorePath] -> DrvSpec
rootSpec cfg tc drvs printed =
    DrvSpec
        { drvName = "shenix-script"
        , drvSystem = configSystem cfg
        , drvBuilder = toolchainBash tc
        , drvArgs = ["-c", catScript tc [] "\"$out\"" [unStorePath out </> "stdout" | out <- printed]]
        , drvSrcs = toolchainSrcs tc
        , drvInputDrvs = nub drvs
        }

-- | A bash script concatenating files into @dest@ (empty when there are none).
catScript :: Toolchain -> [Text] -> Text -> [FilePath] -> Text
catScript tc prelude dest files =
    T.intercalate "; " (["set -euo pipefail", "export PATH=" <> path] ++ prelude ++ [concatenation])
  where
    path = bashQuote (T.intercalate ":" (map T.pack (toolchainBinDirs tc)))
    concatenation
        | null files = ": > " <> dest
        | otherwise = "cat -- " <> T.unwords (map (bashQuote . T.pack) files) <> " > " <> dest

-- | Which of these outputs already exist, asking Nix once per distinct path.
validOutputs :: Config -> [StorePath] -> App (Set.Set StorePath)
validOutputs cfg outs = do
    checked <- ExceptT (forConcurrently (configJobs cfg) (nub outs) (\o -> Right . (o,) <$> isValidPath cfg o))
    pure (Set.fromList [o | (o, True) <- checked])

-- | Print what the batch would do, without building anything.
dryRun :: Config -> World -> App ()
dryRun cfg world = do
    let steps = reachable (batchSteps world)
    paths <- awaitAll steps
    valid <- validOutputs cfg (map pathsOut paths)
    let byId = Map.fromList (zip (map registeredId steps) paths)
        pathsOf r = Map.lookup (registeredId r) byId
        cached r = maybe False ((`Set.member` valid) . pathsOut) (pathsOf r)
    liftIO (TIO.putStr (renderDryRun (configVerbosity cfg) cached pathsOf world))

-- | With the @steps@ flag, say which steps are cached before building.
reportCache :: Config -> [(Registered, StepPaths)] -> App ()
reportCache cfg steps = when (has ShowSteps (configVerbosity cfg)) $ do
    valid <- validOutputs cfg (map (pathsOut . snd) steps)
    forM_ steps $ \(r, paths) -> do
        let status = if pathsOut paths `Set.member` valid then StepCached else StepTodo
        emit cfg (EvStep (registeredCommand r) status (pathsOut paths))

-- | After a successful build: print the script's stdout, then link written files.
deliver :: Config -> World -> StorePath -> App ()
deliver cfg world (StorePath root) = do
    liftIO (printStdout (physicalPath cfg root))
    forM_ (pendingLinks world) $ \(path, src) -> do
        file <- ExceptT (resolveSource src)
        linkIfPresent cfg world (Link path (physicalPath cfg (resolvedPath file)))

linkIfPresent :: Config -> World -> Link -> App ()
linkIfPresent cfg world link = do
    present <- liftIO (doesPathExist (linkTarget link))
    when present $ do
        ExceptT (applyLink link)
        emit cfg (EvLinked (makeRelative (worldCwd world) (linkPath link)) (linkTarget link))

printStdout :: FilePath -> IO ()
printStdout file = BS.readFile file >>= BS.putStr >> hFlush stdout
