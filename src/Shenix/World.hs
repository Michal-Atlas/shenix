{- | The state threaded through the lines of a script: which step last wrote
each file, and which steps and outputs are waiting for the next build.
-}
module Shenix.World (
    Registered (..),
    Input (..),
    InputRole (..),
    StdoutUse (..),
    StepPaths (..),
    registered,
    awaitPaths,
    Source (..),
    ResolvedSource (..),
    resolveSource,
    World (..),
    emptyWorld,
    worldKey,
    lookupWriter,
    nextId,
    stdoutSource,
    recordStep,
    recordStdout,
    batchSteps,
    batchPrints,
    pendingLinks,
    startBatch,
) where

import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Shenix.Error (ShenixError)
import Shenix.Pending (Pending, await, ready)
import Shenix.Resolve (Toolchain)
import Shenix.StorePath (StorePath (..))
import Shenix.Syntax (Command, RedirectMode)
import System.FilePath (joinPath, splitDirectories, (</>))

-- | The paths Nix gave a registered step.
data StepPaths = StepPaths
    { pathsDrv :: StorePath
    , pathsOut :: StorePath
    }
    deriving stock (Eq, Show)

{- | A step registered with Nix, or being registered: its paths arrive when
Nix has answered. Steps are identified by their id.
-}
data Registered = Registered
    { registeredId :: Int
    , registeredCommand :: Command
    , registeredPaths :: Pending StepPaths
    , registeredInputs :: [Input]
    -- ^ What it reads, for explaining the dependency tree.
    , registeredWrites :: [FilePath]
    -- ^ Files it writes (@>*@, @<*>@).
    , registeredStdout :: StdoutUse
    }

instance Eq Registered where
    a == b = registeredId a == registeredId b

instance Show Registered where
    show r = "Registered #" <> show (registeredId r) <> " " <> show (registeredCommand r)

-- | A registered step with known paths and no recorded inputs or outputs.
registered :: Int -> Command -> StorePath -> StorePath -> Registered
registered rid cmd drv out = Registered rid cmd (ready (StepPaths drv out)) [] [] StdoutPrinted

-- | Wait for Nix's answer for a step.
awaitPaths :: Registered -> IO (Either ShenixError StepPaths)
awaitPaths = await . registeredPaths

data Input = Input
    { inputRole :: InputRole
    , inputSource :: Source
    }
    deriving stock (Eq, Show)

data InputRole
    = ReadsStdin
    | ReadsFile FilePath
    | -- | the previous content of a @>>@ target
      AppendsTo FilePath
    | -- | a group collecting a step's stdout
      Collects
    deriving stock (Eq, Show)

-- | Where a step's stdout goes.
data StdoutUse
    = StdoutPrinted
    | StdoutPiped
    | StdoutToFile RedirectMode FilePath
    | -- | captured by the enclosing group
      StdoutGrouped
    deriving stock (Eq, Show)

-- | Where the content of a tracked file comes from.
data Source
    = -- | Imported from disk: the store file and the store path it lives in.
      FromDisk FilePath StorePath
    | -- | Written by a step: a path inside its output (e.g. @stdout@).
      FromStep Registered FilePath
    deriving stock (Eq, Show)

-- | A source with the store paths it needs, once its writer is registered.
data ResolvedSource = ResolvedSource
    { resolvedPath :: FilePath
    , resolvedSrcs :: [StorePath]
    , resolvedDrvs :: [StorePath]
    }
    deriving stock (Eq, Show)

-- | Wait for a source's writer (if any) and give its store location.
resolveSource :: Source -> IO (Either ShenixError ResolvedSource)
resolveSource = \case
    FromDisk file root -> pure (Right (ResolvedSource file [root] []))
    FromStep r sub -> fmap (fromPaths sub) <$> awaitPaths r
  where
    fromPaths sub paths = ResolvedSource (unStorePath (pathsOut paths) </> sub) [] [pathsDrv paths]

data World = World
    { worldCwd :: FilePath
    , worldWriters :: Map FilePath Source
    -- ^ Absolute path to the content its last writer produced.
    , worldSteps :: [Registered]
    -- ^ Steps registered since the last build, newest first.
    , worldPrints :: [Registered]
    -- ^ Steps whose stdout is printed (or captured by a group), newest first.
    , worldCapturing :: Bool
    -- ^ Inside a group whose stdout is redirected or piped.
    , worldNextId :: Int
    , worldToolchains :: Map [Text] Toolchain
    -- ^ Resolved tools by command list; PATH cannot change during a run.
    }
    deriving stock (Eq, Show)

emptyWorld :: FilePath -> World
emptyWorld cwd = World cwd Map.empty [] [] False 1 Map.empty

-- | Allocate the id of the next step.
nextId :: World -> (Int, World)
nextId world = (worldNextId world, world{worldNextId = worldNextId world + 1})

-- | The absolute, normalised key of a path as written on a line.
worldKey :: World -> FilePath -> FilePath
worldKey world p = joinPath (foldl step [] (splitDirectories (worldCwd world </> p)))
  where
    step acc "." = acc
    step acc ".." = if length acc > 1 then init acc else acc
    step acc part = acc ++ [part]

lookupWriter :: World -> FilePath -> Maybe Source
lookupWriter world p = Map.lookup (worldKey world p) (worldWriters world)

stdoutSource :: Registered -> Source
stdoutSource r = FromStep r "stdout"

-- | A step was registered; it writes the given (relative) paths.
recordStep :: Registered -> [FilePath] -> World -> World
recordStep r writes world =
    world
        { worldWriters = foldr write (worldWriters world) writes
        , worldSteps = r : worldSteps world
        }
  where
    write p = Map.insert (worldKey world p) (FromStep r ("files" </> p))

-- | A line ended: its stdout goes to @> file@, or is printed.
recordStdout :: Registered -> Maybe FilePath -> World -> World
recordStdout r target world = case target of
    Just f -> world{worldWriters = Map.insert (worldKey world f) (stdoutSource r) (worldWriters world)}
    Nothing -> world{worldPrints = r : worldPrints world}

batchSteps :: World -> [Registered]
batchSteps = reverse . worldSteps

batchPrints :: World -> [Registered]
batchPrints = reverse . worldPrints

-- | Files written by steps of the current batch: (absolute path, content).
pendingLinks :: World -> [(FilePath, Source)]
pendingLinks world =
    [ (path, src)
    | (path, src@(FromStep r _)) <- Map.toList (worldWriters world)
    , r `elem` worldSteps world
    ]

-- | After a build: nothing is pending, but writers stay known.
startBatch :: World -> World
startBatch world = world{worldSteps = [], worldPrints = []}
