{- | The state threaded through the lines of a script: which step last wrote
each file, and which steps and outputs are waiting for the next build.
-}
module Shenix.World (
    Registered (..),
    Input (..),
    InputRole (..),
    StdoutUse (..),
    registered,
    Origin (..),
    Source (..),
    World (..),
    emptyWorld,
    worldKey,
    lookupWriter,
    sourceSrcs,
    sourceDrvs,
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
import Shenix.StorePath (StorePath (..))
import Shenix.Syntax (Command, RedirectMode)
import System.FilePath (joinPath, splitDirectories, (</>))

-- | A step registered with Nix (not necessarily built yet).
data Registered = Registered
    { registeredCommand :: Command
    , registeredDrv :: StorePath
    , registeredOut :: StorePath
    , registeredInputs :: [Input]
    -- ^ What it reads, for explaining the dependency tree.
    , registeredWrites :: [FilePath]
    -- ^ Files it writes (@>*@, @<*>@).
    , registeredStdout :: StdoutUse
    }
    deriving stock (Eq, Show)

-- | A registered step with no recorded inputs or outputs.
registered :: Command -> StorePath -> StorePath -> Registered
registered cmd drv out = Registered cmd drv out [] [] StdoutPrinted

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
data Origin
    = -- | Imported from disk: the store path to add to @inputSrcs@.
      FromDisk StorePath
    | -- | Written by a step: its derivation goes into @inputDrvs@.
      FromStep Registered
    deriving stock (Eq, Show)

-- | A file in the store (logical path) and its origin.
data Source = Source
    { sourcePath :: FilePath
    , sourceOrigin :: Origin
    }
    deriving stock (Eq, Show)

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
    }
    deriving stock (Eq, Show)

emptyWorld :: FilePath -> World
emptyWorld cwd = World cwd Map.empty [] [] False

-- | The absolute, normalised key of a path as written on a line.
worldKey :: World -> FilePath -> FilePath
worldKey world p = joinPath (foldl step [] (splitDirectories (worldCwd world </> p)))
  where
    step acc "." = acc
    step acc ".." = if length acc > 1 then init acc else acc
    step acc part = acc ++ [part]

lookupWriter :: World -> FilePath -> Maybe Source
lookupWriter world p = Map.lookup (worldKey world p) (worldWriters world)

sourceSrcs :: Source -> [StorePath]
sourceSrcs src = case sourceOrigin src of
    FromDisk root -> [root]
    FromStep _ -> []

sourceDrvs :: Source -> [StorePath]
sourceDrvs src = case sourceOrigin src of
    FromDisk _ -> []
    FromStep r -> [registeredDrv r]

stdoutSource :: Registered -> Source
stdoutSource r = Source (unStorePath (registeredOut r) </> "stdout") (FromStep r)

-- | A step was registered; it writes the given (relative) paths.
recordStep :: Registered -> [FilePath] -> World -> World
recordStep r writes world =
    world
        { worldWriters = foldr write (worldWriters world) writes
        , worldSteps = r : worldSteps world
        }
  where
    write p = Map.insert (worldKey world p) (Source (unStorePath (registeredOut r) </> "files" </> p) (FromStep r))

-- | A line ended: its stdout goes to @> file@, or is printed.
recordStdout :: Registered -> Maybe FilePath -> World -> World
recordStdout r target world = case target of
    Just f -> world{worldWriters = Map.insert (worldKey world f) (stdoutSource r) (worldWriters world)}
    Nothing -> world{worldPrints = r : worldPrints world}

batchSteps :: World -> [Registered]
batchSteps = reverse . worldSteps

batchPrints :: World -> [Registered]
batchPrints = reverse . worldPrints

-- | Files written by steps of the current batch: (absolute path, store file).
pendingLinks :: World -> [(FilePath, FilePath)]
pendingLinks world =
    [ (path, sourcePath src)
    | (path, src) <- Map.toList (worldWriters world)
    , FromStep r <- [sourceOrigin src]
    , r `elem` worldSteps world
    ]

-- | After a build: nothing is pending, but writers stay known.
startBatch :: World -> World
startBatch world = world{worldSteps = [], worldPrints = []}
