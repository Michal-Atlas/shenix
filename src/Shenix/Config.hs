-- | Runtime configuration, read from the environment.
module Shenix.Config (
    Config (..),
    loadConfig,
    envFrom,
    storeRootFromUri,
    physicalPath,
    logicalPath,
) where

import Data.List (stripPrefix)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Shenix.Pending (Jobs, newJobs, unboundedJobs)
import Shenix.Verbosity (Verbosity)
import System.Environment (getEnvironment)
import System.Info (arch, os)

data Config = Config
    { configNix :: FilePath
    -- ^ @SHENIX_NIX@: the nix binary (default @nix@).
    , configNom :: FilePath
    -- ^ @SHENIX_NOM@: the nix-output-monitor binary (default @nom@).
    , configStore :: Maybe Text
    -- ^ @SHENIX_STORE@: a store URL or path passed as @--store@.
    , configStoreRoot :: Maybe FilePath
    -- ^ Where that store keeps @/nix/store@ on disk, for chroot stores.
    , configLinkFarm :: Maybe FilePath
    -- ^ @SHENIX_PATH@: a linkFarm of binaries used as the sandbox PATH.
    , configSystem :: Text
    -- ^ @SHENIX_SYSTEM@: the derivation system (default: this host).
    , configVerbosity :: Verbosity
    , configDryRun :: Bool
    -- ^ @--dry-run@: register and explain, but build nothing.
    , configJobs :: Jobs
    -- ^ How many nix invocations may run at once.
    }
    deriving stock (Eq, Show)

loadConfig :: Verbosity -> IO Config
loadConfig verbosity = do
    cfg <- flip envFrom verbosity <$> getEnvironment
    jobs <- newJobs concurrentNix
    pure cfg{configJobs = jobs}

-- | Independent steps are registered with up to this many nix processes at once.
concurrentNix :: Int
concurrentNix = 8

-- | Pure construction from an environment, for testing.
envFrom :: [(String, String)] -> Verbosity -> Config
envFrom env verbosity =
    Config
        { configNix = fromMaybe "nix" (nonEmpty "SHENIX_NIX")
        , configNom = fromMaybe "nom" (nonEmpty "SHENIX_NOM")
        , configStore = T.pack <$> nonEmpty "SHENIX_STORE"
        , configStoreRoot = nonEmpty "SHENIX_STORE" >>= storeRootFromUri . T.pack
        , configLinkFarm = nonEmpty "SHENIX_PATH"
        , configSystem = maybe hostSystem T.pack (nonEmpty "SHENIX_SYSTEM")
        , configVerbosity = verbosity
        , configDryRun = False
        , configJobs = unboundedJobs
        }
  where
    nonEmpty key = lookup key env >>= \v -> if null v then Nothing else Just v

hostSystem :: Text
hostSystem = T.pack (arch <> "-" <> os)

{- | The chroot directory of a local store given as a path or as
@local?root=DIR@; 'Nothing' for stores using the real @/nix/store@.
-}
storeRootFromUri :: Text -> Maybe FilePath
storeRootFromUri uri
    | "/" `T.isPrefixOf` uri = Just (T.unpack uri)
    | "local?" `T.isPrefixOf` uri = T.unpack <$> lookup "root" (queryParams uri)
    | otherwise = Nothing

queryParams :: Text -> [(Text, Text)]
queryParams uri = map param (T.splitOn "&" (T.drop 1 (T.dropWhile (/= '?') uri)))
  where
    param kv = let (k, v) = T.breakOn "=" kv in (k, T.drop 1 v)

-- | Where a logical store path lives on disk.
physicalPath :: Config -> FilePath -> FilePath
physicalPath cfg p = maybe p (<> p) (configStoreRoot cfg)

-- | The logical store path for a path inside the chroot store, if it is one.
logicalPath :: Config -> FilePath -> FilePath
logicalPath cfg p = fromMaybe p (configStoreRoot cfg >>= (`stripPrefix` p))
