-- | Bringing working-directory files into the Nix store.
module Shenix.Import (
    Imported (..),
    importPath,
    ensureInStore,
) where

import Control.Monad (filterM)
import Data.Text qualified as T
import Shenix.Config (Config (..), logicalPath)
import Shenix.Error (ShenixError (..))
import Shenix.Nix (NixCmd (..), isValidPath, runNix)
import Shenix.Progress (ImportKind (..))
import Shenix.StorePath (StorePath (..), safeName, storeRootOf)
import System.Directory (canonicalizePath)
import System.FilePath (takeFileName)

data Imported = Imported
    { importedPath :: FilePath
    -- ^ Absolute path of the content inside the store.
    , importedRoot :: StorePath
    , importedKind :: ImportKind
    }
    deriving stock (Eq, Show)

-- | Reuse store paths as they are (e.g. earlier results); add anything else.
importPath :: Config -> FilePath -> IO (Either ShenixError Imported)
importPath cfg path = do
    canon <- logicalPath cfg <$> canonicalizePath path
    case storeRootOf canon of
        Right root -> pure (Right (Imported canon root AlreadyInStore))
        Left _ -> (>>= added) <$> runNix cfg (NixStoreAdd (nameFor path) canon) ""
  where
    added out = (\root -> Imported (unStorePath root) root AddedToStore) <$> storeRootOf (T.unpack out)

nameFor :: FilePath -> T.Text
nameFor = safeName . T.pack . takeFileName

-- | With a custom store, copy over any of the paths it does not have yet.
ensureInStore :: Config -> [StorePath] -> IO (Either ShenixError ())
ensureInStore cfg paths = case configStore cfg of
    Nothing -> pure (Right ())
    Just store -> do
        missing <- filterM (fmap not . isValidPath cfg) paths
        if null missing then pure (Right ()) else (() <$) <$> runNix cfg (NixCopy store missing) ""
