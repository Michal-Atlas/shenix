-- | Paths in the Nix store.
module Shenix.StorePath (
    StorePath (..),
    storeDir,
    storeRootOf,
    storeBaseName,
    storePathFromName,
    safeName,
) where

import Data.Char (isAlphaNum, isAscii)
import Data.List (stripPrefix)
import Data.Text (Text)
import Data.Text qualified as T
import Shenix.Error (ShenixError (..))
import System.FilePath (splitDirectories, (</>))

-- | A top-level store path such as @/nix/store/<hash>-name@.
newtype StorePath = StorePath {unStorePath :: FilePath}
    deriving stock (Eq, Ord, Show)

storeDir :: FilePath
storeDir = "/nix/store"

{- | The store path that contains the given (canonical) absolute path, e.g.
@/nix/store/abc-jq/bin/jq@ gives @/nix/store/abc-jq@.
-}
storeRootOf :: FilePath -> Either ShenixError StorePath
storeRootOf path = case stripPrefix (storeDir <> "/") path of
    Just rest | (name : _) <- splitDirectories rest -> Right (storePathFromName name)
    _ -> Left (NotInStore path)

-- | The @<hash>-name@ part, as used in derivation JSON.
storeBaseName :: StorePath -> FilePath
storeBaseName (StorePath p) = drop (length storeDir + 1) p

storePathFromName :: FilePath -> StorePath
storePathFromName name = StorePath (storeDir </> name)

-- | A name made of characters Nix allows in store path names.
safeName :: Text -> Text
safeName t = case T.map safe t of
    "" -> "unnamed"
    s -> T.take 100 s
  where
    safe c = if (isAscii c && isAlphaNum c) || c `elem` ("+-._?=" :: String) then c else '_'
