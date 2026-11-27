-- | Detecting arguments that name files in the working directory.
module Shenix.Outputs (
    isPathLike,
    pathArgs,
) where

import Data.List (nub)
import Data.Text (Text)
import Data.Text qualified as T
import Shenix.Syntax (Command (..))
import System.FilePath (dropTrailingPathSeparator, isRelative, normalise, splitDirectories)

{- | A relative path that stays inside the working directory, such as
@./foo@ or @dir/bar@. Options (@-o@) and bare words are not paths.
-}
isPathLike :: Text -> Bool
isPathLike t =
    "/" `T.isInfixOf` t
        && not ("-" `T.isPrefixOf` t)
        && isRelative s
        && ".." `notElem` splitDirectories s
        && normalisePath s /= "."
  where
    s = T.unpack t

-- | Normalised path-like arguments of a command, without duplicates.
pathArgs :: Command -> [FilePath]
pathArgs = nub . map (normalisePath . T.unpack) . filter isPathLike . commandArgs

normalisePath :: FilePath -> FilePath
normalisePath = dropTrailingPathSeparator . normalise
