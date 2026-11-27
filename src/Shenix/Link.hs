-- | Linking step results back into the working directory.
module Shenix.Link (
    Link (..),
    plannedLinks,
    applyLink,
) where

import Control.Exception (IOException, try)
import Data.Either (fromRight)
import Data.List.NonEmpty (NonEmpty)
import Data.List.NonEmpty qualified as NE
import Data.Text qualified as T
import Shenix.Error (ShenixError (..))
import Shenix.Plan (Plan (..), StepPlan (..))
import Shenix.StorePath (StorePath (..))
import System.Directory
import System.FilePath (takeDirectory, (</>))

-- | A symlink @linkPath -> linkTarget@ to create.
data Link = Link
    { linkPath :: FilePath
    , linkTarget :: FilePath
    }
    deriving stock (Eq, Show)

{- | Links for every declared output, then for @>@. Later links win, so the
last step to produce a path provides it.
-}
plannedLinks :: Plan -> NonEmpty StorePath -> [Link]
plannedLinks plan outs = concat (NE.zipWith stepLinks (planSteps plan) outs) ++ stdoutLink
  where
    stdoutLink = [Link f (unStorePath (NE.last outs) </> "stdout") | Just f <- [planStdout plan]]

stepLinks :: StepPlan -> StorePath -> [Link]
stepLinks step (StorePath out) = [Link p (out </> "files" </> p) | p <- stepOutputs step]

-- | Create the link, replacing a previous file or link at that path.
applyLink :: Link -> IO (Either ShenixError ())
applyLink (Link path target) = do
    result <- try (replaceWithLink path target)
    pure (either (failure path) id result)

failure :: FilePath -> IOException -> Either ShenixError ()
failure path = Left . LinkFailed path . T.pack . show

data PathKind = IsMissing | IsDirectory | IsFileOrLink

replaceWithLink :: FilePath -> FilePath -> IO (Either ShenixError ())
replaceWithLink path target =
    pathKind path >>= \case
        IsDirectory -> pure (Left (LinkFailed path "a directory is in the way"))
        IsMissing -> Right <$> createLinkAt path target
        IsFileOrLink -> removeFile path >> Right <$> createLinkAt path target

pathKind :: FilePath -> IO PathKind
pathKind path = do
    isLink <- fromRight False <$> (try (pathIsSymbolicLink path) :: IO (Either IOException Bool))
    isDir <- doesDirectoryExist path
    isFile <- doesFileExist path
    pure (classify isLink isDir isFile)
  where
    classify True _ _ = IsFileOrLink
    classify _ True _ = IsDirectory
    classify _ _ True = IsFileOrLink
    classify _ _ _ = IsMissing

createLinkAt :: FilePath -> FilePath -> IO ()
createLinkAt path target = do
    createDirectoryIfMissing True (takeDirectory path)
    createFileLink target path
