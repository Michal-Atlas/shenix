-- | Finding the store paths that provide the commands a step runs.
module Shenix.Resolve (
    Toolchain (..),
    baseCommands,
    isBashBuiltin,
    resolveToolchain,
) where

import Control.Monad (filterM)
import Data.List (nub)
import Data.Maybe (catMaybes)
import Data.Text (Text)
import Data.Text qualified as T
import Shenix.Config (Config (..))
import Shenix.Error (ShenixError (..))
import Shenix.StorePath (StorePath, storeRootOf)
import System.Directory (canonicalizePath, doesDirectoryExist, doesPathExist, findExecutable)
import System.FilePath (takeDirectory, (</>))

-- | What a step's sandbox needs to run its command.
data Toolchain = Toolchain
    { toolchainBash :: FilePath
    , toolchainBinDirs :: [FilePath]
    , toolchainSrcs :: [StorePath]
    , toolchainResolved :: [(Text, FilePath)]
    }
    deriving stock (Eq, Show)

-- | Commands the generated builder script itself relies on.
baseCommands :: [Text]
baseCommands = ["bash", "mkdir", "cp", "chmod"]

-- | Builtins bash provides without any binary on PATH.
isBashBuiltin :: Text -> Bool
isBashBuiltin = (`elem` ["echo", "printf", "true", "false", "test", "[", ":", "pwd", "read", "type"])

resolveToolchain :: Config -> [Text] -> IO (Either ShenixError Toolchain)
resolveToolchain cfg cmds = case configLinkFarm cfg of
    Just farm -> linkFarmToolchain farm (baseCommands ++ cmds)
    Nothing -> userPathToolchain (baseCommands ++ cmds)

linkFarmToolchain :: FilePath -> [Text] -> IO (Either ShenixError Toolchain)
linkFarmToolchain farm cmds = do
    canon <- canonicalizePath farm
    hasBin <- doesDirectoryExist (canon </> "bin")
    let binDir = if hasBin then canon </> "bin" else canon
    missing <- filterM (fmap not . doesPathExist . (binDir </>) . T.unpack) (filter (not . isBashBuiltin) cmds)
    pure $ case (missing, storeRootOf canon) of
        (cmd : _, _) -> Left (CommandNotFound cmd)
        ([], root) -> farmToolchain binDir cmds <$> root

farmToolchain :: FilePath -> [Text] -> StorePath -> Toolchain
farmToolchain binDir cmds root =
    Toolchain (binDir </> "bash") [binDir] [root] [(c, binDir </> T.unpack c) | c <- cmds, not (isBashBuiltin c)]

-- | A command resolved from the user's PATH to a binary in the store.
data Tool = Tool
    { toolCommand :: Text
    , toolBinary :: FilePath
    , toolRoot :: StorePath
    }

userPathToolchain :: [Text] -> IO (Either ShenixError Toolchain)
userPathToolchain cmds = do
    tools <- traverse resolveOnPath (nub cmds)
    pure (sequence tools >>= assemble . catMaybes)

assemble :: [Tool] -> Either ShenixError Toolchain
assemble tools = case [toolBinary t | t <- tools, toolCommand t == "bash"] of
    bash : _ ->
        Right
            Toolchain
                { toolchainBash = bash
                , toolchainBinDirs = nub (map (takeDirectory . toolBinary) tools)
                , toolchainSrcs = nub (map toolRoot tools)
                , toolchainResolved = [(toolCommand t, toolBinary t) | t <- tools]
                }
    [] -> Left (CommandNotFound "bash")

-- | Nothing for bash builtins, which need no binary.
resolveOnPath :: Text -> IO (Either ShenixError (Maybe Tool))
resolveOnPath cmd
    | isBashBuiltin cmd = pure (Right Nothing)
    | otherwise =
        findExecutable (T.unpack cmd) >>= \case
            Nothing -> pure (Left (CommandNotFound cmd))
            Just exe -> fmap Just . toolAt cmd <$> canonicalizePath exe

toolAt :: Text -> FilePath -> Either ShenixError Tool
toolAt cmd bin = Tool cmd bin <$> storeRootOf bin
