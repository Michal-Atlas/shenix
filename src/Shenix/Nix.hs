-- | Invoking the @nix@ command line.
module Shenix.Nix (
    NixCmd (..),
    nixArgs,
    runNix,
    runNixBuild,
    isValidPath,
    outPathFromShow,
) where

import Control.Concurrent (forkIO)
import Control.Concurrent.MVar (MVar, newEmptyMVar, putMVar, takeMVar)
import Data.Aeson (Value (..), eitherDecodeStrict)
import Data.Aeson.KeyMap qualified as KeyMap
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding (decodeUtf8Lenient, encodeUtf8)
import Shenix.Config (Config (..), Verbosity (..))
import Shenix.Error (ShenixError (..))
import Shenix.StorePath (StorePath (..), storeRootOf)
import System.Exit (ExitCode (..))
import System.IO (Handle, hClose)
import System.Process

data NixCmd
    = -- | @nix store add --name NAME PATH@
      NixStoreAdd Text FilePath
    | -- | @nix derivation add@ (JSON on stdin)
      NixDerivationAdd
    | -- | @nix derivation show DRV@
      NixDerivationShow StorePath
    | -- | @nix build DRV^out@
      NixBuild StorePath
    | -- | @nix path-info PATH@
      NixPathInfo StorePath
    | -- | @nix copy --to STORE PATHS@ (only with a custom store)
      NixCopy Text [StorePath]
    deriving stock (Eq, Show)

-- | Full argument list. Substitution is always disabled.
nixArgs :: Config -> NixCmd -> [String]
nixArgs cfg cmd = subcommand cfg cmd ++ commonFlags ++ storeFlags cfg cmd

commonFlags :: [String]
commonFlags =
    ["--extra-experimental-features", "nix-command", "--option", "substitute", "false"]

storeFlags :: Config -> NixCmd -> [String]
storeFlags cfg = \case
    NixCopy _ _ -> []
    _ -> maybe [] (\s -> ["--store", T.unpack s]) (configStore cfg)

subcommand :: Config -> NixCmd -> [String]
subcommand cfg = \case
    NixStoreAdd name path -> ["store", "add", "--name", T.unpack name, path]
    NixDerivationAdd -> ["derivation", "add"]
    NixDerivationShow drv -> ["derivation", "show", unStorePath drv]
    NixBuild drv -> ["build", "--no-link", "--print-out-paths", unStorePath drv <> "^out"] ++ logFlag cfg
    NixPathInfo path -> ["path-info", unStorePath path]
    NixCopy to paths -> ["copy", "--no-check-sigs", "--to", T.unpack to] ++ map unStorePath paths

logFlag :: Config -> [String]
logFlag cfg = case configVerbosity cfg of
    Verbose -> ["--print-build-logs"]
    Quiet -> ["--quiet"]

-- | Run nix with the given stdin, capturing stdout; fail on non-zero exit.
runNix :: Config -> NixCmd -> ByteString -> IO (Either ShenixError Text)
runNix cfg cmd input = do
    let args = nixArgs cfg cmd
    (code, out, err) <- readProcessBytes (configNix cfg) args input
    pure $ case code of
        ExitSuccess -> Right (T.strip out)
        ExitFailure _ -> Left (NixFailed args err)

readProcessBytes :: FilePath -> [String] -> ByteString -> IO (ExitCode, Text, Text)
readProcessBytes exe args input =
    withCreateProcess (proc exe args){std_in = CreatePipe, std_out = CreatePipe, std_err = CreatePipe} $
        \mi mo me ph -> case (mi, mo, me) of
            (Just hin, Just hout, Just herr) -> do
                errVar <- readConcurrently herr
                BS.hPut hin input >> hClose hin
                out <- BS.hGetContents hout
                err <- takeMVar errVar
                code <- waitForProcess ph
                pure (code, decodeUtf8Lenient out, decodeUtf8Lenient err)
            _ -> pure (ExitFailure 1, "", "could not open pipes to nix")

-- | Drain a handle on another thread so neither pipe can fill up and block.
readConcurrently :: Handle -> IO (MVar ByteString)
readConcurrently h = do
    var <- newEmptyMVar
    _ <- forkIO (BS.hGetContents h >>= putMVar var)
    pure var

-- | Build a derivation, letting nix print progress and logs to our stderr.
runNixBuild :: Config -> StorePath -> IO (Either ShenixError StorePath)
runNixBuild cfg drv =
    withCreateProcess (proc (configNix cfg) (nixArgs cfg (NixBuild drv))){std_out = CreatePipe} $
        \_ mo _ ph -> do
            out <- maybe (pure "") BS.hGetContents mo
            code <- waitForProcess ph
            pure $ case code of
                ExitSuccess -> storeRootOf (T.unpack (T.strip (decodeUtf8Lenient out)))
                ExitFailure _ -> Left (BuildFailed (unStorePath drv))

-- | Whether a store path is already valid (i.e. built or cached).
isValidPath :: Config -> StorePath -> IO Bool
isValidPath cfg path = either (const False) (const True) <$> runNix cfg (NixPathInfo path) ""

-- | Extract the @out@ path from @nix derivation show@ output (format v4).
outPathFromShow :: Text -> Either ShenixError StorePath
outPathFromShow txt = do
    v <- either (const (unexpected txt)) Right (eitherDecodeStrict (encodeUtf8 txt))
    maybe (unexpected txt) storeRootOf (outPathIn v)

outPathIn :: Value -> Maybe FilePath
outPathIn v = do
    Object drvs <- field "derivations" v
    drv <- case KeyMap.elems drvs of
        [d] -> Just d
        _ -> Nothing
    String path <- field "outputs" drv >>= field "out" >>= field "path"
    pure (absolute (T.unpack path))
  where
    field k = \case
        Object o -> KeyMap.lookup k o
        _ -> Nothing
    absolute p = if take 1 p == "/" then p else "/nix/store/" <> p

unexpected :: Text -> Either ShenixError a
unexpected = Left . UnexpectedNixOutput . T.take 200
