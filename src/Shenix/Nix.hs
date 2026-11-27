-- | Invoking the @nix@ command line.
module Shenix.Nix (
    NixCmd (..),
    BuildOutput (..),
    nixArgs,
    runNix,
    runNixBuild,
    isValidPath,
    outPathFromShow,
) where

import Control.Concurrent (forkIO)
import Control.Concurrent.MVar (MVar, newEmptyMVar, putMVar, takeMVar)
import Control.Monad (when)
import Data.Aeson (Value (..), eitherDecodeStrict)
import Data.Aeson.KeyMap qualified as KeyMap
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding (decodeUtf8Lenient, encodeUtf8)
import Shenix.Config (Config (..))
import Shenix.Error (ShenixError (..))
import Shenix.StorePath (StorePath (..), storeRootOf)
import Shenix.Verbosity (VerboseFlag (..), has)
import System.Exit (ExitCode (..))
import System.IO (Handle, hClose, hPutStrLn, stderr)
import System.Process

data NixCmd
    = -- | @nix store add --name NAME PATH@
      NixStoreAdd Text FilePath
    | -- | @nix derivation add@ (JSON on stdin)
      NixDerivationAdd
    | -- | @nix derivation show DRV@
      NixDerivationShow StorePath
    | -- | @nix build DRV^out@
      NixBuild BuildOutput StorePath
    | -- | @nix path-info PATH@
      NixPathInfo StorePath
    | -- | @nix copy --to STORE PATHS@ (only with a custom store)
      NixCopy Text [StorePath]
    deriving stock (Eq, Show)

-- | Whether nix prints its own output or machine-readable logs for nom.
data BuildOutput = Plain | ForNom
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
    NixBuild output drv ->
        ["build", "--no-link", "--print-out-paths", unStorePath drv <> "^out"] ++ buildFlags cfg output
    NixPathInfo path -> ["path-info", unStorePath path]
    NixCopy to paths -> ["copy", "--no-check-sigs", "--to", T.unpack to] ++ map unStorePath paths

buildFlags :: Config -> BuildOutput -> [String]
buildFlags cfg output = case output of
    Plain -> if logs then ["--print-build-logs"] else ["--quiet"]
    ForNom -> ["--log-format", "internal-json", "-v"] ++ ["--print-build-logs" | logs]
  where
    logs = has ShowLogs (configVerbosity cfg)

-- | Run nix with the given stdin, capturing stdout; fail on non-zero exit.
runNix :: Config -> NixCmd -> ByteString -> IO (Either ShenixError Text)
runNix cfg cmd input = do
    let args = nixArgs cfg cmd
    traceNix cfg args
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

-- | Echo a nix invocation when the @nix@ verbose flag is on.
traceNix :: Config -> [String] -> IO ()
traceNix cfg args =
    when (has ShowNix (configVerbosity cfg)) $
        hPutStrLn stderr (unwords ("$" : configNix cfg : args))

-- | Build a derivation; with @progress@, nix's logs are rendered by nom.
runNixBuild :: Config -> StorePath -> IO (Either ShenixError StorePath)
runNixBuild cfg drv = do
    (code, out) <-
        if has ShowProgress (configVerbosity cfg)
            then buildWithNom cfg drv
            else runBuild cfg Plain drv Inherit
    pure $ case code of
        ExitSuccess -> storeRootOf (T.unpack (T.strip (decodeUtf8Lenient out)))
        ExitFailure _ -> Left (BuildFailed (unStorePath drv))

-- | Pipe nix's stderr into @nom --json@, which draws on the terminal.
buildWithNom :: Config -> StorePath -> IO (ExitCode, ByteString)
buildWithNom cfg drv = do
    (fromNix, toNom) <- createPipe
    -- nix is started first so it takes the only write end of the pipe with it;
    -- nom started earlier would inherit it and never see end-of-input.
    runBuildThen cfg ForNom drv (UseHandle toNom) $ \awaitNix ->
        withCreateProcess (proc (configNom cfg) ["--json"]){std_in = UseHandle fromNix} $
            \_ _ _ nom -> awaitNix <* waitForProcess nom

-- | Run @nix build@, capturing stdout (the out path); stderr goes to @err@.
runBuild :: Config -> BuildOutput -> StorePath -> StdStream -> IO (ExitCode, ByteString)
runBuild cfg output drv err = runBuildThen cfg output drv err id

{- | Start @nix build@ and hand the caller an action that waits for it and
returns its exit code and stdout.
-}
runBuildThen ::
    Config -> BuildOutput -> StorePath -> StdStream -> (IO (ExitCode, ByteString) -> IO a) -> IO a
runBuildThen cfg output drv err continue = do
    let args = nixArgs cfg (NixBuild output drv)
    traceNix cfg args
    withCreateProcess (proc (configNix cfg) args){std_out = CreatePipe, std_err = err} $
        \_ mo _ ph -> continue $ do
            out <- maybe (pure "") BS.hGetContents mo
            code <- waitForProcess ph
            pure (code, out)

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
