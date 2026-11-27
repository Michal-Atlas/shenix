-- | The bash script that runs one pipeline step inside the Nix sandbox.
module Shenix.Builder (
    StepEnv (..),
    builderScript,
) where

import Data.List (intercalate)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Shenix.Quote (bashQuote)
import Shenix.Syntax (Command (..))
import System.FilePath (takeDirectory)

-- | Everything the script needs, with all store paths already resolved.
data StepEnv = StepEnv
    { envBinDirs :: [FilePath]
    , envCommand :: Command
    , envStdin :: Maybe FilePath
    , envStaged :: [(FilePath, FilePath)]
    -- ^ (relative destination, absolute source)
    , envOutputs :: [FilePath]
    }
    deriving stock (Eq, Show)

builderScript :: StepEnv -> Text
builderScript env =
    T.unlines
        ( preamble (envBinDirs env)
            ++ map stageLine (envStaged env)
            ++ map outputDirLine (envOutputs env)
            ++ [commandLine (envCommand env) (envStdin env)]
            ++ map collectLine (envOutputs env)
        )

preamble :: [FilePath] -> [Text]
preamble dirs =
    [ "set -euo pipefail"
    , "export PATH=" <> quote (intercalate ":" dirs)
    , "mkdir -p \"$out/files\" \"$TMPDIR/work\""
    , "cd \"$TMPDIR/work\""
    ]

stageLine :: (FilePath, FilePath) -> Text
stageLine (dest, src) =
    ifExists (quote src) $
        mkdirFor (quote (takeDirectory dest))
            <> ("cp -rL " <> quote src <> " " <> quote dest)
            <> (" && chmod -R u+w " <> quote dest)

-- | Let the command create outputs inside directories, e.g. @./out/file@.
outputDirLine :: FilePath -> Text
outputDirLine p = "mkdir -p " <> quote (takeDirectory p)

commandLine :: Command -> Maybe FilePath -> Text
commandLine (Command name args) stdin =
    T.unwords (map bashQuote (name : args))
        <> (" < " <> quote (fromMaybe "/dev/null" stdin))
        <> " > \"$out/stdout\""

collectLine :: FilePath -> Text
collectLine p =
    ifExists (quote p) $
        mkdirFor (filesDir (takeDirectory p))
            <> ("cp -rP " <> quote p <> " " <> filesDir p)

filesDir :: FilePath -> Text
filesDir p = "\"$out/files\"/" <> quote p

mkdirFor :: Text -> Text
mkdirFor dir = "mkdir -p " <> dir <> " && "

ifExists :: Text -> Text -> Text
ifExists path body = "if [ -e " <> path <> " ]; then " <> body <> "; fi"

quote :: FilePath -> Text
quote = bashQuote . T.pack
