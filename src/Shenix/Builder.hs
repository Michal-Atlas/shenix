-- | The bash script that runs one pipeline step inside the Nix sandbox.
module Shenix.Builder (
    StepEnv (..),
    builderScript,
) where

import Data.List (intercalate)
import Data.Maybe (fromMaybe, isJust)
import Data.Text (Text)
import Data.Text qualified as T
import Shenix.Quote (bashQuote)
import System.FilePath (takeDirectory)

-- | Everything the script needs, with all store paths already resolved.
data StepEnv = StepEnv
    { envBinDirs :: [FilePath]
    , envArgv :: [Text]
    -- ^ The command and its arguments, markers already removed.
    , envStdin :: Maybe FilePath
    , envAppendTo :: Maybe FilePath
    -- ^ Content that stdout is appended to (@>>@).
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
            ++ map appendLine (maybe [] pure (envAppendTo env))
            ++ [commandLine (envArgv env) (envStdin env) (envAppendTo env)]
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
    mkdirFor (quote (takeDirectory dest))
        <> ("cp -rL " <> quote src <> " " <> quote dest)
        <> (" && chmod -R u+w " <> quote dest)

-- | Let the command create outputs inside directories, e.g. @>*out/file@.
outputDirLine :: FilePath -> Text
outputDirLine p = "mkdir -p " <> quote (takeDirectory p)

-- | Start stdout from the previous content of a @>>@ target.
appendLine :: FilePath -> Text
appendLine previous = "cp -L " <> quote previous <> " \"$out/stdout\" && chmod u+w \"$out/stdout\""

commandLine :: [Text] -> Maybe FilePath -> Maybe FilePath -> Text
commandLine argv stdin appendTo =
    T.unwords (map bashQuote argv)
        <> (" < " <> quote (fromMaybe "/dev/null" stdin))
        <> (if isJust appendTo then " >> " else " > ")
        <> "\"$out/stdout\""

-- | Declared outputs must exist; a missing one fails the step.
collectLine :: FilePath -> Text
collectLine p =
    ("[ -e " <> quote p <> " ] || { echo " <> missing <> " >&2; exit 1; }; ")
        <> mkdirFor (filesDir (takeDirectory p))
        <> ("cp -rP " <> quote p <> " " <> filesDir p)
  where
    missing = bashQuote ("shenix: declared output " <> T.pack p <> " was not created")

filesDir :: FilePath -> Text
filesDir p = "\"$out/files\"/" <> quote p

mkdirFor :: Text -> Text
mkdirFor dir = "mkdir -p " <> dir <> " && "

quote :: FilePath -> Text
quote = bashQuote . T.pack
