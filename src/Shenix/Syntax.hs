-- | The abstract syntax of a shenix input line.
module Shenix.Syntax (
    Command (..),
    Pipeline (..),
    Builtin (..),
    Line (..),
    renderCommand,
) where

import Data.Char (isAlphaNum)
import Data.List.NonEmpty (NonEmpty)
import Data.Text (Text)
import Data.Text qualified as T
import Shenix.Quote (bashQuote)

-- | A single program invocation: @name arg1 arg2 ...@.
data Command = Command
    { commandName :: Text
    , commandArgs :: [Text]
    }
    deriving stock (Eq, Show)

-- | @cmd1 < in | cmd2 | cmd3 > out@.
data Pipeline = Pipeline
    { pipelineSteps :: NonEmpty Command
    , pipelineStdin :: Maybe FilePath
    , pipelineStdout :: Maybe FilePath
    }
    deriving stock (Eq, Show)

-- | Commands interpreted by the shell itself rather than built.
data Builtin
    = BuiltinCd (Maybe FilePath)
    | BuiltinExit Int
    deriving stock (Eq, Show)

data Line
    = LineEmpty
    | LineBuiltin Builtin
    | LinePipeline Pipeline
    deriving stock (Eq, Show)

-- | Render for display, quoting words that would not read back as one word.
renderCommand :: Command -> Text
renderCommand (Command name args) = T.unwords (map renderWord (name : args))

renderWord :: Text -> Text
renderWord w
    | not (T.null w) && T.all plain w = w
    | otherwise = bashQuote w
  where
    plain c = isAlphaNum c || c `elem` ("-_./=:,+@%^" :: String)
