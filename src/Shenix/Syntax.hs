{- | The abstract syntax of shenix scripts: as parsed ('Statement', with
variables and markers still in words) and after expansion ('Line').
-}
module Shenix.Syntax (
    -- * Parsed
    VarName (..),
    WordPart (..),
    ShellWord (..),
    RedirectMode (..),
    Redirect (..),
    Marker (..),
    RawArg (..),
    RawCommand (..),
    RawPipeline (..),
    RawGroupOutput (..),
    Statement (..),
    literalWord,
    plainWord,
    renderShellWord,

    -- * Expanded
    Argument (..),
    Command (..),
    Pipeline (..),
    Builtin (..),
    GroupOutput (..),
    Line (..),
    renderCommand,
    markerText,
) where

import Data.Char (isAlphaNum)
import Data.List.NonEmpty (NonEmpty)
import Data.Text (Text)
import Data.Text qualified as T
import Shenix.Quote (bashQuote)

newtype VarName = VarName {unVarName :: Text}
    deriving stock (Eq, Ord, Show)

data WordPart
    = Literal Text
    | -- | @$name@ or @${name}@
      Variable VarName
    | -- | @{a,b}@ or @{1..3}@: one alternative per expanded word
      Braces [[WordPart]]
    deriving stock (Eq, Show)

-- | A word as written, before variable expansion.
newtype ShellWord = ShellWord [WordPart]
    deriving stock (Eq, Show)

-- | How a marked argument takes part in file tracking.
data Marker
    = -- | @<*path@: read
      MarkIn
    | -- | @>*path@: written
      MarkOut
    | -- | @<*>path@: read and written
      MarkInOut
    deriving stock (Eq, Show)

data RawArg = RawPlain ShellWord | RawMarked Marker ShellWord
    deriving stock (Eq, Show)

data RawCommand = RawCommand
    { rawName :: ShellWord
    , rawArgs :: [RawArg]
    }
    deriving stock (Eq, Show)

data RawPipeline = RawPipeline
    { rawSteps :: NonEmpty RawCommand
    , rawStdin :: Maybe ShellWord
    , rawStdout :: Maybe (RedirectMode, ShellWord)
    }
    deriving stock (Eq, Show)

-- | @>@ replaces the file, @>>@ appends to its previous content.
data RedirectMode = Truncate | Append
    deriving stock (Eq, Show)

data Redirect = Redirect
    { redirectMode :: RedirectMode
    , redirectPath :: FilePath
    }
    deriving stock (Eq, Show)

data Statement
    = StPipeline RawPipeline
    | StCd (Maybe ShellWord)
    | StExit (Maybe ShellWord)
    | -- | @for name in words; do body; done@
      StFor VarName [ShellWord] [Statement]
    | -- | @{ body }@ followed by what happens to its stdout
      StGroup [Statement] RawGroupOutput
    deriving stock (Eq, Show)

-- | What follows the @}@ of a group.
data RawGroupOutput
    = GroupPrinted
    | GroupRedirected RedirectMode ShellWord
    | -- | @} | cmd ...@: the group's stdout is the pipeline's stdin
      GroupPiped RawPipeline
    deriving stock (Eq, Show)

-- | The text of a word without variables, e.g. to recognise keywords.
literalWord :: ShellWord -> Maybe Text
literalWord (ShellWord parts) = T.concat <$> traverse literal parts
  where
    literal = \case
        Literal t -> Just t
        Variable _ -> Nothing
        Braces _ -> Nothing

plainWord :: Text -> ShellWord
plainWord t = ShellWord [Literal t]

-- | A word as it could be written, for messages.
renderShellWord :: ShellWord -> Text
renderShellWord (ShellWord parts) = T.concat (map part parts)
  where
    part = \case
        Literal t -> t
        Variable (VarName v) -> "${" <> v <> "}"
        Braces alts -> "{" <> T.intercalate "," (map (renderShellWord . ShellWord) alts) <> "}"

-- | An argument after expansion.
data Argument
    = ArgText Text
    | ArgFile Marker FilePath
    deriving stock (Eq, Show)

-- | A single program invocation: @name arg1 arg2 ...@.
data Command = Command
    { commandName :: Text
    , commandArgs :: [Argument]
    }
    deriving stock (Eq, Show)

-- | @cmd1 < in | cmd2 | cmd3 > out@.
data Pipeline = Pipeline
    { pipelineSteps :: NonEmpty Command
    , pipelineStdin :: Maybe FilePath
    , pipelineStdout :: Maybe Redirect
    }
    deriving stock (Eq, Show)

-- | Commands interpreted by the shell itself rather than built.
data Builtin
    = BuiltinCd (Maybe FilePath)
    | BuiltinExit Int
    deriving stock (Eq, Show)

data Line
    = LineBuiltin Builtin
    | LinePipeline Pipeline
    | LineGroup [Line] GroupOutput
    deriving stock (Eq, Show)

-- | Where a group's concatenated stdout goes.
data GroupOutput
    = ToStdout
    | ToFile Redirect
    | ToPipeline Pipeline
    deriving stock (Eq, Show)

-- | Render for display, markers included, quoting where needed.
renderCommand :: Command -> Text
renderCommand (Command name args) = T.unwords (renderWord name : map renderArg args)

renderArg :: Argument -> Text
renderArg = \case
    ArgText t -> renderWord t
    ArgFile m p -> markerText m <> renderWord (T.pack p)

markerText :: Marker -> Text
markerText = \case
    MarkIn -> "<*"
    MarkOut -> ">*"
    MarkInOut -> "<*>"

renderWord :: Text -> Text
renderWord w
    | not (T.null w) && T.all plain w = w
    | otherwise = bashQuote w
  where
    plain c = isAlphaNum c || c `elem` ("-_./=:,+@%^{}" :: String)
