-- | Every failure shenix can report, as one explicit sum type.
module Shenix.Error (
    ShenixError (..),
    renderError,
) where

import Data.Text (Text)
import Data.Text qualified as T

data ShenixError
    = -- | The input line could not be parsed.
      ParseError Text
    | -- | The input ended inside a construct, e.g. a @for@ without @done@.
      ParseIncomplete Text
    | -- | A @$name@ with no enclosing @for@ binding it.
      UnboundVariable Text
    | -- | A file marked as input exists neither in the store nor on disk.
      MissingInput FilePath
    | -- | A marked path that cannot be used, and why.
      InvalidPath FilePath Text
    | -- | A command was not found in the resolver's search space.
      CommandNotFound Text
    | -- | A path that must live in the Nix store does not.
      NotInStore FilePath
    | -- | A @nix@ invocation failed: arguments and captured stderr.
      NixFailed [String] Text
    | -- | Building the pipeline failed (a step exited non-zero).
      BuildFailed FilePath
    | -- | Nix printed something we could not interpret.
      UnexpectedNixOutput Text
    | -- | The @cd@ builtin could not enter a directory.
      CdFailed FilePath
    | -- | Creating a link into the working directory failed.
      LinkFailed FilePath Text
    deriving stock (Eq, Show)

renderError :: ShenixError -> Text
renderError = ("shenix: " <>) . describe

describe :: ShenixError -> Text
describe = \case
    ParseError msg -> "parse error: " <> msg
    ParseIncomplete what -> "parse error: unexpected end of input, " <> what
    UnboundVariable name -> "unbound variable: $" <> name
    MissingInput path -> "input not found: " <> T.pack path
    InvalidPath path why -> "invalid path " <> T.pack path <> ": " <> why
    CommandNotFound cmd -> "command not found: " <> cmd
    NotInStore path -> "not a Nix store path: " <> T.pack path
    NixFailed args err -> "nix " <> T.pack (unwords args) <> " failed:\n" <> err
    BuildFailed drv -> "pipeline failed while building " <> T.pack drv
    UnexpectedNixOutput out -> "unexpected output from nix: " <> out
    CdFailed dir -> "cd: cannot enter " <> T.pack dir
    LinkFailed path why -> "cannot link " <> T.pack path <> ": " <> why
