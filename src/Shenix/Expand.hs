{- | Expansion: @for@ loops are unrolled, brace expressions multiply words,
then variables are substituted. 'Statement's become 'Line's.
-}
module Shenix.Expand (
    Env,
    expandScript,
    expandWords,
) where

import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Shenix.Error (ShenixError (..))
import Shenix.Syntax
import Text.Read (readMaybe)

-- | Values of the loop variables in scope.
type Env = Map VarName Text

expandScript :: [Statement] -> Either ShenixError [Line]
expandScript = expandStatements Map.empty

expandStatements :: Env -> [Statement] -> Either ShenixError [Line]
expandStatements env = fmap concat . traverse (expandStatement env)

expandStatement :: Env -> Statement -> Either ShenixError [Line]
expandStatement env = \case
    StPipeline raw -> pure . LinePipeline <$> expandPipeline env raw
    StCd dir -> pure . LineBuiltin . BuiltinCd <$> traverse (expandPath env) dir
    StExit code -> pure . LineBuiltin . BuiltinExit <$> maybe (Right 0) (expandCode env) code
    StFor var items body -> do
        values <- concat <$> traverse (expandWords env) items
        concat <$> traverse (\v -> expandStatements (Map.insert var v env) body) values
    StGroup body output -> pure <$> (LineGroup <$> expandStatements env body <*> expandGroupOutput env output)

expandGroupOutput :: Env -> RawGroupOutput -> Either ShenixError GroupOutput
expandGroupOutput env = \case
    GroupPrinted -> Right ToStdout
    GroupRedirected mode w -> ToFile . Redirect mode <$> expandPath env w
    GroupPiped raw -> ToPipeline <$> expandPipeline env raw

expandPipeline :: Env -> RawPipeline -> Either ShenixError Pipeline
expandPipeline env (RawPipeline steps stdin stdout) =
    Pipeline
        <$> traverse (expandCommand env) steps
        <*> traverse (expandPath env) stdin
        <*> traverse (\(mode, w) -> Redirect mode <$> expandPath env w) stdout

expandCommand :: Env -> RawCommand -> Either ShenixError Command
expandCommand env (RawCommand name args) = do
    names <- expandWords env name
    expanded <- concat <$> traverse (expandArg env) args
    case names of
        n : more -> Right (Command n (map ArgText more ++ expanded))
        [] -> Left (AmbiguousExpansion "the command name" 0)

-- | A marked word expands to several marked files: @<*f{1,2}@ is @<*f1 <*f2@.
expandArg :: Env -> RawArg -> Either ShenixError [Argument]
expandArg env = \case
    RawPlain w -> map ArgText <$> expandWords env w
    RawMarked m w -> map (ArgFile m . T.unpack) <$> expandWords env w

-- | All words a word expands to: braces multiply, variables substitute.
expandWords :: Env -> ShellWord -> Either ShenixError [Text]
expandWords env (ShellWord parts) = expandParts env parts

expandParts :: Env -> [WordPart] -> Either ShenixError [Text]
expandParts env = foldr combine (Right [""])
  where
    combine part rest = (\heads tails -> [h <> t | h <- heads, t <- tails]) <$> expandPart env part <*> rest

expandPart :: Env -> WordPart -> Either ShenixError [Text]
expandPart env = \case
    Literal t -> Right [t]
    Variable v -> maybe (Left (UnboundVariable (unVarName v))) (Right . pure) (Map.lookup v env)
    Braces alts -> concat <$> traverse (expandParts env) alts

-- | Where exactly one word is needed: a file name, a directory, a code.
expandSingle :: Text -> Env -> ShellWord -> Either ShenixError Text
expandSingle what env w =
    expandWords env w >>= \case
        [single] -> Right single
        many' -> Left (AmbiguousExpansion (what <> " " <> renderShellWord w) (length many'))

expandPath :: Env -> ShellWord -> Either ShenixError FilePath
expandPath env = fmap T.unpack . expandSingle "a file name" env

expandCode :: Env -> ShellWord -> Either ShenixError Int
expandCode env w = do
    t <- expandSingle "an exit code" env w
    maybe (Left (ParseError ("bad exit code: " <> t))) Right (readMaybe (T.unpack t))
