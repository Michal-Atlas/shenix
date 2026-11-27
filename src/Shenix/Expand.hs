-- | Variable expansion and @for@ unrolling: 'Statement's to 'Line's.
module Shenix.Expand (
    Env,
    expandScript,
    expandWord,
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
        values <- traverse (expandWord env) items
        concat <$> traverse (\v -> expandStatements (Map.insert var v env) body) values

expandPipeline :: Env -> RawPipeline -> Either ShenixError Pipeline
expandPipeline env (RawPipeline steps stdin stdout) =
    Pipeline
        <$> traverse (expandCommand env) steps
        <*> traverse (expandPath env) stdin
        <*> traverse (expandPath env) stdout

expandCommand :: Env -> RawCommand -> Either ShenixError Command
expandCommand env (RawCommand name args) =
    Command <$> expandWord env name <*> traverse (expandArg env) args

expandArg :: Env -> RawArg -> Either ShenixError Argument
expandArg env = \case
    RawPlain w -> ArgText <$> expandWord env w
    RawMarked m w -> ArgFile m <$> expandPath env w

expandWord :: Env -> ShellWord -> Either ShenixError Text
expandWord env (ShellWord parts) = T.concat <$> traverse part parts
  where
    part = \case
        Literal t -> Right t
        Variable v -> maybe (Left (UnboundVariable (unVarName v))) Right (Map.lookup v env)

expandPath :: Env -> ShellWord -> Either ShenixError FilePath
expandPath env = fmap T.unpack . expandWord env

expandCode :: Env -> ShellWord -> Either ShenixError Int
expandCode env w = do
    t <- expandWord env w
    maybe (Left (ParseError ("bad exit code: " <> t))) Right (readMaybe (T.unpack t))
