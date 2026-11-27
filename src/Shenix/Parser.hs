-- | Turning an input line into a 'Line'.
module Shenix.Parser (
    Token (..),
    tokenize,
    parseLine,
) where

import Data.Bifunctor (first)
import Data.Char (isSpace)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NE
import Data.Text (Text)
import Data.Text qualified as T
import Data.Void (Void)
import Shenix.Error (ShenixError (..))
import Shenix.Syntax
import Text.Megaparsec hiding (Token)
import Text.Megaparsec.Char (char, space)
import Text.Read (readMaybe)

data Token = TokWord Text | TokPipe | TokIn | TokOut
    deriving stock (Eq, Show)

type Lexer = Parsec Void Text

tokenize :: Text -> Either ShenixError [Token]
tokenize = first (ParseError . T.pack . errorBundlePretty) . parse tokensP "<input>"

tokensP :: Lexer [Token]
tokensP = space *> many (tokenP <* space) <* eof

tokenP :: Lexer Token
tokenP =
    choice
        [ TokPipe <$ char '|'
        , TokIn <$ char '<'
        , TokOut <$ char '>'
        , TokWord . T.concat <$> some segmentP
        ]

segmentP :: Lexer Text
segmentP = choice [singleQuotedP, doubleQuotedP, bareP]

bareP :: Lexer Text
bareP = takeWhile1P (Just "word character") isBareChar

isBareChar :: Char -> Bool
isBareChar c = not (isSpace c) && c `notElem` ("|<>'\"" :: String)

singleQuotedP :: Lexer Text
singleQuotedP = between (char '\'') (char '\'') (takeWhileP Nothing (/= '\''))

doubleQuotedP :: Lexer Text
doubleQuotedP = T.pack <$> between (char '"') (char '"') (many escapedP)
  where
    -- As in bash: a backslash only escapes these characters inside "...".
    escapedP = try (char '\\' *> oneOf ("\"\\$`" :: String)) <|> anySingleBut '"'

parseLine :: Text -> Either ShenixError Line
parseLine src = tokenize src >>= fromTokens

fromTokens :: [Token] -> Either ShenixError Line
fromTokens = \case
    [] -> Right LineEmpty
    [TokWord "cd"] -> Right (LineBuiltin (BuiltinCd Nothing))
    [TokWord "cd", TokWord dir] -> Right (LineBuiltin (BuiltinCd (Just (T.unpack dir))))
    [TokWord "exit"] -> Right (LineBuiltin (BuiltinExit 0))
    [TokWord "exit", TokWord n] -> LineBuiltin . BuiltinExit <$> readCode n
    toks -> LinePipeline <$> pipelineFromTokens toks

readCode :: Text -> Either ShenixError Int
readCode n = maybe (Left (ParseError ("bad exit code: " <> n))) Right (readMaybe (T.unpack n))

-- | One @|@-separated part of a pipeline, with its own redirections.
data Segment = Segment
    { segmentCommand :: Command
    , segmentStdin :: Maybe FilePath
    , segmentStdout :: Maybe FilePath
    }

pipelineFromTokens :: [Token] -> Either ShenixError Pipeline
pipelineFromTokens toks = traverse segmentFrom (splitPipes toks) >>= assemble

splitPipes :: [Token] -> NonEmpty [Token]
splitPipes = foldr step ([] :| [])
  where
    step TokPipe acc = [] NE.<| acc
    step tok (cur :| rest) = (tok : cur) :| rest

assemble :: NonEmpty Segment -> Either ShenixError Pipeline
assemble segs
    | any hasStdin (NE.tail segs) = Left (ParseError "'<' is only allowed on the first command")
    | any hasStdout (NE.init segs) = Left (ParseError "'>' is only allowed on the last command")
    | otherwise = Right (Pipeline steps (segmentStdin (NE.head segs)) (segmentStdout (NE.last segs)))
  where
    steps = segmentCommand <$> segs
    hasStdin = (/= Nothing) . segmentStdin
    hasStdout = (/= Nothing) . segmentStdout

-- | Accumulator while reading the tokens of one segment.
data SegmentAcc = SegmentAcc
    { accWords :: [Text]
    , accStdin :: Maybe FilePath
    , accStdout :: Maybe FilePath
    }

segmentFrom :: [Token] -> Either ShenixError Segment
segmentFrom toks = collect toks (SegmentAcc [] Nothing Nothing) >>= finish

collect :: [Token] -> SegmentAcc -> Either ShenixError SegmentAcc
collect toks acc = case toks of
    [] -> Right acc
    TokIn : TokWord f : rest -> setOnce "<" (accStdin acc) >> collect rest acc{accStdin = Just (T.unpack f)}
    TokOut : TokWord f : rest -> setOnce ">" (accStdout acc) >> collect rest acc{accStdout = Just (T.unpack f)}
    TokWord w : rest -> collect rest acc{accWords = accWords acc ++ [w]}
    tok : _ -> Left (ParseError ("unexpected " <> renderToken tok))

setOnce :: Text -> Maybe FilePath -> Either ShenixError ()
setOnce op = maybe (Right ()) (const (Left (ParseError ("duplicate '" <> op <> "'"))))

finish :: SegmentAcc -> Either ShenixError Segment
finish acc = case accWords acc of
    [] -> Left (ParseError "empty command")
    name : args -> Right (Segment (Command name args) (accStdin acc) (accStdout acc))

renderToken :: Token -> Text
renderToken = \case
    TokWord w -> w
    TokPipe -> "'|'"
    TokIn -> "'<'"
    TokOut -> "'>'"
