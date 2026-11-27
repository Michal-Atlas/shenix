-- | Turning script text into 'Statement's.
module Shenix.Parser (
    Token (..),
    tokenize,
    parseScript,
) where

import Control.Monad (void)
import Data.Bifunctor (first)
import Data.Char (isAlpha, isAlphaNum, isSpace)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NE
import Data.Text (Text)
import Data.Text qualified as T
import Data.Void (Void)
import Shenix.Error (ShenixError (..))
import Shenix.Syntax
import Text.Megaparsec hiding (Token)
import Text.Megaparsec.Char (char, string)

data Token
    = TokWord ShellWord
    | TokMarked Marker ShellWord
    | TokPipe
    | TokIn
    | TokOut
    | -- | @;@ or a newline
      TokSep
    deriving stock (Eq, Show)

type Lexer = Parsec Void Text

tokenize :: Text -> Either ShenixError [Token]
tokenize = first (ParseError . T.pack . errorBundlePretty) . parse tokensP "<input>"

tokensP :: Lexer [Token]
tokensP = blankP *> many (tokenP <* blankP) <* eof

-- | Spaces, tabs and @#@ comments; newlines are separators, not blanks.
blankP :: Lexer ()
blankP = skipMany (hspace1 <|> commentP)
  where
    hspace1 = void (takeWhile1P Nothing (\c -> isSpace c && c /= '\n'))
    commentP = void (char '#' *> takeWhileP Nothing (/= '\n'))

tokenP :: Lexer Token
tokenP =
    choice
        [ TokSep <$ (char ';' <|> char '\n')
        , TokMarked MarkInOut <$> (try (string "<*>") *> wordP)
        , TokMarked MarkIn <$> (try (string "<*") *> wordP)
        , TokMarked MarkOut <$> (try (string ">*") *> wordP)
        , TokPipe <$ char '|'
        , TokIn <$ char '<'
        , TokOut <$ char '>'
        , TokWord <$> wordP
        ]

wordP :: Lexer ShellWord
wordP = ShellWord . mergeLiterals . concat <$> some segmentP

segmentP :: Lexer [WordPart]
segmentP = choice [pure . Literal <$> singleQuotedP, doubleQuotedP, bareP]

singleQuotedP :: Lexer Text
singleQuotedP = between (char '\'') (char '\'') (takeWhileP Nothing (/= '\''))

doubleQuotedP :: Lexer [WordPart]
doubleQuotedP = between (char '"') (char '"') (many (variableP <|> Literal . T.singleton <$> escapedP))
  where
    -- As in bash: a backslash only escapes these characters inside "...".
    escapedP = try (char '\\' *> oneOf ("\"\\$`" :: String)) <|> anySingleBut '"'

bareP :: Lexer [WordPart]
bareP = some (variableP <|> Literal <$> takeWhile1P (Just "word character") isBareChar)

isBareChar :: Char -> Bool
isBareChar c = not (isSpace c) && c `notElem` ("|<>'\";$" :: String)

-- | @$name@, @${name}@, or a lone @$@ taken literally.
variableP :: Lexer WordPart
variableP = char '$' *> (Variable <$> nameP <|> pure (Literal "$"))
  where
    nameP = VarName <$> (between (char '{') (char '}') identifierP <|> identifierP)

identifierP :: Lexer Text
identifierP = T.cons <$> satisfy isNameStart <*> takeWhileP Nothing isNameChar
  where
    isNameStart c = isAlpha c || c == '_'
    isNameChar c = isAlphaNum c || c == '_'

mergeLiterals :: [WordPart] -> [WordPart]
mergeLiterals = \case
    Literal a : Literal b : rest -> mergeLiterals (Literal (a <> b) : rest)
    part : rest -> part : mergeLiterals rest
    [] -> []

-- * Statements

parseScript :: Text -> Either ShenixError [Statement]
parseScript src = do
    toks <- tokenize src
    (stmts, rest) <- statementsP False toks
    case rest of
        [] -> Right stmts
        tok : _ -> Left (ParseError ("unexpected " <> renderToken tok))

{- | Statements separated by 'TokSep'. Inside a @for@ body, stops before the
@done@ keyword; running out of input there is 'ParseIncomplete'.
-}
statementsP :: Bool -> [Token] -> Either ShenixError ([Statement], [Token])
statementsP inBody toks = case dropWhile (== TokSep) toks of
    [] | inBody -> Left (ParseIncomplete "expected 'done'")
    [] -> Right ([], [])
    rest@(TokWord w : _) | inBody && literalWord w == Just "done" -> Right ([], rest)
    rest -> do
        (stmt, rest') <- statementP rest
        (stmts, rest'') <- statementsP inBody rest'
        Right (stmt : stmts, rest'')

statementP :: [Token] -> Either ShenixError (Statement, [Token])
statementP = \case
    TokWord w : rest | literalWord w == Just "for" -> forP rest
    toks -> do
        let (simple, rest) = break (== TokSep) toks
        stmt <- simpleStatement simple
        Right (stmt, rest)

-- | After @for@: @NAME in WORDS; do BODY; done@.
forP :: [Token] -> Either ShenixError (Statement, [Token])
forP = \case
    TokWord nameW : TokWord inW : rest
        | Just name <- literalWord nameW
        , literalWord inW == Just "in" -> do
            (items, afterItems) <- wordsUntilSep rest
            body <- expectKeyword "do" (dropWhile (== TokSep) afterItems)
            (stmts, afterBody) <- statementsP True body
            afterDone <- expectKeyword "done" afterBody
            Right (StFor (VarName name) items stmts, afterDone)
    [] -> Left (ParseIncomplete "expected 'for NAME in ...'")
    _ -> Left (ParseError "expected 'for NAME in WORDS; do ...; done'")

wordsUntilSep :: [Token] -> Either ShenixError ([ShellWord], [Token])
wordsUntilSep = \case
    TokWord w : rest -> first (w :) <$> wordsUntilSep rest
    TokSep : rest -> Right ([], rest)
    [] -> Left (ParseIncomplete "expected 'do'")
    tok : _ -> Left (ParseError ("unexpected " <> renderToken tok <> " in for list"))

expectKeyword :: Text -> [Token] -> Either ShenixError [Token]
expectKeyword kw = \case
    TokWord w : rest | literalWord w == Just kw -> Right rest
    [] -> Left (ParseIncomplete ("expected '" <> kw <> "'"))
    tok : _ -> Left (ParseError ("expected '" <> kw <> "', got " <> renderToken tok))

simpleStatement :: [Token] -> Either ShenixError Statement
simpleStatement = \case
    [TokWord cd] | literalWord cd == Just "cd" -> Right (StCd Nothing)
    [TokWord cd, TokWord dir] | literalWord cd == Just "cd" -> Right (StCd (Just dir))
    [TokWord ex] | literalWord ex == Just "exit" -> Right (StExit Nothing)
    [TokWord ex, TokWord code] | literalWord ex == Just "exit" -> Right (StExit (Just code))
    toks -> StPipeline <$> pipelineFromTokens toks

-- | One @|@-separated part of a pipeline, with its own redirections.
data Segment = Segment
    { segmentCommand :: RawCommand
    , segmentStdin :: Maybe ShellWord
    , segmentStdout :: Maybe ShellWord
    }

pipelineFromTokens :: [Token] -> Either ShenixError RawPipeline
pipelineFromTokens toks = traverse segmentFrom (splitPipes toks) >>= assemble

splitPipes :: [Token] -> NonEmpty [Token]
splitPipes = foldr step ([] :| [])
  where
    step TokPipe acc = [] NE.<| acc
    step tok (cur :| rest) = (tok : cur) :| rest

assemble :: NonEmpty Segment -> Either ShenixError RawPipeline
assemble segs
    | any hasStdin (NE.tail segs) = Left (ParseError "'<' is only allowed on the first command")
    | any hasStdout (NE.init segs) = Left (ParseError "'>' is only allowed on the last command")
    | otherwise = Right (RawPipeline steps (segmentStdin (NE.head segs)) (segmentStdout (NE.last segs)))
  where
    steps = segmentCommand <$> segs
    hasStdin = (/= Nothing) . segmentStdin
    hasStdout = (/= Nothing) . segmentStdout

-- | Accumulator while reading the tokens of one segment.
data SegmentAcc = SegmentAcc
    { accArgs :: [RawArg]
    , accStdin :: Maybe ShellWord
    , accStdout :: Maybe ShellWord
    }

segmentFrom :: [Token] -> Either ShenixError Segment
segmentFrom toks = collect toks (SegmentAcc [] Nothing Nothing) >>= finish

collect :: [Token] -> SegmentAcc -> Either ShenixError SegmentAcc
collect toks acc = case toks of
    [] -> Right acc
    TokIn : TokWord f : rest -> setOnce "<" (accStdin acc) >> collect rest acc{accStdin = Just f}
    TokOut : TokWord f : rest -> setOnce ">" (accStdout acc) >> collect rest acc{accStdout = Just f}
    TokWord w : rest -> collect rest acc{accArgs = accArgs acc ++ [RawPlain w]}
    TokMarked m w : rest -> collect rest acc{accArgs = accArgs acc ++ [RawMarked m w]}
    tok : _ -> Left (ParseError ("unexpected " <> renderToken tok))

setOnce :: Text -> Maybe ShellWord -> Either ShenixError ()
setOnce op = maybe (Right ()) (const (Left (ParseError ("duplicate '" <> op <> "'"))))

finish :: SegmentAcc -> Either ShenixError Segment
finish acc = case accArgs acc of
    [] -> Left (ParseError "empty command")
    RawPlain name : args -> Right (Segment (RawCommand name args) (accStdin acc) (accStdout acc))
    RawMarked _ _ : _ -> Left (ParseError "a command name cannot be a marked file")

renderToken :: Token -> Text
renderToken = \case
    TokWord _ -> "word"
    TokMarked m _ -> "'" <> markerText m <> "'"
    TokPipe -> "'|'"
    TokIn -> "'<'"
    TokOut -> "'>'"
    TokSep -> "';'"
