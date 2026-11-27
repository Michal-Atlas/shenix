-- | Turning script text into 'Statement's.
module Shenix.Parser (
    Token (..),
    tokenize,
    parseScript,
) where

import Control.Monad (void)
import Data.Bifunctor (first)
import Data.Char (isAlpha, isAlphaNum, isDigit, isSpace)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NE
import Data.Maybe (fromMaybe, isJust)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Void (Void)
import Shenix.Error (ShenixError (..), locate)
import Shenix.Syntax
import Text.Megaparsec hiding (Token)
import Text.Megaparsec.Char (char, letterChar, string)
import Text.Megaparsec.Char.Lexer qualified as L

data Token
    = TokWord ShellWord
    | TokMarked Marker ShellWord
    | TokPipe
    | TokIn
    | TokOut
    | -- | @>>@
      TokAppend
    | -- | @;@ or a newline
      TokSep
    | -- | Shell syntax shenix does not support, e.g. @&&@ or @2>@.
      TokUnsupported Text
    deriving stock (Eq, Show)

-- | A token and the offset in the source where it starts.
data Tok = Tok
    { tokOffset :: Int
    , tokValue :: Token
    }

type Lexer = Parsec Void Text

tokenize :: Text -> Either ShenixError [Token]
tokenize src = map tokValue <$> tokenizeLocated src

tokenizeLocated :: Text -> Either ShenixError [Tok]
tokenizeLocated src = first (lexError src) (parse tokensP "<input>" src)

lexError :: Text -> ParseErrorBundle Text Void -> ShenixError
lexError src bundle = SyntaxError (locate src (errorOffset err)) (oneLine (parseErrorTextPretty err))
  where
    err = NE.head (bundleErrors bundle)
    oneLine = T.intercalate "; " . filter (not . T.null) . map T.strip . T.lines . T.pack

tokensP :: Lexer [Tok]
tokensP = blankP *> many ((Tok <$> getOffset <*> tokenP) <* blankP) <* eof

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
        , TokMarked MarkInOut <$> (try (string "<*>") *> markedWordP)
        , TokMarked MarkIn <$> (try (string "<*") *> markedWordP)
        , TokMarked MarkOut <$> (try (string ">*") *> markedWordP)
        , TokAppend <$ try (string ">>")
        , TokPipe <$ char '|'
        , TokIn <$ char '<'
        , TokOut <$ char '>'
        , unsupportedP
        , TokWord <$> wordP
        ]

markedWordP :: Lexer ShellWord
markedWordP = wordP <?> "a file name directly after the marker (no space)"

-- | Operators we recognise only to reject them with a clear message.
unsupportedP :: Lexer Token
unsupportedP =
    TokUnsupported
        <$> choice
            [ try (string "&&")
            , try (string "||")
            , string "&"
            , string "("
            , string ")"
            , string "`"
            , try (takeWhile1P Nothing isDigit <* lookAhead (char '>' <|> char '<')) >>= \fd -> pure (fd <> ">")
            ]

wordP :: Lexer ShellWord
wordP = ShellWord . mergeLiterals . concat <$> some segmentP

segmentP :: Lexer [WordPart]
segmentP = choice [pure . Literal <$> singleQuotedP, doubleQuotedP, bareP]

singleQuotedP :: Lexer Text
singleQuotedP = char '\'' *> takeWhileP Nothing (/= '\'') <* (char '\'' <?> "a closing ' to end the quoted text")

doubleQuotedP :: Lexer [WordPart]
doubleQuotedP = char '"' *> many (variableP <|> Literal . T.singleton <$> escapedP) <* closing
  where
    -- As in bash: a backslash only escapes these characters inside "...".
    escapedP = try (char '\\' *> oneOf ("\"\\$`" :: String)) <|> anySingleBut '"'
    closing = char '"' <?> "a closing \" to end the quoted text"

bareP :: Lexer [WordPart]
bareP =
    some
        ( choice
            [ variableP
            , braceP
            , Literal <$> takeWhile1P (Just "word character") isBareChar
            , Literal "{" <$ char '{'
            ]
        )

isBareChar :: Char -> Bool
isBareChar c = not (isSpace c) && c `notElem` ("|<>'\";$&()`{" :: String)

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

-- * Brace expansion

{- | @{a,b}@ or a sequence @{1..5}@. Anything else (e.g. @{a}@) is not a
brace expression and is read literally, as in bash.
-}
braceP :: Lexer WordPart
braceP = try (char '{' *> (sequenceP <|> alternativesP) <* char '}')

alternativesP :: Lexer WordPart
alternativesP = do
    firstAlt <- alternativeP
    rest <- some (char ',' *> alternativeP)
    pure (Braces (firstAlt : rest))

alternativeP :: Lexer [WordPart]
alternativeP =
    mergeLiterals . concat
        <$> many
            ( choice
                [ pure . Literal <$> singleQuotedP
                , doubleQuotedP
                , pure <$> variableP
                , pure <$> braceP
                , pure . Literal <$> takeWhile1P Nothing (\c -> isBareChar c && c `notElem` (",}" :: String))
                , [Literal "{"] <$ char '{'
                ]
            )

-- | One end of a sequence: a number (with its spelling, for padding) or a letter.
data SeqEnd = SeqInt Text Integer | SeqChar Char

sequenceP :: Lexer WordPart
sequenceP = try $ do
    from <- seqEndP
    _ <- string ".."
    to <- seqEndP
    step <- optional (string ".." *> L.signed (pure ()) L.decimal)
    _ <- lookAhead (char '}')
    maybe empty (pure . Braces . map (pure . Literal)) (sequenceItems from to step)

seqEndP :: Lexer SeqEnd
seqEndP = SeqChar <$> letterChar <|> uncurry SeqInt <$> match (L.signed (pure ()) L.decimal)

sequenceItems :: SeqEnd -> SeqEnd -> Maybe Integer -> Maybe [Text]
sequenceItems from to step = case (from, to) of
    (SeqInt ta a, SeqInt tb b) -> Just (map (padTo (width ta tb)) (range a b))
    (SeqChar a, SeqChar b) -> Just (map (T.singleton . toEnum . fromInteger) (range (charCode a) (charCode b)))
    _ -> Nothing
  where
    stride = max 1 (abs (fromMaybe 1 step))
    range a b = if a <= b then [a, a + stride .. b] else [a, a - stride .. b]
    charCode = toInteger . fromEnum

-- | Zero-pad like bash when either end was written with a leading zero.
width :: Text -> Text -> Int
width a b = if padded a || padded b then max (T.length a) (T.length b) else 0
  where
    padded t = let digits = T.dropWhile (== '-') t in T.length digits > 1 && "0" `T.isPrefixOf` digits

padTo :: Int -> Integer -> Text
padTo w n = sign <> T.justifyRight (w - T.length sign) '0' (T.pack (show (abs n)))
  where
    sign = if n < 0 then "-" else ""

mergeLiterals :: [WordPart] -> [WordPart]
mergeLiterals = \case
    Literal a : Literal b : rest -> mergeLiterals (Literal (a <> b) : rest)
    part : rest -> part : mergeLiterals rest
    [] -> []

-- * Statements

-- | Why statement parsing failed, before the source is used to locate it.
data Failure
    = -- | At this offset, with this message.
      FailAt Int Text
    | -- | Input ended inside the construct starting at this offset.
      FailIncomplete Int Text

type Parse a = Either Failure a

parseScript :: Text -> Either ShenixError [Statement]
parseScript src = do
    toks <- tokenizeLocated src
    first (fromFailure src) $
        statementsP Nothing toks >>= \case
            (stmts, []) -> Right stmts
            (_, Tok o t : _) -> Left (FailAt o ("unexpected " <> describeToken t))

fromFailure :: Text -> Failure -> ShenixError
fromFailure src = \case
    FailAt o msg -> SyntaxError (locate src o) msg
    FailIncomplete o msg -> ParseIncomplete (msg <> " to close the 'for' on line " <> T.pack (show (lineOf o)))
  where
    lineOf o = 1 + T.count "\n" (T.take o src)

{- | Statements separated by 'TokSep'. Inside a @for@ body (given the offset
of its @for@), stops before @done@.
-}
statementsP :: Maybe Int -> [Tok] -> Parse ([Statement], [Tok])
statementsP enclosing toks = case dropWhile isSep toks of
    [] -> maybe (Right ([], [])) (\o -> Left (FailIncomplete o "expected 'done'")) enclosing
    rest@(Tok _ (TokWord w) : _) | isJust enclosing && literalWord w == Just "done" -> Right ([], rest)
    rest -> do
        (stmt, rest') <- statementP rest
        first (stmt :) <$> statementsP enclosing rest'

isSep :: Tok -> Bool
isSep = (== TokSep) . tokValue

statementP :: [Tok] -> Parse (Statement, [Tok])
statementP = \case
    Tok o (TokWord w) : rest | literalWord w == Just "for" -> forP o rest
    toks -> do
        let (simple, rest) = break isSep toks
        stmt <- simpleStatement simple
        Right (stmt, rest)

-- | After @for@ (at the given offset): @NAME in WORDS; do BODY; done@.
forP :: Int -> [Tok] -> Parse (Statement, [Tok])
forP o = \case
    Tok _ (TokWord w) : rest
        | Just name <- literalWord w
        , isIdentifier name -> do
            afterIn <- keyword o "in" ("after 'for " <> name <> "'") rest
            (items, afterItems) <- forItemsP o afterIn
            body <- keyword o "do" "after the list of a 'for'" (dropWhile isSep afterItems)
            (stmts, afterBody) <- statementsP (Just o) body
            afterDone <- keyword o "done" "to close the 'for'" afterBody
            endOfStatement "'done'" afterDone
            Right (StFor (VarName name) items stmts, afterDone)
    Tok at _ : _ -> Left (FailAt at "expected a loop variable name, e.g. 'for i in 1 2 3; do ...; done'")
    [] -> Left (FailIncomplete o "expected a loop variable")

isIdentifier :: Text -> Bool
isIdentifier name = case T.uncons name of
    Just (c, rest) -> (isAlpha c || c == '_') && T.all (\x -> isAlphaNum x || x == '_') rest
    Nothing -> False

forItemsP :: Int -> [Tok] -> Parse ([ShellWord], [Tok])
forItemsP o = \case
    Tok _ (TokWord w) : rest -> first (w :) <$> forItemsP o rest
    Tok _ TokSep : rest -> Right ([], rest)
    Tok at t : _ -> Left (FailAt at ("unexpected " <> describeToken t <> " in the list of a 'for'; end the list with ';' or a new line"))
    [] -> Left (FailIncomplete o "expected 'do'")

keyword :: Int -> Text -> Text -> [Tok] -> Parse [Tok]
keyword o kw context = \case
    Tok _ (TokWord w) : rest | literalWord w == Just kw -> Right rest
    Tok at t : _ -> Left (FailAt at ("expected '" <> kw <> "' " <> context <> ", found " <> describeToken t))
    [] -> Left (FailIncomplete o ("expected '" <> kw <> "'"))

endOfStatement :: Text -> [Tok] -> Parse ()
endOfStatement what = \case
    Tok at t : _ | t /= TokSep -> Left (FailAt at ("expected ';' or a new line after " <> what <> ", found " <> describeToken t))
    _ -> Right ()

simpleStatement :: [Tok] -> Parse Statement
simpleStatement toks = case map tokValue toks of
    [TokWord w] | literalWord w == Just "cd" -> Right (StCd Nothing)
    [TokWord w, TokWord dir] | literalWord w == Just "cd" -> Right (StCd (Just dir))
    [TokWord w] | literalWord w == Just "exit" -> Right (StExit Nothing)
    [TokWord w, TokWord code] | literalWord w == Just "exit" -> Right (StExit (Just code))
    TokWord w : _ : _ | Just b <- literalWord w, b `elem` ["cd", "exit"] -> builtinMisuse b toks
    _ -> StPipeline <$> pipelineP toks

-- | Points at the first argument @cd@ or @exit@ cannot take.
builtinMisuse :: Text -> [Tok] -> Parse Statement
builtinMisuse b toks = Left (FailAt (extra toks) msg)
  where
    msg = "'" <> b <> "' takes at most one plain argument" <> if b == "cd" then " (a directory)" else " (an exit code)"
    extra = \case
        _ : Tok _ (TokWord _) : t : _ -> tokOffset t
        _ : t : _ -> tokOffset t
        _ -> 0

-- | One @|@-separated part of a pipeline, with its own redirections.
data Segment = Segment
    { segmentCommand :: RawCommand
    , segmentStdin :: Maybe (Int, ShellWord)
    , segmentStdout :: Maybe (Int, RedirectMode, ShellWord)
    }

pipelineP :: [Tok] -> Parse RawPipeline
pipelineP toks = segmentsP toks >>= assemble

-- | Split at @|@, reporting a missing command next to the pipe.
segmentsP :: [Tok] -> Parse (NonEmpty Segment)
segmentsP toks = case break ((== TokPipe) . tokValue) toks of
    (seg, []) -> pure <$> pipeSegmentP seg
    ([], Tok o _ : _) -> Left (FailAt o "missing command before '|'")
    (_, [Tok o _]) -> Left (FailAt o "missing command after '|'")
    (seg, _ : rest) -> NE.cons <$> pipeSegmentP seg <*> segmentsP rest

assemble :: NonEmpty Segment -> Parse RawPipeline
assemble segs = case (laterStdin, earlierStdout) of
    (o : _, _) -> Left (FailAt o "'<' can only feed the first command of a pipeline; use '<*file' to give a later command a file")
    (_, o : _) -> Left (FailAt o "'>' can only follow the last command of a pipeline; use '>*file' to mark a file a command writes")
    _ -> Right (RawPipeline (segmentCommand <$> segs) (snd <$> segmentStdin (NE.head segs)) (dropOffset <$> segmentStdout (NE.last segs)))
  where
    laterStdin = [o | Segment _ (Just (o, _)) _ <- NE.tail segs]
    earlierStdout = [o | Segment _ _ (Just (o, _, _)) <- NE.init segs]
    dropOffset (_, mode, w) = (mode, w)

-- | Accumulator while reading the tokens of one segment.
data SegmentAcc = SegmentAcc
    { accArgs :: [(Int, RawArg)]
    , accStdin :: Maybe (Int, ShellWord)
    , accStdout :: Maybe (Int, RedirectMode, ShellWord)
    }

pipeSegmentP :: [Tok] -> Parse Segment
pipeSegmentP toks = collect toks (SegmentAcc [] Nothing Nothing) >>= finishSegment

collect :: [Tok] -> SegmentAcc -> Parse SegmentAcc
collect toks acc = case toks of
    [] -> Right acc
    Tok o TokIn : rest -> do
        (w, rest') <- redirectTarget o "<" rest
        whenSet (accStdin acc) o "only one '<' per command"
        collect rest' acc{accStdin = Just (o, w)}
    Tok o op : rest | Just mode <- outputMode op -> do
        (w, rest') <- redirectTarget o (if mode == Append then ">>" else ">") rest
        whenSet (accStdout acc) o "only one '>' or '>>' per command"
        collect rest' acc{accStdout = Just (o, mode, w)}
    Tok o (TokWord w) : rest -> collect rest acc{accArgs = accArgs acc ++ [(o, RawPlain w)]}
    Tok o (TokMarked m w) : rest -> collect rest acc{accArgs = accArgs acc ++ [(o, RawMarked m w)]}
    Tok o (TokUnsupported what) : _ -> Left (FailAt o (unsupported what))
    Tok o t : _ -> Left (FailAt o ("unexpected " <> describeToken t))

unsupported :: Text -> Text
unsupported = \case
    op | op `elem` ["&&", "||"] -> "'" <> op <> "' is not supported; put the commands on separate lines"
    "&" -> "'&' (background jobs) is not supported; independent lines already build in parallel"
    op | op `elem` ["(", ")"] -> "subshells and '(' ')' are not supported"
    "`" -> "command substitution with '`' is not supported"
    fd -> "file descriptor redirections like '" <> fd <> "' are not supported; only stdout can be redirected"

outputMode :: Token -> Maybe RedirectMode
outputMode = \case
    TokOut -> Just Truncate
    TokAppend -> Just Append
    _ -> Nothing

redirectTarget :: Int -> Text -> [Tok] -> Parse (ShellWord, [Tok])
redirectTarget o op = \case
    Tok _ (TokWord w) : rest -> Right (w, rest)
    Tok at t : _ -> Left (FailAt at ("'" <> op <> "' must be followed by a file name, found " <> describeToken t <> hint t))
    [] -> Left (FailAt o ("'" <> op <> "' must be followed by a file name"))
  where
    hint t = if op == ">" && isJust (outputMode t) then " (write '>>' without a space to append)" else ""

whenSet :: Maybe a -> Int -> Text -> Parse ()
whenSet existing o msg = maybe (Right ()) (const (Left (FailAt o msg))) existing

finishSegment :: SegmentAcc -> Parse Segment
finishSegment acc = case accArgs acc of
    (_, RawPlain name) : args -> Right (Segment (RawCommand name (map snd args)) (accStdin acc) (accStdout acc))
    (o, RawMarked _ _) : _ -> Left (FailAt o "a command name cannot be a marked file")
    [] -> Left (FailAt (redirectOffset acc) "missing command: a redirection needs a command to apply to")

redirectOffset :: SegmentAcc -> Int
redirectOffset acc = fromMaybe 0 (fmap fst (accStdin acc) <|> fmap (\(o, _, _) -> o) (accStdout acc))

describeToken :: Token -> Text
describeToken = \case
    TokWord w -> "'" <> renderShellWord w <> "'"
    TokMarked m w -> "'" <> markerText m <> renderShellWord w <> "'"
    TokPipe -> "'|'"
    TokIn -> "'<'"
    TokOut -> "'>'"
    TokAppend -> "'>>'"
    TokSep -> "';' or a new line"
    TokUnsupported what -> "'" <> what <> "'"
