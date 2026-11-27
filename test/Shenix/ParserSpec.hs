module Shenix.ParserSpec (spec) where

import Data.List.NonEmpty (NonEmpty (..))
import Data.Text (Text)
import Shenix.Error (Location (..), ShenixError (..))
import Shenix.Parser
import Shenix.Syntax
import Test.Hspec

lit :: Text -> ShellWord
lit = plainWord

var :: Text -> ShellWord
var = ShellWord . pure . Variable . VarName

cmd :: Text -> [RawArg] -> RawCommand
cmd name = RawCommand (lit name)

simple :: [RawCommand] -> Maybe ShellWord -> Maybe ShellWord -> Statement
simple (c : cs) i o = StPipeline (RawPipeline (c :| cs) i ((Truncate,) <$> o))
simple [] _ _ = StExit Nothing

isParseError :: Either ShenixError b -> Bool
isParseError = either (const True) (const False)

-- | The line, column and message of a located syntax error.
syntaxError :: Either ShenixError b -> Maybe (Int, Int, Text)
syntaxError = \case
    Left (SyntaxError loc msg) -> Just (locLine loc, locColumn loc, msg)
    _ -> Nothing

isIncomplete :: Either ShenixError b -> Bool
isIncomplete = \case
    Left (ParseIncomplete _) -> True
    _ -> False

spec :: Spec
spec = do
    describe "tokenize" $ do
        it "splits words and operators without spaces" $
            tokenize "a|b<c>d" `shouldBe` Right [TokWord (lit "a"), TokPipe, TokWord (lit "b"), TokIn, TokWord (lit "c"), TokOut, TokWord (lit "d")]
        it "reads each file marker as a prefix" $
            tokenize "<*a >*b <*>c" `shouldBe` Right [TokMarked MarkIn (lit "a"), TokMarked MarkOut (lit "b"), TokMarked MarkInOut (lit "c")]
        it "allows quoted marked paths" $
            tokenize "<*'my file'" `shouldBe` Right [TokMarked MarkIn (lit "my file")]
        it "expands variables in bare words and double quotes only" $
            tokenize "$x \"${x}y\" '$x'"
                `shouldBe` Right
                    [ TokWord (var "x")
                    , TokWord (ShellWord [Variable (VarName "x"), Literal "y"])
                    , TokWord (lit "$x")
                    ]
        it "treats a lone $ literally" $
            tokenize "a$ $" `shouldBe` Right [TokWord (lit "a$"), TokWord (lit "$")]
        it "keeps backslashes that escape nothing in double quotes, as bash does" $
            tokenize "\"a\\nb\\\\c\"" `shouldBe` Right [TokWord (lit "a\\nb\\c")]
        it "reads '>>' as one append operator" $
            tokenize "a >> b" `shouldBe` Right [TokWord (lit "a"), TokAppend, TokWord (lit "b")]
        it "reads brace expressions" $
            tokenize "x{a,b}" `shouldBe` Right [TokWord (ShellWord [Literal "x", Braces [[Literal "a"], [Literal "b"]]])]
        it "reads standalone braces as group tokens and others as words" $ do
            tokenize "{ a }" `shouldBe` Right [TokGroupOpen, TokWord (lit "a"), TokGroupClose]
            tokenize "{} x} '{'" `shouldBe` Right [TokWord (lit "{}"), TokWord (lit "x}"), TokWord (lit "{")]
            tokenize "{a,b}" `shouldBe` Right [TokWord (ShellWord [Braces [[Literal "a"], [Literal "b"]]])]
        it "recognises unsupported operators" $
            tokenize "a && b 2>e" `shouldBe` Right [TokWord (lit "a"), TokUnsupported "&&", TokWord (lit "b"), TokUnsupported "2>", TokOut, TokWord (lit "e")]
        it "turns ';' and newlines into separators and drops comments" $
            tokenize "a; b # note\nc" `shouldBe` Right [TokWord (lit "a"), TokSep, TokWord (lit "b"), TokSep, TokWord (lit "c")]
        it "rejects an unterminated quote" $
            tokenize "'oops" `shouldSatisfy` isParseError

    describe "parseScript" $ do
        it "parses an empty script" $
            parseScript "  \n ; # nothing\n" `shouldBe` Right []
        it "parses a pipeline with redirections and markers" $
            parseScript "sort < in | uniq -c <*>db > out"
                `shouldBe` Right [simple [cmd "sort" [], cmd "uniq" [RawPlain (lit "-c"), RawMarked MarkInOut (lit "db")]] (Just (lit "in")) (Just (lit "out"))]
        it "parses several lines" $
            parseScript "a\nb; c" `shouldBe` Right [simple [cmd "a" []] Nothing Nothing, simple [cmd "b" []] Nothing Nothing, simple [cmd "c" []] Nothing Nothing]
        it "parses builtins" $
            parseScript "cd /tmp; exit 3"
                `shouldBe` Right [StCd (Just (lit "/tmp")), StExit (Just (lit "3"))]
        it "parses a for loop" $
            parseScript "for i in 1 2; do echo $i; done"
                `shouldBe` Right [StFor (VarName "i") [lit "1", lit "2"] [simple [cmd "echo" [RawPlain (var "i")]] Nothing Nothing]]
        it "parses nested loops across lines" $
            parseScript "for a in x\ndo\n  for b in y; do echo $a$b; done\ndone"
                `shouldBe` Right
                    [ StFor
                        (VarName "a")
                        [lit "x"]
                        [StFor (VarName "b") [lit "y"] [simple [cmd "echo" [RawPlain (ShellWord [Variable (VarName "a"), Variable (VarName "b")])]] Nothing Nothing]]
                    ]
        it "reports an unfinished loop as incomplete" $ do
            parseScript "for i in 1 2; do" `shouldSatisfy` isIncomplete
            parseScript "for i in 1 2; do echo $i" `shouldSatisfy` isIncomplete
            parseScript "for i in 1 2" `shouldSatisfy` isIncomplete
        it "parses '>>' redirections" $
            parseScript "echo \"run\" >> log.txt"
                `shouldBe` Right [StPipeline (RawPipeline (cmd "echo" [RawPlain (lit "run")] :| []) Nothing (Just (Append, lit "log.txt")))]
        it "locates errors by line and column" $
            syntaxError (parseScript "echo ok\necho hi > > out")
                `shouldBe` Just (2, 11, "'>' must be followed by a file name, found '>' (write '>>' without a space to append)")
        it "explains misplaced redirections" $
            syntaxError (parseScript "sort | uniq < f")
                `shouldBe` Just (1, 13, "'<' can only feed the first command of a pipeline; use '<*file' to give a later command a file")
        it "points at a missing command next to its pipe" $ do
            syntaxError (parseScript "a | | b") `shouldBe` Just (1, 5, "missing command before '|'")
            syntaxError (parseScript "a |") `shouldBe` Just (1, 3, "missing command after '|'")
        it "rejects unsupported syntax with a hint" $
            fmap (\(l, c, _) -> (l, c)) (syntaxError (parseScript "echo a && echo b")) `shouldBe` Just (1, 8)
        it "explains a malformed for loop" $
            syntaxError (parseScript "for i a b; do echo; done") `shouldBe` Just (1, 7, "expected 'in' after 'for i', found 'a'")
        it "parses a redirected group with or without the trailing ';'" $ do
            let body = [simple [cmd "a" []] Nothing Nothing, simple [cmd "b" []] Nothing Nothing]
            parseScript "{ a; b } > f" `shouldBe` Right [StGroup body (GroupRedirected Truncate (lit "f"))]
            parseScript "{ a; b; } >> f" `shouldBe` Right [StGroup body (GroupRedirected Append (lit "f"))]
            parseScript "{\n a\n b\n}" `shouldBe` Right [StGroup body GroupPrinted]
        it "parses a piped group" $
            parseScript "{ a } | sort > out"
                `shouldBe` Right [StGroup [simple [cmd "a" []] Nothing Nothing] (GroupPiped (RawPipeline (cmd "sort" [] :| []) Nothing (Just (Truncate, lit "out"))))]
        it "nests groups and loops" $
            parseScript "{ { a }; for i in 1; do b; done } > f"
                `shouldBe` Right
                    [ StGroup
                        [StGroup [simple [cmd "a" []] Nothing Nothing] GroupPrinted, StFor (VarName "i") [lit "1"] [simple [cmd "b" []] Nothing Nothing]]
                        (GroupRedirected Truncate (lit "f"))
                    ]
        it "keeps braces outside statement positions as words" $
            parseScript "echo } {" `shouldBe` Right [simple [cmd "echo" [RawPlain (lit "}"), RawPlain (lit "{")]] Nothing Nothing]
        it "reports an unclosed group as incomplete" $
            parseScript "{ echo a" `shouldSatisfy` isIncomplete
        it "explains what may follow a group" $ do
            syntaxError (parseScript "{ a } x") `shouldBe` Just (1, 7, "after '}' expected ';', a new line, '>', '>>' or '|', found 'x'")
            syntaxError (parseScript "{ a } | cat < f") `shouldBe` Just (1, 13, "the group already feeds this pipeline's stdin; '<' cannot be used here")
            syntaxError (parseScript "a; }") `shouldBe` Just (1, 4, "'}' without a matching '{'")
        it "rejects a marked command name" $
            parseScript "<*a b" `shouldSatisfy` isParseError
        it "rejects '<' after the first command" $
            parseScript "a | b < f" `shouldSatisfy` isParseError
        it "rejects '>' before the last command" $
            parseScript "a > f | b" `shouldSatisfy` isParseError
        it "rejects empty pipeline parts" $
            parseScript "a | | b" `shouldSatisfy` isParseError
        it "rejects duplicate redirections" $
            parseScript "a > x > y" `shouldSatisfy` isParseError
        it "treats 'done' outside a loop as a command" $
            parseScript "done" `shouldBe` Right [simple [cmd "done" []] Nothing Nothing]
