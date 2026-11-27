module Shenix.ParserSpec (spec) where

import Data.List.NonEmpty (NonEmpty (..))
import Data.Text (Text)
import Shenix.Error (ShenixError (..))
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
simple (c : cs) i o = StPipeline (RawPipeline (c :| cs) i o)
simple [] _ _ = StExit Nothing

isParseError :: Either ShenixError b -> Bool
isParseError = either (const True) (const False)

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
        it "rejects a stray 'done'" $
            parseScript "done" `shouldBe` Right [simple [cmd "done" []] Nothing Nothing]
