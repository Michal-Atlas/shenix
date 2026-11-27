module Shenix.ParserSpec (spec) where

import Data.List.NonEmpty (NonEmpty (..))
import Data.Text (Text)
import Shenix.Parser
import Shenix.Syntax
import Test.Hspec

pipeline :: [Command] -> Maybe FilePath -> Maybe FilePath -> Line
pipeline (c : cs) i o = LinePipeline (Pipeline (c :| cs) i o)
pipeline [] _ _ = LineEmpty

cmd :: Text -> [Text] -> Command
cmd = Command

isParseError :: Either a b -> Bool
isParseError = either (const True) (const False)

spec :: Spec
spec = do
    describe "tokenize" $ do
        it "splits words and operators without spaces" $
            tokenize "a|b<c>d" `shouldBe` Right [TokWord "a", TokPipe, TokWord "b", TokIn, TokWord "c", TokOut, TokWord "d"]
        it "keeps quoted text verbatim" $
            tokenize "'a | b' \"c \\\" d\"" `shouldBe` Right [TokWord "a | b", TokWord "c \" d"]
        it "keeps backslashes that escape nothing in double quotes, as bash does" $
            tokenize "\"a\\nb\\\\c\"" `shouldBe` Right [TokWord "a\\nb\\c"]
        it "joins adjacent segments into one word" $
            tokenize "foo'bar'\"baz\"" `shouldBe` Right [TokWord "foobarbaz"]
        it "rejects an unterminated quote" $
            tokenize "'oops" `shouldSatisfy` isParseError

    describe "parseLine" $ do
        it "parses an empty line" $
            parseLine "   " `shouldBe` Right LineEmpty
        it "parses a pipeline with redirections" $
            parseLine "sort < in.txt | uniq -c > out.txt"
                `shouldBe` Right (pipeline [cmd "sort" [], cmd "uniq" ["-c"]] (Just "in.txt") (Just "out.txt"))
        it "allows redirections before arguments" $
            parseLine "> out echo hi" `shouldBe` Right (pipeline [cmd "echo" ["hi"]] Nothing (Just "out"))
        it "parses builtins" $ do
            parseLine "cd /tmp" `shouldBe` Right (LineBuiltin (BuiltinCd (Just "/tmp")))
            parseLine "cd" `shouldBe` Right (LineBuiltin (BuiltinCd Nothing))
            parseLine "exit 3" `shouldBe` Right (LineBuiltin (BuiltinExit 3))
        it "rejects '<' after the first command" $
            parseLine "a | b < f" `shouldSatisfy` isParseError
        it "rejects '>' before the last command" $
            parseLine "a > f | b" `shouldSatisfy` isParseError
        it "rejects empty pipeline parts" $ do
            parseLine "a | | b" `shouldSatisfy` isParseError
            parseLine "| a" `shouldSatisfy` isParseError
        it "rejects a redirection without a file" $
            parseLine "a >" `shouldSatisfy` isParseError
        it "rejects duplicate redirections" $
            parseLine "a > x > y" `shouldSatisfy` isParseError
