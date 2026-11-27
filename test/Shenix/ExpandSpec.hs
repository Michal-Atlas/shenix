module Shenix.ExpandSpec (spec) where

import Data.Text (Text)
import Data.Text qualified as T
import Shenix.Error (ShenixError (..))
import Shenix.Expand (expandScript)
import Shenix.Parser (parseScript)
import Shenix.Syntax
import Test.Hspec

expand :: Text -> Either ShenixError [Line]
expand src = parseScript src >>= expandScript

-- | The argv of every pipeline line, for compact assertions.
argvs :: [Line] -> [[Argument]]
argvs ls = [concatMap (\(Command n as) -> ArgText n : as) cs | LinePipeline (Pipeline cs _ _) <- ls]

spec :: Spec
spec = describe "expandScript" $ do
    it "unrolls a loop, substituting the variable" $
        argvs <$> expand "for i in a b; do echo $i; done"
            `shouldBe` Right [[ArgText "echo", ArgText "a"], [ArgText "echo", ArgText "b"]]
    it "unrolls nested loops in order" $
        argvs <$> expand "for x in 1 2; do for y in a b; do echo $x$y; done; done"
            `shouldBe` Right [[ArgText "echo", ArgText t] | t <- ["1a", "1b", "2a", "2b"]]
    it "expands variables inside marked paths and redirections" $
        expand "for f in a; do cat <*$f > ${f}.out; done"
            `shouldBe` Right [LinePipeline (Pipeline (pure (Command "cat" [ArgFile MarkIn "a"])) Nothing (Just (Redirect Truncate "a.out")))]
    it "expands braces into several arguments" $
        argvs <$> expand "echo a{1,2}b {x..z} {3..1} {1..7..3} {08..10}"
            `shouldBe` Right [ArgText "echo" : map ArgText ["a1b", "a2b", "x", "y", "z", "3", "2", "1", "1", "4", "7", "08", "09", "10"]]
    it "expands nested braces in order" $
        argvs <$> expand "echo {a,b{1,2}}{x,y}"
            `shouldBe` Right [ArgText "echo" : map ArgText ["ax", "ay", "b1x", "b1y", "b2x", "b2y"]]
    it "keeps empty alternatives" $
        argvs <$> expand "echo f{,.bak}" `shouldBe` Right [map ArgText ["echo", "f", "f.bak"]]
    it "reads non-brace expressions literally, as bash does" $
        argvs <$> expand "echo {a} {} '{1,2}' \"{1..2}\" {1..}"
            `shouldBe` Right [map ArgText ["echo", "{a}", "{}", "{1,2}", "{1..2}", "{1..}"]]
    it "expands braces in loop lists and marked files" $
        argvs <$> expand "for i in {1..2}; do cat <*f$i{a,b}; done"
            `shouldBe` Right [[ArgText "cat", ArgFile MarkIn "f1a", ArgFile MarkIn "f1b"], [ArgText "cat", ArgFile MarkIn "f2a", ArgFile MarkIn "f2b"]]
    it "rejects a file name that expands to several words" $
        expand "echo x > {a,b}" `shouldBe` Left (AmbiguousExpansion "a file name {a,b}" 2)
    it "parses '>>' as append" $
        expand "echo run >> log.txt"
            `shouldBe` Right [LinePipeline (Pipeline (pure (Command "echo" [ArgText "run"])) Nothing (Just (Redirect Append "log.txt")))]
    it "expands group bodies and outputs" $
        expand "for i in a b; do { echo $i } >> $i.log; done"
            `shouldBe` Right
                [ LineGroup [LinePipeline (Pipeline (pure (Command "echo" [ArgText v])) Nothing Nothing)] (ToFile (Redirect Append (T.unpack v <> ".log")))
                | v <- ["a", "b"]
                ]
    it "leaves single-quoted variables alone" $
        argvs <$> expand "for i in 1; do echo '$i'; done"
            `shouldBe` Right [[ArgText "echo", ArgText "$i"]]
    it "rejects unbound variables" $
        expand "echo $nope" `shouldBe` Left (UnboundVariable "nope")
    it "scopes loop variables to their body" $
        expand "for i in 1; do echo $i; done; echo $i" `shouldBe` Left (UnboundVariable "i")
    it "expands exit codes" $
        expand "exit 4" `shouldBe` Right [LineBuiltin (BuiltinExit 4)]
