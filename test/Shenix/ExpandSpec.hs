module Shenix.ExpandSpec (spec) where

import Data.Text (Text)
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
            `shouldBe` Right [LinePipeline (Pipeline (pure (Command "cat" [ArgFile MarkIn "a"])) Nothing (Just "a.out"))]
    it "leaves single-quoted variables alone" $
        argvs <$> expand "for i in 1; do echo '$i'; done"
            `shouldBe` Right [[ArgText "echo", ArgText "$i"]]
    it "rejects unbound variables" $
        expand "echo $nope" `shouldBe` Left (UnboundVariable "nope")
    it "scopes loop variables to their body" $
        expand "for i in 1; do echo $i; done; echo $i" `shouldBe` Left (UnboundVariable "i")
    it "expands exit codes" $
        expand "exit 4" `shouldBe` Right [LineBuiltin (BuiltinExit 4)]
