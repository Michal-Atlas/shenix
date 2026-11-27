module Shenix.OutputsSpec (spec) where

import Shenix.Outputs
import Shenix.Syntax (Command (..))
import Test.Hspec

spec :: Spec
spec = do
    describe "isPathLike" $ do
        it "accepts relative paths with a slash" $ do
            isPathLike "./foo" `shouldBe` True
            isPathLike "dir/bar.txt" `shouldBe` True
        it "rejects bare words, options, absolute and escaping paths" $ do
            isPathLike "foo" `shouldBe` False
            isPathLike "-o/x" `shouldBe` False
            isPathLike "/etc/passwd" `shouldBe` False
            isPathLike "../up" `shouldBe` False
            isPathLike "./" `shouldBe` False
    describe "absolutePathArgs" $
        it "keeps absolute arguments verbatim" $
            absolutePathArgs (Command "grep" ["nix", "/etc/passwd", "./x", "/etc/passwd"]) `shouldBe` ["/etc/passwd"]
    describe "pathArgs" $
        it "normalises and deduplicates" $
            pathArgs (Command "cp" ["./a", "a", "a/", "out/b", "./out/b"]) `shouldBe` ["a", "out/b"]
