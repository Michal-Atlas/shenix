module Shenix.StorePathSpec (spec) where

import Shenix.Error (ShenixError (..))
import Shenix.StorePath
import Test.Hspec

spec :: Spec
spec = do
    describe "storeRootOf" $ do
        it "finds the top-level store path of a file inside it" $
            storeRootOf "/nix/store/abc-jq-1.7/bin/jq" `shouldBe` Right (StorePath "/nix/store/abc-jq-1.7")
        it "accepts a top-level store path" $
            storeRootOf "/nix/store/abc-x" `shouldBe` Right (StorePath "/nix/store/abc-x")
        it "rejects paths outside the store" $
            storeRootOf "/usr/bin/jq" `shouldBe` Left (NotInStore "/usr/bin/jq")
        it "rejects the store directory itself" $
            storeRootOf "/nix/store/" `shouldBe` Left (NotInStore "/nix/store/")
    describe "storeBaseName" $
        it "strips the store directory" $
            storeBaseName (StorePath "/nix/store/abc-x") `shouldBe` "abc-x"
    describe "safeName" $ do
        it "replaces characters Nix rejects" $
            safeName "my file/é" `shouldBe` "my_file__"
        it "never returns an empty name" $
            safeName "" `shouldBe` "unnamed"
