module Shenix.ProgressSpec (spec) where

import Shenix.Progress
import Shenix.StorePath (StorePath (..))
import Shenix.Syntax (Command (..))
import Test.Hspec

spec :: Spec
spec = describe "renderEvent" $ do
    it "shows cached steps" $
        renderEvent (EvStep 1 2 (Command "echo" ["hi"]) StepCached (StorePath "/nix/store/o-echo"))
            `shouldBe` "[1/2] echo hi  cached  /nix/store/o-echo"
    it "shows steps being built" $
        renderEvent (EvStep 2 2 (Command "wc" []) StepBuilding (StorePath "/nix/store/o-wc"))
            `shouldBe` "[2/2] wc  building  /nix/store/o-wc"
    it "quotes arguments that contain spaces" $
        renderEvent (EvStep 1 1 (Command "tr" [" ", "\n"]) StepCached (StorePath "/nix/store/o"))
            `shouldBe` "[1/1] tr ' ' '\n'  cached  /nix/store/o"
    it "shows imported inputs" $
        renderEvent (EvImported "in" (StorePath "/nix/store/i-in") AddedToStore)
            `shouldBe` "input in added /nix/store/i-in"
