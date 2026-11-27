module Shenix.ProgressSpec (spec) where

import Data.Set qualified as Set
import Shenix.Progress
import Shenix.StorePath (StorePath (..))
import Shenix.Syntax (Argument (..), Command (..), Marker (..))
import Shenix.Verbosity
import Test.Hspec

withPaths :: Verbosity
withPaths = Verbosity (Set.singleton ShowPaths)

spec :: Spec
spec = do
    describe "renderEvent" $ do
        it "labels cached and pending steps without paths by default" $ do
            renderEvent quiet (EvStep (Command "echo" [ArgText "hi"]) StepCached (StorePath "/nix/store/h-echo"))
                `shouldBe` "[cached] echo hi"
            renderEvent quiet (EvStep (Command "wc" []) StepTodo (StorePath "/nix/store/h-wc"))
                `shouldBe` "[todo] wc"
        it "appends store paths with the paths flag" $
            renderEvent withPaths (EvStep (Command "wc" []) StepTodo (StorePath "/nix/store/h-wc"))
                `shouldBe` "[todo] wc  /nix/store/h-wc"
        it "quotes arguments that contain spaces" $
            renderEvent quiet (EvStep (Command "tr" [ArgText " ", ArgText "\n"]) StepCached (StorePath "/nix/store/o"))
                `shouldBe` "[cached] tr ' ' '\n'"
        it "shortens paths in other events unless paths is set" $ do
            let ev = EvLinked "out" "/nix/store/abc-shenix-tr/stdout"
            renderEvent quiet ev `shouldBe` "link out -> shenix-tr/stdout"
            renderEvent withPaths ev `shouldBe` "link out -> /nix/store/abc-shenix-tr/stdout"
        it "shows imported inputs" $
            renderEvent quiet (EvImported "in" (StorePath "/nix/store/i-in") AddedToStore)
                `shouldBe` "input in (added) in"
        it "shows markers and where an input came from" $
            renderEvent quiet (EvReused "log" (Command "sh" [ArgFile MarkInOut "log"]))
                `shouldBe` "input log (written by: sh <*>log)"
    describe "eventFlag" $
        it "maps steps to the steps flag" $
            eventFlag (EvStep (Command "a" []) StepTodo (StorePath "/nix/store/x")) `shouldBe` ShowSteps
    describe "shortPath" $ do
        it "keeps paths outside the store" $
            shortPath "/usr/bin/x" `shouldBe` "/usr/bin/x"
        it "handles chroot store paths" $
            shortPath "/srv/st/nix/store/abc-jq-1.8/bin/jq" `shouldBe` "jq-1.8/bin/jq"
