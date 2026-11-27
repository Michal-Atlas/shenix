module Shenix.PlanSpec (spec) where

import Data.Foldable (toList)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict qualified as Map
import Shenix.Error (ShenixError (..))
import Shenix.Plan
import Shenix.Syntax
import Test.Hspec

pipeline :: [Command] -> Maybe FilePath -> Maybe FilePath -> Pipeline
pipeline (c : cs) = Pipeline (c :| cs)
pipeline [] = Pipeline (Command "true" [] :| [])

steps :: Pipeline -> Either ShenixError [StepPlan]
steps = fmap (toList . planSteps) . planPipeline

isInvalid :: Either ShenixError b -> Bool
isInvalid = \case
    Left (InvalidPath _ _) -> True
    _ -> False

spec :: Spec
spec = describe "planPipeline" $ do
    it "chains stdin through the steps" $
        map stepStdin <$> steps (pipeline [Command "a" [], Command "b" []] (Just "in") Nothing)
            `shouldBe` Right [StdinFile "in", StdinPrevious]
    it "reads /dev/null without '<'" $
        map stepStdin <$> steps (pipeline [Command "a" []] Nothing Nothing) `shouldBe` Right [StdinNone]
    it "takes reads and writes from the markers" $ do
        let c = Command "x" [ArgFile MarkIn "a", ArgFile MarkOut "b", ArgFile MarkInOut "c", ArgText "d"]
        Right [s] <- pure (steps (pipeline [c] Nothing Nothing))
        stepReads s `shouldBe` ["a", "c"]
        stepWrites s `shouldBe` ["b", "c"]
    it "rejects absolute outputs" $
        steps (pipeline [Command "x" [ArgFile MarkOut "/tmp/o"]] Nothing Nothing) `shouldSatisfy` isInvalid
    it "rejects relative paths leaving the working directory" $
        steps (pipeline [Command "x" [ArgFile MarkIn "../up"]] Nothing Nothing) `shouldSatisfy` isInvalid
    it "allows absolute inputs" $
        map stepReads <$> steps (pipeline [Command "grep" [ArgText "nix", ArgFile MarkIn "/etc/passwd"]] Nothing Nothing)
            `shouldBe` Right [["/etc/passwd"]]
    describe "stepArgv" $ do
        it "removes markers" $
            stepArgv Map.empty (Command "sed" [ArgText "-i", ArgFile MarkInOut "f"]) `shouldBe` ["sed", "-i", "f"]
        it "replaces absolute inputs by their store paths" $
            stepArgv (Map.fromList [("/etc/passwd", "/nix/store/h-passwd")]) (Command "grep" [ArgText "nix", ArgFile MarkIn "/etc/passwd"])
                `shouldBe` ["grep", "nix", "/nix/store/h-passwd"]
