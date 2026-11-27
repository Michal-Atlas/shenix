module Shenix.PlanSpec (spec) where

import Data.Foldable (toList)
import Data.List.NonEmpty (NonEmpty (..))
import Shenix.Plan
import Shenix.Syntax
import Test.Hspec

plan :: [FilePath] -> [Command] -> Maybe FilePath -> Maybe FilePath -> [StepPlan]
plan existing (c : cs) i o = toList (planSteps (planPipeline (`elem` existing) (Pipeline (c :| cs) i o)))
plan _ [] _ _ = []

spec :: Spec
spec = describe "planPipeline" $ do
    it "chains stdin through the steps" $
        map stepStdin (plan [] [Command "a" [], Command "b" [], Command "c" []] (Just "in") Nothing)
            `shouldBe` [StdinInput "in", StdinPrevious, StdinPrevious]
    it "reads /dev/null without '<'" $
        map stepStdin (plan [] [Command "a" []] Nothing Nothing) `shouldBe` [StdinNone]
    it "numbers steps from one" $
        map stepIndex (plan [] [Command "a" [], Command "b" []] Nothing Nothing) `shouldBe` [1, 2]
    it "stages existing files and expects missing ones as outputs" $ do
        let steps = plan ["in"] [Command "cp" ["./in", "./out"]] Nothing Nothing
        map stepStaged steps `shouldBe` [[Staged "in" FromCwd]]
        map stepOutputs steps `shouldBe` [["out"]]
    it "stages a file produced by an earlier step" $ do
        let steps = plan [] [Command "touch" ["./f"], Command "cat" ["./f"]] Nothing Nothing
        map stepStaged steps `shouldBe` [[], [Staged "f" (FromStep 1)]]
    it "lists working-directory inputs" $ do
        let p = planPipeline (== "x/y") (Pipeline (Command "cat" ["x/y"] :| []) (Just "in") Nothing)
        cwdInputs p `shouldBe` ["in", "x/y"]
