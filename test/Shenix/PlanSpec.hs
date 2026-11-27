module Shenix.PlanSpec (spec) where

import Data.Foldable (toList)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict qualified as Map
import Shenix.Plan
import Shenix.Syntax
import Test.Hspec

-- | A host where the given relative paths exist and no absolute file does.
cwd :: [FilePath] -> HostView
cwd existing = HostView (`elem` existing) (const False)

plan :: [FilePath] -> [Command] -> Maybe FilePath -> Maybe FilePath -> [StepPlan]
plan existing (c : cs) i o = toList (planSteps (planPipeline (cwd existing) (Pipeline (c :| cs) i o)))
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
        let p = planPipeline (cwd ["x/y"]) (Pipeline (Command "cat" ["x/y"] :| []) (Just "in") Nothing)
        cwdInputs p `shouldBe` ["in", "x/y"]
    it "imports absolute arguments that are host files" $ do
        let host = HostView (const False) (== "/etc/passwd")
            grep = Command "grep" ["nix", "/etc/passwd", "/missing"]
            p = planPipeline host (Pipeline (grep :| []) Nothing Nothing)
        map stepHostFiles (toList (planSteps p)) `shouldBe` [["/etc/passwd"]]
        cwdInputs p `shouldBe` ["/etc/passwd"]
    it "rewrites matching arguments only" $
        rewriteArgs (Map.fromList [("/etc/passwd", "/nix/store/h-passwd")]) (Command "grep" ["/etc/passwd", "x"])
            `shouldBe` Command "grep" ["/nix/store/h-passwd", "x"]
