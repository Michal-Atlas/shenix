module Shenix.WorldSpec (spec) where

import Data.Map.Strict qualified as Map
import Shenix.StorePath (StorePath (..))
import Shenix.Syntax (Command (..))
import Shenix.World
import Test.Hspec

step :: String -> Registered
step name = Registered (Command "c" []) (StorePath ("/nix/store/d-" <> name <> ".drv")) (StorePath ("/nix/store/o-" <> name))

world :: World
world = emptyWorld "/work"

spec :: Spec
spec = do
    describe "worldKey" $ do
        it "resolves relative paths against the cwd" $
            worldKey world "a/./b" `shouldBe` "/work/a/b"
        it "keeps absolute paths and collapses '..'" $ do
            worldKey world "/etc/passwd" `shouldBe` "/etc/passwd"
            worldKey world "../x" `shouldBe` "/x"
    describe "recordStep" $ do
        let w = recordStep (step "a") ["out/f"] world
        it "makes the step the writer of its outputs" $
            lookupWriter w "out/f" `shouldBe` Just (Source "/nix/store/o-a/files/out/f" (FromStep (step "a")))
        it "leaves other files to the disk" $
            lookupWriter w "other" `shouldBe` Nothing
        it "lets a later writer win" $
            sourceDrvs <$> lookupWriter (recordStep (step "b") ["out/f"] w) "out/f"
                `shouldBe` Just [StorePath "/nix/store/d-b.drv"]
    describe "recordStdout" $ do
        it "writes '>' targets" $
            lookupWriter (recordStdout (step "a") (Just "x") world) "x" `shouldBe` Just (stdoutSource (step "a"))
        it "queues stdout for printing otherwise" $
            batchPrints (recordStdout (step "a") Nothing world) `shouldBe` [StorePath "/nix/store/o-a"]
    describe "dependencies" $ do
        it "only come from written files" $ do
            sourceDrvs (Source "/nix/store/i-in" (FromDisk (StorePath "/nix/store/i-in"))) `shouldBe` []
            sourceSrcs (Source "/nix/store/i-in" (FromDisk (StorePath "/nix/store/i-in"))) `shouldBe` [StorePath "/nix/store/i-in"]
            sourceDrvs (stdoutSource (step "a")) `shouldBe` [StorePath "/nix/store/d-a.drv"]
    describe "batches" $ do
        let w = recordStep (step "b") ["g"] (recordStep (step "a") ["f"] world)
        it "lists steps oldest first" $
            batchSteps w `shouldBe` [step "a", step "b"]
        it "links what the batch wrote" $
            Map.fromList (pendingLinks w) `shouldBe` Map.fromList [("/work/f", "/nix/store/o-a/files/f"), ("/work/g", "/nix/store/o-b/files/g")]
        it "forgets pending work but keeps writers after a build" $ do
            let w' = startBatch w
            (batchSteps w', pendingLinks w') `shouldBe` ([], [])
            lookupWriter w' "f" `shouldBe` lookupWriter w "f"
