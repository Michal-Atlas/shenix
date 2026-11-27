module Shenix.WorldSpec (spec) where

import Data.Map.Strict qualified as Map
import Shenix.StorePath (StorePath (..))
import Shenix.Syntax (Command (..))
import Shenix.World
import Test.Hspec

-- | A step whose paths are already known; the id identifies it.
step :: Int -> String -> Registered
step rid name = registered rid (Command "c" []) (StorePath ("/nix/store/d-" <> name <> ".drv")) (StorePath ("/nix/store/o-" <> name))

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
    describe "steps" $ do
        it "are identified by id" $ do
            step 1 "a" `shouldBe` step 1 "other"
            step 1 "a" `shouldNotBe` step 2 "a"
        it "get increasing ids" $
            fst (nextId (snd (nextId world))) `shouldBe` 2
    describe "recordStep" $ do
        let w = recordStep (step 1 "a") ["out/f"] world
        it "makes the step the writer of its outputs" $
            lookupWriter w "out/f" `shouldBe` Just (FromStep (step 1 "a") "files/out/f")
        it "leaves other files to the disk" $
            lookupWriter w "other" `shouldBe` Nothing
        it "lets a later writer win" $
            lookupWriter (recordStep (step 2 "b") ["out/f"] w) "out/f" `shouldBe` Just (FromStep (step 2 "b") "files/out/f")
    describe "recordStdout" $ do
        it "writes '>' targets" $
            lookupWriter (recordStdout (step 1 "a") (Just "x") world) "x" `shouldBe` Just (stdoutSource (step 1 "a"))
        it "queues stdout for printing otherwise" $
            batchPrints (recordStdout (step 1 "a") Nothing world) `shouldBe` [step 1 "a"]
    describe "resolveSource" $ do
        it "gives a disk file and the store path to depend on" $
            resolveSource (FromDisk "/nix/store/i-in" (StorePath "/nix/store/i-in"))
                `shouldReturn` Right (ResolvedSource "/nix/store/i-in" [StorePath "/nix/store/i-in"] [])
        it "gives a step's file and its derivation to depend on" $
            resolveSource (stdoutSource (step 1 "a"))
                `shouldReturn` Right (ResolvedSource "/nix/store/o-a/stdout" [] [StorePath "/nix/store/d-a.drv"])
    describe "batches" $ do
        let w = recordStep (step 2 "b") ["g"] (recordStep (step 1 "a") ["f"] world)
        it "lists steps oldest first" $
            batchSteps w `shouldBe` [step 1 "a", step 2 "b"]
        it "links what the batch wrote" $
            Map.fromList (pendingLinks w) `shouldBe` Map.fromList [("/work/f", FromStep (step 1 "a") "files/f"), ("/work/g", FromStep (step 2 "b") "files/g")]
        it "forgets pending work but keeps writers after a build" $ do
            let w' = startBatch w
            (batchSteps w', pendingLinks w') `shouldBe` ([], [])
            lookupWriter w' "f" `shouldBe` lookupWriter w "f"
