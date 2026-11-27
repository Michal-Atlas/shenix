module Shenix.LinkSpec (spec) where

import Data.List.NonEmpty (NonEmpty (..))
import Shenix.Link
import Shenix.Plan
import Shenix.StorePath (StorePath (..))
import Shenix.Syntax (Command (..))
import System.Directory
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec

step :: Int -> [FilePath] -> StepPlan
step i outs = StepPlan i (Command "c" []) StdinNone [] outs []

spec :: Spec
spec = do
    describe "plannedLinks" $
        it "links outputs per step, then stdout of the last step" $ do
            let plan = Plan (step 1 ["a"] :| [step 2 ["b"]]) (Just "out")
                outs = StorePath "/nix/store/1" :| [StorePath "/nix/store/2"]
            plannedLinks plan outs
                `shouldBe` [ Link "a" "/nix/store/1/files/a"
                           , Link "b" "/nix/store/2/files/b"
                           , Link "out" "/nix/store/2/stdout"
                           ]
    describe "applyLink" $ do
        it "creates parent directories and replaces existing files" $
            withSystemTempDirectory "shenix" $ \dir -> do
                let path = dir </> "sub" </> "x"
                createDirectoryIfMissing True (dir </> "sub")
                writeFile path "old"
                applyLink (Link path "/target") `shouldReturn` Right ()
                getSymbolicLinkTarget path `shouldReturn` "/target"
        it "refuses to replace a directory" $
            withSystemTempDirectory "shenix" $ \dir -> do
                createDirectory (dir </> "d")
                result <- applyLink (Link (dir </> "d") "/target")
                result `shouldSatisfy` either (const True) (const False)
