module Shenix.VerbositySpec (spec) where

import Data.Set qualified as Set
import Shenix.Verbosity
import Test.Hspec

spec :: Spec
spec = do
    describe "flagsForLevel" $ do
        it "is empty without -v" $
            flagsForLevel 0 `shouldBe` Set.empty
        it "shows only progress with -v" $
            flagsForLevel 1 `shouldBe` Set.singleton ShowProgress
        it "adds flags with each level" $
            flagsForLevel 3 `shouldSatisfy` \s -> all (`Set.member` s) [ShowProgress, ShowSteps, ShowPaths]
        it "enables everything at -vvvv and beyond" $
            flagsForLevel 9 `shouldBe` Set.fromList [minBound .. maxBound]
    describe "parseFlags" $ do
        it "parses a single flag" $
            parseFlags "paths" `shouldBe` Right (Set.singleton ShowPaths)
        it "parses combinations" $
            parseFlags "paths,inputs" `shouldBe` Right (Set.fromList [ShowPaths, ShowInputs])
        it "round-trips every flag name" $
            mapM_ (\f -> parseFlags (flagName f) `shouldBe` Right (Set.singleton f)) [minBound .. maxBound]
        it "rejects unknown names" $
            parseFlags "paths,bogus" `shouldSatisfy` either (const True) (const False)
    describe "normaliseArgs" $ do
        it "turns a bare --verbose into -v" $
            normaliseArgs ["--verbose", "-c", "x"] `shouldBe` ["-v", "-c", "x"]
        it "keeps --verbose=FLAGS" $
            normaliseArgs ["--verbose=paths"] `shouldBe` ["--verbose=paths"]
