module Shenix.BuilderSpec (spec) where

import Data.Text qualified as T
import Shenix.Builder
import Test.Hspec

env :: StepEnv
env =
    StepEnv
        { envBinDirs = ["/nix/store/a-coreutils/bin", "/nix/store/b-jq/bin"]
        , envArgv = ["jq", ".x", "out/r"]
        , envStdin = Just "/nix/store/c-prev/stdout"
        , envAppendTo = Nothing
        , envStaged = [("in/data", "/nix/store/d-data")]
        , envOutputs = ["out/r"]
        }

spec :: Spec
spec = describe "builderScript" $ do
    let script = builderScript env
        line n = T.lines script !! n
    it "fails on the first error" $
        line 0 `shouldBe` "set -euo pipefail"
    it "sets PATH to exactly the resolved bin directories" $
        line 1 `shouldBe` "export PATH='/nix/store/a-coreutils/bin:/nix/store/b-jq/bin'"
    it "runs the command with stdin and stdout redirected" $
        script `shouldSatisfy` T.isInfixOf "'jq' '.x' 'out/r' < '/nix/store/c-prev/stdout' > \"$out/stdout\""
    it "stages inputs into the work directory" $
        script `shouldSatisfy` T.isInfixOf "cp -rL '/nix/store/d-data' 'in/data'"
    it "creates the parent directories of outputs" $
        script `shouldSatisfy` T.isInfixOf "mkdir -p 'out'\n"
    it "collects declared outputs" $
        script `shouldSatisfy` T.isInfixOf "cp -rP 'out/r' \"$out/files\"/'out/r'"
    it "fails when a declared output is missing" $
        script `shouldSatisfy` T.isInfixOf "[ -e 'out/r' ] || { echo 'shenix: declared output out/r was not created' >&2; exit 1; }"
    it "appends to the previous content for '>>'" $ do
        let appending = builderScript env{envAppendTo = Just "/nix/store/e-log/stdout"}
        appending `shouldSatisfy` T.isInfixOf "cp -L '/nix/store/e-log/stdout' \"$out/stdout\" && chmod u+w \"$out/stdout\""
        appending `shouldSatisfy` T.isInfixOf "< '/nix/store/c-prev/stdout' >> \"$out/stdout\""
    it "reads /dev/null without stdin" $
        builderScript env{envStdin = Nothing} `shouldSatisfy` T.isInfixOf "< '/dev/null'"
