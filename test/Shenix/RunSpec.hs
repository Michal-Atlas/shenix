module Shenix.RunSpec (spec) where

import Data.Text qualified as T
import Shenix.Config (envFrom)
import Shenix.Derivation (DrvSpec (..))
import Shenix.Resolve (Toolchain (..))
import Shenix.Run (groupSpec, rootSpec)
import Shenix.StorePath (StorePath (..))
import Shenix.Syntax (Command (..))
import Shenix.Verbosity (quiet)
import Shenix.World (Origin (..), Registered (..), Source (..), registered)
import Test.Hspec

toolchain :: Toolchain
toolchain = Toolchain "/nix/store/b-bash/bin/bash" ["/nix/store/c-coreutils/bin"] [StorePath "/nix/store/b-bash"] []

step :: String -> Registered
step n = registered (Command (T.pack n) []) (StorePath ("/nix/store/d-" <> n <> ".drv")) (StorePath ("/nix/store/o-" <> n))

script :: DrvSpec -> T.Text
script = T.unwords . drvArgs

spec :: Spec
spec = describe "rootSpec" $ do
    let cfg = envFrom [] quiet
        root = rootSpec cfg toolchain [step "a", step "b", step "c"] [step "a", step "c"]
    it "concatenates the unredirected stdouts in order" $
        script root `shouldSatisfy` T.isInfixOf "cat -- '/nix/store/o-a/stdout' '/nix/store/o-c/stdout' > \"$out\""
    it "depends on every step, printed or not" $
        drvInputDrvs root `shouldBe` map StorePath ["/nix/store/d-a.drv", "/nix/store/d-b.drv", "/nix/store/d-c.drv"]
    it "builds a group's stdout from the previous content and captured steps" $ do
        let previous = Source "/nix/store/o-log/stdout" (FromStep (step "log"))
            group = groupSpec cfg toolchain [step "a"] (Just previous)
        script group `shouldSatisfy` T.isInfixOf "cat -- '/nix/store/o-log/stdout' '/nix/store/o-a/stdout' > \"$out/stdout\""
        drvInputDrvs group `shouldBe` map StorePath ["/nix/store/d-a.drv", "/nix/store/d-log.drv"]
    it "produces empty output when nothing is printed" $
        script (rootSpec cfg toolchain [step "a"] []) `shouldSatisfy` T.isInfixOf ": > \"$out\""
