module Shenix.RunSpec (spec) where

import Data.Text qualified as T
import Shenix.Config (envFrom)
import Shenix.Derivation (DrvSpec (..))
import Shenix.Resolve (Toolchain (..))
import Shenix.Run (groupSpec, rootSpec)
import Shenix.StorePath (StorePath (..))
import Shenix.Verbosity (quiet)
import Shenix.World (ResolvedSource (..))
import Test.Hspec

toolchain :: Toolchain
toolchain = Toolchain "/nix/store/b-bash/bin/bash" ["/nix/store/c-coreutils/bin"] [StorePath "/nix/store/b-bash"] []

drv, out :: String -> StorePath
drv n = StorePath ("/nix/store/d-" <> n <> ".drv")
out n = StorePath ("/nix/store/o-" <> n)

stdoutOf :: String -> ResolvedSource
stdoutOf n = ResolvedSource ("/nix/store/o-" <> n <> "/stdout") [] [drv n]

script :: DrvSpec -> T.Text
script = T.unwords . drvArgs

spec :: Spec
spec = do
    let cfg = envFrom [] quiet
    describe "rootSpec" $ do
        let root = rootSpec cfg toolchain (map drv ["a", "b", "c"]) (map out ["a", "c"])
        it "concatenates the unredirected stdouts in order" $
            script root `shouldSatisfy` T.isInfixOf "cat -- '/nix/store/o-a/stdout' '/nix/store/o-c/stdout' > \"$out\""
        it "depends on every step, printed or not" $
            drvInputDrvs root `shouldBe` map drv ["a", "b", "c"]
        it "produces empty output when nothing is printed" $
            script (rootSpec cfg toolchain [drv "a"] []) `shouldSatisfy` T.isInfixOf ": > \"$out\""
    describe "groupSpec" $
        it "builds a group's stdout from the previous content and captured steps" $ do
            let group = groupSpec cfg toolchain (Just (stdoutOf "log")) [stdoutOf "a"]
            script group `shouldSatisfy` T.isInfixOf "cat -- '/nix/store/o-log/stdout' '/nix/store/o-a/stdout' > \"$out/stdout\""
            drvInputDrvs group `shouldBe` [drv "log", drv "a"]
