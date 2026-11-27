module Shenix.NixSpec (spec) where

import Data.List (isInfixOf)
import Data.Set qualified as Set
import Shenix.Config (Config (..), envFrom, logicalPath, physicalPath, storeRootFromUri)
import Shenix.Error (ShenixError (..))
import Shenix.Nix
import Shenix.StorePath (StorePath (..))
import Shenix.Verbosity (VerboseFlag (..), Verbosity (..), quiet)
import Test.Hspec
import Test.QuickCheck

genNixCmd :: Gen NixCmd
genNixCmd =
    elements
        [ NixStoreAdd "f" "/tmp/f"
        , NixDerivationAdd
        , NixDerivationShow drv
        , NixBuild Plain drv
        , NixBuild ForNom drv
        , NixPathInfo (StorePath "/nix/store/o-out")
        , NixCopy "local?root=/tmp/s" [StorePath "/nix/store/o-out"]
        ]
  where
    drv = StorePath "/nix/store/d-x.drv"

defaultCfg, storeCfg :: Config
defaultCfg = envFrom [] quiet
storeCfg = envFrom [("SHENIX_STORE", "/tmp/s")] quiet

isStoreCmd :: NixCmd -> Bool
isStoreCmd = \case
    NixCopy _ _ -> False
    _ -> True

spec :: Spec
spec = do
    describe "nixArgs" $ do
        it "always disables substitutes" $
            forAll genNixCmd $ \cmd ->
                ["--option", "substitute", "false"] `isInfixOf` nixArgs defaultCfg cmd
                    && ["--option", "substitute", "false"] `isInfixOf` nixArgs storeCfg cmd
        it "passes --store only when SHENIX_STORE is set" $
            forAll genNixCmd $ \cmd ->
                not (["--store"] `isInfixOf` nixArgs defaultCfg cmd)
                    && (["--store", "/tmp/s"] `isInfixOf` nixArgs storeCfg cmd) == isStoreCmd cmd
        it "builds the out output of a derivation" $
            take 4 (nixArgs defaultCfg (NixBuild Plain (StorePath "/nix/store/d-x.drv")))
                `shouldBe` ["build", "--no-link", "--print-out-paths", "/nix/store/d-x.drv^out"]
        it "prints build logs only when verbose" $ do
            let build = NixBuild Plain (StorePath "/nix/store/d-x.drv")
                logs = defaultCfg{configVerbosity = Verbosity (Set.singleton ShowLogs)}
            nixArgs defaultCfg build `shouldNotSatisfy` elem "--print-build-logs"
            nixArgs defaultCfg build `shouldSatisfy` elem "--quiet"
            nixArgs logs build `shouldSatisfy` elem "--print-build-logs"
        it "emits internal-json logs only for nom" $ do
            let forNom = nixArgs defaultCfg (NixBuild ForNom (StorePath "/nix/store/d-x.drv"))
            forNom `shouldSatisfy` isInfixOf ["--log-format", "internal-json", "-v"]
            forNom `shouldNotSatisfy` elem "--quiet"
            nixArgs defaultCfg (NixBuild Plain (StorePath "/nix/store/d-x.drv"))
                `shouldNotSatisfy` elem "internal-json"
    describe "storeRootFromUri" $ do
        it "treats a plain path as a chroot store" $
            storeRootFromUri "/srv/st" `shouldBe` Just "/srv/st"
        it "reads root= of a local store" $
            storeRootFromUri "local?real=/x&root=/srv/st" `shouldBe` Just "/srv/st"
        it "has no root for the daemon" $
            storeRootFromUri "daemon" `shouldBe` Nothing
    describe "physicalPath / logicalPath" $ do
        let chroot = envFrom [("SHENIX_STORE", "local?root=/srv/st")] quiet
        it "maps store paths into the chroot and back" $ do
            physicalPath chroot "/nix/store/o-x" `shouldBe` "/srv/st/nix/store/o-x"
            logicalPath chroot "/srv/st/nix/store/o-x" `shouldBe` "/nix/store/o-x"
        it "is the identity for the default store" $
            physicalPath defaultCfg "/nix/store/o-x" `shouldBe` "/nix/store/o-x"
    describe "outPathFromShow" $ do
        it "reads the out path of a v4 derivation" $
            outPathFromShow "{\"derivations\":{\"d-x.drv\":{\"outputs\":{\"out\":{\"path\":\"o-x\"}}}},\"version\":4}"
                `shouldBe` Right (StorePath "/nix/store/o-x")
        it "rejects anything else" $
            outPathFromShow "{}" `shouldSatisfy` either isUnexpected (const False)
  where
    isUnexpected = \case
        UnexpectedNixOutput _ -> True
        _ -> False
