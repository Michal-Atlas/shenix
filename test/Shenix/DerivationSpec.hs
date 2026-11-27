module Shenix.DerivationSpec (spec) where

import Data.Aeson (Value, decode)
import Shenix.Derivation
import Shenix.StorePath (StorePath (..))
import Test.Hspec

spec' :: DrvSpec
spec' =
    DrvSpec
        { drvName = "shenix-tr"
        , drvSystem = "x86_64-linux"
        , drvBuilder = "/nix/store/b-bash/bin/bash"
        , drvArgs = ["-c", "true"]
        , drvSrcs = [StorePath "/nix/store/b-bash"]
        , drvInputDrvs = [StorePath "/nix/store/p-prev.drv"]
        }

expected :: Maybe Value
expected =
    decode
        "{\"name\":\"shenix-tr\",\"system\":\"x86_64-linux\",\"builder\":\"/nix/store/b-bash/bin/bash\",\
        \\"args\":[\"-c\",\"true\"],\"env\":{\"out\":\"\"},\
        \\"inputs\":{\"srcs\":[\"b-bash\"],\"drvs\":{\"p-prev.drv\":{\"outputs\":[\"out\"],\"dynamicOutputs\":{}}}},\
        \\"outputs\":{\"out\":{}},\"version\":4}"

spec :: Spec
spec = do
    describe "derivationJson" $
        it "produces the nix derivation JSON (v4)" $
            Just (derivationJson spec') `shouldBe` expected
    describe "drvNameFor" $ do
        it "prefixes the command" $
            drvNameFor "tr" `shouldBe` "shenix-tr"
        it "sanitises characters Nix rejects" $
            drvNameFor "[" `shouldBe` "shenix-_"
