module Main (main) where

import Shenix.BuilderSpec qualified
import Shenix.DerivationSpec qualified
import Shenix.LinkSpec qualified
import Shenix.NixSpec qualified
import Shenix.OutputsSpec qualified
import Shenix.ParserSpec qualified
import Shenix.PlanSpec qualified
import Shenix.ProgressSpec qualified
import Shenix.QuoteSpec qualified
import Shenix.StorePathSpec qualified
import Shenix.VerbositySpec qualified
import Test.Hspec

main :: IO ()
main = hspec $ do
    describe "Builder" Shenix.BuilderSpec.spec
    describe "Derivation" Shenix.DerivationSpec.spec
    describe "Link" Shenix.LinkSpec.spec
    describe "Nix" Shenix.NixSpec.spec
    describe "Outputs" Shenix.OutputsSpec.spec
    describe "Parser" Shenix.ParserSpec.spec
    describe "Plan" Shenix.PlanSpec.spec
    describe "Progress" Shenix.ProgressSpec.spec
    describe "Quote" Shenix.QuoteSpec.spec
    describe "StorePath" Shenix.StorePathSpec.spec
    describe "Verbosity" Shenix.VerbositySpec.spec
