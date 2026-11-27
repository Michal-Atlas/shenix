module Main (main) where

import Shenix.BuilderSpec qualified
import Shenix.DerivationSpec qualified
import Shenix.DryRunSpec qualified
import Shenix.ExpandSpec qualified
import Shenix.LinkSpec qualified
import Shenix.NixSpec qualified
import Shenix.ParserSpec qualified
import Shenix.PendingSpec qualified
import Shenix.PlanSpec qualified
import Shenix.ProgressSpec qualified
import Shenix.QuoteSpec qualified
import Shenix.RunSpec qualified
import Shenix.StorePathSpec qualified
import Shenix.VerbositySpec qualified
import Shenix.WorldSpec qualified
import Test.Hspec

main :: IO ()
main = hspec $ do
    describe "Builder" Shenix.BuilderSpec.spec
    describe "Derivation" Shenix.DerivationSpec.spec
    describe "DryRun" Shenix.DryRunSpec.spec
    describe "Expand" Shenix.ExpandSpec.spec
    describe "Link" Shenix.LinkSpec.spec
    describe "Nix" Shenix.NixSpec.spec
    describe "Parser" Shenix.ParserSpec.spec
    describe "Pending" Shenix.PendingSpec.spec
    describe "Plan" Shenix.PlanSpec.spec
    describe "Progress" Shenix.ProgressSpec.spec
    describe "Quote" Shenix.QuoteSpec.spec
    describe "Run" Shenix.RunSpec.spec
    describe "StorePath" Shenix.StorePathSpec.spec
    describe "Verbosity" Shenix.VerbositySpec.spec
    describe "World" Shenix.WorldSpec.spec
