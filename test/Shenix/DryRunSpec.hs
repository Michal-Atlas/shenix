module Shenix.DryRunSpec (spec) where

import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Shenix.DryRun (reachable, renderDryRun)
import Shenix.StorePath (StorePath (..))
import Shenix.Syntax (Argument (..), Command (..), Marker (..), RedirectMode (..))
import Shenix.Verbosity (VerboseFlag (..), Verbosity (..), quiet)
import Shenix.World
import Test.Hspec

mk :: String -> Command -> [Input] -> [FilePath] -> StdoutUse -> Registered
mk n cmd = Registered cmd (StorePath ("/nix/store/d-" <> n <> ".drv")) (StorePath ("/nix/store/o-" <> n))

-- | @echo hi > a@, then @cat <*a | tr a-z A-Z@, plus an unrelated @sort <*in@.
echoStep, catStep, trStep, sortStep :: Registered
echoStep = mk "echo" (Command "echo" [ArgText "hi"]) [] [] (StdoutToFile Truncate "a")
catStep = mk "cat" (Command "cat" [ArgFile MarkIn "a"]) [Input (ReadsFile "a") (stdoutSource echoStep)] [] StdoutPiped
trStep = mk "tr" (Command "tr" [ArgText "a-z", ArgText "A-Z"]) [Input ReadsStdin (stdoutSource catStep)] [] StdoutPrinted
sortStep = mk "sort" (Command "sort" [ArgFile MarkIn "in", ArgFile MarkOut "out"]) [Input (ReadsFile "in") (Source "/nix/store/i-in" (FromDisk (StorePath "/nix/store/i-in")))] ["out"] StdoutPrinted

world :: World
world = foldl (\w (r, writes) -> recordStep r writes w) (emptyWorld "/work") [(echoStep, []), (catStep, []), (trStep, []), (sortStep, ["out"])]

render :: Verbosity -> Text
render v = renderDryRun v (== echoStep) world

spec :: Spec
spec = do
    describe "renderDryRun" $ do
        it "summarises what is cached and what would be built" $
            take 1 (T.lines (render quiet)) `shouldBe` ["dry run: 4 steps, 1 cached, 3 to build; nothing was run"]
        it "draws steps nothing depends on at the top, their producers below" $
            filter (T.isInfixOf "] ") (T.lines (render quiet))
                `shouldBe` [ "├── [todo] tr a-z A-Z"
                           , "│   └── [todo] cat <*a"
                           , "│       └── [cached] echo hi"
                           , "└── [todo] sort <*in >*out"
                           ]
        it "explains inputs and outputs" $ do
            let out = render quiet
            out `shouldSatisfy` T.isInfixOf "← reads a from: echo hi"
            out `shouldSatisfy` T.isInfixOf "← reads in from disk"
            out `shouldSatisfy` T.isInfixOf "→ stdout: > a"
            out `shouldSatisfy` T.isInfixOf "→ writes out"
        it "lists the files that would be linked" $
            reverse (T.lines (render quiet)) `shouldSatisfy` ((== ["would link: out"]) . take 1)
        it "shows store paths only with the paths flag" $ do
            render quiet `shouldNotSatisfy` T.isInfixOf "/nix/store"
            render (Verbosity (Set.singleton ShowPaths)) `shouldSatisfy` T.isInfixOf "drv: /nix/store/d-tr.drv"
        it "expands a shared dependency once" $ do
            let twice = mk "tr2" (Command "tr2" []) [Input ReadsStdin (stdoutSource catStep)] [] StdoutPrinted
                w = recordStep twice [] world
                lines' = T.lines (renderDryRun quiet (const False) w)
            length (filter (T.isInfixOf "] cat <*a") lines') `shouldBe` 2
            length (filter (T.isInfixOf "(shown above)") lines') `shouldBe` 1
    describe "reachable" $
        it "includes every producer once" $
            map registeredDrv (reachable [trStep, catStep]) `shouldBe` map registeredDrv [trStep, catStep, echoStep]
