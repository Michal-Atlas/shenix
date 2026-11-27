{- | @--dry-run@: the registered steps of a batch shown as a dependency
tree, with what each step reads and writes.
-}
module Shenix.DryRun (
    renderDryRun,
    reachable,
) where

import Control.Monad.Trans.State.Strict (State, evalState, gets, modify)
import Data.List (nub)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Shenix.StorePath (StorePath (..))
import Shenix.Syntax (RedirectMode (..), renderCommand)
import Shenix.Verbosity (VerboseFlag (..), Verbosity, has)
import Shenix.World
import System.FilePath (makeRelative)

{- | Render the batch. @cached@ says whether a step's output already exists;
@pathsOf@ gives the paths Nix assigned (shown with the @paths@ flag).
-}
renderDryRun :: Verbosity -> (Registered -> Bool) -> (Registered -> Maybe StepPaths) -> World -> Text
renderDryRun v cached pathsOf world = T.unlines (summary : rootLine : tree ++ links)
  where
    steps = batchSteps world
    toBuild = length (filter (not . cached) steps)
    summary =
        "dry run: "
            <> count (length steps) "step"
            <> ", "
            <> showT (length steps - toBuild)
            <> " cached, "
            <> showT toBuild
            <> " to build; nothing was run"
    rootLine = "script (prints the stdout of " <> count (length (batchPrints world)) "step" <> ")"
    tree = evalState (renderChildren (Style v cached pathsOf) "" (sinks steps)) Set.empty
    linked = [T.pack (makeRelative (worldCwd world) p) | (p, _) <- pendingLinks world]
    links = ["would link: " <> T.intercalate ", " linked | not (null linked)]

-- | Steps nothing else in the batch depends on: the roots of the tree.
sinks :: [Registered] -> [Registered]
sinks steps = [r | r <- steps, r `notElem` consumed]
  where
    consumed = [p | r <- steps, p <- producers r]

-- | The steps whose outputs a step reads, in input order.
producers :: Registered -> [Registered]
producers r = nub [p | Input _ (FromStep p _) <- registeredInputs r]

-- | Every step a set of steps depends on, themselves included.
reachable :: [Registered] -> [Registered]
reachable = go Set.empty
  where
    go _ [] = []
    go seen (r : rest)
        | registeredId r `Set.member` seen = go seen rest
        | otherwise = r : go (Set.insert (registeredId r) seen) (producers r ++ rest)

-- | How to draw steps: verbosity, cache status and paths.
data Style = Style
    { styleVerbosity :: Verbosity
    , styleCached :: Registered -> Bool
    , stylePaths :: Registered -> Maybe StepPaths
    }

-- | Steps already drawn, by id.
type Render = State (Set Int)

renderChildren :: Style -> Text -> [Registered] -> Render [Text]
renderChildren style indent rs = concat <$> traverse child (zip [1 :: Int ..] rs)
  where
    child (i, r)
        | i == length rs = renderNode style (indent <> "└── ") (indent <> "    ") r
        | otherwise = renderNode style (indent <> "├── ") (indent <> "│   ") r

-- | A step, its details, and (unless shown already) the steps it reads from.
renderNode :: Style -> Text -> Text -> Registered -> Render [Text]
renderNode style lead indent r = do
    seen <- gets (Set.member (registeredId r))
    modify (Set.insert (registeredId r))
    let header = lead <> statusTag (styleCached style r) <> " " <> renderCommand (registeredCommand r)
        children = producers r
        detailIndent = indent <> if null children then "  " else "│ "
    if seen
        then pure [header <> "  (shown above)"]
        else (header :) . (map (detailIndent <>) (details style r) ++) <$> renderChildren style indent children

statusTag :: Bool -> Text
statusTag isCached = if isCached then "[cached]" else "[todo]"

details :: Style -> Registered -> [Text]
details style r = map (describeInput v) (registeredInputs r) ++ outputs ++ paths
  where
    v = styleVerbosity style
    outputs = describeStdout (registeredStdout r) : ["→ writes " <> T.pack f | f <- registeredWrites r]
    paths = case stylePaths style r of
        Just p | has ShowPaths v -> ["drv: " <> T.pack (unStorePath (pathsDrv p)), "out: " <> T.pack (unStorePath (pathsOut p))]
        _ -> []

describeInput :: Verbosity -> Input -> Text
describeInput v (Input role src) = "← " <> what <> " " <> origin
  where
    what = case role of
        ReadsStdin -> "stdin"
        ReadsFile f -> "reads " <> T.pack f
        AppendsTo f -> "appends to " <> T.pack f <> ", currently"
        Collects -> "collects stdout"
    origin = case src of
        FromStep p _ -> "from: " <> renderCommand (registeredCommand p)
        FromDisk file _ -> "from disk" <> if has ShowPaths v then " (" <> T.pack file <> ")" else ""

describeStdout :: StdoutUse -> Text
describeStdout = \case
    StdoutPrinted -> "→ stdout: printed"
    StdoutPiped -> "→ stdout: piped into the next command"
    StdoutToFile Truncate f -> "→ stdout: > " <> T.pack f
    StdoutToFile Append f -> "→ stdout: >> " <> T.pack f
    StdoutGrouped -> "→ stdout: collected by the enclosing group"

count :: Int -> Text -> Text
count n noun = showT n <> " " <> noun <> if n == 1 then "" else "s"

showT :: Int -> Text
showT = T.pack . show
