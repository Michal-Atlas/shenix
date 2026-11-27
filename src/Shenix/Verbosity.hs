-- | Which kinds of diagnostic output are enabled.
module Shenix.Verbosity (
    VerboseFlag (..),
    Verbosity (..),
    quiet,
    flagsForLevel,
    parseFlags,
    flagName,
    has,
    normaliseArgs,
) where

import Data.List (intercalate)
import Data.Set (Set)
import Data.Set qualified as Set

data VerboseFlag
    = -- | Show build progress with nix-output-monitor.
      ShowProgress
    | -- | One line per step: cached or still to build.
      ShowSteps
    | -- | Files imported into the store.
      ShowInputs
    | -- | Links created in the working directory.
      ShowLinks
    | -- | Which binary each command resolved to.
      ShowResolve
    | -- | Store paths on all of the above.
      ShowPaths
    | -- | Full build logs.
      ShowLogs
    | -- | Every nix command shenix runs.
      ShowNix
    deriving stock (Eq, Ord, Show, Enum, Bounded)

newtype Verbosity = Verbosity (Set VerboseFlag)
    deriving stock (Eq, Show)

quiet :: Verbosity
quiet = Verbosity Set.empty

-- | The flags enabled by @-v@ repeated n times.
flagsForLevel :: Int -> Set VerboseFlag
flagsForLevel n = Set.fromList (concat (take n levels))
  where
    levels =
        [ [ShowProgress]
        , [ShowSteps, ShowInputs, ShowLinks]
        , [ShowResolve, ShowPaths]
        , [ShowLogs, ShowNix]
        ]

flagName :: VerboseFlag -> String
flagName = \case
    ShowProgress -> "progress"
    ShowSteps -> "steps"
    ShowInputs -> "inputs"
    ShowLinks -> "links"
    ShowResolve -> "resolve"
    ShowPaths -> "paths"
    ShowLogs -> "logs"
    ShowNix -> "nix"

-- | Parse a comma-separated list such as @paths,inputs@.
parseFlags :: String -> Either String (Set VerboseFlag)
parseFlags = fmap Set.fromList . traverse parseFlag . splitCommas

parseFlag :: String -> Either String VerboseFlag
parseFlag name = case [f | f <- [minBound ..], flagName f == name] of
    f : _ -> Right f
    [] -> Left ("unknown verbose flag '" <> name <> "', expected one of: " <> validNames)
  where
    validNames = intercalate ", " (map flagName [minBound .. maxBound])

splitCommas :: String -> [String]
splitCommas s = case break (== ',') s of
    (word, []) -> [word]
    (word, _ : rest) -> word : splitCommas rest

has :: VerboseFlag -> Verbosity -> Bool
has flag (Verbosity flags) = flag `Set.member` flags

-- | A bare @--verbose@ means @-v@; @--verbose=LIST@ is left alone.
normaliseArgs :: [String] -> [String]
normaliseArgs = map (\a -> if a == "--verbose" then "-v" else a)
