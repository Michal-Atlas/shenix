-- | The JSON form of a derivation accepted by @nix derivation add@.
module Shenix.Derivation (
    DrvSpec (..),
    derivationJson,
    drvNameFor,
) where

import Data.Aeson (Value, object, (.=))
import Data.Aeson.Key qualified as Key
import Data.Text (Text)
import Shenix.StorePath (StorePath, safeName, storeBaseName)

data DrvSpec = DrvSpec
    { drvName :: Text
    , drvSystem :: Text
    , drvBuilder :: FilePath
    , drvArgs :: [Text]
    , drvSrcs :: [StorePath]
    , drvInputDrvs :: [StorePath]
    }
    deriving stock (Eq, Show)

-- | Input-addressed derivation, JSON format version 4. Nix fills in @out@.
derivationJson :: DrvSpec -> Value
derivationJson d =
    object
        [ "name" .= drvName d
        , "system" .= drvSystem d
        , "builder" .= drvBuilder d
        , "args" .= drvArgs d
        , "env" .= object ["out" .= ("" :: Text)]
        , "inputs" .= object ["srcs" .= map storeBaseName (drvSrcs d), "drvs" .= inputDrvs (drvInputDrvs d)]
        , "outputs" .= object ["out" .= object []]
        , "version" .= (4 :: Int)
        ]

inputDrvs :: [StorePath] -> Value
inputDrvs drvs = object [Key.fromString (storeBaseName drv) .= dependsOnOut | drv <- drvs]
  where
    dependsOnOut = object ["outputs" .= ["out" :: Text], "dynamicOutputs" .= object []]

-- | A store-path-safe name for a step running the given command.
drvNameFor :: Text -> Text
drvNameFor cmd = "shenix-" <> safeName cmd
