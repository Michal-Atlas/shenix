-- | Quoting of values embedded in generated bash scripts.
module Shenix.Quote (
    bashQuote,
) where

import Data.Text (Text)
import Data.Text qualified as T

-- | Single-quote a value so bash reads it back verbatim.
bashQuote :: Text -> Text
bashQuote t = "'" <> T.replace "'" "'\\''" t <> "'"
