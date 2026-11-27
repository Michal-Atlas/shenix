module Shenix.QuoteSpec (spec) where

import Data.Text qualified as T
import Shenix.Quote (bashQuote)
import System.Process (readProcess)
import Test.Hspec
import Test.QuickCheck

-- | Printable ASCII, which survives argv and any locale unchanged.
newtype Printable = Printable String
    deriving stock (Show)

instance Arbitrary Printable where
    arbitrary = Printable <$> listOf (elements [' ' .. '~'])

spec :: Spec
spec = describe "bashQuote" $ do
    it "wraps plain text in single quotes" $
        bashQuote "abc" `shouldBe` "'abc'"
    it "escapes embedded single quotes" $
        bashQuote "it's" `shouldBe` "'it'\\''s'"
    it "is read back verbatim by bash" $
        property $ \(Printable s) -> ioProperty $ do
            out <- readProcess "bash" ["-c", "printf %s " <> T.unpack (bashQuote (T.pack s))] ""
            pure (out === s)
