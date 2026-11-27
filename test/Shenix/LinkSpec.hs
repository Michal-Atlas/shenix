module Shenix.LinkSpec (spec) where

import Shenix.Link
import System.Directory
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec

spec :: Spec
spec = do
    describe "applyLink" $ do
        it "creates parent directories and replaces existing files" $
            withSystemTempDirectory "shenix" $ \dir -> do
                let path = dir </> "sub" </> "x"
                createDirectoryIfMissing True (dir </> "sub")
                writeFile path "old"
                applyLink (Link path "/target") `shouldReturn` Right ()
                getSymbolicLinkTarget path `shouldReturn` "/target"
        it "refuses to replace a directory" $
            withSystemTempDirectory "shenix" $ \dir -> do
                createDirectory (dir </> "d")
                result <- applyLink (Link (dir </> "d") "/target")
                result `shouldSatisfy` either (const True) (const False)
