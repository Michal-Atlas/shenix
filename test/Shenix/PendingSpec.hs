module Shenix.PendingSpec (spec) where

import Control.Concurrent.MVar (modifyMVar_, newMVar, readMVar)
import Shenix.Error (ShenixError (..))
import Shenix.Pending
import Test.Hspec

spec :: Spec
spec = do
    describe "Pending" $ do
        it "gives ready values at once" $
            await (ready (3 :: Int)) `shouldReturn` Right 3
        it "gives the result of a background job" $ do
            jobs <- newJobs 2
            p <- spawn jobs (pure (Right (20 :: Int))) (pure . Right . (+ 1))
            await p `shouldReturn` Right 21
        it "propagates a failed dependency without running the work" $ do
            jobs <- newJobs 2
            ran <- newMVar False
            p <- spawn jobs (await (failed (MissingInput "x") :: Pending Int)) (\_ -> Right () <$ modifyMVar_ ran (const (pure True)))
            await p `shouldReturn` Left (MissingInput "x")
            readMVar ran `shouldReturn` False
        it "turns exceptions into errors" $ do
            jobs <- newJobs 1
            p <- spawn jobs (pure (Right ())) (\_ -> error "boom" :: IO (Either ShenixError ()))
            result <- await p
            result `shouldSatisfy` either (\case InternalError _ -> True; _ -> False) (const False)
        it "does not deadlock a dependency chain longer than the limit" $ do
            jobs <- newJobs 1
            let chain prev n = spawn jobs (await prev) (pure . Right . (+ n))
            final <- foldr (\n acc -> acc >>= (`chain` n)) (pure (ready (0 :: Int))) [1 .. 20]
            await final `shouldReturn` Right 210
    describe "forConcurrently" $
        it "keeps results in input order" $ do
            jobs <- newJobs 3
            forConcurrently jobs [1 .. 10 :: Int] (pure . Right . (* 2)) `shouldReturn` Right [2, 4 .. 20]
