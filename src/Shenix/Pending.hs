{- | Results that are computed in the background: registration of a step
waits for Nix only where a dependency's answer is needed, so independent
steps are registered concurrently.
-}
module Shenix.Pending (
    Pending,
    ready,
    failed,
    await,
    Jobs,
    unboundedJobs,
    newJobs,
    spawn,
    forConcurrently,
) where

import Control.Concurrent (forkIO)
import Control.Concurrent.MVar (MVar, newEmptyMVar, putMVar, readMVar)
import Control.Concurrent.QSem (QSem, newQSem, signalQSem, waitQSem)
import Control.Exception (SomeException, bracket_, displayException, try)
import Data.Text qualified as T
import Shenix.Error (ShenixError (..))

-- | A value that is either known or still being computed by a job.
data Pending a
    = Ready (Either ShenixError a)
    | Waiting (MVar (Either ShenixError a))

ready :: a -> Pending a
ready = Ready . Right

failed :: ShenixError -> Pending a
failed = Ready . Left

-- | Block until the value is known.
await :: Pending a -> IO (Either ShenixError a)
await = \case
    Ready result -> pure result
    Waiting var -> readMVar var

-- | A limit on how many jobs run their work at the same time.
data Jobs = Unbounded | Bounded QSem

instance Show Jobs where
    show = \case
        Unbounded -> "Unbounded"
        Bounded _ -> "Bounded"

-- | Equality ignores the semaphore: configurations compare by settings.
instance Eq Jobs where
    _ == _ = True

unboundedJobs :: Jobs
unboundedJobs = Unbounded

newJobs :: Int -> IO Jobs
newJobs n = Bounded <$> newQSem n

{- | Run a job in the background. @prepare@ may wait for other pending values
and does not count against the limit; @work@ (e.g. calling nix) does. This
way a job waiting for its dependencies never holds a slot they need.
-}
spawn :: Jobs -> IO (Either ShenixError b) -> (b -> IO (Either ShenixError a)) -> IO (Pending a)
spawn jobs prepare work = do
    var <- newEmptyMVar
    _ <- forkIO (safely (prepare >>= either (pure . Left) (withSlot jobs . work)) >>= putMVar var)
    pure (Waiting var)

withSlot :: Jobs -> IO a -> IO a
withSlot = \case
    Unbounded -> id
    Bounded sem -> bracket_ (waitQSem sem) (signalQSem sem)

-- | Turn an unexpected exception in a job into an error value.
safely :: IO (Either ShenixError a) -> IO (Either ShenixError a)
safely action = either crashed id <$> try action
  where
    crashed :: SomeException -> Either ShenixError a
    crashed e = Left (InternalError (T.pack (displayException e)))

-- | Run an action for every element under the limit; results in order.
forConcurrently :: Jobs -> [a] -> (a -> IO (Either ShenixError b)) -> IO (Either ShenixError [b])
forConcurrently jobs xs act = do
    pending <- traverse (\x -> spawn jobs (pure (Right x)) act) xs
    sequence <$> traverse await pending
