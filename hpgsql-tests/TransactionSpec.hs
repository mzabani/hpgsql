module TransactionSpec where

import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (cancel, concurrently, wait, withAsync)
import Control.Exception.Safe (Exception, SomeException, throwIO, throwString)
import Control.Monad (forM_)
import qualified Data.List as List
import DbUtils (aroundConn)
import Hpgsql
import Hpgsql.Query (sql)
import Hpgsql.Transaction
  ( IsolationLevel (..),
    ReadWriteMode (..),
    TransactionStatus (..),
    beginMode,
    rollback,
    transactionStatus,
    withTransaction,
    withTransactionMode,
  )
import Hpgsql.Types (Only (..))
import System.Timeout (timeout)
import Test.Hspec

spec :: Spec
spec = aroundConn $ describe "Hpgsql.Transaction" $ parallel $ do
  it
    "Every combination of IsolationLevel and ReadWriteMode generates a valid BEGIN statement"
    everyBeginCombinationIsValid
  it
    "withTransaction issues ROLLBACK when the inner action throws a synchronous exception"
    withTransactionRollsBackOnSyncException
  it
    "withTransaction lets irrecoverable errors propagate"
    withTransactionLetsIrrecoverableErrorsPropagate
  it
    "withTransaction issues ROLLBACK when the inner action is killed by an asynchronous exception"
    withTransactionRollsBackOnAsyncException
  it
    "stress: a different thread sharing the connection is never crashed by another thread's in-flight automatic ROLLBACK"
    rollbackInFlightInterruptionStress

everyBeginCombinationIsValid :: HPgConnection -> IO ()
everyBeginCombinationIsValid conn =
  forM_ [minBound .. maxBound :: IsolationLevel] $ \il ->
    forM_ [minBound .. maxBound :: ReadWriteMode] $ \rw -> do
      beginMode conn il rw
      transactionStatus conn `shouldReturn` TransInTrans
      rollback conn
      transactionStatus conn `shouldReturn` TransIdle
      -- Test withTransaction
      withTransactionMode conn il rw $ do
        transactionStatus conn `shouldReturn` TransInTrans
      transactionStatus conn `shouldReturn` TransIdle

-- | A synchronous exception thrown from inside 'withTransaction' must cause a
-- @ROLLBACK@ and then propagate unchanged.
withTransactionRollsBackOnSyncException :: HPgConnection -> IO ()
withTransactionRollsBackOnSyncException conn = do
  ( withTransaction conn $ do
      execute_ conn [sql|CREATE TABLE tx_sync_test (v INT NOT NULL)|]
      transactionStatus conn `shouldReturn` TransInTrans
      throwIO SyncBoom
    )
    `shouldThrow` \SyncBoom -> True

  -- After the block: transaction is rolled back and the CREATE TABLE is gone.
  transactionStatus conn `shouldReturn` TransIdle
  query conn [sql|SELECT 1 FROM pg_class WHERE relname = 'tx_sync_test'|]
    `shouldReturn` ([] :: [Only Int])

withTransactionLetsIrrecoverableErrorsPropagate :: HPgConnection -> IO ()
withTransactionLetsIrrecoverableErrorsPropagate conn = do
  let irrecEx = IrrecoverableHpgsqlError {hpgsqlDetails = "Example irrecoverable error", relatedStatement = Nothing, innerException = Nothing}
  (withTransaction conn (throwIO irrecEx))
    `shouldThrow` (\(ex :: IrrecoverableHpgsqlError) -> ex.hpgsqlDetails == irrecEx.hpgsqlDetails)

withTransactionRollsBackOnAsyncException :: HPgConnection -> IO ()
withTransactionRollsBackOnAsyncException conn = do
  ( concurrently
      ( withTransaction conn $ do
          transactionStatus conn `shouldReturn` TransInTrans
          execute_ conn [sql|CREATE TABLE tx_async_test (v INT NOT NULL)|]
          execute_ conn [sql|SELECT pg_sleep(1000)|]
      )
      (threadDelay 1000_000 >> throwString "asynchronous boom")
    )
    `shouldThrow` \(ex :: SomeException) -> "asynchronous boom" `List.isInfixOf` show ex

  -- The transaction hasn't been rolled back yet because hpgsql is wise
  -- not to run SQL commands on an asynchronous exception.
  -- It's only right before the next SQL statement that the ROLLBACK will
  -- be sent to postgres.
  transactionStatus conn `shouldReturn` TransActive
  query conn [sql|SELECT 1 FROM pg_class WHERE relname = 'tx_async_test'|]
    `shouldReturn` ([] :: [Only Int])
  transactionStatus conn `shouldReturn` TransIdle

-- | Real-concurrency, real-timing version: sweeps a range of tiny interruption
-- delays to try to land exactly inside the window where a thread has sent its
-- own automatic ROLLBACK but hasn't finished reading the reply yet (`timeout`
-- doesn't kill the thread, so it survives stuck in that state). A second,
-- genuinely different thread touching the connection during that window must
-- never crash, and -- unlike the precise test above -- everything here is real,
-- so we can and do assert the whole thing still resolves correctly.
rollbackInFlightInterruptionStress :: HPgConnection -> IO ()
rollbackInFlightInterruptionStress conn =
  forM_ [1 .. 2000 :: Int] $ \delayMicros -> do
    -- Abandon an explicit transaction for real (the owning thread dies), so the
    -- connection ends up owing a ROLLBACK before its next command.
    withAsync (withTransaction conn $ execute_ conn [sql|SELECT pg_sleep(2)|]) $ \victim ->
      threadDelay 5_000 >> cancel victim

    -- Try to resolve the owed ROLLBACK ourselves, interrupting across the swept
    -- delay (without killing this thread -- `timeout` doesn't) to try to land
    -- exactly while reading the ROLLBACK's own reply: the window the bug lived in.
    _ <- timeout delayMicros (query1 conn [sql|SELECT 1|] :: IO (Only Int))

    withAsync (timeout (3 * 1000_000) (query1 conn [sql|SELECT 2|] :: IO (Only Int))) $ \probe -> do
      -- We (the same thread that may have been left stuck above) retry, which is
      -- what actually resolves any pending state, exactly like a real caller
      -- retrying after a timeout would.
      query1 conn [sql|SELECT 1|] `shouldReturn` (Only (1 :: Int))
      -- Meanwhile, `probe` -- a genuinely different thread -- must never have
      -- crashed, and must eventually succeed too.
      wait probe `shouldReturn` Just (Only (2 :: Int))

data SyncBoom = SyncBoom
  deriving (Show)

instance Exception SyncBoom
