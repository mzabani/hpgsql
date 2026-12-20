module PreparedStatementsSpec where

import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (cancel, withAsync)
import Control.Exception.Safe (SomeException, fromException, try)
import Control.Monad (forM, forM_, replicateM)
import Data.Int (Int32)
import qualified Data.List.NonEmpty as NE
import Data.Maybe (isJust)
import Data.Text (Text)
import DbUtils (aroundConn, irrecoverableErrorWithMsg, irrecoverableErrorWithMsgAndStmt, pgErrorMustContain, withRollback)
import GHC.Float (castFloatToWord32)
import Hpgsql (ErrorDetail (..), HPgConnection, PostgresError, execute_, query, query1)
import Hpgsql.Connection (ResetConnectionOpts (..), resetConnectionState)
import Hpgsql.Encoding (FieldEncoder (..), ToPgField (..), rowDecoder)
import Hpgsql.Internal.InternalTypes (Query (..), SingleQuery (..))
import Hpgsql.Pipeline (pipeline, runPipeline)
import Hpgsql.Query (breakQueryIntoStatements, escapeIdentifier, mkQuery, nonPreparedStatement, preparedStatement, sql, sqlPrep, vALUES)
import Hpgsql.Types (Only (..))
import Test.Hspec

spec :: Spec
spec = do
  describe "isPrepared flag" $ do
    it "sql quasiquoter, vALUES, escapeIdentifier, and preparedness under concatenation" $ do
      let sqlQuery = [sql|SELECT 1|]
          valuesQuery = vALUES [(1 :: Int, True)]
          identQuery = escapeIdentifier "my_table"
      sqlQuery.isPrepared `shouldBe` False
      valuesQuery.isPrepared `shouldBe` False
      identQuery.isPrepared `shouldBe` False
      ([sqlPrep|INSERT INTO x ^{valuesQuery}|]).isPrepared `shouldBe` True
      ([sqlPrep|SELECT * FROM ^{identQuery};|]).isPrepared `shouldBe` True

    it "preparedStatement sets isPrepared to True" $ do
      let q = [sql|SELECT 1|]
      q.isPrepared `shouldBe` False
      (preparedStatement q).isPrepared `shouldBe` True

    it "nonPreparedStatement sets isPrepared to False" $ do
      let q = preparedStatement [sql|SELECT 1|]
      q.isPrepared `shouldBe` True
      (nonPreparedStatement q).isPrepared `shouldBe` False

    it "breakQueryIntoStatements preserves isPrepared = False" $ do
      let q = [sql|SELECT 1; SELECT 2; SELECT 3|]
      q.isPrepared `shouldBe` False
      assertIsPreparedPropagation q

    it "breakQueryIntoStatements preserves isPrepared = True" $ do
      let q = preparedStatement [sql|SELECT 1; SELECT 2; SELECT 3|]
      q.isPrepared `shouldBe` True
      assertIsPreparedPropagation q

  -- `untypedFieldEncoder`/`compositeTypeEncoder`-style encoders (deliberately `toTypeOid =
  -- \_ -> Nothing`, to let Postgres infer the type) can no longer silently collide across
  -- different types at the same prepared query shape: computing a prepared statement's name
  -- now requires every parameter's OID to be resolvable, and raises a clear,
  -- `IrrecoverableHpgsqlError` up front (naming the offending statement) instead of a hash
  -- collision -- or the confusing low-level protocol errors/silent corruption that collision
  -- used to cause. Non-prepared (`sql`) queries are untouched: `preparedStmtHash` is `Nothing`
  -- for those regardless, so the OID-resolvability check never runs for them.
  aroundConn $ describe "Unresolved-OID encoders (untypedFieldEncoder-style)" $ do
    it "sqlPrep raises a clear error up front instead of silently colliding/corrupting" $ \conn -> do
      (query1 conn [sqlPrep|SELECT #{UntypedTxt "hello"}|] :: IO (Only Text))
        `shouldThrow` irrecoverableErrorWithMsgAndStmt "SELECT $1" "unknown PG type OIDs"

    it "sql (non-prepared) is unaffected by the OID-resolvability check" $ \conn -> do
      query1 conn [sql|SELECT #{UntypedTxt "hello"}|] `shouldReturn` Only ("hello" :: Text)

    -- `runPipelineInternal` used to short-circuit entirely for an empty `Pipeline` (one
    -- reducing to zero actual `SingleQuery`s, e.g. built from `pure x` alone, with no
    -- `pipeline`/`pipelineExec` calls combined in): `case mQueries of Nothing -> pure $ run
    -- conn []; ...`. That short-circuit got dropped while threading `sendPipeline`'s new
    -- `mkQueryStateAndMsgs` callback through: `sendPipeline` is now called unconditionally
    -- with `numQueriesToSend = 0`, which still sends a bare `Sync` message over the wire
    -- (nothing stops `[SomeMessage Sync]` from being the sole outgoing message). The
    -- resulting `ReadyForQuery` response has no `QueryId` to be associated with (since
    -- `currentPipeline` is `[]`), so it's left unconsumed on the socket and corrupts the
    -- very next operation on the connection.
    it "REGRESSION: an empty pipeline (zero real queries) leaves the connection unusable for the next query" $ \conn -> do
      runPipeline conn (pure (42 :: Int)) `shouldReturn` 42
      execute_ conn "SELECT 1"
        `shouldThrow` irrecoverableErrorWithMsg "Could not parse postgres message with ident char 'Z'"

  aroundConn $ describe "Running prepared queries" $ do
    it "Prepared query without arguments running twice in the same pipeline for the first time" $ \conn -> forM_ [1, 2 :: Int] $ const $ do
      (l1, l2) <- runPipeline conn $ (,) <$> pipeline [sqlPrep|SELECT 42|] <*> pipeline [sqlPrep|SELECT 42|]
      l1 `shouldReturn` [Only (42 :: Int)]
      l2 `shouldReturn` [Only (42 :: Int)]

    it "Prepared query with arguments returns correct row" $ \conn -> forM_ [1, 2 :: Int] $ const $ do
      let x = 10 :: Int
          y = 32 :: Int
      query conn [sqlPrep|SELECT #{x} + #{y}|] `shouldReturn` [Only (42 :: Int)]
      withRollback conn $ do
        query conn [sql|SELECT #{y} + #{x}|] `shouldReturn` [Only (42 :: Int)]
        query conn [sqlPrep|SELECT #{y} + #{x}|] `shouldReturn` [Only (42 :: Int)]
      query conn [sqlPrep|SELECT #{4 :: Int} + #{y}|] `shouldReturn` [Only (36 :: Int)]
      query conn [sql|SELECT #{4 :: Int} + #{y}|] `shouldReturn` [Only (36 :: Int)]

      -- Same query text, different param type ("SELECT #{...}" renders as literally
      -- "SELECT $1" no matter what type is interpolated, via the polymorphic
      -- `genericSelect` helper below), to make sure hpgsql correctly accounts for
      -- different parameter types instead of reusing a prepared statement that was
      -- actually Parsed for a different type:
      query1 conn (genericSelect (1 :: Int)) `shouldReturn` Only (1 :: Int)
      query1 conn (genericSelect ("hello" :: Text)) `shouldReturn` Only ("hello" :: Text)

      -- A different same query text (via `genericSelect2`, kept textually distinct from
      -- `genericSelect` above so the two scenarios don't collide with each other), this
      -- time with two *same-byte-width* types (Int32 and Float are both 4 bytes): if
      -- types aren't properly accounted for, there isn't even a size mismatch to raise
      -- an error on, so the second call's Float bytes get silently reinterpreted as an
      -- Int32 (the IEEE-754 bit pattern of 1.5):
      query1 conn (genericSelect2 (5 :: Int32)) `shouldReturn` Only (5 :: Int32)
      query1 conn (genericSelect2 (1.5 :: Float))
        -- `shouldReturn` Only (fromIntegral (castFloatToWord32 1.5) :: Int32)
        `shouldReturn` Only (1.5 :: Float)

      -- Same query text can even collide with itself inside a single multi-statement
      -- query: breakQueryIntoStatements renumbers placeholders back to $1 for every
      -- sub-statement, and every non-final sub-statement's text includes its trailing
      -- semicolon, so substatements 1 and 2 below are both literally "SELECT $1;"
      -- regardless of the Haskell-level type interpolated into each:
      let intVal = 1 :: Int
          textVal = "hello" :: Text
      query conn [sqlPrep|SELECT #{intVal};SELECT #{textVal};SELECT 1|]
        `shouldReturn` [Only (1 :: Int)]
      -- `shouldThrow` pgErrorMustContain "SELECT $1;" [(ErrorCode, "08P01")]

      -- Same query shape with explicit dollar-numbered placeholders written out of
      -- textual order ("$2" appears before "$1"): the parameter *number* must still
      -- determine which supplied value binds to which placeholder, not the order the
      -- placeholders are written in the SQL text:
      let p = (10 :: Int, 20 :: Int)
      query conn (preparedStatement (mkQuery "SELECT $1,$2" p)) `shouldReturn` [(10, 20) :: (Int, Int)]
      query conn (preparedStatement (mkQuery "SELECT $2,$1" p)) `shouldReturn` [(20, 10) :: (Int, Int)]

    it "resetConnectionState's deallocatePreparedStmts=True clears internal prepared statements cache" $ \conn -> do
      query1 conn (genericSelect (1 :: Int)) `shouldReturn` Only (1 :: Int)
      resetConnectionState
        conn
        ( Just
            ResetConnectionOpts
              { closeAllCursors = True,
                resetAll = True,
                resetRole = True,
                deallocatePreparedStmts = True,
                unlistenAll = True,
                releaseAdvisoryLocks = True,
                discardTempTables = True,
                discardSequences = True,
                checkTransactionState = True
              }
        )
      query1 conn (genericSelect (2 :: Int)) `shouldReturn` Only (2 :: Int)

    -- `resetConnectionState`'s cache-clearing calls (`clearInternalNotificationQueue`,
    -- `clearInternalPreparedStmtsCache`) are plain, unprotected statements that run
    -- \*after* the interruptible network round-trip (`runPipeline conn (...) >>= sequence_`)
    -- that actually sends "DEALLOCATE ALL; DISCARD PLANS;" to the server -- there's no
    -- `mask`/`bracket`/`finally` tying them together. An async exception (e.g. a
    -- `timeout`, or another thread cancelling this one) landing after the server has
    -- processed the SQL but before these calls run leaves the exact same desync this
    -- commit just fixed: the server has forgotten the prepared statements, but hpgsql's
    -- local cache still believes they exist. The exact delay that lands in this window
    -- is machine/load-dependent, so we sweep a range and only require that the known
    -- failure mode (26000 "prepared statement ... does not exist") shows up at least once.
    it "GAP: interrupting resetConnectionState mid-flight can leave the local prepared-statement cache stale" $ \conn -> do
      let isStaleCacheError (Left e) = maybe False (pgErrorMustContain "SELECT $1" [(ErrorCode, "26000")]) (fromException e)
          isStaleCacheError (Right (Only (_ :: Int))) = False
          oneSweep = do
            results <- forM [1 .. 400 :: Int] $ \i -> try @_ @SomeException $ do
              let delayUs = i * 5
              query1 conn (genericSelect (1 :: Int)) `shouldReturn` Only (1 :: Int)
              withAsync
                ( resetConnectionState
                    conn
                    ( Just
                        ResetConnectionOpts
                          { closeAllCursors = True,
                            resetAll = True,
                            resetRole = True,
                            deallocatePreparedStmts = True,
                            unlistenAll = True,
                            releaseAdvisoryLocks = True,
                            discardTempTables = True,
                            discardSequences = True,
                            checkTransactionState = True
                          }
                    )
                )
                $ \a -> threadDelay delayUs >> cancel a
              query1 conn (genericSelect (2 :: Int)) :: IO (Only Int)
            pure $ any isStaleCacheError results
      -- The exact delay that lands in the vulnerable window varies by machine/load,
      -- so retry the whole sweep a few times before giving up.
      foundIt <- or <$> replicateM 5 oneSweep
      foundIt `shouldBe` True

-- Reports `toTypeOid = \_ -> Nothing`, same as the public
-- `untypedFieldEncoder`/`compositeTypeEncoder` APIs, to let Postgres infer the type.
newtype UntypedTxt = UntypedTxt Text

instance ToPgField UntypedTxt where
  fieldEncoder = FieldEncoder {toTypeOid = \_ -> Nothing, toPgField = \encCtx (UntypedTxt t) -> fieldEncoder.toPgField encCtx t}

genericSelect :: (ToPgField a) => a -> Query
genericSelect x = [sqlPrep|SELECT #{x}|]

genericSelect2 :: (ToPgField a) => a -> Query
genericSelect2 x = [sqlPrep|SELECT #{x} AS v|]

assertIsPreparedPropagation :: Query -> IO ()
assertIsPreparedPropagation q = do
  let stmts = NE.toList $ breakQueryIntoStatements q
  mapM_ (\s -> isJust s.preparedStmtHash `shouldBe` q.isPrepared) stmts
