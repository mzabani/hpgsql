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

  aroundConn $ describe "Unresolved PG types" $ do
    it "sqlPrep throws when PG types cannot be resolved" $ \conn -> do
      -- we use a hash of query text and type OIDs for prepared statements' names.
      -- When PG types can't be resolved by hpgsql (typically because they're not in
      -- the TypeInfo cache), the hashes could collide for different SQL statements
      -- with same text but different PG types involved.
      -- This could cause postgres to throw errors at best, or nasty corruption at
      -- worse when running with arguments of different types but same sizes.
      -- So we made a choice to throw in that case, explicitly.
      -- That should be alright because this exception still requires:
      -- - Users not to refresh the typeInfo cache when connecting, which is not the default.
      -- - Users not to call refreshTypeInfoCache themselves when using a non-default option.
      -- - Users to ignore the many docs saying that stuff breaks when you do that.
      -- - Users using custom types and prepared statements together.
      (query1 conn [sqlPrep|SELECT #{UntypedTxt "hello"}|] :: IO (Only Text))
        `shouldThrow` irrecoverableErrorWithMsgAndStmt "SELECT $1" "There are unknown PG type OIDs as query arguments"

    it "sql (non-prepared) is unaffected by unknown types" $ \conn -> do
      query1 conn [sql|SELECT #{UntypedTxt "hello"}|] `shouldReturn` Only ("hello" :: Text)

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

    -- Postgres's extended-query `Parse` creates a SESSION-scoped prepared statement
    -- that is NOT undone by a later error in the same pipeline, nor by a transaction
    -- ROLLBACK -- not even for the exact statement whose own Bind/Execute is what
    -- failed. Verified directly against `pg_prepared_statements`. This is why it's
    -- correct for hpgsql to record a statement as "prepared" in its local cache the
    -- moment `ParseComplete` is received, without waiting to see whether that
    -- statement (or a later one in the same pipeline/transaction) ultimately succeeds.
    it "a later pipeline statement's failure, or a transaction ROLLBACK, does not undo an earlier successful Parse" $ \conn -> do
      Only countBefore <- query1 conn [sql|SELECT count(*) FROM pg_prepared_statements|] :: IO (Only Int)
      (getR1, getR2) <- runPipeline conn $ (,) <$> pipeline [sqlPrep|SELECT 1|] <*> pipeline [sqlPrep|SELECT 1/0|]
      ((,) <$> getR1 <*> getR2 :: IO ([Only Int], [Only Int]))
        `shouldThrow` pgErrorMustContain "SELECT 1/0" [(ErrorCode, "22012")]
      Only countAfterPipeline <- query1 conn [sql|SELECT count(*) FROM pg_prepared_statements|] :: IO (Only Int)
      countAfterPipeline `shouldBe` countBefore + 2
      -- Both are still genuinely usable afterwards, not merely present:
      query1 conn [sqlPrep|SELECT 1|] `shouldReturn` Only (1 :: Int)
      (query1 conn [sqlPrep|SELECT 1/0|] :: IO (Only Int))
        `shouldThrow` pgErrorMustContain "SELECT 1/0" [(ErrorCode, "22012")]

      -- Same, but inside an explicit transaction that gets ROLLBACK'd:
      withRollback conn $ do
        query1 conn [sqlPrep|SELECT 2|] `shouldReturn` Only (2 :: Int)
        execute_ conn "SELECT 1/0" `shouldThrow` pgErrorMustContain "SELECT 1/0" [(ErrorCode, "22012")]
      Only countAfterRollback <- query1 conn [sql|SELECT count(*) FROM pg_prepared_statements|] :: IO (Only Int)
      countAfterRollback `shouldBe` countAfterPipeline + 1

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
