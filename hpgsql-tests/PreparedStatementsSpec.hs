module PreparedStatementsSpec where

import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (cancel, withAsync)
import Control.Exception.Safe (SomeException, try)
import Control.Monad (forM_)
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
import Hpgsql.Pipeline (pipeline, pipelineExec_, runPipeline)
import Hpgsql.Query (breakQueryIntoStatements, escapeIdentifier, mkQuery, nonPreparedStatement, preparedStatement, sql, sqlPrep, vALUES)
import Hpgsql.Types (Only (..))
import System.Timeout (timeout)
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
      -- `preparedGenericSelect` helper below), to make sure hpgsql correctly accounts for
      -- different parameter types instead of reusing a prepared statement that was
      -- actually Parsed for a different type:
      query1 conn (preparedGenericSelect (1 :: Int)) `shouldReturn` Only (1 :: Int)
      query1 conn (preparedGenericSelect ("hello" :: Text)) `shouldReturn` Only ("hello" :: Text)

      -- A different same query text (via `genericSelect2`, kept textually distinct from
      -- `preparedGenericSelect` above so the two scenarios don't collide with each other), this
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

    it "Exercise resetConnectionState interruption safety" $ \conn ->
      forM_ [1 .. 2_000 :: Int] $ \i -> do
        query1 conn (preparedGenericSelect (1 :: Int)) `shouldReturn` Only (1 :: Int)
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
          $ \a -> threadDelay i >> cancel a
        -- The same prepared statement (just different args) should still work.
        -- If hpgsql isn't very careful about clearing its own internal prepared stmt
        -- names cache at the right time, it would fail here.
        query1 conn (preparedGenericSelect (2 :: Int)) `shouldReturn` Only (2 :: Int)

-- Reports `toTypeOid = \_ -> Nothing`, same as the public
-- `untypedFieldEncoder`/`compositeTypeEncoder` APIs, to let Postgres infer the type.
newtype UntypedTxt = UntypedTxt Text

instance ToPgField UntypedTxt where
  fieldEncoder = FieldEncoder {toTypeOid = \_ -> Nothing, toPgField = \encCtx (UntypedTxt t) -> fieldEncoder.toPgField encCtx t}

preparedGenericSelect :: (ToPgField a) => a -> Query
preparedGenericSelect x = [sqlPrep|SELECT #{x}|]

genericSelect2 :: (ToPgField a) => a -> Query
genericSelect2 x = [sqlPrep|SELECT #{x} AS v|]

assertIsPreparedPropagation :: Query -> IO ()
assertIsPreparedPropagation q = do
  let stmts = NE.toList $ breakQueryIntoStatements q
  mapM_ (\s -> isJust s.preparedStmtHash `shouldBe` q.isPrepared) stmts
