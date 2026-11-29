module BasicTestsSpec where

import Control.Monad (forM_, void)
import Data.Text (Text)
import DbUtils
  ( aroundConn,
    irrecoverableErrorWithMsg,
    irrecoverableErrorWithMsgAndStmt,
    pgErrorMustContain,
    withRollback,
  )
import Hpgsql
import Hpgsql.Connection (getParameterStatus)
import Hpgsql.Encoding (FromPgRow (..))
import Hpgsql.Encoding.RowDecoderMonadic (toMonadicRowDecoder)
import Hpgsql.Pipeline (pipelineExec, pipelineExec_, runPipeline)
import Hpgsql.Query (mkQuery, sql, sqlPrep)
import Hpgsql.Transaction (TransactionStatus (..), transactionStatus)
import Hpgsql.Types (Only (..))
import Streaming (Of (..))
import qualified Streaming.Prelude as S
import Test.Hspec

spec :: Spec
spec = do
  aroundConn $ describe "Hpgsql" $ parallel $ do
    it
      "Querying and returning a few rows"
      queryingAndReturningAFewRows
    it
      "Querying and returning a few rows with more than one statement in the same query"
      queryingAndReturningAFewRowsMoreThanOneStatement
    it
      "Querying and returning 0 rows"
      queryingAndReturningZeroRows
    it
      "Querying streaming sum"
      queryingStreamingSum
    it
      "Executing non-rows-returning statement"
      executingCountReturningStatements
    it
      "Executing query string with multiple statements and the last one being a non-rows-returning statement"
      executingMixedRowsAndCountReturningStatements
    it
      "Mismatch in number of columns"
      queryMWithismatchInNumberOfColumns
    it
      "Mismatch in column types"
      queryMWithismatchInTypesOfColumns
    it
      "Query that errors and another successful query after that"
      queryThatErrorsFollowedBySuccessfulQuery
    it
      "Query that errors before returning any rows and another successful query after that"
      queryThatErrorsBeforeReturningAnyRowsFollowedBySuccessfulQuery
    it
      "Applying commands without caring for returned rows/value"
      discardingReturnCountsAndValues
    it
      "Prepared statement - well formed queries"
      wellFormedPreparedStatements
    it
      "Prepared statement - bad result row parser - right number of columns but wrong types throws"
      preparedStatementWrongTypes
    it
      "Prepared statement - bad result row parser - right number of columns but wrong types throws even without returned rows"
      preparedStatementWrongTypesThrowsEvenWithZeroReturnedRows
    it
      "Command counts"
      checkCommandCounts
    it
      "Query transaction status in all transaction states"
      queryTransactionStatusInAllTransactionStates
    it
      "Raise NOTICE then run query"
      raiseNoticeThenRunQuery
    it
      "Changing parameter statuses"
      changeParameterStatus

queryingAndReturningAFewRows :: HPgConnection -> IO ()
queryingAndReturningAFewRows conn =
  forM_ [1 .. 2] $
    const $ do
      queryWith (rowDecoder @(Int, Int)) conn "with nums(v) as (values (37), (49), (-13)) SELECT v, 10 FROM nums" `shouldReturn` [(37, 10), (49, 10), (-13, 10)]
      -- Test the Aplicative and Monad instances of RowDecoderMonadic
      queryMWith ((,) <$> toMonadicRowDecoder (rowDecoder @(Only Int)) <*> toMonadicRowDecoder (rowDecoder @(Only Int))) conn "with nums(v) as (values (37), (49), (-13)) SELECT v, 10 FROM nums" `shouldReturn` [(Only 37, Only 10), (Only 49, Only 10), (Only (-13), Only 10)]
      queryMWith
        ( do
            (f1, f2) <- toMonadicRowDecoder (rowDecoder @(Int, Int))
            Only f3 <- toMonadicRowDecoder (rowDecoder @(Only Int))
            pure (f1, f2, f3)
        )
        conn
        "with nums(v) as (values (37), (49), (-13)) SELECT v, 10, v FROM nums"
        `shouldReturn` [(37, 10, 37), (49, 10, 49), ((-13), 10, (-13))]

queryingAndReturningAFewRowsMoreThanOneStatement :: HPgConnection -> IO ()
queryingAndReturningAFewRowsMoreThanOneStatement conn = do
  queryWith (rowDecoder @(Int, Int)) conn "SELECT 1; SELECT TRUE; with nums(v) as (values (37), (49), (-13)) SELECT v, 10 FROM nums" `shouldReturn` [(37, 10), (49, 10), (-13, 10)]

queryingAndReturningZeroRows :: HPgConnection -> IO ()
queryingAndReturningZeroRows conn =
  forM_ [1 .. 2] $
    const $
      queryWith (rowDecoder @(Only Int)) conn "SELECT * FROM generate_series(1,3) WHERE false" `shouldReturn` []

queryingStreamingSum :: HPgConnection -> IO ()
queryingStreamingSum conn = do
  res <- querySWith (rowDecoder @(Only Int)) conn "SELECT * FROM generate_series(1,10000)"
  S.sum_ (S.map fromOnly res) `shouldReturn` ((1 + 10000) * 5000)

executingCountReturningStatements :: HPgConnection -> IO ()
executingCountReturningStatements conn = withRollback conn $ do
  void $ execute conn "CREATE TABLE xyz();"
  void $ execute conn "DROP TABLE xyz;"

executingMixedRowsAndCountReturningStatements :: HPgConnection -> IO ()
executingMixedRowsAndCountReturningStatements conn = withRollback conn $ do
  results <- runPipeline conn $ traverse pipelineExec ["SELECT 1", "CREATE TABLE xyz();", "DELETE FROM xyz;"]
  sequenceA results `shouldReturn` [1, 0, 0]
  execute_ conn "DROP TABLE xyz;"

queryMWithismatchInNumberOfColumns :: HPgConnection -> IO ()
queryMWithismatchInNumberOfColumns conn = do
  queryWith (rowDecoder @(Bool, Bool)) conn "select 1, 2, 3"
    `shouldThrow` pgErrorMustContain "select 1, 2, 3" [(ErrorCode, "08P01"), (ErrorHumanReadableMsg, "bind message has 2 result formats but query has 3 columns")]
  queryMWith (toMonadicRowDecoder $ rowDecoder @(Bool, Bool)) conn "select 1, 2, 3"
    `shouldThrow` irrecoverableErrorWithMsgAndStmt "select 1, 2, 3" "Query result column types do not match expected column types"
  queryWith (rowDecoder @(Int, Int, Int, String)) conn "select 1, 2, 3"
    `shouldThrow` pgErrorMustContain "select 1, 2, 3" [(ErrorCode, "08P01"), (ErrorHumanReadableMsg, "bind message has 4 result formats but query has 3 columns")]
  queryMWith (toMonadicRowDecoder $ rowDecoder @(Int, Int, Int, String)) conn "select 1, 2, 3"
    `shouldThrow` irrecoverableErrorWithMsgAndStmt "select 1, 2, 3" "More columns expected by the row parser than found in query results. Expected 4 but got 3"

  -- When fetching more columns than expected
  queryWith (rowDecoder @(Only Int)) conn "select 1, 2"
    `shouldThrow` irrecoverableErrorWithMsg
      "Query result contains 2 columns but row parser expected 1"
  queryMWith
    (toMonadicRowDecoder $ rowDecoder @(Only Int))
    conn
    "select 1, 2"
    `shouldThrow` irrecoverableErrorWithMsg "User-supplied row decoder succeeded in decoding bytes from PostgreSQL's response, but it either decoded fewer or more bytes than it should have given each individual row"

queryMWithismatchInTypesOfColumns :: HPgConnection -> IO ()
queryMWithismatchInTypesOfColumns conn = do
  queryWith (rowDecoder @(Bool, Bool)) conn "select 1, 2"
    `shouldThrow` irrecoverableErrorWithMsg "Query result column types do not match expected column types"
  queryMWith (toMonadicRowDecoder $ rowDecoder @(Bool, Bool)) conn "select 1, 2"
    `shouldThrow` irrecoverableErrorWithMsg "Query result column types do not match expected column types"

queryThatErrorsFollowedBySuccessfulQuery :: HPgConnection -> IO ()
queryThatErrorsFollowedBySuccessfulQuery conn = do
  -- TODO: Test empty query string
  queryWith (rowDecoder @(Only Bool)) conn "select 1/(x - 2) > 0 from generate_series(1,2) subq(x)"
    `shouldThrow` pgErrorMustContain "select 1/(x - 2) > 0 from generate_series(1,2) subq(x)" [(ErrorCode, "22012"), (ErrorHumanReadableMsg, "division by zero")]
  queryWith (rowDecoder @(Only Bool)) conn "select FALSE from generate_series(1,2) subq(x)"
    `shouldReturn` [Only False, Only False]

queryThatErrorsBeforeReturningAnyRowsFollowedBySuccessfulQuery :: HPgConnection -> IO ()
queryThatErrorsBeforeReturningAnyRowsFollowedBySuccessfulQuery conn = do
  queryWith (rowDecoder @(Only Bool)) conn "select 1/0"
    `shouldThrow` pgErrorMustContain "select 1/0" [(ErrorCode, "22012"), (ErrorHumanReadableMsg, "division by zero")]
  queryWith (rowDecoder @(Only Bool)) conn "select FALSE from generate_series(1,2) subq(x)"
    `shouldReturn` [Only False, Only False]

discardingReturnCountsAndValues :: HPgConnection -> IO ()
discardingReturnCountsAndValues conn = withRollback conn $ do
  runPipeline conn (traverse pipelineExec_ ["CREATE TABLE xx(id serial primary key, name text)", "SELECT * FROM generate_series(1,10000)"]) >>= sequence_
  runPipeline conn (traverse pipelineExec_ ["SELECT * FROM generate_series(1,10000)", "INSERT INTO xx(name) values ('test'), ('abc')"]) >>= sequence_
  execute_ conn "DROP TABLE xx;"

wellFormedPreparedStatements :: HPgConnection -> IO ()
wellFormedPreparedStatements conn = withRollback conn $ do
  runPipeline conn (traverse pipelineExec_ ["CREATE TABLE xx(num int)", "CREATE TABLE yy()", "INSERT INTO xx (num) SELECT * FROM generate_series(1,10)"]) >>= sequence_
  queryWith (rowDecoder @(Only Int)) conn "SELECT COUNT(*) FROM xx WHERE num IN (8, 9)" `shouldReturn` [Only 2]
  queryWith (rowDecoder @(Only Int)) conn (mkQuery "SELECT COUNT(*) FROM xx WHERE num BETWEEN $1 AND $2" (1 :: Int, 5 :: Int)) `shouldReturn` [Only 5]
  queryWith (rowDecoder @(Only Int)) conn "SELECT * FROM xx WHERE num < 0" `shouldReturn` []
  execute_ conn "DROP TABLE xx;"

preparedStatementWrongTypes :: HPgConnection -> IO ()
preparedStatementWrongTypes conn = do
  queryWith (rowDecoder @(Int, Text)) conn [sqlPrep|SELECT 1, 2|] `shouldThrow` irrecoverableErrorWithMsg "Query result column types do not match expected column types"
  queryMWith (toMonadicRowDecoder $ rowDecoder @(Int, Text)) conn [sqlPrep|SELECT 1, 2|] `shouldThrow` irrecoverableErrorWithMsg "Query result column types do not match expected column types"

preparedStatementWrongTypesThrowsEvenWithZeroReturnedRows :: HPgConnection -> IO ()
preparedStatementWrongTypesThrowsEvenWithZeroReturnedRows conn = do
  queryWith (rowDecoder @(Int, Text)) conn [sqlPrep|SELECT 1, 2 WHERE FALSE -- No rows still throws|] `shouldThrow` irrecoverableErrorWithMsg "Query result column types do not match expected column types"
  -- Monadic Row Decoder doesn't check types per query; it checks them per field per row. This
  -- is because a monadic row decoder can change how it decodes a field depending on the values.
  queryMWith (toMonadicRowDecoder $ rowDecoder @(Int, Text)) conn [sqlPrep|SELECT 1, 2 WHERE FALSE|] `shouldReturn` []

checkCommandCounts :: HPgConnection -> IO ()
checkCommandCounts conn = withRollback conn $ do
  execute_ conn "CREATE TABLE xx(id serial primary key, val int);"
  execute conn "INSERT INTO xx(val) select * from generate_series(1,100)" `shouldReturn` 100
  execute conn "UPDATE xx SET val=val+1" `shouldReturn` 100
  execute conn "DELETE FROM xx WHERE val > 2" `shouldReturn` 99
  execute conn "DELETE FROM xx" `shouldReturn` 1
  execute conn "DROP TABLE xx;" `shouldReturn` 0

queryTransactionStatusInAllTransactionStates :: HPgConnection -> IO ()
queryTransactionStatusInAllTransactionStates conn = do
  -- First a nice case
  transactionStatus conn `shouldReturn` TransIdle
  execute_ conn "BEGIN"
  transactionStatus conn `shouldReturn` TransInTrans
  execute_ conn "COMMIT"
  transactionStatus conn `shouldReturn` TransIdle

  -- Now a failure
  execute_ conn "BEGIN"
  transactionStatus conn `shouldReturn` TransInTrans
  execute_ conn "SELECT 1/0" `shouldThrow` pgErrorMustContain "SELECT 1/0" []
  transactionStatus conn `shouldReturn` TransInError
  execute_ conn "ROLLBACK"
  transactionStatus conn `shouldReturn` TransIdle

raiseNoticeThenRunQuery :: HPgConnection -> IO ()
raiseNoticeThenRunQuery conn = do
  execute_ conn "DO $$ BEGIN\nRAISE NOTICE 'test1'; RAISE NOTICE 'test2';\nEND;\n$$;"
  queryWith (rowDecoder @(Only Bool)) conn "select FALSE from generate_series(1,2) subq(x)"
    `shouldReturn` [Only False, Only False]

changeParameterStatus :: HPgConnection -> IO ()
changeParameterStatus conn = do
  getParameterStatus conn "standard_conforming_strings" `shouldReturn` Just "on"
  execute_ conn "SET standard_conforming_strings to off"
  getParameterStatus conn "standard_conforming_strings" `shouldReturn` Just "off"
  execute_ conn "SET standard_conforming_strings to on"
  getParameterStatus conn "standard_conforming_strings" `shouldReturn` Just "on"
