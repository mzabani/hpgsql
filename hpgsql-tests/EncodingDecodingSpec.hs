module EncodingDecodingSpec where

import Control.Applicative ((<|>))
import Control.Monad (join, void, when)
import Control.Monad.IO.Class (liftIO)
import qualified Data.Aeson as Aeson
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Builder as BSBuilder
import qualified Data.ByteString.Builder.Extra as BSBuilder
import qualified Data.ByteString.Lazy as LBS
import Data.CaseInsensitive (CI)
import qualified Data.CaseInsensitive as CI
import Data.Char (chr)
import Data.Functor ((<&>))
import Data.Functor.Contravariant (contramap)
import Data.Int (Int16, Int32, Int64, Int8)
import qualified Data.List as List
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust, isNothing)
import Data.Ratio ((%))
import Data.Scientific (Scientific, scientific)
import Data.String (fromString)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as TE
import qualified Data.Text.Lazy as LT
import Data.Time (Day, DiffTime, LocalTime (..), NominalDiffTime, TimeOfDay, UTCTime (..), ZonedTime (..), fromGregorian, picosecondsToDiffTime, secondsToDiffTime, timeOfDayToTime, timeToTimeOfDay)
import Data.Time.Format.ISO8601 (iso8601Show)
import Data.Time.LocalTime (CalendarDiffTime (..), zonedTimeToUTC)
import Data.UUID.Types (UUID)
import qualified Data.UUID.Types as UUID
import Data.Vector (Vector)
import qualified Data.Vector as Vector
import Data.Word (Word16, Word32, Word8)
import DbUtils
  ( aroundConn,
    irrecoverableErrorWithMsg,
    irrecoverableErrorWithMsgAndStmt,
    testConnInfo,
    withRollback,
  )
import Debug.Trace
import GHC.Float (float2Double)
import GHC.Generics (Generic)
import Hedgehog (PropertyT, annotateShow, (===))
import qualified Hedgehog as Gen
import qualified Hedgehog.Gen as Gen
import qualified Hedgehog.Range as Gen
import Hpgsql
import Hpgsql.Builder
import qualified Hpgsql.Builder as Builder
import Hpgsql.Connection (ConnectOpts (..), connect, connectOpts, defaultConnectOpts, refreshTypeInfoCache, withConnectionOpts)
import Hpgsql.Encoding (EncodingContext (..), FieldDecoder (..), FieldEncoder (..), FieldInfo (..), FromPgField (..), FromPgRow (..), LowerCasedPgEnum (..), RowDecoder, RowEncoder (..), ToPgField (..), ToPgRow (..), arrayField, compositeTypeDecoder, compositeTypeEncoder, failSingleFieldRowDecoder, nullableField, rawBytesFieldDecoder, singleField, typeFieldDecoder, typeFieldEncoder, typeMustBeNamed, typeOidWithName)
import qualified Hpgsql.Internal.PinnedByteArray as PBA
import Hpgsql.Pipeline (pipeline, pipeline1, pipeline1With, pipelineSWithFI, pipelineWith, pipelineWithFI, runPipeline)
import Hpgsql.Query (escapeIdentifier, mkQuery, sql, vALUES)
import Hpgsql.Time (Unbounded (..))
import Hpgsql.TypeInfo (Oid (..), boolOid, dateOid, int4Oid, textOid)
import Hpgsql.Types (Only (..), PGArray (..), PgJson)
import Numeric (showHex)
import Test.Hspec
import Test.Hspec.Hedgehog (hedgehog)
import TestUtils (genJsonValue)

spec :: Spec
spec = parallel $ do
  describe "Encoding and decoding" $ do
    aroundConn $ do
      it
        "Values round-trip"
        valuesRoundTrip
      it
        "bytea values round-trip"
        byteaValuesRoundTrip
      it
        "Date types round-trip"
        dateAndTimestampTzRoundTrip
      it
        "Numeric values round-trip"
        numericValuesRoundTrip
      it
        "Numeric values round-trip even when result types are larger"
        numericValuesRoundTripEvenWhenTargetTypesAreLarger
      it
        "Numeric extreme values round-trip"
        numericExtremeValuesRoundTrip
      it
        "Rational values round-trip"
        rationalValuesRoundTrip
      it
        "Scientific values round-trip with a correct scale()"
        scientificValuesRoundTripWithVariedScale
      it
        "Json values round-trip"
        jsonValuesRoundTrip
      it
        "Date decoding"
        dateDecoding
      it
        "Date encoding"
        dateEncoding
      it
        "Timestamp decoding"
        timestampDecoding
      it
        "Timestamp encoding"
        timestampEncoding
      it
        "Less usual types"
        lessUsualTypes
      it
        "bytea text decoding"
        byteaTextDecoding
      it
        "Date and timestamp text decoding"
        dateAndTimestampTextDecoding
      it
        "Numeric text decoding"
        numericTextDecoding
      it
        "Numeric text decoding with larger result types"
        numericTextDecodingLargerTypes
      it
        "Numeric extreme text decoding"
        numericExtremeTextDecoding
      it
        "Oid text decoding"
        oidTextDecoding
      it
        "Char text decoding"
        charTextDecoding
      it
        "UUID values round-trip"
        uuidRoundTrip
      it
        "UUID text decoding"
        uuidTextDecoding
      it
        "CI Text values round-trip"
        ciTextRoundTrip
      it
        "CI Text text decoding"
        ciTextTextDecoding
      it
        "Text values round-trip"
        textRoundTrip
      it
        "Text text decoding"
        textTextDecoding
      it
        "TimeOfDay values round-trip"
        timeOfDayRoundTrip
      it
        "LocalTime values round-trip"
        localTimeRoundTrip
      it
        "TimeOfDay text decoding"
        timeOfDayTextDecoding
      it
        "LocalTime text decoding"
        localTimeTextDecoding
      it
        "ZonedTime text decoding"
        zonedTimeTextDecoding
      it
        "Json text decoding"
        jsonTextDecoding
      it
        "Values type round-trip"
        valuesTypeRoundTrip
      it
        "Domain types decode into larger Haskell types"
        domainTypesDecodeIntoLargerHaskellTypes
      it
        "FieldInfo-based row decoders and our *FI methods"
        fieldInfosRowDecoder
  aroundConn $ describe "Custom types" $ do
    it "Composite type" queryCompositeType
    it
      "Querying array types"
      queryArrayTypes
    it
      "Querying enum types"
      queryEnumTypes
    it
      "FieldDecoder Semigroup tries first then falls back"
      fieldDecoderSemigroup
    it
      "Generically derived types"
      queryGenericallyDerivedTypes
    it
      "Generically derived types round-trip"
      queryGenericallyDerivedTypesRoundTrip
  it
    "0-columns results can be decoded"
    zeroColumnsResults

zeroColumnsResults :: IO ()
zeroColumnsResults = do
  hpgsqlConnInfo <- testConnInfo
  -- This test is important to test the "slow" decoding path of `decodeDataRow`
  -- in BinarySerializer.hs. The number of rows needs to be a bit large
  -- and the recvChunkSize pretty small for that code path to be exercised,
  -- as per some debug printing.
  withConnectionOpts defaultConnectOpts {recvChunkSize = 5} hpgsqlConnInfo 10 $ \conn -> do
    execute conn "SELECT FROM generate_series(1,601)" `shouldReturn` 601

valuesRoundTrip :: HPgConnection -> IO ()
valuesRoundTrip conn = do
  let row = ((-49) :: Int, False :: Bool, 2 :: Int16, 3 :: Int32, fromGregorian 1900 02 28, 42 :: Int64, UTCTime (fromGregorian 1999 12 31) 0, '意' :: Char, '&' :: Char, CalendarDiffTime 3 86403, Nothing :: Maybe Bool)
  queryWith rowDecoder conn (mkQuery "SELECT $1, $2, $3, $4, $5, $6, $7, $8, $9, $10, $11" row) `shouldReturn` [row]

byteaValuesRoundTrip :: HPgConnection -> PropertyT IO ()
byteaValuesRoundTrip conn = hedgehog $ do
  let genBs = Gen.bytes (Gen.linear 0 50)
  (b1, b2, b3, b4, b5) <- Gen.forAll $ (,,,,) <$> genBs <*> genBs <*> genBs <*> genBs <*> genBs
  let row = (b1, LBS.fromStrict b1, b2, LBS.fromStrict b2, b3, LBS.fromStrict b3, b4, LBS.fromStrict b4, b5, LBS.fromStrict b5)
  res <- liftIO $ queryWith rowDecoder conn (mkQuery "SELECT $1, $2, $3, $4, $5, $6, $7, $8, $9, $10" row)
  res === [row]

dateAndTimestampTzRoundTrip :: HPgConnection -> PropertyT IO ()
dateAndTimestampTzRoundTrip conn = hedgehog $ do
  -- PG type value limits: https://www.postgresql.org/docs/current/datatype-datetime.html
  yearForDate :: Integer <- Gen.forAll $ Gen.integral (Gen.linear (-4712) 5874896)
  yearForTimetz :: Integer <- Gen.forAll $ Gen.integral (Gen.linear (-4712) 294275)
  month :: Int <- Gen.forAll $ Gen.int $ Gen.linear 1 12
  day :: Int <- Gen.forAll $ Gen.int $ Gen.linear 1 32 -- In case there are some weird calendar dates, go all the way to 32
  timeOfDay :: DiffTime <- Gen.forAll $ fmap (picosecondsToDiffTime . (* 1_000_000)) $ Gen.integral $ Gen.linear 0 86_400_000_000 -- Postgres has microsecond precision, so don't go beyond that
  someIntervalTimeMicros :: Integer <- Gen.forAll $ Gen.integral $ Gen.linear (-100 * 86_400_000_000) (100 * 86_400_000_000) -- +-100 days in microseconds
  someNumberOfMonths :: Integer <- Gen.forAll $ Gen.integral $ Gen.linear (-1000) 1000
  someNominalDiffTimeMicros :: Integer <- Gen.forAll $ Gen.integral $ Gen.linear (-1_000_000_000_000) 1_000_000_000_000
  let date = fromGregorian yearForDate month day
      timetz = UTCTime (fromGregorian yearForTimetz month day) timeOfDay
      someIntervalTime :: NominalDiffTime = realToFrac $ picosecondsToDiffTime (someIntervalTimeMicros * 1_000_000)
      someCalendarDiffTime = CalendarDiffTime someNumberOfMonths someIntervalTime
      someNominalDiffTime :: NominalDiffTime = realToFrac $ picosecondsToDiffTime (someNominalDiffTimeMicros * 1_000_000)
      row = (date, date, timetz, someCalendarDiffTime, Finite timetz, Finite date, someNominalDiffTime)
      rowRes = (date, date, UTCTime (fromGregorian 1900 1 1) 13, UTCTime (fromGregorian 1993 4 15) (11 * 3600 + 49 * 60 + 55 + 0.5), timetz, someCalendarDiffTime, Finite timetz, Finite date, CalendarDiffTime 0 0)
  -- TODO: If we change the server's timezone, does this still round-trip?
  annotateShow someNominalDiffTime
  let (nomSecs, nomRemMicros) = someNominalDiffTimeMicros `quotRem` 1_000_000
  res <- liftIO $ queryWith rowDecoder conn (mkQuery ("SELECT $1, $2, '1900-01-01T00:00:13Z'::timestamptz, '1993-04-15T11:49:55.5Z'::timestamptz, $3, $4, $5, $6, $7 - INTERVAL '" <> fromString (show nomSecs) <> " seconds " <> fromString (show nomRemMicros) <> " microseconds'") row)
  res === [rowRes]

numericValuesRoundTrip :: HPgConnection -> PropertyT IO ()
numericValuesRoundTrip conn = hedgehog $ do
  floatVal :: Float <- Gen.forAll $ Gen.float $ Gen.exponentialFloatFrom 0 (-1e38) 1e38
  floatVal2 :: Float <- Gen.forAll $ Gen.float $ Gen.linearFracFrom 0 (-1e38) 1e38
  doubleVal :: Double <- Gen.forAll $ Gen.double $ Gen.exponentialFloatFrom 0 (-1e308) 1e308
  doubleVal2 :: Double <- Gen.forAll $ Gen.double $ Gen.linearFracFrom 0 (-1e308) 1e308
  integerVal :: Integer <- Gen.forAll $ (*) <$> (fromIntegral @Int64 <$> Gen.enumBounded) <*> (fromIntegral @Int64 <$> Gen.enumBounded)
  let row = (1.521 :: Double, 1.521 :: Double, 1.521 :: Scientific, floatVal, floatVal2, doubleVal, doubleVal2, integerVal)
      rowRes = (1.521 :: Scientific, 1.5 :: Scientific, 1.521 :: Scientific, floatVal, floatVal2, doubleVal, doubleVal2, integerVal)
  res <- liftIO $ queryWith rowDecoder conn (mkQuery "SELECT $1::numeric, $2::numeric(4,1), $3, $4, $5, $6, $7, $8" row)
  res === [rowRes]

numericValuesRoundTripEvenWhenTargetTypesAreLarger :: HPgConnection -> PropertyT IO ()
numericValuesRoundTripEvenWhenTargetTypesAreLarger conn = hedgehog $ do
  floatVal :: Float <- Gen.forAll $ Gen.float $ Gen.exponentialFloatFrom 0 (-1e38) 1e38
  int2Val :: Int16 <- Gen.forAll Gen.enumBounded
  int4Val :: Int32 <- Gen.forAll Gen.enumBounded
  int8Val :: Int64 <- Gen.forAll Gen.enumBounded
  let row = (floatVal, int2Val, int2Val, int2Val, int2Val, int4Val, int4Val, int4Val, int8Val, int8Val)
      rowRes = (float2Double floatVal, fromIntegral int2Val :: Int32, fromIntegral int2Val :: Int64, fromIntegral int2Val :: Integer, fromIntegral int2Val :: Scientific, fromIntegral int4Val :: Int64, fromIntegral int4Val :: Integer, fromIntegral int4Val :: Scientific, fromIntegral int8Val :: Integer, fromIntegral int8Val :: Scientific)
  res <- liftIO $ queryWith rowDecoder conn (mkQuery "SELECT $1, $2, $3, $4, $5, $6, $7, $8, $9, $10" row)
  res === [rowRes]

numericExtremeValuesRoundTrip :: HPgConnection -> IO ()
numericExtremeValuesRoundTrip conn = do
  -- Integer boundary values
  let int16Row = (minBound :: Int16, maxBound :: Int16)
      int32Row = (minBound :: Int32, maxBound :: Int32)
      int64Row = (minBound :: Int64, maxBound :: Int64)
  queryWith rowDecoder conn (mkQuery "SELECT $1, $2" int16Row) `shouldReturn` [int16Row]
  queryWith rowDecoder conn (mkQuery "SELECT $1, $2" int32Row) `shouldReturn` [int32Row]
  queryWith rowDecoder conn (mkQuery "SELECT $1, $2" int64Row) `shouldReturn` [int64Row]
  -- NaN for Float and Double
  [(f :: Float, d :: Double)] <- queryWith rowDecoder conn (mkQuery "SELECT $1, $2" (nanFloat, nanDouble))
  f `shouldSatisfy` isNaN
  d `shouldSatisfy` isNaN
  -- +-Infinity for Float and Double
  let infRow = (posInfFloat, negInfFloat, posInfDouble, negInfDouble)
  queryWith rowDecoder conn (mkQuery "SELECT $1, $2, $3, $4" infRow) `shouldReturn` [infRow]
  -- NaN and +-Infinity encoded as Float, decoded as Double
  [(d1 :: Double, d2 :: Double, d3 :: Double)] <- queryWith rowDecoder conn (mkQuery "SELECT $1, $2, $3" (nanFloat, posInfFloat, negInfFloat))
  d1 `shouldSatisfy` isNaN
  d2 `shouldBe` posInfDouble
  d3 `shouldBe` negInfDouble
  where
    nanFloat = (0 / 0) :: Float
    nanDouble = (0 / 0) :: Double
    posInfFloat = (1 / 0) :: Float
    negInfFloat = ((-1) / 0) :: Float
    posInfDouble = (1 / 0) :: Double
    negInfDouble = ((-1) / 0) :: Double

rationalValuesRoundTrip :: HPgConnection -> IO ()
rationalValuesRoundTrip conn = do
  -- Rationals with terminating decimal representations round-trip exactly
  let row = (1 % 2 :: Rational, 3 % 4 :: Rational, 7 % 8 :: Rational, 1 % 5 :: Rational, (-3) % 20 :: Rational, 0 % 1 :: Rational, 123456789 % 1000 :: Rational)
      qry = mkQuery "SELECT $1, $2, $3, $4, $5, $6, $7" row
  queryWith rowDecoder conn qry `shouldReturn` [row]
  -- Specialized row parsers of each type are a different implementation from
  -- the simpler fieldDecoders, so we need to test both
  queryWith
    ( (,,,,,,)
        <$> singleField notRewrittenFieldDecoder
        <*> singleField notRewrittenFieldDecoder
        <*> singleField notRewrittenFieldDecoder
        <*> singleField notRewrittenFieldDecoder
        <*> singleField notRewrittenFieldDecoder
        <*> singleField notRewrittenFieldDecoder
        <*> singleField notRewrittenFieldDecoder
    )
    conn
    qry
    `shouldReturn` [row]
  -- Decoding from integer types
  let intRow = (42 :: Int32, (-7) :: Int16)
      ratRes = (42 % 1 :: Rational, (-7) % 1 :: Rational)
      intQry = mkQuery "SELECT $1, $2" intRow
  queryWith rowDecoder conn intQry `shouldReturn` [ratRes]
  queryWith ((,) <$> singleField notRewrittenFieldDecoder <*> singleField notRewrittenFieldDecoder) conn intQry `shouldReturn` [ratRes]

scientificValuesRoundTripWithVariedScale :: HPgConnection -> PropertyT IO ()
scientificValuesRoundTripWithVariedScale conn = hedgehog $ do
  coeff :: Integer <- Gen.forAll $ Gen.integral (Gen.linearFrom 0 (-(10 ^ (18 :: Int))) (10 ^ (18 :: Int)))
  expon :: Int <- Gen.forAll $ Gen.int (Gen.linearFrom 0 (-40) 40)
  let val = scientific coeff expon
      qry = mkQuery "SELECT $1::numeric, scale($1::numeric)" (Only val)
  [(decodedVal, decodedScale)] <- liftIO $ queryWith rowDecoder conn qry
  decodedVal === val
  if expon >= 0
    then decodedScale === (0 :: Int32) -- Whole numbers
    else do
      -- Example: 10^(-2) is 0.01, so minNeededScale is 2.
      -- However, 0.0100::numeric is the same number, but has
      -- scale 4 in postgres.
      let minNeededScale = fromIntegral (-expon) :: Int32
      annotateShow (minNeededScale, decodedScale)
      (decodedScale >= minNeededScale) === True

jsonValuesRoundTrip :: HPgConnection -> PropertyT IO ()
jsonValuesRoundTrip conn = hedgehog $ do
  jsonVal1 :: Aeson.Value <- Gen.forAll genJsonValue
  jsonVal2 :: Aeson.Value <- Gen.forAll genJsonValue
  jsonVal3 :: Aeson.Value <- Gen.forAll genJsonValue
  let qry = [sql|SELECT #{jsonVal1}, #{jsonVal1}::jsonb, #{jsonVal2}::json, #{jsonVal3}::jsonb, NULL::json, NULL::jsonb|]
  -- Specialized row parsers of each type are a different implementation from
  -- the simpler fieldDecoders, so we need to test both
  (res1, res2) <-
    liftIO $
      runPipeline conn $
        (,)
          <$> pipeline1With rowDecoder qry
          <*> pipeline1With
            ( (,,,,,)
                <$> singleField notRewrittenFieldDecoder
                <*> singleField notRewrittenFieldDecoder
                <*> singleField notRewrittenFieldDecoder
                <*> singleField notRewrittenFieldDecoder
                <*> singleField (nullableField (notRewrittenFieldDecoder @Aeson.Value))
                <*> singleField (nullableField (notRewrittenFieldDecoder @PgJson))
            )
            qry
  (v1, v2, v3, v4, v5, v6) :: (Aeson.Value, Aeson.Value, PgJson, PgJson, Maybe Aeson.Value, Maybe PgJson) <- liftIO res1
  v1 === jsonVal1
  v2 === jsonVal1
  Aeson.toJSON v3 === jsonVal2
  Aeson.toJSON v4 === jsonVal3
  v5 === Nothing
  isNothing v6 === True
  (v7, v8, v9, v10, v11, v12) :: (Aeson.Value, Aeson.Value, PgJson, PgJson, Maybe Aeson.Value, Maybe PgJson) <- liftIO res2
  v7 === jsonVal1
  v8 === jsonVal1
  Aeson.toJSON v9 === jsonVal2
  Aeson.toJSON v10 === jsonVal3
  v11 === Nothing
  isNothing v12 === True

dateDecoding :: HPgConnection -> IO ()
dateDecoding conn = do
  let rowRes = (fromGregorian 1999 12 31, fromGregorian 2010 01 01, fromGregorian 2011 07 04, fromGregorian 1981 03 17, NegInfinity @UTCTime, PosInfinity @UTCTime, NegInfinity @Day, PosInfinity @Day)
      qry = mkQuery "SELECT '1999-12-31'::date, '2010-01-01'::date, '2011-07-04'::date, '1981-03-17'::date, '-infinity'::timestamptz, 'infinity'::timestamptz, '-infinity'::date, 'infinity'::date" ()
  queryWith rowDecoder conn qry `shouldReturn` [rowRes]
  -- Specialized row parsers of each type are a different implementation from
  -- the simpler fieldDecoders, so we need to test both
  queryWith
    ( (,,,,,,,)
        <$> singleField notRewrittenFieldDecoder
        <*> singleField notRewrittenFieldDecoder
        <*> singleField notRewrittenFieldDecoder
        <*> singleField notRewrittenFieldDecoder
        <*> singleField notRewrittenFieldDecoder
        <*> singleField notRewrittenFieldDecoder
        <*> singleField notRewrittenFieldDecoder
        <*> singleField notRewrittenFieldDecoder
    )
    conn
    qry
    `shouldReturn` [rowRes]
  -- ZonedTime has no Eq instance, so Unbounded ZonedTime infinities are compared via zonedTimeToUTC
  let zonedTimeInfinityQry = mkQuery "SELECT '-infinity'::timestamptz, 'infinity'::timestamptz" ()
      expectedZonedTimeInfinities = (NegInfinity @UTCTime, PosInfinity @UTCTime)
      toUtcPair (a, b) = (fmap zonedTimeToUTC a, fmap zonedTimeToUTC b)
  [ztRow1] <- queryWith (rowDecoder @(Unbounded ZonedTime, Unbounded ZonedTime)) conn zonedTimeInfinityQry
  toUtcPair ztRow1 `shouldBe` expectedZonedTimeInfinities
  [ztRow2] <- queryWith ((,) <$> singleField notRewrittenFieldDecoder <*> singleField notRewrittenFieldDecoder) conn zonedTimeInfinityQry
  toUtcPair ztRow2 `shouldBe` expectedZonedTimeInfinities

dateEncoding :: HPgConnection -> IO ()
dateEncoding conn = do
  let row = (fromGregorian 1999 12 31, fromGregorian 2010 01 01, fromGregorian 2011 07 04, fromGregorian 1981 03 17)
  queryWith rowDecoder conn (mkQuery "SELECT $1, $2, $3, $4" row) `shouldReturn` [row]

timestampDecoding :: HPgConnection -> IO ()
timestampDecoding conn = do
  let rowRes = (UTCTime (fromGregorian 1999 12 31) 0, UTCTime (fromGregorian 2010 01 01) 0, UTCTime (fromGregorian 2011 07 04) (secondsToDiffTime 1), UTCTime (fromGregorian 1981 03 17) 43200, UTCTime (fromGregorian 1900 11 30) 43201)
  queryWith rowDecoder conn (mkQuery "SELECT '1999-12-31'::timestamptz, '2010-01-01'::timestamptz, '2011-07-04T00:00:01Z'::timestamptz, '1981-03-17T12:00:00Z'::timestamptz, '1900-11-30T12:00:01Z'::timestamptz" ()) `shouldReturn` [rowRes]

timestampEncoding :: HPgConnection -> IO ()
timestampEncoding conn = do
  let row = (UTCTime (fromGregorian 1999 12 31) 0, UTCTime (fromGregorian 2010 01 01) 0, UTCTime (fromGregorian 2011 07 04) (secondsToDiffTime 1), UTCTime (fromGregorian 1981 03 17) 0, UTCTime (fromGregorian 1981 03 17) 43200)
  query1 conn (mkQuery "SELECT $1, $2, $3, $4, $5" row) `shouldReturn` row

lessUsualTypes :: HPgConnection -> IO ()
lessUsualTypes conn = do
  -- Just making sure this doesn't throw is likely enough
  void $ queryWith (rowDecoder @(Oid, Int, String, Char)) conn "SELECT oid, typlen, typname, typcategory FROM pg_type"
  void $ queryWith (rowDecoder @(Oid, Int16, String, Char)) conn "SELECT oid, typlen, typname, typcategory FROM pg_type"

byteaTextDecoding :: HPgConnection -> PropertyT IO ()
byteaTextDecoding conn = hedgehog $ do
  someBs :: ByteString <- Gen.forAll $ Gen.bytes (Gen.linear 0 50)
  let lazyBs :: LBS.ByteString = LBS.fromStrict someBs
      hexStr = concatMap (\w -> let s = showHex w "" in if length s < 2 then '0' : s else s) (BS.unpack someBs)
      qry = fromString $ "SELECT '\\x" <> hexStr <> "'::bytea, '\\x" <> hexStr <> "'::bytea"
  (res1, res2) <-
    liftIO $
      runPipeline conn $
        (,)
          <$> pipeline1With rowDecoder qry
          -- Specialized row parsers of each type are a different implementation from
          -- the simpler fieldDecoders, so we need to test both
          <*> pipeline1With ((,) <$> singleField notRewrittenFieldDecoder <*> singleField notRewrittenFieldDecoder) qry
  let expectedResult = (someBs, lazyBs)
  liftIO res1 >>= (=== expectedResult)
  liftIO res2 >>= (=== expectedResult)

dateAndTimestampTextDecoding :: HPgConnection -> PropertyT IO ()
dateAndTimestampTextDecoding conn = hedgehog $ do
  yearForDate :: Integer <- Gen.forAll $ Gen.integral (Gen.linear 1 9999)
  yearForTimetz :: Integer <- Gen.forAll $ Gen.integral (Gen.linear 1 9999)
  month :: Int <- Gen.forAll $ Gen.int $ Gen.linear 1 12
  day :: Int <- Gen.forAll $ Gen.int $ Gen.linear 1 28
  timeOfDayMicros :: Integer <- Gen.forAll $ Gen.integral $ Gen.linear 0 86_399_999_999
  someNumberOfMonths :: Integer <- Gen.forAll $ Gen.integral $ Gen.linear (-1000) 1000
  someIntervalTimeMicros :: Integer <- Gen.forAll $ Gen.integral $ Gen.linear (-100 * 86_400_000_000) (100 * 86_400_000_000)
  someNominalDiffTimeMicros :: Integer <- Gen.forAll $ Gen.integral $ Gen.linear (-1_000_000_000_000) 1_000_000_000_000
  let date = fromGregorian yearForDate month day
      timeOfDay = picosecondsToDiffTime (timeOfDayMicros * 1_000_000)
      timetz = UTCTime (fromGregorian yearForTimetz month day) timeOfDay
      someIntervalTime :: NominalDiffTime = realToFrac $ picosecondsToDiffTime (someIntervalTimeMicros * 1_000_000)
      someCalendarDiffTime = CalendarDiffTime someNumberOfMonths someIntervalTime
      someNominalDiffTime :: NominalDiffTime = realToFrac $ picosecondsToDiffTime (someNominalDiffTimeMicros * 1_000_000)
      (intervalSecs, intervalRemMicros) = someIntervalTimeMicros `quotRem` 1_000_000
      (nomSecs, nomRemMicros) = someNominalDiffTimeMicros `quotRem` 1_000_000
      qry =
        fromString $
          "SELECT '"
            <> iso8601Show date
            <> "'::date"
            <> ", '"
            <> iso8601Show timetz
            <> "'::timestamptz"
            <> ", '"
            <> show someNumberOfMonths
            <> " months "
            <> show intervalSecs
            <> " seconds "
            <> show intervalRemMicros
            <> " microseconds'::interval"
            <> ", '"
            <> iso8601Show timetz
            <> "'::timestamptz"
            <> ", '"
            <> iso8601Show date
            <> "'::date"
            <> ", '"
            <> show nomSecs
            <> " seconds "
            <> show nomRemMicros
            <> " microseconds'::interval"
  (res1, res2) <-
    liftIO $
      runPipeline conn $
        (,)
          <$> pipeline1With rowDecoder qry
          -- Specialized row parsers of each type are a different implementation from
          -- the simpler fieldDecoders, so we need to test both
          <*> pipeline1With ((,,,,,) <$> singleField notRewrittenFieldDecoder <*> singleField notRewrittenFieldDecoder <*> singleField notRewrittenFieldDecoder <*> singleField notRewrittenFieldDecoder <*> singleField notRewrittenFieldDecoder <*> singleField notRewrittenFieldDecoder) qry
  let expectedResult = (date, timetz, someCalendarDiffTime, Finite timetz, Finite date, CalendarDiffTime 0 someNominalDiffTime)
  liftIO res1 >>= (=== expectedResult)
  liftIO res2 >>= (=== expectedResult)

numericTextDecoding :: HPgConnection -> PropertyT IO ()
numericTextDecoding conn = hedgehog $ do
  floatVal :: Float <- Gen.forAll $ Gen.float $ Gen.exponentialFloatFrom 0 (-1e38) 1e38
  floatVal2 :: Float <- Gen.forAll $ Gen.float $ Gen.linearFracFrom 0 (-1e38) 1e38
  doubleVal :: Double <- Gen.forAll $ Gen.double $ Gen.exponentialFloatFrom 0 (-1e308) 1e308
  doubleVal2 :: Double <- Gen.forAll $ Gen.double $ Gen.linearFracFrom 0 (-1e308) 1e308
  integerVal :: Integer <- Gen.forAll $ (*) <$> (fromIntegral @Int64 <$> Gen.enumBounded) <*> (fromIntegral @Int64 <$> Gen.enumBounded)
  let qry =
        fromString $
          "SELECT '1.521'::numeric, '1.521'::numeric(4,1), '1.521'::numeric"
            <> ", '"
            <> show floatVal
            <> "'::float4"
            <> ", '"
            <> show floatVal2
            <> "'::float4"
            <> ", '"
            <> show doubleVal
            <> "'::float8"
            <> ", '"
            <> show doubleVal2
            <> "'::float8"
            <> ", '"
            <> show integerVal
            <> "'::numeric"
  (res1, res2) <-
    liftIO $
      runPipeline conn $
        (,)
          <$> pipeline1With rowDecoder qry
          -- Specialized row parsers of each type are a different implementation from
          -- the simpler fieldDecoders, so we need to test both
          <*> pipeline1With ((,,,,,,,) <$> singleField notRewrittenFieldDecoder <*> singleField notRewrittenFieldDecoder <*> singleField notRewrittenFieldDecoder <*> singleField notRewrittenFieldDecoder <*> singleField notRewrittenFieldDecoder <*> singleField notRewrittenFieldDecoder <*> singleField notRewrittenFieldDecoder <*> singleField notRewrittenFieldDecoder) qry
  let expectedResult = (1.521 :: Scientific, 1.5 :: Scientific, 1.521 :: Scientific, floatVal, floatVal2, doubleVal, doubleVal2, integerVal)
  liftIO res1 >>= (=== expectedResult)
  liftIO res2 >>= (=== expectedResult)

numericTextDecodingLargerTypes :: HPgConnection -> PropertyT IO ()
numericTextDecodingLargerTypes conn = hedgehog $ do
  floatVal :: Float <- Gen.forAll $ Gen.float $ Gen.exponentialFloatFrom 0 (-1e38) 1e38
  int2Val :: Int16 <- Gen.forAll Gen.enumBounded
  int4Val :: Int32 <- Gen.forAll Gen.enumBounded
  int8Val :: Int64 <- Gen.forAll Gen.enumBounded
  let qry =
        fromString $
          "SELECT '"
            <> show floatVal
            <> "'::float4"
            <> ", '"
            <> show int2Val
            <> "'::int2"
            <> ", '"
            <> show int2Val
            <> "'::int2"
            <> ", '"
            <> show int2Val
            <> "'::int2"
            <> ", '"
            <> show int2Val
            <> "'::int2"
            <> ", '"
            <> show int4Val
            <> "'::int4"
            <> ", '"
            <> show int4Val
            <> "'::int4"
            <> ", '"
            <> show int4Val
            <> "'::int4"
            <> ", '"
            <> show int8Val
            <> "'::int8"
            <> ", '"
            <> show int8Val
            <> "'::int8"
  (res1, res2) <-
    liftIO $
      runPipeline conn $
        (,)
          <$> pipeline1With rowDecoder qry
          -- Specialized row parsers of each type are a different implementation from
          -- the simpler fieldDecoders, so we need to test both
          <*> pipeline1With ((,,,,,,,,,) <$> singleField notRewrittenFieldDecoder <*> singleField notRewrittenFieldDecoder <*> singleField notRewrittenFieldDecoder <*> singleField notRewrittenFieldDecoder <*> singleField notRewrittenFieldDecoder <*> singleField notRewrittenFieldDecoder <*> singleField notRewrittenFieldDecoder <*> singleField notRewrittenFieldDecoder <*> singleField notRewrittenFieldDecoder <*> singleField notRewrittenFieldDecoder) qry
  let expectedResult = (float2Double floatVal, fromIntegral int2Val :: Int32, fromIntegral int2Val :: Int64, fromIntegral int2Val :: Integer, fromIntegral int2Val :: Scientific, fromIntegral int4Val :: Int64, fromIntegral int4Val :: Integer, fromIntegral int4Val :: Scientific, fromIntegral int8Val :: Integer, fromIntegral int8Val :: Scientific)
  liftIO res1 >>= (=== expectedResult)
  liftIO res2 >>= (=== expectedResult)

numericExtremeTextDecoding :: HPgConnection -> IO ()
numericExtremeTextDecoding conn = do
  -- Specialized row parsers of each type are a different implementation from
  -- the simpler fieldDecoders, so we need to test both
  let int16Qry = fromString $ "SELECT '" <> show (minBound :: Int16) <> "'::int2, '" <> show (maxBound :: Int16) <> "'::int2"
      int32Qry = fromString $ "SELECT '" <> show (minBound :: Int32) <> "'::int4, '" <> show (maxBound :: Int32) <> "'::int4"
      int64Qry = fromString $ "SELECT '" <> show (minBound :: Int64) <> "'::int8, '" <> show (maxBound :: Int64) <> "'::int8"
      nanQry = "SELECT 'NaN'::float4, 'NaN'::float8"
      infQry = "SELECT 'Infinity'::float4, '-Infinity'::float4, 'Infinity'::float8, '-Infinity'::float8"
      mixQry = "SELECT 'NaN'::float4, 'Infinity'::float4, '-Infinity'::float4"
  (int16Res1, int16Res2, int32Res1, int32Res2, int64Res1, int64Res2, nanRes1, nanRes2, infRes1, infRes2, mixRes1, mixRes2) <-
    runPipeline conn $
      (,,,,,,,,,,,)
        <$> pipeline1With rowDecoder int16Qry
        <*> pipeline1With ((,) <$> singleField notRewrittenFieldDecoder <*> singleField notRewrittenFieldDecoder) int16Qry
        <*> pipeline1With rowDecoder int32Qry
        <*> pipeline1With ((,) <$> singleField notRewrittenFieldDecoder <*> singleField notRewrittenFieldDecoder) int32Qry
        <*> pipeline1With rowDecoder int64Qry
        <*> pipeline1With ((,) <$> singleField notRewrittenFieldDecoder <*> singleField notRewrittenFieldDecoder) int64Qry
        <*> pipeline1With rowDecoder nanQry
        <*> pipeline1With ((,) <$> singleField notRewrittenFieldDecoder <*> singleField notRewrittenFieldDecoder) nanQry
        <*> pipeline1With rowDecoder infQry
        <*> pipeline1With ((,,,) <$> singleField notRewrittenFieldDecoder <*> singleField notRewrittenFieldDecoder <*> singleField notRewrittenFieldDecoder <*> singleField notRewrittenFieldDecoder) infQry
        <*> pipeline1With rowDecoder mixQry
        <*> pipeline1With ((,,) <$> singleField notRewrittenFieldDecoder <*> singleField notRewrittenFieldDecoder <*> singleField notRewrittenFieldDecoder) mixQry
  -- Integer boundary values
  int16Res1 `shouldReturn` (minBound :: Int16, maxBound :: Int16)
  int16Res2 `shouldReturn` (minBound :: Int16, maxBound :: Int16)
  int32Res1 `shouldReturn` (minBound :: Int32, maxBound :: Int32)
  int32Res2 `shouldReturn` (minBound :: Int32, maxBound :: Int32)
  int64Res1 `shouldReturn` (minBound :: Int64, maxBound :: Int64)
  int64Res2 `shouldReturn` (minBound :: Int64, maxBound :: Int64)
  -- NaN for Float and Double
  (f1 :: Float, d1 :: Double) <- nanRes1
  f1 `shouldSatisfy` isNaN
  d1 `shouldSatisfy` isNaN
  (f2 :: Float, d2 :: Double) <- nanRes2
  f2 `shouldSatisfy` isNaN
  d2 `shouldSatisfy` isNaN
  -- +-Infinity for Float and Double
  let infRow = (posInfFloat, negInfFloat, posInfDouble, negInfDouble)
  infRes1 `shouldReturn` infRow
  infRes2 `shouldReturn` infRow
  -- NaN and +-Infinity encoded as Float, decoded as Double
  (md1 :: Double, md2 :: Double, md3 :: Double) <- mixRes1
  md1 `shouldSatisfy` isNaN
  md2 `shouldBe` posInfDouble
  md3 `shouldBe` negInfDouble
  (md4 :: Double, md5 :: Double, md6 :: Double) <- mixRes2
  md4 `shouldSatisfy` isNaN
  md5 `shouldBe` posInfDouble
  md6 `shouldBe` negInfDouble
  where
    posInfFloat = (1 / 0) :: Float
    negInfFloat = ((-1) / 0) :: Float
    posInfDouble = (1 / 0) :: Double
    negInfDouble = ((-1) / 0) :: Double

jsonTextDecoding :: HPgConnection -> PropertyT IO ()
jsonTextDecoding conn = hedgehog $ do
  jsonVal1 :: Aeson.Value <- Gen.forAll genJsonValue
  jsonVal2 :: Aeson.Value <- Gen.forAll genJsonValue
  jsonVal3 :: Aeson.Value <- Gen.forAll genJsonValue
  let encodeJson = pgEscape . Text.unpack . TE.decodeUtf8 . LBS.toStrict . Aeson.encode
      qry =
        fromString $
          "SELECT '"
            <> encodeJson jsonVal1
            <> "'::json"
            <> ", '"
            <> encodeJson jsonVal1
            <> "'::jsonb"
            <> ", '"
            <> encodeJson jsonVal2
            <> "'::json"
            <> ", '"
            <> encodeJson jsonVal3
            <> "'::jsonb"
  -- Specialized row parsers of each type are a different implementation from
  -- the simpler fieldDecoders, so we need to test both
  (res1, res2) <-
    liftIO $
      runPipeline conn $
        (,)
          <$> pipeline1With rowDecoder qry
          <*> pipeline1With ((,,,) <$> singleField notRewrittenFieldDecoder <*> singleField notRewrittenFieldDecoder <*> singleField notRewrittenFieldDecoder <*> singleField notRewrittenFieldDecoder) qry
  (v1, v2, v3, v4) :: (Aeson.Value, Aeson.Value, PgJson, PgJson) <- liftIO res1
  v1 === jsonVal1
  v2 === jsonVal1
  Aeson.toJSON v3 === jsonVal2
  Aeson.toJSON v4 === jsonVal3
  (v5, v6, v7, v8) :: (Aeson.Value, Aeson.Value, PgJson, PgJson) <- liftIO res2
  v5 === jsonVal1
  v6 === jsonVal1
  Aeson.toJSON v7 === jsonVal2
  Aeson.toJSON v8 === jsonVal3
  where
    pgEscape = concatMap $ \case
      '\'' -> "''"
      c -> [c]

oidTextDecoding :: HPgConnection -> PropertyT IO ()
oidTextDecoding conn = hedgehog $ do
  oidVal :: Int32 <- Gen.forAll $ Gen.int32 (Gen.linearFrom 0 0 maxBound)
  let qry = fromString $ "SELECT '" <> show oidVal <> "'::oid"
  -- Specialized row parsers of each type are a different implementation from
  -- the simpler fieldDecoders, so we need to test both
  (res1, res2) <-
    liftIO $
      runPipeline conn $
        (,)
          <$> pipeline1With rowDecoder qry
          <*> pipeline1With (Only <$> singleField notRewrittenFieldDecoder) qry
  let expectedResult = Only (Oid oidVal)
  liftIO res1 >>= (=== expectedResult)
  liftIO res2 >>= (=== expectedResult)

charTextDecoding :: HPgConnection -> PropertyT IO ()
charTextDecoding conn = hedgehog $ do
  textChar :: Char <- Gen.forAll $ Gen.filter (\c -> c /= '\0' && c /= '\'') Gen.unicode
  asciiChar :: Char <- Gen.forAll $ Gen.filter (\c -> c /= '\0' && c /= '\'') Gen.ascii
  bpcharChar :: Char <- Gen.forAll $ Gen.filter (\c -> c /= '\0' && c /= '\'') Gen.unicode
  let qry =
        fromString $
          "SELECT '"
            <> [textChar]
            <> "'::text, '"
            <> [asciiChar]
            <> "'::\"char\", '"
            <> [bpcharChar]
            <> "'::bpchar"
            -- Postgres's `"char"` type (distinct from `char`/`character`, which is `bpchar`)
            -- stores only a single raw byte: casting a multi-byte UTF8 character truncates
            -- it down to its first byte, which need not be valid UTF8 on its own (e.g. 'é'
            -- is UTF8 bytes 0xC3 0xA9, truncated to the single byte 0xC3). This must decode
            -- as that raw byte's numeric value (code point 195, i.e. 'Ã'), not be routed
            -- through UTF8 text decoding.
            <> ", 'é'::\"char\""
  -- Specialized row parsers of each type are a different implementation from
  -- the simpler fieldDecoders, so we need to test both
  (res1, res2) <-
    liftIO $
      runPipeline conn $
        (,)
          <$> pipeline1With rowDecoder qry
          <*> pipeline1With ((,,,) <$> singleField notRewrittenFieldDecoder <*> singleField notRewrittenFieldDecoder <*> singleField notRewrittenFieldDecoder <*> singleField notRewrittenFieldDecoder) qry
  let expectedResult = (textChar, asciiChar, bpcharChar, chr 195)
  liftIO res1 >>= (=== expectedResult)
  liftIO res2 >>= (=== expectedResult)

uuidRoundTrip :: HPgConnection -> PropertyT IO ()
uuidRoundTrip conn = hedgehog $ do
  let genUuid = Gen.maybe $ do
        uuidBytes <- Gen.bytes (Gen.singleton 16)
        let Just uuid = UUID.fromByteString (LBS.fromStrict uuidBytes)
        pure uuid
  row <- Gen.forAll $ (,,,,,,,,,) <$> genUuid <*> genUuid <*> genUuid <*> genUuid <*> genUuid <*> genUuid <*> genUuid <*> genUuid <*> genUuid <*> genUuid
  res <- liftIO $ queryWith rowDecoder conn (mkQuery "SELECT $1, $2, $3, $4, $5, $6, $7, $8, $9, $10" row)
  res === [row]

uuidTextDecoding :: HPgConnection -> PropertyT IO ()
uuidTextDecoding conn = hedgehog $ do
  uuidBytes <- Gen.forAll $ Gen.bytes (Gen.singleton 16)
  let Just uuid = UUID.fromByteString (LBS.fromStrict uuidBytes)
      qry = fromString $ "SELECT '" <> UUID.toString uuid <> "'::uuid"
  (res1, res2) <-
    liftIO $
      runPipeline conn $
        (,)
          <$> pipeline1With rowDecoder qry
          -- Specialized row parsers of each type are a different implementation from
          -- the simpler fieldDecoders, so we need to test both
          <*> pipeline1With (Only <$> singleField notRewrittenFieldDecoder) qry
  let expectedResult = Only uuid
  liftIO res1 >>= (=== expectedResult)
  liftIO res2 >>= (=== expectedResult)

ciTextRoundTrip :: HPgConnection -> PropertyT IO ()
ciTextRoundTrip conn = hedgehog $ do
  let genCIText = CI.mk <$> Gen.text (Gen.linear 0 50) (Gen.filter (/= '\0') Gen.unicode)
      genCILazyText = CI.mk . LT.fromStrict <$> Gen.text (Gen.linear 0 50) (Gen.filter (/= '\0') Gen.unicode)
      genCIString = CI.mk <$> Gen.string (Gen.linear 0 50) (Gen.filter (/= '\0') Gen.unicode)
  row <-
    Gen.forAll $
      (,,,,,,,,,)
        <$> genCIText
        <*> genCIText
        <*> genCIText
        <*> genCIText
        <*> genCILazyText
        <*> genCILazyText
        <*> genCILazyText
        <*> genCIString
        <*> genCIString
        <*> genCIString
  res <-
    liftIO $
      query conn (mkQuery "SELECT $1, $2, $3, $4, $5, $6, $7, $8, $9, $10" row)
  res === [row]

ciTextTextDecoding :: HPgConnection -> PropertyT IO ()
ciTextTextDecoding conn = hedgehog $ do
  someText :: Text <- Gen.forAll $ Gen.text (Gen.linear 0 50) (Gen.filter (\c -> c /= '\0' && c /= '\'') Gen.unicode)
  let qry = fromString $ "SELECT '" <> Text.unpack someText <> "'::citext, '" <> Text.unpack someText <> "'::citext, '" <> Text.unpack someText <> "'::citext"
  (res1, res2) <-
    liftIO $
      runPipeline conn $
        (,)
          <$> pipeline1With rowDecoder qry
          -- Specialized row parsers of each type are a different implementation from
          -- the simpler fieldDecoders, so we need to test both
          <*> pipeline1With ((,,) <$> singleField notRewrittenFieldDecoder <*> singleField notRewrittenFieldDecoder <*> singleField notRewrittenFieldDecoder) qry
  let expectedResult = (CI.mk someText, CI.mk (LT.fromStrict someText), CI.mk (Text.unpack someText))
  liftIO res1 >>= (=== expectedResult)
  liftIO res2 >>= (=== expectedResult)

textRoundTrip :: HPgConnection -> PropertyT IO ()
textRoundTrip conn = hedgehog $ do
  let genText = Gen.maybe $ Gen.text (Gen.linear 0 300) (Gen.filter (/= '\0') Gen.unicode)
      genLazyText = Gen.maybe $ LT.fromStrict <$> Gen.text (Gen.linear 0 300) (Gen.filter (/= '\0') Gen.unicode)
      genString = Gen.maybe $ Gen.string (Gen.linear 0 300) (Gen.filter (/= '\0') Gen.unicode)
  row <-
    Gen.forAll $
      (,,,,,,,,,)
        <$> genText
        <*> genText
        <*> genText
        <*> genText
        <*> genLazyText
        <*> genLazyText
        <*> genLazyText
        <*> genString
        <*> genString
        <*> genString
  res <-
    liftIO $
      query conn (mkQuery "SELECT $1, $2, $3, $4, $5, $6, $7, $8, $9, $10" row)
  res === [row]

textTextDecoding :: HPgConnection -> PropertyT IO ()
textTextDecoding conn = hedgehog $ do
  someText :: Text <- Gen.forAll $ Gen.text (Gen.linear 0 300) (Gen.filter (\c -> c /= '\0' && c /= '\'') Gen.unicode)
  let qry = fromString $ "SELECT '" <> Text.unpack someText <> "'::text, '" <> Text.unpack someText <> "'::text, '" <> Text.unpack someText <> "'::text, '" <> Text.unpack someText <> "'::bpchar"
  (res1, res2) <-
    liftIO $
      runPipeline conn $
        (,)
          <$> pipeline1With rowDecoder qry
          -- Specialized row parsers of each type are a different implementation from
          -- the simpler fieldDecoders, so we need to test both
          <*> pipeline1With ((,,,) <$> singleField notRewrittenFieldDecoder <*> singleField notRewrittenFieldDecoder <*> singleField notRewrittenFieldDecoder <*> singleField notRewrittenFieldDecoder) qry
  let expectedResult = (someText, LT.fromStrict someText, Text.unpack someText, someText)
  liftIO res1 >>= (=== expectedResult)
  liftIO res2 >>= (=== expectedResult)

timeOfDayRoundTrip :: HPgConnection -> PropertyT IO ()
timeOfDayRoundTrip conn = hedgehog $ do
  let genTimeOfDay = do
        timeOfDayMicros <- Gen.integral $ Gen.linear 0 86_399_999_999
        pure $ timeToTimeOfDay $ picosecondsToDiffTime (timeOfDayMicros * 1_000_000)
  row <- Gen.forAll $ (,,,,,,,,,) <$> genTimeOfDay <*> genTimeOfDay <*> genTimeOfDay <*> genTimeOfDay <*> genTimeOfDay <*> genTimeOfDay <*> genTimeOfDay <*> genTimeOfDay <*> genTimeOfDay <*> genTimeOfDay
  res <- liftIO $ queryWith rowDecoder conn (mkQuery "SELECT $1, $2, $3, $4, $5, $6, $7, $8, $9, $10" row)
  res === [row]

localTimeRoundTrip :: HPgConnection -> PropertyT IO ()
localTimeRoundTrip conn = hedgehog $ do
  let genLocalTime = do
        year <- Gen.integral (Gen.linear (-4712) 294275)
        month <- Gen.int $ Gen.linear 1 12
        day <- Gen.int $ Gen.linear 1 28
        timeOfDayMicros <- Gen.integral $ Gen.linear 0 86_399_999_999
        let localDay = fromGregorian year month day
            localTimeOfDay = timeToTimeOfDay $ picosecondsToDiffTime (timeOfDayMicros * 1_000_000)
        pure $ LocalTime localDay localTimeOfDay
  row <- Gen.forAll $ (,,,,,,,,,) <$> genLocalTime <*> genLocalTime <*> genLocalTime <*> genLocalTime <*> genLocalTime <*> genLocalTime <*> genLocalTime <*> genLocalTime <*> genLocalTime <*> genLocalTime
  res <- liftIO $ queryWith rowDecoder conn (mkQuery "SELECT $1, $2, $3, $4, $5, $6, $7, $8, $9, $10" row)
  res === [row]

timeOfDayTextDecoding :: HPgConnection -> PropertyT IO ()
timeOfDayTextDecoding conn = hedgehog $ do
  let genTimeOfDay = do
        timeOfDayMicros <- Gen.integral $ Gen.linear 0 86_399_999_999
        pure $ timeToTimeOfDay $ picosecondsToDiffTime (timeOfDayMicros * 1_000_000)
  row <- Gen.forAll $ (,,,,,,,,,) <$> genTimeOfDay <*> genTimeOfDay <*> genTimeOfDay <*> genTimeOfDay <*> genTimeOfDay <*> genTimeOfDay <*> genTimeOfDay <*> genTimeOfDay <*> genTimeOfDay <*> genTimeOfDay
  let (t1, t2, t3, t4, t5, t6, t7, t8, t9, t10) = row
      qry =
        fromString $
          "SELECT '"
            <> iso8601Show t1
            <> "'::time"
            <> ", '"
            <> iso8601Show t2
            <> "'::time"
            <> ", '"
            <> iso8601Show t3
            <> "'::time"
            <> ", '"
            <> iso8601Show t4
            <> "'::time"
            <> ", '"
            <> iso8601Show t5
            <> "'::time"
            <> ", '"
            <> iso8601Show t6
            <> "'::time"
            <> ", '"
            <> iso8601Show t7
            <> "'::time"
            <> ", '"
            <> iso8601Show t8
            <> "'::time"
            <> ", '"
            <> iso8601Show t9
            <> "'::time"
            <> ", '"
            <> iso8601Show t10
            <> "'::time"
  (res1, res2) <-
    liftIO $
      runPipeline conn $
        (,)
          <$> pipeline1With rowDecoder qry
          -- Specialized row parsers of each type are a different implementation from
          -- the simpler fieldDecoders, so we need to test both
          <*> pipeline1With ((,,,,,,,,,) <$> singleField notRewrittenFieldDecoder <*> singleField notRewrittenFieldDecoder <*> singleField notRewrittenFieldDecoder <*> singleField notRewrittenFieldDecoder <*> singleField notRewrittenFieldDecoder <*> singleField notRewrittenFieldDecoder <*> singleField notRewrittenFieldDecoder <*> singleField notRewrittenFieldDecoder <*> singleField notRewrittenFieldDecoder <*> singleField notRewrittenFieldDecoder) qry
  liftIO res1 >>= (=== row)
  liftIO res2 >>= (=== row)

localTimeTextDecoding :: HPgConnection -> PropertyT IO ()
localTimeTextDecoding conn = hedgehog $ do
  let genLocalTime = do
        year <- Gen.integral (Gen.linear 1 9999)
        month <- Gen.int $ Gen.linear 1 12
        day <- Gen.int $ Gen.linear 1 28
        timeOfDayMicros <- Gen.integral $ Gen.linear 0 86_399_999_999
        let localDay = fromGregorian year month day
            localTimeOfDay = timeToTimeOfDay $ picosecondsToDiffTime (timeOfDayMicros * 1_000_000)
        pure $ LocalTime localDay localTimeOfDay
  row <- Gen.forAll $ (,,,,,,,,,) <$> genLocalTime <*> genLocalTime <*> genLocalTime <*> genLocalTime <*> genLocalTime <*> genLocalTime <*> genLocalTime <*> genLocalTime <*> genLocalTime <*> genLocalTime
  let (lt1, lt2, lt3, lt4, lt5, lt6, lt7, lt8, lt9, lt10) = row
      qry =
        fromString $
          "SELECT '"
            <> iso8601Show lt1
            <> "'::timestamp"
            <> ", '"
            <> iso8601Show lt2
            <> "'::timestamp"
            <> ", '"
            <> iso8601Show lt3
            <> "'::timestamp"
            <> ", '"
            <> iso8601Show lt4
            <> "'::timestamp"
            <> ", '"
            <> iso8601Show lt5
            <> "'::timestamp"
            <> ", '"
            <> iso8601Show lt6
            <> "'::timestamp"
            <> ", '"
            <> iso8601Show lt7
            <> "'::timestamp"
            <> ", '"
            <> iso8601Show lt8
            <> "'::timestamp"
            <> ", '"
            <> iso8601Show lt9
            <> "'::timestamp"
            <> ", '"
            <> iso8601Show lt10
            <> "'::timestamp"
  (res1Val, res2Val) <-
    liftIO $ withRollback conn $ do
      -- Doesn't seem like the timezone matters, but we set to
      -- UTC because this is a textual representation, and the
      -- test's intention is only to make sure what we don't have
      -- FromPgField and ToPgField instances for `LocalTime` that
      -- are the inverse of each other but produce bogus values
      -- nonetheless.
      execute conn "SET LOCAL timezone = 'UTC'"
      (res1, res2) <-
        runPipeline conn $
          (,)
            <$> pipeline1With rowDecoder qry
            -- Specialized row parsers of each type are a different implementation from
            -- the simpler fieldDecoders, so we need to test both
            <*> pipeline1With ((,,,,,,,,,) <$> singleField notRewrittenFieldDecoder <*> singleField notRewrittenFieldDecoder <*> singleField notRewrittenFieldDecoder <*> singleField notRewrittenFieldDecoder <*> singleField notRewrittenFieldDecoder <*> singleField notRewrittenFieldDecoder <*> singleField notRewrittenFieldDecoder <*> singleField notRewrittenFieldDecoder <*> singleField notRewrittenFieldDecoder <*> singleField notRewrittenFieldDecoder) qry
      (,) <$> res1 <*> res2
  res1Val === row
  res2Val === row

zonedTimeTextDecoding :: HPgConnection -> PropertyT IO ()
zonedTimeTextDecoding conn = hedgehog $ do
  let genUTCTime = do
        year <- Gen.integral (Gen.linear 1 9999)
        month <- Gen.int $ Gen.linear 1 12
        day <- Gen.int $ Gen.linear 1 28
        timeOfDayMicros <- Gen.integral $ Gen.linear 0 86_399_999_999
        pure $ UTCTime (fromGregorian year month day) (picosecondsToDiffTime (timeOfDayMicros * 1_000_000))
  row <- Gen.forAll $ (,,,,,,,,,) <$> genUTCTime <*> genUTCTime <*> genUTCTime <*> genUTCTime <*> genUTCTime <*> genUTCTime <*> genUTCTime <*> genUTCTime <*> genUTCTime <*> genUTCTime
  let (ut1, ut2, ut3, ut4, ut5, ut6, ut7, ut8, ut9, ut10) = row
      qry =
        fromString $
          "SELECT '"
            <> iso8601Show ut1
            <> "'::timestamptz"
            <> ", '"
            <> iso8601Show ut2
            <> "'::timestamptz"
            <> ", '"
            <> iso8601Show ut3
            <> "'::timestamptz"
            <> ", '"
            <> iso8601Show ut4
            <> "'::timestamptz"
            <> ", '"
            <> iso8601Show ut5
            <> "'::timestamptz"
            <> ", '"
            <> iso8601Show ut6
            <> "'::timestamptz"
            <> ", '"
            <> iso8601Show ut7
            <> "'::timestamptz"
            <> ", '"
            <> iso8601Show ut8
            <> "'::timestamptz"
            <> ", '"
            <> iso8601Show ut9
            <> "'::timestamptz"
            <> ", '"
            <> iso8601Show ut10
            <> "'::timestamptz"
  -- ZonedTime has no Eq instance, so we compare the UTCTime each value represents instead.
  let toComparable :: (ZonedTime, ZonedTime, ZonedTime, ZonedTime, ZonedTime, Unbounded ZonedTime, Unbounded ZonedTime, Unbounded ZonedTime, Unbounded ZonedTime, Unbounded ZonedTime) -> (UTCTime, UTCTime, UTCTime, UTCTime, UTCTime, Unbounded UTCTime, Unbounded UTCTime, Unbounded UTCTime, Unbounded UTCTime, Unbounded UTCTime)
      toComparable (zt1, zt2, zt3, zt4, zt5, uzt1, uzt2, uzt3, uzt4, uzt5) =
        (zonedTimeToUTC zt1, zonedTimeToUTC zt2, zonedTimeToUTC zt3, zonedTimeToUTC zt4, zonedTimeToUTC zt5, fmap zonedTimeToUTC uzt1, fmap zonedTimeToUTC uzt2, fmap zonedTimeToUTC uzt3, fmap zonedTimeToUTC uzt4, fmap zonedTimeToUTC uzt5)
      expectedResult = (ut1, ut2, ut3, ut4, ut5, Finite ut6, Finite ut7, Finite ut8, Finite ut9, Finite ut10)
  (res1, res2) <-
    liftIO $
      runPipeline conn $
        (,)
          <$> pipeline1With rowDecoder qry
          -- Specialized row parsers of each type are a different implementation from
          -- the simpler fieldDecoders, so we need to test both
          <*> pipeline1With ((,,,,,,,,,) <$> singleField notRewrittenFieldDecoder <*> singleField notRewrittenFieldDecoder <*> singleField notRewrittenFieldDecoder <*> singleField notRewrittenFieldDecoder <*> singleField notRewrittenFieldDecoder <*> singleField notRewrittenFieldDecoder <*> singleField notRewrittenFieldDecoder <*> singleField notRewrittenFieldDecoder <*> singleField notRewrittenFieldDecoder <*> singleField notRewrittenFieldDecoder) qry
  (toComparable <$> liftIO res1) >>= (=== expectedResult)
  (toComparable <$> liftIO res2) >>= (=== expectedResult)

fieldDecoderSemigroup :: HPgConnection -> IO ()
fieldDecoderSemigroup conn = do
  let eitherIntOrText :: FieldDecoder (Either Int Text)
      eitherIntOrText = (Left <$> fieldDecoder) <> (Right <$> fieldDecoder)
      decoder = (,) <$> singleField eitherIntOrText <*> singleField eitherIntOrText
  queryWith decoder conn "SELECT 42, 'hello'::text" `shouldReturn` [(Left 42, Right "hello")]

queryCompositeType :: HPgConnection -> IO ()
queryCompositeType conn = withRollback conn $ do
  -- TODO: Test composite types inside composite types
  -- TODO: Test empty composite type
  -- TODO: Test that composite types with few or more columns than expected generate good error messages
  -- TODO: Test that composite types with the right number of columns but wrong attribute types generates good error messages
  -- TODO: Test that one can create a record type with FromPgField and ToPgField instances!
  execute conn "CREATE TYPE int_and_bool AS (numfield INT, boolfield BOOL);"
  execute conn "CREATE TYPE mixed_bin_text AS (numfield INT, textfield TEXT);"
  let intAndBoolParser = singleField $ compositeTypeDecoder $ rowDecoder @(Int, Bool)
      intAndTextParser = singleField $ compositeTypeDecoder $ rowDecoder @(Int, Text)
      intAndBoolParserNullableFields = singleField $ compositeTypeDecoder $ rowDecoder @(Maybe Int, Maybe Bool)
      intAndBoolParserNullableValue = singleField $ nullableField $ compositeTypeDecoder $ rowDecoder @(Int, Bool)
  queryWith intAndBoolParser conn (mkQuery "SELECT ROW($1,$2)::int_and_bool" (14 :: Int, True)) `shouldReturn` [(14, True)]
  query1 conn (mkQuery "SELECT ROW($1,$2)::int_and_bool" (14 :: Int, True)) `shouldReturn` (Only $ IntAndBool 14 True)
  queryWith ((,,) <$> intAndBoolParserNullableFields <*> intAndBoolParserNullableFields <*> intAndBoolParserNullableFields) conn (mkQuery "SELECT ROW(NULL,$1)::int_and_bool, ROW($2,NULL)::int_and_bool, ROW(NULL, NULL)::int_and_bool" (True, 27 :: Int)) `shouldReturn` [((Nothing, Just True), (Just 27, Nothing), (Nothing, Nothing))]
  queryWith ((,) <$> intAndBoolParser <*> intAndBoolParser) conn (mkQuery "SELECT ROW($1,$2)::int_and_bool, ROW($3,$4)::int_and_bool" ((-42) :: Int, True, 91 :: Int, False)) `shouldReturn` [((-42, True), (91, False))]
  queryWith intAndTextParser conn (mkQuery "SELECT ROW($1,$2)::mixed_bin_text" (14 :: Int, "abc" :: Text)) `shouldReturn` [(14, "abc")]
  queryWith intAndBoolParserNullableValue conn "SELECT NULL::int_and_bool" `shouldReturn` [Nothing]
  -- Round-trip using compositeTypeEncoder
  join $ runPipeline conn $ refreshTypeInfoCache conn
  query1 conn (mkQuery "SELECT $1" (Only (IntAndBool 14 True))) `shouldReturn` (Only $ IntAndBool 14 True)
  query1 conn (mkQuery "SELECT $1" (Only (IntAndBool (-42) False))) `shouldReturn` (Only $ IntAndBool (-42) False)
  queryWith (singleField $ nullableField fieldDecoder) conn (mkQuery "SELECT $1" (Only (Nothing :: Maybe IntAndBool))) `shouldReturn` [Nothing @IntAndBool]
  queryWith (singleField $ nullableField fieldDecoder) conn (mkQuery "SELECT $1" (Only (Just (IntAndBool 99 True)))) `shouldReturn` [Just (IntAndBool 99 True)]

data IntAndBool = IntAndBool Int Bool
  deriving stock (Eq, Show)

instance FromPgField IntAndBool where
  fieldDecoder = compositeTypeDecoder (rowDecoder @(Int, Bool)) <&> \(i, b) -> IntAndBool i b

instance ToPgField IntAndBool where
  fieldEncoder =
    typeFieldEncoder (typeOidWithName "int_and_bool") $
      compositeTypeEncoder $
        contramap (\(IntAndBool i b) -> (fromIntegral i :: Int32, b)) rowEncoder

queryArrayTypes :: HPgConnection -> PropertyT IO ()
queryArrayTypes conn = hedgehog $ do
  intArrDim1 <- fmap Vector.fromList $ Gen.forAll $ Gen.list (Gen.linear 0 20) $ Gen.int (Gen.linearFrom 0 (-1000) 1000)
  nullIntArrDim1 <- fmap PGArray $ Gen.forAll $ Gen.list (Gen.linear 0 20) $ Gen.maybe $ Gen.int (Gen.linearFrom 0 (-1000) 1000)
  let qryIntArrays = mkQuery "SELECT $1, $1, $2" (intArrDim1, nullIntArrDim1)
      qryIntVec = mkQuery "SELECT ARRAY[$1,$2,$3]" (13 :: Int, 31 :: Int, 45 :: Int)
      qryInt16Vec = mkQuery "SELECT ARRAY[$1,$2,$3]" (13 :: Int16, 49 :: Int16, 91 :: Int16)
      qryMaybeInt16Vec = mkQuery "SELECT ARRAY[$1,$2,$3]" (13 :: Int16, Nothing :: Maybe Int16, Just (91 :: Int16))
      qryMaybeTextVec = mkQuery "SELECT ARRAY[$1,$2,$3] -- Maybe Text" (Just ("Hello" :: Text), Nothing :: Maybe String, Just ("again" :: Text))
      qryJsonVec = mkQuery "SELECT ARRAY[$1,$2,$3] -- json" (Aeson.String "Hello", Aeson.Null, Aeson.Number 4)
      qryMultiDim1 = [sql|SELECT ARRAY[ARRAY[1,2,3,4],ARRAY[4,5,6, 7]]|]
      qryMultiDim2 = [sql|SELECT ARRAY[ARRAY[1,2,3],ARRAY[4,5,6], ARRAY[7,8,9]]|]
      multiDimArray1 = Vector.fromList [Vector.fromList [1, 2, 3, 4], Vector.fromList [4, 5, 6, 7 :: Int]]
      multiDimArray2 = Vector.fromList [Vector.fromList [1, 2, 3], Vector.fromList [4, 5, 6 :: Int], Vector.fromList [7, 8, 9 :: Int]]
  -- Specialized row parsers of each type are a different implementation from
  -- the simpler fieldDecoders, so we need to test both. We also decode each
  -- single-dimension array query into both `Vector` and `PGArray`, and the
  -- plain int vector additionally through `arrayField`, a third, standalone
  -- array-decoding implementation that isn't tied to any `FromPgField` instance.
  ( resIntArrays1,
    resIntArrays2,
    resIntVecV1,
    resIntVecV2,
    resIntArrP1,
    resIntArrP2,
    resIntVecAF,
    resInt16VecV1,
    resInt16VecV2,
    resInt16ArrP1,
    resInt16ArrP2,
    resMaybeInt16VecV1,
    resMaybeInt16VecV2,
    resMaybeInt16ArrP1,
    resMaybeInt16ArrP2,
    resMaybeTextVecV1,
    resMaybeTextVecV2,
    resMaybeTextArrP1,
    resMaybeTextArrP2,
    resJsonVecV1,
    resJsonVecV2,
    resJsonArrP1,
    resJsonArrP2,
    resMultiDim1a,
    resMultiDim1b,
    resMultiDim2a,
    resMultiDim2b
    ) <-
    liftIO $
      runPipeline conn $
        (,,,,,,,,,,,,,,,,,,,,,,,,,,)
          <$> pipeline1With rowDecoder qryIntArrays
          <*> pipeline1With ((,,) <$> singleField notRewrittenFieldDecoder <*> singleField notRewrittenFieldDecoder <*> singleField notRewrittenFieldDecoder) qryIntArrays
          <*> pipeline1With (rowDecoder @(Only (Vector Int))) qryIntVec
          <*> pipeline1With (Only <$> singleField (notRewrittenFieldDecoder @(Vector Int))) qryIntVec
          <*> pipeline1With (rowDecoder @(Only (PGArray Int))) qryIntVec
          <*> pipeline1With (Only <$> singleField (notRewrittenFieldDecoder @(PGArray Int))) qryIntVec
          <*> pipeline1With (Only <$> singleField (arrayField Vector.replicateM (fieldDecoder @Int))) qryIntVec
          <*> pipeline1With (rowDecoder @(Only (Vector Int16))) qryInt16Vec
          <*> pipeline1With (Only <$> singleField (notRewrittenFieldDecoder @(Vector Int16))) qryInt16Vec
          <*> pipeline1With (rowDecoder @(Only (PGArray Int16))) qryInt16Vec
          <*> pipeline1With (Only <$> singleField (notRewrittenFieldDecoder @(PGArray Int16))) qryInt16Vec
          <*> pipeline1With (rowDecoder @(Only (Vector (Maybe Int16)))) qryMaybeInt16Vec
          <*> pipeline1With (Only <$> singleField (notRewrittenFieldDecoder @(Vector (Maybe Int16)))) qryMaybeInt16Vec
          <*> pipeline1With (rowDecoder @(Only (PGArray (Maybe Int16)))) qryMaybeInt16Vec
          <*> pipeline1With (Only <$> singleField (notRewrittenFieldDecoder @(PGArray (Maybe Int16)))) qryMaybeInt16Vec
          <*> pipeline1With (rowDecoder @(Only (Vector (Maybe Text)))) qryMaybeTextVec
          <*> pipeline1With (Only <$> singleField (notRewrittenFieldDecoder @(Vector (Maybe Text)))) qryMaybeTextVec
          <*> pipeline1With (rowDecoder @(Only (PGArray (Maybe Text)))) qryMaybeTextVec
          <*> pipeline1With (Only <$> singleField (notRewrittenFieldDecoder @(PGArray (Maybe Text)))) qryMaybeTextVec
          <*> pipeline1With (rowDecoder @(Only (Vector Aeson.Value))) qryJsonVec
          <*> pipeline1With (Only <$> singleField (notRewrittenFieldDecoder @(Vector Aeson.Value))) qryJsonVec
          <*> pipeline1With (rowDecoder @(Only (PGArray Aeson.Value))) qryJsonVec
          <*> pipeline1With (Only <$> singleField (notRewrittenFieldDecoder @(PGArray Aeson.Value))) qryJsonVec
          <*> pipeline1With (rowDecoder @(Only (Vector (Vector Int)))) qryMultiDim1
          <*> pipeline1With (Only <$> singleField (notRewrittenFieldDecoder @(Vector (Vector Int)))) qryMultiDim1
          <*> pipeline1With (rowDecoder @(Only (Vector (Vector Int)))) qryMultiDim2
          <*> pipeline1With (Only <$> singleField (notRewrittenFieldDecoder @(Vector (Vector Int)))) qryMultiDim2
  liftIO resIntArrays1 >>= (=== (intArrDim1, intArrDim1, nullIntArrDim1))
  liftIO resIntArrays2 >>= (=== (intArrDim1, intArrDim1, nullIntArrDim1))
  liftIO resIntVecV1 >>= (=== Only (Vector.fromList [13 :: Int, 31, 45]))
  liftIO resIntVecV2 >>= (=== Only (Vector.fromList [13 :: Int, 31, 45]))
  liftIO resIntArrP1 >>= (=== Only (PGArray [13 :: Int, 31, 45]))
  liftIO resIntArrP2 >>= (=== Only (PGArray [13 :: Int, 31, 45]))
  liftIO resIntVecAF >>= (=== Only (Vector.fromList [13 :: Int, 31, 45]))
  liftIO resInt16VecV1 >>= (=== Only (Vector.fromList [13, 49, 91 :: Int16]))
  liftIO resInt16VecV2 >>= (=== Only (Vector.fromList [13, 49, 91 :: Int16]))
  liftIO resInt16ArrP1 >>= (=== Only (PGArray [13, 49, 91 :: Int16]))
  liftIO resInt16ArrP2 >>= (=== Only (PGArray [13, 49, 91 :: Int16]))
  liftIO resMaybeInt16VecV1 >>= (=== Only (Vector.fromList [Just 13, Nothing, Just 91 :: Maybe Int16]))
  liftIO resMaybeInt16VecV2 >>= (=== Only (Vector.fromList [Just 13, Nothing, Just 91 :: Maybe Int16]))
  liftIO resMaybeInt16ArrP1 >>= (=== Only (PGArray [Just 13, Nothing, Just 91 :: Maybe Int16]))
  liftIO resMaybeInt16ArrP2 >>= (=== Only (PGArray [Just 13, Nothing, Just 91 :: Maybe Int16]))
  liftIO resMaybeTextVecV1 >>= (=== Only (Vector.fromList [Just "Hello", Nothing, Just "again"]))
  liftIO resMaybeTextVecV2 >>= (=== Only (Vector.fromList [Just "Hello", Nothing, Just "again"]))
  liftIO resMaybeTextArrP1 >>= (=== Only (PGArray [Just "Hello", Nothing, Just "again"]))
  liftIO resMaybeTextArrP2 >>= (=== Only (PGArray [Just "Hello", Nothing, Just "again"]))
  liftIO resJsonVecV1 >>= (=== Only (Vector.fromList [Aeson.String "Hello", Aeson.Null, Aeson.Number 4]))
  liftIO resJsonVecV2 >>= (=== Only (Vector.fromList [Aeson.String "Hello", Aeson.Null, Aeson.Number 4]))
  liftIO resJsonArrP1 >>= (=== Only (PGArray [Aeson.String "Hello", Aeson.Null, Aeson.Number 4]))
  liftIO resJsonArrP2 >>= (=== Only (PGArray [Aeson.String "Hello", Aeson.Null, Aeson.Number 4]))
  liftIO resMultiDim1a >>= (=== Only multiDimArray1)
  liftIO resMultiDim1b >>= (=== Only multiDimArray1)
  liftIO resMultiDim2a >>= (=== Only multiDimArray2)
  liftIO resMultiDim2b >>= (=== Only multiDimArray2)

data MyEnum = Val1 | Val2 | Val3
  deriving stock (Eq, Show)

instance FromPgField MyEnum where
  fieldDecoder =
    let convert = \case
          "val1" -> Right Val1
          "val2" -> Right Val2
          "val3" -> Right Val3
          x -> Left $ "Invalid value for MyEnum:" ++ show x
     in rawBytesFieldDecoder convert

myEnumFieldDecoderWithTypeInfoCheck :: FieldDecoder MyEnum
myEnumFieldDecoderWithTypeInfoCheck =
  let convert = \case
        "val1" -> Right Val1
        "val2" -> Right Val2
        "val3" -> Right Val3
        x -> error $ "Invalid value for MyEnum: " ++ show x
   in typeFieldDecoder
        (typeMustBeNamed "myenum")
        $ rawBytesFieldDecoder convert

instance ToPgField MyEnum where
  fieldEncoder =
    let convert = \case
          Val1 -> "val1" :: Text
          Val2 -> "val2"
          Val3 -> "val3"
     in typeFieldEncoder
          (typeOidWithName "myenum")
          $ contramap convert fieldEncoder

queryEnumTypes :: HPgConnection -> IO ()
queryEnumTypes conn = withRollback conn $ do
  execute conn "CREATE TYPE myenum AS ENUM ('val1', 'val2', 'val3');"
  -- Specialized row parsers of each type are a different implementation from
  -- the simpler fieldDecoders, so we need to test both
  queryWith rowDecoder conn "SELECT 'val1'::myenum, 'val2'::myenum, 'val3'::myenum, NULL::myenum" `shouldReturn` [(Val1, Val2, Val3, Nothing :: Maybe MyEnum)]
  queryWith ((,,,) <$> singleField notRewrittenFieldDecoder <*> singleField notRewrittenFieldDecoder <*> singleField notRewrittenFieldDecoder <*> singleField notRewrittenFieldDecoder) conn "SELECT 'val1'::myenum, 'val2'::myenum, 'val3'::myenum, NULL::myenum" `shouldReturn` [(Val1, Val2, Val3, Nothing :: Maybe MyEnum)]
  queryWith rowDecoder conn (mkQuery "SELECT $1, $2, $3, $4" (Val1, Val2, Val3, Nothing :: Maybe MyEnum)) `shouldReturn` [(Val1, Val2, Val3, Nothing :: Maybe MyEnum)]
  queryWith ((,,,) <$> singleField notRewrittenFieldDecoder <*> singleField notRewrittenFieldDecoder <*> singleField notRewrittenFieldDecoder <*> singleField notRewrittenFieldDecoder) conn (mkQuery "SELECT $1, $2, $3, $4" (Val1, Val2, Val3, Nothing :: Maybe MyEnum)) `shouldReturn` [(Val1, Val2, Val3, Nothing :: Maybe MyEnum)]
  -- The statement below will fail because the new myenum type is not in the typeCache
  -- yet. Then we add it and it will pass
  queryWith (singleField myEnumFieldDecoderWithTypeInfoCheck) conn "SELECT 'val2'::myenum"
    `shouldThrow` irrecoverableErrorWithMsgAndStmt "SELECT 'val2'::myenum" "Query result column types do not match expected column types"
  queryWith (singleField myEnumFieldDecoderWithTypeInfoCheck) conn "SELECT ARRAY['val2'::myenum]"
    `shouldThrow` irrecoverableErrorWithMsgAndStmt "SELECT ARRAY['val2'::myenum]" "Query result column types do not match expected column types"
  (refreshTyiCacheAction, queryRes) <-
    runPipeline conn $
      (,)
        <$> refreshTypeInfoCache conn
        <*> pipelineWith (singleField myEnumFieldDecoderWithTypeInfoCheck) "SELECT 'val2'::myenum"
  refreshTyiCacheAction
  queryRes `shouldReturn` [Val2]
  query conn "SELECT ARRAY['val2'::myenum]" `shouldReturn` [Only (PGArray [Val2])]

  -- LowerCasedPGEnum for both specialized row decoder and field decoder
  execute conn "CREATE TYPE lcenum AS ENUM ('eval1', 'eval2', 'eval3', 'unmapped_value');"
  queryWith rowDecoder conn "SELECT 'eval1'::lcenum, 'eval2'::lcenum, 'eval3'::lcenum, NULL::lcenum" `shouldReturn` [(EVal1, EVal2, EVal3, Nothing :: Maybe SomeGenericEnum)]

  queryWith ((,,,) <$> singleField notRewrittenFieldDecoder <*> singleField notRewrittenFieldDecoder <*> singleField notRewrittenFieldDecoder <*> singleField notRewrittenFieldDecoder) conn "SELECT 'eval1'::lcenum, 'eval2'::lcenum, 'eval3'::lcenum, NULL::lcenum" `shouldReturn` [(EVal1, EVal2, EVal3, Nothing :: Maybe SomeGenericEnum)]

  -- Now with an unmapped value, for which we expect a good error message
  queryWith (rowDecoder :: RowDecoder (Only SomeGenericEnum)) conn "SELECT 'unmapped_value'::lcenum" `shouldThrow` irrecoverableErrorWithMsg "Invalid enum value. Not one of"
  queryWith (singleField $ notRewrittenFieldDecoder @SomeGenericEnum) conn "SELECT 'unmapped_value'::lcenum" `shouldThrow` irrecoverableErrorWithMsg "Invalid enum value. Not one of"

data SomeGenericEnum = EVal1 | EVal2 | EVal3
  deriving stock (Eq, Generic, Show)
  deriving (FromPgField, ToPgField) via (LowerCasedPgEnum SomeGenericEnum)

data SomeGenericRecord = SomeGenericRecord
  { a :: Int,
    b :: SomeGenericEnum,
    c :: Text,
    d :: Bool,
    e :: Bool
  }
  deriving stock (Eq, Generic, Show)
  deriving anyclass (FromPgRow, ToPgRow)

data SomeGenericProdType
  = SomeGenericProdType
      Int
      SomeGenericEnum
      Text
      Bool
      Bool
  deriving stock (Eq, Generic, Show)
  deriving anyclass (FromPgRow, ToPgRow)

genSomeGenericEnum :: Gen.Gen SomeGenericEnum
genSomeGenericEnum = Gen.element [EVal1, EVal2, EVal3]

genSomeGenericRecord :: Gen.Gen SomeGenericRecord
genSomeGenericRecord =
  SomeGenericRecord
    <$> Gen.int Gen.linearBounded
    <*> genSomeGenericEnum
    <*> Gen.text (Gen.linear 0 50) (Gen.filter (/= '\0') Gen.unicode)
    <*> Gen.bool
    <*> Gen.bool

genSomeGenericProdType :: Gen.Gen SomeGenericProdType
genSomeGenericProdType =
  SomeGenericProdType
    <$> Gen.int Gen.linearBounded
    <*> genSomeGenericEnum
    <*> Gen.text (Gen.linear 0 50) (Gen.filter (/= '\0') Gen.unicode)
    <*> Gen.bool
    <*> Gen.bool

queryGenericallyDerivedTypes :: HPgConnection -> IO ()
queryGenericallyDerivedTypes conn = withRollback conn $ do
  execute conn "CREATE TYPE myenum AS ENUM ('eval1', 'eval2', 'eval3');"
  (r1, r2, r3) <-
    runPipeline conn $
      (,,)
        <$> pipelineWith rowDecoder "SELECT 13, 'eval2'::myenum, 'Some text', true, false"
        <*> pipelineWith rowDecoder "SELECT 13, 'eval2'::myenum, 'Some text', true, false"
        <*> pipelineWith rowDecoder "SELECT 'eval1'::myenum, 'eval2'::myenum, 'eval3'::myenum"
  r1 `shouldReturn` [SomeGenericRecord 13 EVal2 "Some text" True False]
  r2 `shouldReturn` [SomeGenericProdType 13 EVal2 "Some text" True False]
  r3 `shouldReturn` [(EVal1, EVal2, EVal3)]

queryGenericallyDerivedTypesRoundTrip :: HPgConnection -> PropertyT IO ()
queryGenericallyDerivedTypesRoundTrip conn = hedgehog $ do
  someRec <- Gen.forAll genSomeGenericRecord
  somePT <- Gen.forAll genSomeGenericProdType
  -- \$2 is cast to `myenum` explicitly because `LowerCasedPgEnum`'s `ToPgField`
  -- instance returns no type OID, so postgres needs the cast to pick the enum type.
  (res1, res2) <- liftIO $ withRollback conn $ do
    execute conn "CREATE TYPE myenum AS ENUM ('eval1', 'eval2', 'eval3');"
    r1 <- queryWith rowDecoder conn (mkQuery "SELECT $1, $2::myenum, $3, $4, $5" someRec)
    r2 <- queryWith rowDecoder conn (mkQuery "SELECT $1, $2::myenum, $3, $4, $5" somePT)
    pure (r1, r2)
  res1 === [someRec]
  res2 === [somePT]

valuesTypeRoundTrip :: HPgConnection -> PropertyT IO ()
valuesTypeRoundTrip conn = hedgehog $ do
  rows2Tuple <- Gen.forAll $ Gen.list (Gen.linear 0 20) $ (,) <$> Gen.int (Gen.linearFrom 0 (-1000) 1000) <*> Gen.bool
  rowsSingleVal <- Gen.forAll $ Gen.list (Gen.linear 0 20) $ Only <$> Gen.int (Gen.linearFrom 0 (-1000) 1000)
  results2Tuple <- liftIO $ query conn [sql|WITH ^{escapeIdentifier "t"} AS (^{vALUES rows2Tuple}) SELECT * FROM ^{escapeIdentifier "t"}|]
  resultsSingleVal <- liftIO $ query conn [sql|WITH ^{escapeIdentifier "t"} AS (^{vALUES rowsSingleVal}) SELECT * FROM t|]
  List.sort results2Tuple === List.sort rows2Tuple
  List.sort resultsSingleVal === List.sort rowsSingleVal

domainTypesDecodeIntoLargerHaskellTypes :: HPgConnection -> IO ()
domainTypesDecodeIntoLargerHaskellTypes conn = withRollback conn $ do
  execute
    conn
    [sql|CREATE DOMAIN text_100 AS TEXT CHECK (LENGTH(VALUE) <= 100);
         CREATE DOMAIN text_50 AS text_100 CHECK (LENGTH(VALUE) <= 50);
         CREATE DOMAIN int_positive AS int8 CHECK (VALUE > 0);
         CREATE TYPE mixed_text AS (t1 TEXT, t2 text_100, arrt3 text_50[], arr4 int_positive[])|]
  -- Postgres returns the OIDs of base types, not custom types, for scalar values of that type.
  -- When in arrays, however, postgres returns the right OID.
  -- Discussion about why it works like that: https://www.postgresql.org/message-id/22643.1546632887%40sss.pgh.pa.us
  query1 conn "SELECT 'some_val'::text_100, 'some_val2'::text_50, 'other_val'::text, 4::int_positive" `shouldReturn` ("some_val" :: String, "some_val2" :: Text, "other_val" :: Text, 4 :: Int)
  query1 @(Only (Vector Text)) conn "SELECT ARRAY['v1', 'v2', 'v3']::text_100[]" `shouldThrow` irrecoverableErrorWithMsg "Array contains elements of type OID"
  query1 @(Only (Vector Text)) conn "SELECT ARRAY['v1', 'v2', 'v3']::text_50[]" `shouldThrow` irrecoverableErrorWithMsg "Array contains elements of type OID"
  query1 @(Only (Vector Text)) conn "SELECT ARRAY[1, 2, 3]::int_positive[]" `shouldThrow` irrecoverableErrorWithMsg "Array contains elements of type OID"
  query1With (singleField $ compositeTypeDecoder $ rowDecoder @(Text, String, PGArray Text, PGArray Int64)) conn "SELECT ROW('abc', 'def', '{ghc,xyz,qwerty}', '{9,8,7}')::mixed_text" `shouldThrow` irrecoverableErrorWithMsg "Parser for composite type found type OIDs"
  join $ runPipeline conn $ refreshTypeInfoCache conn
  query1 conn "SELECT 'some_val'::text_100, 'some_val2'::text_50, 'other_val'::text, 4::int_positive" `shouldReturn` ("some_val" :: String, "some_val2" :: Text, "other_val" :: Text, 4 :: Int64)
  query1 conn "SELECT ARRAY['v1', 'v2', 'v3']::text_100[]" `shouldReturn` Only (Vector.fromList ["v1" :: String, "v2", "v3"])
  query1 conn "SELECT ARRAY['v1', 'v2', 'v3']::text_50[]" `shouldReturn` Only (Vector.fromList ["v1" :: String, "v2", "v3"])
  query1 conn "SELECT ARRAY[1, 2, 3]::int_positive[]" `shouldReturn` Only (Vector.fromList [1 :: Int, 2, 3])
  query1With (singleField $ compositeTypeDecoder $ rowDecoder @(Text, String, PGArray Text, PGArray Int64)) conn "SELECT ROW('abc', 'def', '{ghc,xyz,qwerty}', '{9,8,7}')::mixed_text" `shouldReturn` ("abc", "def", PGArray ["ghc", "xyz", "qwerty"], PGArray [9, 8, 7])

data Person = Person {name :: Text, born :: Day, heightMeters :: Double}
  deriving stock (Generic)
  deriving anyclass (FromPgRow)

-- | Due to our rewrite rules (see Note [singleField notRewrittenFieldDecoder rewrite rules]),
-- it's a bit hard to test our FieldDecoders directly - without the specialized row
-- decoders taking their place.
-- This helps with that by having a NOINLINE annotation ensure the rules don't
-- apply.
{-# NOINLINE notRewrittenFieldDecoder #-}
notRewrittenFieldDecoder :: (FromPgField a) => FieldDecoder a
notRewrittenFieldDecoder = fieldDecoder

data ValueOfManyTypes = ValueBool Bool | ValueInt Int | ValueDay Day | ValueText Text
  deriving stock (Eq, Show)

instance FromPgField ValueOfManyTypes where
  fieldDecoder = (ValueBool <$> fieldDecoder) <> (ValueInt <$> fieldDecoder) <> (ValueDay <$> fieldDecoder) <> (ValueText <$> fieldDecoder)

-- | Tests the *FI variants of our methods. They're useful for apps that allow users to
-- supply queries directly, since in those cases you don't know the types or how many
-- fields the query will fetch.
fieldInfosRowDecoder :: HPgConnection -> IO ()
fieldInfosRowDecoder conn = do
  let qry = "SELECT 1, true, '2020-01-01'::date, 'abc'::text"
  (res1IO, res2IO) <-
    runPipeline conn $
      (,)
        -- One of the decoders uses `FieldInfo` directly, the other uses the FromPgField
        -- decoder, which uses "alternatives" (semigroup concat, actually).
        -- They're pretty much the same thing, but exercise slightly different code paths,
        -- particularly the Semigroup instances (which rely on parsing failure) for one,
        -- so sort of useful to have.
        <$> pipelineWithFI buildRowDec qry
        <*> pipelineWithFI buildRowDec2 qry
  [res1] <- res1IO
  [res2] <- res2IO
  res1 `shouldBe` res2

  -- Now we expect decoding failure messages for an unsupported type
  queryWithFI buildRowDec conn "SELECT 1.34::real" `shouldThrow` irrecoverableErrorWithMsg "Not one of the accepted types"
  queryWithFI buildRowDec2 conn "SELECT 1.34::real" `shouldThrow` irrecoverableErrorWithMsg "Query result column types do not match expected column types"
  where
    buildRowDec :: [FieldInfo] -> RowDecoder [ValueOfManyTypes]
    buildRowDec = traverse buildFieldDec

    buildRowDec2 :: [FieldInfo] -> RowDecoder [ValueOfManyTypes]
    buildRowDec2 = traverse (const $ singleField fieldDecoder)

    buildFieldDec :: FieldInfo -> RowDecoder ValueOfManyTypes
    buildFieldDec fi
      | fi.fieldTypeOid == boolOid = ValueBool <$> fieldRowDecoder
      | fi.fieldTypeOid == int4Oid = ValueInt <$> fieldRowDecoder
      | fi.fieldTypeOid == dateOid = ValueDay <$> fieldRowDecoder
      | fi.fieldTypeOid == textOid = ValueText <$> fieldRowDecoder
      | otherwise = failSingleFieldRowDecoder "Not one of the accepted types"
