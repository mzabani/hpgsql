module Hpgsql.Internal
  ( -- * Connection
    connect,
    connectOpts,
    defaultConnectOpts,
    withConnection,
    withConnectionOpts,
    closeGracefully,
    closeForcefully,
    connectionIsClosed,

    -- * Query
    query,
    queryWith,
    queryWithFI,
    queryMWith,
    queryS,
    querySWith,
    querySWithFI,
    querySMWith,
    query1,
    query1With,
    queryMay,
    queryMayWith,
    execute,
    execute_,

    -- * Pipeline
    Pipeline,
    runPipeline,
    pipelineS,
    pipelineSWith,
    pipelineSWithFI,
    pipelineSMWith,
    pipeline,
    pipelineWith,
    pipelineWithFI,
    pipelineExec,
    pipelineExec_,
    pipeline1,
    pipeline1With,
    pipelineMay,
    pipelineMayWith,

    -- * Copy
    copyStart,
    copyEnd,
    putCopyData,
    withCopy,
    withCopy_,
    copyFrom,
    copyFromS,

    -- * Pool
    resetConnectionState,

    -- * Transaction
    transactionStatus,

    -- * Notifications
    getNotification,
    getNotificationNonBlocking,

    -- * Type info
    refreshTypeInfoCache,
    resetTypeInfoCache,
    getParameterStatus,
    getBackendPid,

    -- * Misc
    cancelActiveStatement,

    -- * Infrastructure (not re-exported publicly)
    connectionReadyForNewPipeline,
    fullTransactionStatus,
    receiveNextMsgWithMaskedContinuation,
    receiveNextMsgWithMaskedContinuationButDontThrowOnParsingFailure,
    sendCancellationRequest,
    isLastInPipeline,
    updateConnStateTxn,
    withControlMsgsLock,
    receiveOutstandingResponseMsgsAtomically,
    consumeResults,
    consumeResultsIgnoreRows,
    consumeStreamingResults,
    WhichRowDecoder (..),
    mkPostgresError,
    throwPostgresError,
    throwIrrecoverableErrorWithStatement,
    lookupQueryText,
    sendPipeline,
    waitUntilPipelineIsReadyForNewQuery,
    acquireOwnershipOfOrphanedQueries,
    nonAtomicSendMsg,
    rethrowAsIrrecoverable,
    atomicallySendControlMsgs,
    atomicallySendControlMsgs_,
    SomeMessage (..),
    runPipelineInternal,
    InternalConnectOrCancelRequest (..),
    internalConnectOrCancel,
    debugPrint,
    _globalDebugLock,
    timeDebugNonBlockingOperation,
    chunkBuildersBySize,
    pipelineExecInternal,
    pipelineM,
    withCopyInternal,
    copyEndInternal,
    putCopyError,
  )
where

import Control.Applicative (Alternative (..))
import Control.Concurrent (modifyMVar, modifyMVar_, readMVar)
import Control.Concurrent.MVar (MVar, newMVar)
import Control.Concurrent.STM (STM, TVar)
import qualified Control.Concurrent.STM as STM
import Control.Exception.Safe (Exception (..), MonadThrow, SomeException, bracket, bracketOnError, finally, handleJust, mask, mask_, onException, throw, toException, tryJust)
import Control.Monad (foldM, forM, forM_, join, unless, void, when)
import Data.ByteString (ByteString)
import qualified Data.ByteString.Lazy as LBS
import Data.Data (Proxy (..))
import Data.Either (isLeft, isRight)
import Data.IORef (atomicWriteIORef, newIORef, readIORef)
import Data.Int (Int32, Int64)
import qualified Data.List as List
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NE
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, isJust, mapMaybe)
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Text.Encoding (decodeUtf8)
import qualified Data.Text.IO as Text
import Data.Time (DiffTime, diffTimeToPicoseconds, secondsToDiffTime)
import GHC.Conc (ThreadStatus (..), threadStatus)
import Hpgsql.Base
import qualified Hpgsql.Builder as Builder
import Hpgsql.Encoding.Internal (FieldInfo (FieldInfo), FromPgRow (..), RowDecoder (..), RowEncoder (..), ToPgRow (..))
import Hpgsql.Encoding.RowDecoderMonadic (ConversionState (..), RowDecoderMonadic (..))
import Hpgsql.Internal.InternalTypes (BindComplete (..), CommandComplete (..), ConnectOpts (..), ConnectionString (..), CopyInResponse (..), CopyQueryState (..), DataRow (..), Either3 (..), EncodingContext (..), ErrorDetail (..), ErrorResponse (..), HPgConnection (..), InternalConnectionState (..), IrrecoverableHpgsqlError (..), MustRollbackState (..), NoData (..), NotificationResponse (..), ParseComplete (..), Pipeline (..), PipelineState (..), PostgresError (..), PreparedStatementName, Query (..), QueryId (..), QueryProtocol (..), QueryState (..), ReadyForQuery (..), ResetConnectionOpts (..), ResponseMsg (..), ResponseMsgsReceived (..), RowDescription (..), SingleQuery (..), TransactionStatus (..), WeakThreadId (..), mkMutex, queryToByteString, statementSucceeded, throwIrrecoverableError)
import Hpgsql.Internal.PinnedByteArray (LazyPinnedByteArray, takePgMessageIdentAndLen)
import qualified Hpgsql.Internal.PinnedByteArray as PBA
import Hpgsql.Locking (getMyWeakThreadId, withMutex)
import Hpgsql.Msgs (AuthenticationMethod (..), AuthenticationResponse (..), BackendKeyData (..), Bind (..), CancelRequest (..), CopyData (..), CopyDone (..), Describe (..), Execute (..), FromPgMessage (..), NoticeResponse (..), ParameterStatus (..), Parse (..), PasswordMessage (..), PgMsgParser (..), SASLInitialResponse (..), SASLResponse (..), StartupMessage (..), Sync (..), Terminate (..), ToPgMessage (..), parsePgMessage)
import qualified Hpgsql.Msgs as Msgs
import Hpgsql.Networking (RecvResult (..), SendResult (..), recvNonBlocking, sendNonBlocking, socketWaitRead, socketWaitWrite)
import Hpgsql.Query (breakQueryIntoStatements, mkQuery)
import qualified Hpgsql.ScramSHA256 as ScramSHA256
import qualified Hpgsql.SimpleParser as Parser
import Hpgsql.TypeInfo (ArrayTypeDetails (..), DomainTypeDetails (..), TypeDetails (..), TypeInfo (..), buildTypeInfoCache, builtinPgTypesMap)
import Network.Socket (AddrInfo (..))
import qualified Network.Socket as Socket
import qualified Network.Socket.ByteString as SocketBS
import qualified Network.Socket.ByteString.Lazy as SocketLBS
import Streaming (Of (..), Stream)
import qualified Streaming as S
import qualified Streaming.Prelude as S
import System.IO (stderr)
import System.IO.Error (isResourceVanishedError)
import System.IO.Unsafe (unsafePerformIO)
import System.Mem.Weak (deRefWeak)
import System.Timeout (timeout)

-- | Returns a Left with the current pipeline if connection is not ready for a new pipeline, a Right
-- with the current transaction status otherwise.
connectionReadyForNewPipeline :: InternalConnectionState -> Either (NonEmpty QueryState) TransactionStatus
connectionReadyForNewPipeline (pipelineStmts . currentPipeline -> pip) =
  -- You can tell there are two ways to represent no active pipeline, aka being ready
  -- to send a new query: and empty pipeline and a pipeline with a ReadyForQuery received.
  -- This might seem silly, but it really helps resuming interrupted execution from a point
  -- when ReadyForQuery was already received, because we can still associate a ReadyForQuery
  -- with a QueryId.
  -- The empty list should only exist immediately after connecting and before the very first
  -- query is sent. After that it's never empty again as new pipelines replace old ones.
  case pip of
    [] -> Right TransIdle
    (q1 : qs) -> case headMaybe $
      mapMaybe
        ( \qstate -> case responseMsgsState qstate of
            ReadyForQueryReceived _ (ReadyForQuery s) -> Just s
            _ -> Nothing
        )
        pip of
      Nothing -> Left (q1 :| qs)
      Just st -> Right st

-- | Returns the transaction's status _before_ the current pipeline was sent
-- and the current transaction status.
-- The former can be used to determine if the pipeline was initiated inside
-- an explicit or implicit transaction.
fullTransactionStatus :: TVar InternalConnectionState -> STM (TransactionStatus, TransactionStatus)
fullTransactionStatus sttv = do
  st <- STM.readTVar sttv
  (st.transactionStatusBeforeCurrentPipeline,) <$> case connectionReadyForNewPipeline st of
    Right s -> pure s
    Left pip ->
      pure $
        if any
          ( ( \case
                ErrorResponseReceived _ _ -> True
                _ -> False
            )
              . responseMsgsState
          )
          pip
          then
            TransInError
          else TransActive

-- | The current transaction status.
-- Note that if `withTransaction` is interruped by an asynchronous exception,
-- this may still report `TransActive` until you run your next command.
-- See `withTransaction` for details.
transactionStatus :: HPgConnection -> IO TransactionStatus
transactionStatus conn = snd <$> STM.atomically (fullTransactionStatus conn.internalConnectionState)

connect :: ConnectionString -> DiffTime -> IO HPgConnection
connect =
  connectOpts defaultConnectOpts

connectOpts :: ConnectOpts -> ConnectionString -> DiffTime -> IO HPgConnection
connectOpts =
  internalConnectOrCancel
    Connect

defaultConnectOpts :: ConnectOpts
defaultConnectOpts =
  ConnectOpts
    { killedThreadPollIntervalMs = 500,
      cancellationRequestResendIntervalMs = 500,
      fillTypeInfoCache = True,
      recvChunkSize = 16000
    }

data InternalConnectOrCancelRequest a where
  Connect :: InternalConnectOrCancelRequest HPgConnection
  CancelNotConnect :: CancelRequest -> AddrInfo -> InternalConnectOrCancelRequest ()

internalConnectOrCancel :: InternalConnectOrCancelRequest a -> ConnectOpts -> ConnectionString -> DiffTime -> IO a
internalConnectOrCancel connectOrCancel connOpts originalConnStr@ConnectionString {..} conntimeout = do
  sockOrTimeout <- timeout (fromInteger $ diffTimeToPicoseconds conntimeout `div` 1_000_000) getConnectedSocket
  case sockOrTimeout of
    Nothing -> throwIrrecoverableError "Could not connect in the supplied timeout"
    -- TODO: It's still possible for an asynchronous exception to interrupt this before the `onException` handler is installed
    Just (sock, addrInfo) -> flip onException (Socket.close sock) $ do
      Socket.withFdSocket sock Socket.getNonBlock >>= \case
        False -> throwIrrecoverableError "Socket is not marked as non-blocking, which is not supported by hpgsql. You might be running on an unsupported platform"
        True -> pure ()
      socketIsClosed <- newMVar False
      recvBuffer <- newIORef PBA.emptyLazyPBA
      sendBuffer <- newMVar mempty
      socketMutex <- mkMutex
      let encodingContext = EncodingContext builtinPgTypesMap
      connParams <- newMVar mempty
      notifQueue <- STM.newTQueueIO
      currentConnectionState <-
        STM.newTVarIO $
          InternalConnectionState
            { nextQueryId = 0,
              currentPipeline = PipelineState [] (pure ()),
              notificationsReceived = notifQueue,
              mustIssueRollbackBeforeNextCommand = NeedNotRollback,
              preparedStatementNames = mempty,
              transactionStatusBeforeCurrentPipeline = TransIdle,
              encodingContext
            }
      let hpgConnPartialDoNotReturn = HPgConnection sock socketIsClosed recvBuffer sendBuffer socketMutex originalConnStr addrInfo connParams currentConnectionState 0 "" connOpts
      case connectOrCancel of
        CancelNotConnect cancelRequest _ -> do
          nonAtomicSendMsg hpgConnPartialDoNotReturn cancelRequest
          -- We _must_ wait until the socket is closed _by the other end_ (PostgreSQL-the-server),
          -- because otherwise this cancellation request might be processed while the client sends
          -- another query. See https://www.postgresql.org/message-id/flat/27126.1126649920%40sss.pgh.pa.us#75364d0966758fccad56cd6c71547771
          void $ tryJust (\err -> if isResourceVanishedError err then Just () else Nothing) $ socketWaitRead (socket hpgConnPartialDoNotReturn)
          Socket.close sock
        Connect -> do
          debugPrint "Sending startup message"
          -- We set the client_encoding to UTF8 at connection time
          nonAtomicSendMsg hpgConnPartialDoNotReturn $ StartupMessage {user = Text.unpack user, database = Text.unpack database, options = "-c client_encoding=UTF8 " <> Text.unpack options}
          AuthenticationResponse authMethod <- receiveNextMsgWithMaskedContinuationButDontThrowOnParsingFailure hpgConnPartialDoNotReturn (msgParser @Msgs.AuthenticationResponse) $ \case
            Right knownAuthMsg -> pure knownAuthMsg
            Left unknownAuthMsg -> throwIrrecoverableError $ "Received unknown authentication message from PostgreSQL. This is probably an authentication method unsupported by hpgsql. More details about the message: " <> Text.pack (show unknownAuthMsg)
          case authMethod of
            AuthOk -> pure ()
            AuthCleartextPassword -> do
              nonAtomicSendMsg hpgConnPartialDoNotReturn $ PasswordMessage authMethod (Text.unpack user) (Text.unpack password)
              receiveAuthOkOrThrow hpgConnPartialDoNotReturn
            AuthMD5Password _ -> do
              nonAtomicSendMsg hpgConnPartialDoNotReturn $ PasswordMessage authMethod (Text.unpack user) (Text.unpack password)
              receiveAuthOkOrThrow hpgConnPartialDoNotReturn
            AuthSASL mechanisms
              | "SCRAM-SHA-256" `elem` mechanisms -> do
                  -- 1. Generate and send client-first-message
                  clientFirstMsg <- ScramSHA256.generateClientFirstMessage
                  nonAtomicSendMsg hpgConnPartialDoNotReturn $ SASLInitialResponse "SCRAM-SHA-256" clientFirstMsg.fullMessage

                  -- 2. Receive server-first-message
                  saslContinueMsg <-
                    receiveNextMsgUnsafe
                      hpgConnPartialDoNotReturn
                      (Right <$> msgParser @AuthenticationResponse <|> Left <$> msgParser @ErrorResponse)
                  serverFirst <- case saslContinueMsg of
                    Right (AuthenticationResponse (AuthSASLContinue d)) -> pure d
                    Left errResp -> throw $ IrrecoverableHpgsqlError {hpgsqlDetails = "SCRAM-SHA-256 authentication failed", innerException = Just $ toException $ mkPostgresError "" errResp, relatedStatement = Nothing}
                    _ -> throwIrrecoverableError "Expected AuthSASLContinue during SCRAM-SHA-256 authentication"

                  -- 3. Generate and send client-final-message
                  clientFinalMsg <- case ScramSHA256.handleServerFirstMsg password clientFirstMsg serverFirst of
                    Left err -> throwIrrecoverableError $ "SCRAM-SHA-256 error: " <> Text.pack err
                    Right r -> pure r
                  nonAtomicSendMsg hpgConnPartialDoNotReturn $ SASLResponse clientFinalMsg

                  -- 4. Receive server-final-message
                  saslFinalMsg <-
                    receiveNextMsgUnsafe
                      hpgConnPartialDoNotReturn
                      (Right <$> msgParser @AuthenticationResponse <|> Left <$> msgParser @ErrorResponse)
                  case saslFinalMsg of
                    Right (AuthenticationResponse (AuthSASLFinal serverFinalData)) ->
                      case ScramSHA256.verifyServerFinal clientFinalMsg serverFinalData of
                        Left err -> throwIrrecoverableError $ "SCRAM-SHA-256 server verification failed: " <> Text.pack err
                        Right () -> pure ()
                    Left errResp -> throw $ IrrecoverableHpgsqlError {hpgsqlDetails = "SCRAM-SHA-256 authentication failed", innerException = Just $ toException $ mkPostgresError "" errResp, relatedStatement = Nothing}
                    _ -> throwIrrecoverableError "Expected AuthSASLFinal during SCRAM-SHA-256 authentication"

                  -- 5. Receive AuthOk
                  receiveAuthOkOrThrow hpgConnPartialDoNotReturn
            _ -> throwIrrecoverableError $ "Hpgsql does not yet support authenticating with method " <> Text.pack (show authMethod)
          errorOrBackendKeyData <- receiveNextMsgUnsafe hpgConnPartialDoNotReturn $ Right <$> msgParser @BackendKeyData <|> Left <$> msgParser @ErrorResponse
          case errorOrBackendKeyData of
            Left errResp -> throw $ IrrecoverableHpgsqlError {hpgsqlDetails = "Socket connected but postgresql threw an error during connection startup handshake", innerException = Just $ toException $ mkPostgresError "" errResp, relatedStatement = Nothing}
            Right backendKeyData -> do
              readyForQueryOrError <- receiveNextMsgUnsafe hpgConnPartialDoNotReturn $ Right <$> msgParser @ReadyForQuery <|> Left <$> msgParser @ErrorResponse
              case readyForQueryOrError of
                Left errResp -> throw $ IrrecoverableHpgsqlError {hpgsqlDetails = "A postgresql error happened while connecting", innerException = Just $ toException $ mkPostgresError "" errResp, relatedStatement = Nothing}
                Right ReadyForQuery {} -> pure ()
              debugPrint $ "Connected with backend PID " ++ show (backendPid backendKeyData)
              let finalConn = hpgConnPartialDoNotReturn {connPid = backendPid backendKeyData, cancelSecretKey = backendSecretKey backendKeyData}
              when (fillTypeInfoCache connOpts) $ join $ runPipeline finalConn $ refreshTypeInfoCache finalConn
              pure finalConn
  where
    -- \| Unsafe version of `withSafeReceiveNextMsg`.
    receiveNextMsgUnsafe :: (Show a) => HPgConnection -> PgMsgParser a -> IO a
    receiveNextMsgUnsafe conn parser = receiveNextMsgWithMaskedContinuation conn parser pure

    receiveAuthOkOrThrow :: HPgConnection -> IO ()
    receiveAuthOkOrThrow conn = do
      authMsg <- receiveNextMsgUnsafe conn (Right <$> msgParser @AuthenticationResponse <|> Left <$> msgParser @ErrorResponse)
      case authMsg of
        Left errResp -> throw $ IrrecoverableHpgsqlError {hpgsqlDetails = "A postgresql error happened while connecting", innerException = Just $ toException $ mkPostgresError "" errResp, relatedStatement = Nothing}
        Right (AuthenticationResponse authMethod) ->
          case authMethod of
            AuthOk -> pure ()
            _ -> throwIrrecoverableError "Failed to authenticate user."

    getConnectedSocket = rethrowAsIrrecoverable $ do
      addrInfo <- case connectOrCancel of
        CancelNotConnect _ addrInfo -> pure addrInfo
        Connect ->
          if "/" `Text.isInfixOf` hostname
            then
              pure
                AddrInfo
                  { addrFlags = [],
                    addrFamily = Socket.AF_UNIX,
                    addrSocketType = Socket.Stream,
                    addrProtocol = Socket.defaultProtocol,
                    addrAddress = Socket.SockAddrUnix $ Text.unpack (Text.dropWhileEnd (== '/') hostname) ++ "/.s.PGSQL." ++ show port,
                    addrCanonName = Nothing
                  }
            else do
              addrInfos <- Socket.getAddrInfo (Just Socket.defaultHints {Socket.addrSocketType = Socket.Stream}) (Just $ Text.unpack hostname) (Just $ show port)
              case addrInfos of
                [] -> throwIrrecoverableError "Could not resolve address"
                addrInfo : _ -> pure addrInfo
      -- TODO: It's still possible for an asynchronous exception to interrupt this before the `onException` handler is installed
      sock <- Socket.openSocket addrInfo
      flip onException (Socket.close sock) $ do
        Socket.connect sock (Socket.addrAddress addrInfo)
        pure (sock, addrInfo)

-- | Fetches custom types from postgres and refreshes this connection's
-- internal typeInfo cache with them.
-- Note that builtin postgres types are always available in the typeInfo cache;
-- this just refreshes any other custom types, including removing those that
-- no longer exist and adding new ones.
-- Hpgsql runs this automatically for new connections unless you disable it.
-- This is a Pipeline so you can batch it with other commands for reduced latency.
-- See `ConnectOpts` and `resetTypeInfoCache` for more.
refreshTypeInfoCache :: HPgConnection -> Pipeline (IO ())
refreshTypeInfoCache conn =
  -- https://www.postgresql.org/docs/current/system-catalog-initial-data.html#SYSTEM-CATALOG-OID-ASSIGNMENT
  -- says "OIDs assigned during normal database operation are constrained to be 16384 or higher. This ensures that the range 10000—16383 is free for OIDs assigned automatically by genbki.pl or during initdb. These automatically-assigned OIDs are not considered stable, and may change from one installation to another."
  let fetchPipeline = pipeline "select oid, typname, typarray, typelem, typcategory, typtype, typbasetype from pg_catalog.pg_type WHERE oid >= 16384"
   in fillTypeInfoCache <$> fetchPipeline
  where
    fillTypeInfoCache queryResultsIO = do
      queryResults <- queryResultsIO
      let customTypes = buildTypeInfoCache $ map (\(oid, typname, typarray, typelem, typcategory, typtype, typbasetype) -> TypeInfo oid typname (if typarray == 0 then Nothing else Just typarray) (toTypeDetails typelem typcategory typtype typbasetype)) queryResults
      STM.atomically $ do
        st <- STM.readTVar conn.internalConnectionState
        STM.writeTVar conn.internalConnectionState $ st {encodingContext = EncodingContext $ customTypes <> builtinPgTypesMap}
    toTypeDetails typelem typcategory typtype typbasetype = case (typcategory, typtype) of
      ('A', _) -> ArrayType (ArrayTypeDetails typelem)
      (_, 'c') -> CompositeType
      (_, 'd') -> DomainType (DomainTypeDetails typbasetype)
      (_, 'e') -> EnumType
      (_, 'p') -> PseudoType
      (_, 'r') -> RangeType
      (_, 'm') -> MultiRangeType
      _ -> BasicType

-- | Useful to reset the connection's internal typeInfo cache
-- to the builtin postgres types.
resetTypeInfoCache :: HPgConnection -> IO ()
resetTypeInfoCache conn = STM.atomically $ do
  st <- STM.readTVar conn.internalConnectionState
  STM.writeTVar conn.internalConnectionState $ st {encodingContext = EncodingContext builtinPgTypesMap}

-- | See https://www.postgresql.org/docs/current/protocol-flow.html#PROTOCOL-ASYNC for a list
-- of parameters that this is capable of querying.
getParameterStatus :: HPgConnection -> Text -> IO (Maybe Text)
getParameterStatus HPgConnection {parameterStatusMap} paramName = Map.lookup paramName <$> readMVar parameterStatusMap

getBackendPid :: HPgConnection -> Int32
getBackendPid HPgConnection {connPid} = connPid

-- | Resets many forms of connection state in an attempt to make it
-- as similar as possible to a newly opened connection. It can be useful to
-- run this before e.g. putting a connection back into a connection pool.
-- Check `ResetConnectionOpts` for more details.
resetConnectionState ::
  HPgConnection ->
  -- | Pass `Nothing` to use defaults.
  Maybe ResetConnectionOpts ->
  IO ()
resetConnectionState conn@HPgConnection {internalConnectionState} mCleanOpts = do
  let deallocateStmt :: ByteString = "DEALLOCATE ALL"
      stmts =
        -- What if there are notifications in the socket buffer? It seems reasonable to assume that when
        -- running "UNLISTEN *" those would be received, so this might be fine as long as we
        -- clear the internal queue _after_ "UNLISTEN *".
        (if cleanOpts.unlistenAll then ["UNLISTEN *"] else [])
          ++ (if cleanOpts.closeAllCursors then ["CLOSE ALL"] else [])
          ++ (if cleanOpts.resetAll then ["RESET ALL"] else [])
          ++ (if cleanOpts.resetRole then ["SET SESSION AUTHORIZATION DEFAULT"] else [])
          -- `DEALLOCATE ALL` is not transactional, so even if later statements in the pipeline fail,
          -- postgress will have deallocated prepared statements if this succeeds on its own.
          -- This is actually reasonable because prepared statements semantics are meant for sessions, not
          -- transactions. See https://www.postgresql.org/message-id/flat/20040623161636.GA38671%40xs4all.nl
          ++ (if cleanOpts.deallocatePreparedStmts then [mkQuery deallocateStmt ()] else [])
          ++ (if cleanOpts.deallocatePreparedStmts then ["DISCARD PLANS"] else [])
          ++ (if cleanOpts.releaseAdvisoryLocks then ["SELECT pg_advisory_unlock_all()"] else [])
          ++ (if cleanOpts.discardTempTables then ["DISCARD TEMP"] else [])
          ++ (if cleanOpts.discardSequences then ["DISCARD SEQUENCES"] else [])
      clearInternalState = do
        st <- STM.readTVar internalConnectionState
        -- Remember that if `DEALLOCATE ALL` succeeds, prepared statements have been deallocated
        -- even if the rest of the pipeline fails.
        when (any (\qs -> qs.queryText == deallocateStmt && statementSucceeded qs) st.currentPipeline.pipelineStmts) clearInternalPreparedStmtsCache
        when
          (cleanOpts.unlistenAll && all statementSucceeded st.currentPipeline.pipelineStmts)
          clearInternalNotificationQueue
  runPipelineInternal conn WaitUntilPipelineReadyForNewQuery (traverse pipelineExec_ stmts) SendPipelineHooks {afterPipelineReadyForNewQuery = assertNoOpenTransaction, onMsgsSentTxn = pure (), onPipelineConsumedTxn = clearInternalState} >>= sequence_
  where
    cleanOpts = fromMaybe ResetConnectionOpts {closeAllCursors = True, resetAll = True, resetRole = True, deallocatePreparedStmts = False, unlistenAll = True, releaseAdvisoryLocks = True, discardTempTables = True, discardSequences = True, checkTransactionState = True} mCleanOpts
    assertNoOpenTransaction = when cleanOpts.checkTransactionState $ do
      txnStatus <- snd <$> fullTransactionStatus internalConnectionState
      unless (txnStatus == TransIdle) $ throwIrrecoverableError $ "The connection's transaction was left in an invalid state: " <> Text.pack (show txnStatus) <> ". Make sure to close this connection with `closeForcefully`"
    clearInternalNotificationQueue = do
      st <- STM.readTVar internalConnectionState
      emptyQueue <- STM.newTQueue
      STM.writeTVar internalConnectionState $ st {notificationsReceived = emptyQueue}
    clearInternalPreparedStmtsCache = do
      st <- STM.readTVar internalConnectionState
      STM.writeTVar internalConnectionState $ st {preparedStatementNames = mempty}

-- | Closes the connection with postgres. Do not use this in exception handlers; use `closeForcefully`
-- instead.
closeGracefully :: HPgConnection -> IO ()
closeGracefully conn = closeInternalFinally conn $ do
  withControlMsgsLock
    conn
    (const $ pure ())
    (const $ pure ())
    $ \() -> do
      nonAtomicSendMsg conn Terminate

-- | Closes the connection with postgres as quickly as possible, without
-- the proper postgres protocol handshake procedures. This is equivalent to
-- closing the connection's socket in the kernel without making postgres
-- aware of it.
-- Use this if you need to close the connection in exception handlers or
-- if you received an irrecoverable Hpgsql exception.
closeForcefully :: HPgConnection -> IO ()
closeForcefully conn = closeInternalFinally conn $ pure ()

-- | Returns `True` if the connection has already been closed.
connectionIsClosed :: HPgConnection -> IO Bool
connectionIsClosed conn = readMVar conn.socketClosed

closeInternalFinally :: HPgConnection -> IO () -> IO ()
closeInternalFinally conn f = do
  isClosed <- readMVar conn.socketClosed
  unless isClosed $ finally f (Socket.close conn.socket >> modifyMVar_ conn.socketClosed (const $ pure True))

withConnection :: ConnectionString -> DiffTime -> (HPgConnection -> IO a) -> IO a
withConnection connstr conntimeout f = bracketOnError (connect connstr conntimeout) closeForcefully $ \conn -> do
  res <- f conn
  closeGracefully conn
  pure res

withConnectionOpts :: ConnectOpts -> ConnectionString -> DiffTime -> (HPgConnection -> IO a) -> IO a
withConnectionOpts connOpts connstr conntimeout f = bracketOnError (connectOpts connOpts connstr conntimeout) closeForcefully $ \conn -> do
  res <- f conn
  closeGracefully conn
  pure res

-- | Just like `receiveNextMsgWithMaskedContinuation` but passes a `Maybe a` to
-- the continuation instead of throwing an exception on parser failure. On parsing
-- failure, this makes sure the message buffer remains unaltered.
receiveNextMsgWithMaskedContinuation :: (Show a) => HPgConnection -> PgMsgParser a -> (a -> STM b) -> IO b
receiveNextMsgWithMaskedContinuation conn parser f =
  receiveNextMsgWithMaskedContinuationButDontThrowOnParsingFailure conn parser $ \case
    Right p -> f p
    Left (msgIdentChar, mPgError) -> throw IrrecoverableHpgsqlError {hpgsqlDetails = "Could not parse postgres message with ident char " <> Text.pack (show msgIdentChar) <> ". This is an internal error in Hpgsql. Please report it.", innerException = toException <$> mPgError, relatedStatement = Nothing}

data ReceiveWhat a b where
  ReceiveDataRows :: ByteString -> Parser.Parser a -> ReceiveWhat [a] (Maybe (NonEmpty a))
  ReceiveArbitraryMsg :: PgMsgParser a -> (Either (Char, Maybe PostgresError) a -> STM b) -> ReceiveWhat a b

-- | Masks asynchronous exceptions in between the moment the message is extracted from
-- the internal buffer and the supplied function runs to completion.
-- This is important for control messages (i.e. not `DataRow`) because if you extract a
-- message from the buffer, you must be able to update the connection's internal state,
-- lest it will be left in a very broken place.
receiveNextMsgWithMaskedContinuationButDontThrowOnParsingFailure :: (Show a) => HPgConnection -> PgMsgParser a -> (Either (Char, Maybe PostgresError) a -> STM b) -> IO b
receiveNextMsgWithMaskedContinuationButDontThrowOnParsingFailure conn parser f = receiveNextMsgGeneric conn (ReceiveArbitraryMsg parser f)

-- | Masks asynchronous exceptions in between the moment the message is extracted from
-- the internal buffer and the supplied function runs to completion.
-- This is important for control messages (i.e. not `DataRow`) because if you extract a
-- message from the buffer, you must be able to update the connection's internal state,
-- lest it will be left in a very broken place.
receiveNextMsgGeneric :: HPgConnection -> ReceiveWhat a b -> IO b
receiveNextMsgGeneric conn@HPgConnection {socket, recvBuffer} receiveWhat = do
  -- We need to preserve the invariant that the internal buffer's first byte is
  -- always the first byte of a valid Message while keeping this function
  -- interruptible.
  -- This means we can't extract a message partially from the internal buffer,
  -- due to the presence of asynchronous exceptions.
  -- So we append to the buffer up until it has been fully fetched,
  -- and then extract it from the buffer in one piece.
  (initialBuf, initialBufLen) <- receiveUntilBufferHasAtLeast 5
  let (msgIdentChar, lenPlus4) = fromMaybe (error "impossible") $ takePgMessageIdentAndLen initialBuf
  let lenLeftToFetch :: Int = fromIntegral $ lenPlus4 - 4
      fullMessageLen = 5 + lenLeftToFetch
  (nowBuf, nowBufLen) <- if initialBufLen >= fullMessageLen then pure (initialBuf, initialBufLen) else receiveUntilBufferHasAtLeast fullMessageLen
  let fullMsg = PBA.copyStrictSlice 0 fullMessageLen nowBuf
  receivedNoticeOrParameterSoTryAgain <- go msgIdentChar fullMsg nowBuf nowBufLen
  case receivedNoticeOrParameterSoTryAgain of
    Nothing -> receiveNextMsgGeneric conn receiveWhat
    Just res -> pure res
  where
    modifyIORefIO ioref io = do
      (!newC, !v) <- io
      atomicWriteIORef ioref newC
      pure v
    -- We mask_ because if the supplied STM action runs with a message extracted from
    -- the recvBuffer, then we _must_ remove that message from recvBuffer.
    -- Ideally we'd have non-retriable STM at the type-level here. Maybe later.
    -- Make sure to do very little work inside `go`!
    go msgIdentChar fullMsgPBA nowBuf nowBufLen = mask_ $ modifyIORefIO recvBuffer $ do
      let bufferWithoutMsg = PBA.fromStrict $ PBA.copyStrictSlice (PBA.length fullMsgPBA) (nowBufLen - PBA.length fullMsgPBA) nowBuf
          fullMsg = LBS.fromStrict $ PBA.toByteString fullMsgPBA
          handleUnexpectedMsg onNotAnyReasonableMsg =
            -- This could be a Notification, NOTICE or a ParameterStatus message, since these
            -- can be received _at any time_ according to the docs.
            case parsePgMessage msgIdentChar fullMsg (Left3 <$> msgParser @NotificationResponse <|> Middle3 <$> msgParser @NoticeResponse <|> Right3 <$> msgParser @ParameterStatus) of
              Just (Left3 notifResponse) -> do
                debugPrint "Received notification. Will add it to internal queue."
                STM.atomically $ do
                  sttv <- STM.readTVar $ internalConnectionState conn
                  STM.writeTQueue (notificationsReceived sttv) notifResponse
                pure (bufferWithoutMsg, Nothing)
              Just (Middle3 (NoticeResponse details)) -> do
                let severity =
                      fromMaybe
                        "Notice of unknown severity"
                        (Map.lookup ErrorSeverity details)
                    humanmsg = fromMaybe "no message" (Map.lookup ErrorHumanReadableMsg details)
                Text.hPutStrLn stderr $ decodeUtf8 $ LBS.toStrict $ severity <> ": " <> humanmsg
                pure (bufferWithoutMsg, Nothing)
              Just (Right3 (ParameterStatus {..})) -> do
                when (parameterName == "client_encoding" && parameterValue /= "UTF8") $ throwIrrecoverableError $ "Postgres sent us a change of client_encoding to not UTF8, and Hpgsql only supports UTF8. The encoding postgres sent us is " <> parameterValue
                modifyMVar_ (parameterStatusMap conn) $ \(!paramMap) -> pure (Map.insert parameterName parameterValue paramMap)
                pure (bufferWithoutMsg, Nothing)
              Nothing -> do
                -- Just in case this is a postgres error, it might include useful information,
                -- so we spit that out
                let mPgError = mkPostgresError "" <$> parsePgMessage msgIdentChar fullMsg (msgParser @ErrorResponse)
                fmap (nowBuf,) $ Just <$> STM.atomically (onNotAnyReasonableMsg (msgIdentChar, mPgError))
      case receiveWhat of
        ReceiveDataRows queryText rowDec ->
          -- Parse as many DataRows as we can to do as much work as we can per buffer "churn"
          let strictNowBuf = PBA.toStrict nowBuf
           in case Parser.parseOnly (Parser.parseAtLeastOne rowDec) strictNowBuf of
                Parser.ParseOk rows unconsumedBufferBegin -> do
                  let unconsumedBuffer = PBA.drop unconsumedBufferBegin.idx strictNowBuf
                  debugPrint $ "Received " ++ show (NE.length rows) ++ " rows"
                  pure (PBA.fromStrict unconsumedBuffer, Just (Just rows))
                Parser.ParseFail err ->
                  -- This could still be the user-supplied parser is wrong, and yet there are still
                  -- rows to be decoded. In that case, we throw.
                  case Parser.parseOnly Parser.takeDataRow strictNowBuf of
                    Parser.ParseOk () _ -> throwIrrecoverableErrorWithStatement queryText (Text.pack err)
                    Parser.ParseFail _ -> handleUnexpectedMsg $ const $ pure Nothing -- No error when we stop receiving DataRows, only emptiness
        ReceiveArbitraryMsg parser f ->
          case parsePgMessage msgIdentChar fullMsg parser of
            Just msg -> fmap (bufferWithoutMsg,) $ Just <$> STM.atomically (f (Right msg))
            Nothing -> handleUnexpectedMsg (f . Left)

    -- \| Appends into the internal buffer by reading from the socket
    -- until the buffer has at least N bytes.
    -- Returns the current buffer and its length.
    receiveUntilBufferHasAtLeast :: Int -> IO (LazyPinnedByteArray, Int)
    receiveUntilBufferHasAtLeast minBytesNecessary = do
      currentBuffer <- readIORef recvBuffer
      let nBytesInBuffer = PBA.lazyLength currentBuffer
      if nBytesInBuffer >= minBytesNecessary
        then pure (currentBuffer, nBytesInBuffer)
        else do
          -- This takes from the kernel's recv buffer and appends to our buffer atomically,
          -- or an exception is thrown when receiving.
          mask $ \restore -> rethrowAsIrrecoverable $ do
            restore $ socketWaitRead socket
            recvRes <- timeDebugNonBlockingOperation "recv" $ recvNonBlocking socket (max conn.connOpts.recvChunkSize $ fromIntegral $ minBytesNecessary - nBytesInBuffer)
            case recvRes of
              RecvSuccess someBytes -> atomicWriteIORef recvBuffer (currentBuffer `PBA.append` someBytes)
              RecvRemotePeerClosed ->
                throwIrrecoverableError "recv: Remote peer has closed the connection"
              RecvTryAgain -> pure ()
          receiveUntilBufferHasAtLeast minBytesNecessary

sendCancellationRequest :: HPgConnection -> IO ()
sendCancellationRequest conn = do
  copyState <-
    STM.atomically $
      STM.readTVar (internalConnectionState conn) >>= \st -> pure $ case st.currentPipeline.pipelineStmts of
        [QueryState {queryProtocol = CopyQuery copyState}] -> Just copyState
        _ -> Nothing
  let markCopyFailSent = do
        let sttv = internalConnectionState conn
        st <- STM.readTVar sttv
        case st.currentPipeline.pipelineStmts of
          [qs@QueryState {queryProtocol = CopyQuery StillCopying}] -> STM.writeTVar (internalConnectionState conn) $ st {currentPipeline = PipelineState [qs {queryProtocol = CopyQuery CopyFailAndSyncSent}] st.currentPipeline.onPipelineConsumed}
          _ -> throwIrrecoverableError "Impossible: when marking CopyFail state was invalid"
  case copyState of
    Just StillCopying ->
      atomicallySendControlMsgs_ conn ([SomeMessage $ Msgs.CopyFail "COPY statement cancelled by Hpgsql", SomeMessage Sync], markCopyFailSent)
    Just CopyDoneAndSyncSent ->
      pure
        () -- Already finished, nothing to cancel
    Just CopyFailAndSyncSent ->
      pure
        () -- Already cancelled, no need to send another
    Nothing ->
      internalConnectOrCancel
        (CancelNotConnect (CancelRequest conn.connPid conn.cancelSecretKey) conn.connectedTo)
        (connOpts conn)
        (originalConnStr conn)
        (secondsToDiffTime 30)

isLastInPipeline :: HPgConnection -> QueryId -> IO Bool
isLastInPipeline conn qryId = STM.atomically $ updateConnStateTxn conn $ \sttv -> do
  InternalConnectionState {currentPipeline = PipelineState {pipelineStmts = queries}} <- STM.readTVar sttv
  pure $ case lastMaybe queries of
    Nothing -> False
    Just q -> queryIdentifier q == qryId

updateConnStateTxn :: HPgConnection -> (TVar InternalConnectionState -> STM a) -> STM a
updateConnStateTxn conn f = f (internalConnectionState conn)

-- | Run an acquire STM transaction, then the supplied function, then a release
-- STM transaction (bracket style), while holding a connection-level lock.
-- This is necessary for "control" messages, i.e. messages that affect the
-- connection's internal state.
withControlMsgsLock ::
  HPgConnection ->
  (TVar InternalConnectionState -> STM a) ->
  (TVar InternalConnectionState -> STM b) ->
  (a -> IO c) ->
  IO c
withControlMsgsLock conn@HPgConnection {socket, socketMutex} acqStm relStm f = do
  withMutex socketMutex $ do
    -- Check the connection status here as this function is in almost
    -- every code path
    connIsClosed <- connectionIsClosed conn
    when connIsClosed $ throwIrrecoverableError "Attempting to use a database connection that has been closed"
    -- The lock is acquired, so now we run flushSendBuffer
    -- so the caller will only see internal state after previous
    -- messages were sent
    flushSendBuffer
    bracket
      (STM.atomically $ updateConnStateTxn conn acqStm)
      (const $ void $ STM.atomically $ updateConnStateTxn conn relStm)
      ( \acq -> do
          res <- f acq
          -- Flush the send buffer that `f` may have populated and
          -- apply all internal connection state changes before we
          -- let the release STM transaction look at it.
          flushSendBuffer
          pure res
      )
  where
    flushSendBuffer :: IO ()
    flushSendBuffer =
      -- An exception here could be a socket error or something
      -- that forces us to discard the connection
      rethrowAsIrrecoverable $
        mask $
          \restore -> do
            let go = do
                  others <- modifyMVar conn.sendBuffer $ \case
                    [] -> pure ([], [])
                    buff@((!msgs, afterSentTxn) : xs) ->
                      if LBS.null msgs
                        then do
                          -- debugPrint "Finished sending msgs"
                          STM.atomically afterSentTxn
                          pure (xs, xs)
                        else do
                          restore $ socketWaitWrite socket
                          sendRes <- timeDebugNonBlockingOperation "sendNonBlocking" $ sendNonBlocking socket msgs
                          case sendRes of
                            SendSuccess n -> do
                              -- debugPrint $ "Sent " ++ show n ++ ". Left: " ++ show (LBS.length (LBS.drop n msgs))
                              let !remaining = LBS.drop n msgs
                                  fin = (remaining, afterSentTxn) : xs
                              pure (fin, fin)
                            SendTryAgain -> pure (buff, buff) -- `man 2 select` says "even if a file descriptor indicates as writable, a large write may still block"
                            SendRemotePeerClosed -> throwIrrecoverableError "send: Remote peer has closed the connection"

                  -- debugPrint $ show $ stop || null others
                  unless (null others) go
            go

-- | Receives the next response message for the given QueryId atomically, updates
-- internal connection state to reflect it, and returns the updated state alongside the
-- received message.
-- This also receives ReadyForQuery if the query is already in ErrorResponse or if it's the
-- last in the pipeline and has received CommandComplete.
-- If a pipeline has already received ReadyForQuery, this will return that ReadyForQuery
-- without receiving any new messages. This is helpful if a thread is interrupted
-- You don't want to use this for receiving DataRows in large scale, because the costs of
-- STM transactions apply here.
receiveOutstandingResponseMsgsAtomically :: WeakThreadId -> HPgConnection -> QueryId -> IO (Maybe ResponseMsg, ResponseMsgsReceived)
receiveOutstandingResponseMsgsAtomically thisThreadId conn qryId = do
  -- debugPrint $ "Internal state: [Waiting] until ok to receive response control messages for QueryId " ++ show qryId
  withControlMsgsLock
    conn
    -- Check last received message and take lock before receiving next message
    (getQueryStateIfSafeToReceiveMsg qryId thisThreadId)
    (const $ pure ())
    $ \qryState -> do
      case responseMsgsState qryState of
        NoMsgsReceived -> receiveParseOrBindCompleteAtomically
        ParseCompleteReceived _ -> receiveBindCompleteAtomically
        BindCompleteReceived _ -> receiveNoDataOrRowDescriptionOrCopyInResponseAtomically
        RowDescriptionOrNoDataOrCopyInResponseReceived _ -> receiveDataRowOrCommandCompleteAtomically
        ErrorResponseReceived _ _ -> receiveReadyForQueryAtomically
        state@(CommandCompleteReceived _ _) -> ifM (isLastInPipeline conn qryId) receiveReadyForQueryAtomically (pure (Nothing, state)) -- Nothing more to receive after CommandComplete unless it's the last query in the pipeline
        state@(ReadyForQueryReceived _ _) -> pure (Nothing, state) -- Definitely nothing to receive if we're here
  where
    -- \| We don't send a `Parse` msg for already-prepared statements, and so for those
    -- we don't even get a `ParseComplete`.
    -- We do have an assertion in `updateQueryStateIfFirstOrThrow` to ensure we aren't
    -- dismissive of messages arriving in unexpected order.
    receiveParseOrBindCompleteAtomically = receiveNextMsgWithMaskedContinuation conn (Right3 <$> msgParser @ParseComplete <|> Left3 <$> msgParser @ErrorResponse <|> Middle3 <$> msgParser @BindComplete) $ \msgE -> do
      updateQueryStateIfFirstOrThrow $ case msgE of
        Right3 msg -> RespParseComplete msg
        Middle3 msg -> RespBindComplete msg
        Left3 err -> RespErrorResponse err
    receiveBindCompleteAtomically = receiveNextMsgWithMaskedContinuation conn (Right <$> msgParser @BindComplete <|> Left <$> msgParser @ErrorResponse) $ \msgE -> do
      updateQueryStateIfFirstOrThrow $ case msgE of
        Right msg -> RespBindComplete msg
        Left err -> RespErrorResponse err
    receiveNoDataOrRowDescriptionOrCopyInResponseAtomically = receiveNextMsgWithMaskedContinuation conn (Right <$> (Right3 <$> msgParser @RowDescription <|> Left3 <$> msgParser @NoData <|> Middle3 <$> msgParser @CopyInResponse) <|> Left <$> msgParser @ErrorResponse) $ \msgE -> do
      updateQueryStateIfFirstOrThrow $ case msgE of
        Right (Left3 msg) -> RespNoData msg
        Right (Middle3 msg) -> RespCopyInResponse msg
        Right (Right3 msg) -> RespRowDescription msg
        Left err -> RespErrorResponse err
    receiveDataRowOrCommandCompleteAtomically = receiveNextMsgWithMaskedContinuation conn (Right3 <$> msgParser @DataRow <|> Middle3 <$> msgParser @CommandComplete <|> Left3 <$> msgParser @ErrorResponse) $ \msgE -> do
      updateQueryStateIfFirstOrThrow $ case msgE of
        Right3 msg -> RespDataRow msg
        Middle3 msg -> RespCommandComplete msg
        Left3 msg -> RespErrorResponse msg
    receiveReadyForQueryAtomically = receiveNextMsgWithMaskedContinuation conn (msgParser @ReadyForQuery) $ \rq -> updateQueryStateIfFirstOrThrow $ RespReadyForQuery rq

    updateQueryStateIfFirstOrThrow :: ResponseMsg -> STM (Maybe ResponseMsg, ResponseMsgsReceived)
    updateQueryStateIfFirstOrThrow respMsg = updateConnStateTxn conn $ \sttv -> do
      -- IMPORTANT: No `STM.retry` here as this is called unmasked and must terminate promptly!
      st <- STM.readTVar sttv
      firstPendingQry <- getQueryStateIfSafeToReceiveMsg qryId thisThreadId sttv
      (newState, newPrepStmtNames) <- case (respMsg, firstPendingQry.responseMsgsState) of
        (RespParseComplete msg, NoMsgsReceived) ->
          -- Add the parsed statement name to internal state if there is one.
          -- Even if this statement fails or if a future statement in the pipeline or
          -- transaction fails, this prepared statement remains cached by us because
          -- it remains cached by postgres.
          let newPrepStmtCache :: Set PreparedStatementName = maybe st.preparedStatementNames (`Set.insert` st.preparedStatementNames) firstPendingQry.queryPrepStmtName
           in pure (ParseCompleteReceived msg, newPrepStmtCache)
        (RespBindComplete msg, ParseCompleteReceived _) -> pure (BindCompleteReceived msg, st.preparedStatementNames)
        (RespBindComplete msg, NoMsgsReceived) -> do
          -- This transition should only happen for already-prepared statements.
          let isPrepared = isJust firstPendingQry.queryPrepStmtName
          unless isPrepared $ throwIrrecoverableErrorWithStatement firstPendingQry.queryText "Bug in Hpgsql. Received a BindComplete without a ParseComplete but SQL statement wasn't prepared"
          pure (BindCompleteReceived msg, st.preparedStatementNames)
        (RespNoData msg, BindCompleteReceived _) -> pure (RowDescriptionOrNoDataOrCopyInResponseReceived $ Left3 msg, st.preparedStatementNames)
        (RespRowDescription msg, BindCompleteReceived _) -> pure (RowDescriptionOrNoDataOrCopyInResponseReceived $ Middle3 msg, st.preparedStatementNames)
        (RespCopyInResponse msg, BindCompleteReceived _) -> pure (RowDescriptionOrNoDataOrCopyInResponseReceived $ Right3 msg, st.preparedStatementNames)
        (RespDataRow _, RowDescriptionOrNoDataOrCopyInResponseReceived prev) -> pure (RowDescriptionOrNoDataOrCopyInResponseReceived prev, st.preparedStatementNames) -- When draining a query that was already fetching rows, this can happen
        (RespErrorResponse msg, _) -> pure (ErrorResponseReceived Nothing msg, st.preparedStatementNames)
        (RespCommandComplete msg, RowDescriptionOrNoDataOrCopyInResponseReceived noDataRowDesc) -> pure (CommandCompleteReceived noDataRowDesc msg, st.preparedStatementNames)
        (RespReadyForQuery rq, ErrorResponseReceived _ err) -> pure (ReadyForQueryReceived (Left err) rq, st.preparedStatementNames)
        (RespReadyForQuery rq, CommandCompleteReceived _ cmd) -> pure (ReadyForQueryReceived (Right cmd) rq, st.preparedStatementNames)
        (_, before) -> throwIrrecoverableErrorWithStatement firstPendingQry.queryText $ "Bug in Hpgsql. Response messages in invalid order. Had " <> Text.pack (show before) <> " and received " <> Text.pack (show respMsg)
      let allQueries = st.currentPipeline.pipelineStmts
          newInternalState =
            st
              { currentPipeline =
                  PipelineState
                    { -- We could set the pipeline to an empty list when receiving a ReadyForQuery,
                      -- and that would be one fewer state to handle, but it disassociates a QueryId
                      -- from ReadyForQuery and makes it impossible to resume interruption of `consumeResults`
                      -- for a query that has finished executing, leading to bugs if query result
                      -- consumption is interrupted in just the right place.
                      pipelineStmts =
                        map
                          ( \qs ->
                              if queryIdentifier qs == qryId
                                then
                                  qs
                                    { responseMsgsState = newState
                                    }
                                else qs
                          )
                          allQueries,
                      onPipelineConsumed = st.currentPipeline.onPipelineConsumed
                    },
                preparedStatementNames = newPrepStmtNames
              }
      STM.writeTVar sttv newInternalState
      case newState of
        ReadyForQueryReceived _msg _rq -> do
          -- Reset `onPipelineConsumed` when we run it so we are certain it runs exactly once
          st.currentPipeline.onPipelineConsumed
          stateAfter <- STM.readTVar sttv
          STM.writeTVar sttv $ stateAfter {currentPipeline = newInternalState.currentPipeline {onPipelineConsumed = pure ()}}
        _ -> pure ()
      pure (Just respMsg, newState)

-- | Given a `QueryId` and this thread's `WeakThreadId`, returns the Query Id's `QueryState`
-- if that is the active query in the pipeline.
-- If there's no active pipeline, or if the desired Query Id does not exist in the active pipeline,
-- or if the active pipeline is owned by a different thread, or if previous queries in the pipeline
-- have erred or haven't all completed, this will throw an exception.
-- Basically, this throws unless it's time to receive _some_ message related to the supplied Query ID.
getQueryStateIfSafeToReceiveMsg :: QueryId -> WeakThreadId -> TVar InternalConnectionState -> STM QueryState
getQueryStateIfSafeToReceiveMsg qryId thisThreadId sttv = do
  st <- STM.readTVar sttv
  case st.currentPipeline.pipelineStmts of
    [] -> throwIrrecoverableError $ "QueryId " <> Text.pack (show qryId) <> " does not exist because the pipeline is empty. This is most likely a bug in Hpgsql, but just in case, are you trying to consume a pipeline that no longer exists?"
    queries
      | all ((> qryId) . queryIdentifier) queries -> throwIrrecoverableError $ "Trying to receive outstanding messages for a pipeline that has already been fully consumed. Information about this pipeline no longer available in internal state.: " <> Text.pack (show (qryId, queries))
      | any ((/= thisThreadId) . queryOwner) queries -> throwIrrecoverableError "Hpgsql does not support consuming different SQL statements' results of the same pipeline from different threads. Behaviour is undefined if you try that."
    (splitQueries -> (earlierQueries, thisQuery))
      | any queryInError earlierQueries -> throwIrrecoverableError "Another query in the same pipeline threw an error"
      | not (all queryComplete earlierQueries) -> throwIrrecoverableError "Are you trying to consume a statement's results before consuming the results of previous statements of the same pipeline? Hpgsql does not support that. It is also possible a previous statement in the pipeline threw an irrecoverable error, and you still tried to consume another statement's results, which is also not supported."
      | otherwise -> pure thisQuery
  where
    splitQueries :: [QueryState] -> ([QueryState], QueryState)
    splitQueries qs = case List.span ((< qryId) . queryIdentifier) qs of
      (_, []) -> error $ "Could not find query with right Id: " ++ show (qs, qryId)
      (as, firstQuery : _others)
        | queryIdentifier firstQuery == qryId -> (as, firstQuery)
        | otherwise -> error $ "Could not find query right Id (part 2): " ++ show (qs, qryId)

queryComplete :: QueryState -> Bool
queryComplete QueryState {responseMsgsState} = case responseMsgsState of
  CommandCompleteReceived _ _ -> True
  _ -> False

queryInError :: QueryState -> Bool
queryInError QueryState {responseMsgsState} = case responseMsgsState of
  ErrorResponseReceived _ _ -> True
  ReadyForQueryReceived (Left ErrorResponse {}) _ -> True
  _ -> False

-- | After sending a pipeline of queries to the backend, run this function for each query to fetch that query's results.
-- You must call the returned IO function and consume the returned Stream completely until you get to the
-- `Either ErrorResponse CommandComplete` object.
-- For non-row returning statements like INSERT, DELETE, and UPDATE, the returned Stream will be empty but the execution status
-- will still be available in the Stream's result.
-- This function can also "consume results" of a `COPY FROM STDIN` statement, which essentially means it can receive the
-- control messages of that starting from any possible state.
-- By following these rules you will always keep the internal connection's state healthy, even in the presence of concurrency
-- and asynchronous exceptions.
consumeResults ::
  HPgConnection ->
  QueryId ->
  -- | Builds a row decoder in IO so it can throw exceptions when receiving an unexpected message
  (Either3 NoData RowDescription CopyInResponse -> IO (Parser.Parser a)) ->
  IO (Stream (Of (NonEmpty a)) IO (Either ErrorResponse CommandComplete))
consumeResults conn qryId rowDec = do
  -- debugPrint "++++ Inside consumeResults"
  -- We assume it's possible to receive a DataRow here even in the first call because `consumeResults`
  -- can be used to drain results or orphaned queries/pipelines that had been partially consumed.
  -- We could have two different functions - one for draining and another for consuming results -, but
  -- that's more code paths to test, with draining very rarely exercised.
  thisThreadId <- getMyWeakThreadId
  let receiveUntilTimeToReceiveRows :: IO (Either3 ErrorResponse (Maybe DataRow, Either3 NoData RowDescription CopyInResponse) CommandComplete)
      receiveUntilTimeToReceiveRows = do
        nextMsg <- receiveOutstandingResponseMsgsAtomically thisThreadId conn qryId
        case nextMsg of
          (Just (RespDataRow dr), RowDescriptionOrNoDataOrCopyInResponseReceived noDataOrRowDesc) -> pure $ Middle3 (Just dr, noDataOrRowDesc)
          (Just (RespDataRow _), _) -> throwIrrecoverableError "Impossible: Got DataRow but did not have RowDescOrNoData before?"
          (_, ErrorResponseReceived _mNoDataOrRowDesc err) -> pure $ Left3 err
          (_, CommandCompleteReceived _noDataOrRowDesc cmd) -> pure $ Right3 cmd
          (_, RowDescriptionOrNoDataOrCopyInResponseReceived noDataOrRowDesc) -> pure $ Middle3 (Nothing, noDataOrRowDesc)
          (_, ParseCompleteReceived _) -> receiveUntilTimeToReceiveRows
          (_, BindCompleteReceived _) -> receiveUntilTimeToReceiveRows
          (_, ReadyForQueryReceived errOrCmd _) -> pure $ either Left3 Right3 errOrCmd
          (_, NoMsgsReceived) -> receiveUntilTimeToReceiveRows -- TODO: This should be unreachable
  firstMsg <- receiveUntilTimeToReceiveRows
  case firstMsg of
    Left3 err -> do
      receiveReadyForQueryIfNecessary thisThreadId
      pure (pure $ Left err)
    Right3 cmd -> do
      receiveReadyForQueryIfNecessary thisThreadId
      pure (pure $ Right cmd)
    Middle3 (mDataRow, eRowDesc) -> do
      finalDecoder <- rowDec eRowDesc
      qText <- lookupQueryText conn qryId
      let allOtherRows =
            S.unfold
              ( \() -> do
                  -- Without this check, consuming a Stream would be essentially an unchecked and
                  -- direct window into the socket, meaning users might advance a Stream, run another
                  -- query, put the connection back into the pool, etc., and then try to advance
                  -- that same first Stream again, maybe fetching rows from another query or deadlocking
                  -- (because there are no DataRows to be received).
                  -- While we document Streams must be linearly consumed or else undefined behaviour,
                  -- this check proved to have no performance cost in our benchmarks. It might have a cost
                  -- when receiving e.g. very large text values because there's little multiple-rows batching
                  -- in that case, but still it's a very healthy check to have.
                  -- Streams are still not thread-safe, and there's still a check-then-receive race condition.
                  -- But that is so adversarial (and we have documented Streams must be consumed by a single thread)
                  -- that it's not worth worrying about.
                  qryState <- STM.atomically $ getQueryStateIfSafeToReceiveMsg qryId thisThreadId conn.internalConnectionState
                  when (queryComplete qryState || queryInError qryState) $ throwIrrecoverableError "Cannot receive rows of a query that has already failed or completed"

                  mRows <- receiveNextMsgGeneric conn (ReceiveDataRows qText finalDecoder)
                  case mRows of
                    Just rows -> pure $ Right (rows :> ())
                    Nothing -> do
                      stateAfterNextMsg <- snd <$> receiveOutstandingResponseMsgsAtomically thisThreadId conn qryId
                      case stateAfterNextMsg of
                        ErrorResponseReceived _ err -> do
                          receiveReadyForQueryIfNecessary thisThreadId
                          pure $ Left $ Left err
                        CommandCompleteReceived _ cmd -> do
                          receiveReadyForQueryIfNecessary thisThreadId
                          pure $ Left $ Right cmd
                        ReadyForQueryReceived errOrCmd _ -> pure $ Left errOrCmd
                        st -> throwIrrecoverableError $ "Internal error in Hpgsql. After the last DataRow we should get either an ErrorResponse or a CommandComplete message. State: " <> Text.pack (show st)
              )
              ()
          finalStream = case mDataRow of
            Nothing -> allOtherRows
            Just dr ->
              case Parser.parseOnly (finalDecoder <* Parser.endOfInput) dr.fullDataRow of
                Parser.ParseOk decodedRow _ -> NE.singleton decodedRow `S.cons` allOtherRows
                Parser.ParseFail err -> S.effect $ throwIrrecoverableErrorWithStatement qText (Text.pack err)
      pure finalStream
  where
    receiveReadyForQueryIfNecessary :: WeakThreadId -> IO ()
    receiveReadyForQueryIfNecessary thisThreadId = void $ receiveOutstandingResponseMsgsAtomically thisThreadId conn qryId

mkPostgresError :: ByteString -> ErrorResponse -> PostgresError
mkPostgresError stmtText (ErrorResponse errDetailMap) = PostgresError {pgErrorDetails = errDetailMap, failedStatement = stmtText}

throwPostgresError :: ByteString -> ErrorResponse -> IO a
throwPostgresError stmtText errResp = throw $ mkPostgresError stmtText errResp

throwIrrecoverableErrorWithStatement :: (MonadThrow m) => ByteString -> Text -> m a
throwIrrecoverableErrorWithStatement stmtText errMsg = throw $ IrrecoverableHpgsqlError {hpgsqlDetails = errMsg, innerException = Nothing, relatedStatement = Just stmtText}

lookupQueryText :: HPgConnection -> QueryId -> IO ByteString
lookupQueryText conn qryId = STM.atomically $ do
  st <- STM.readTVar (internalConnectionState conn)
  pure $ maybe "" queryText $ List.find ((== qryId) . queryIdentifier) st.currentPipeline.pipelineStmts

-- | Executes a SQL statement (that may or may not be row-returning) and
-- returns the count of affected rows of the given query.
execute :: HPgConnection -> Query -> IO Int64
execute conn qry = join $ runPipeline conn (pipelineExec qry)

-- | Executes a SQL statement that may or may not be row-returning.
execute_ :: HPgConnection -> Query -> IO ()
execute_ conn qry = void $ execute conn qry

consumeResultsIgnoreRows :: HPgConnection -> QueryId -> IO Int64
consumeResultsIgnoreRows conn qryId = do
  qText <- lookupQueryText conn qryId
  resultsStream <- consumeResults conn qryId (const $ pure Parser.takeDataRow)
  results <- S.effects resultsStream
  case results of
    Left err -> throwPostgresError qText err
    Right (CommandComplete n) -> pure n

-- | Runs a query and streams results directly from the connection's socket, i.e. without using cursors.
-- Once you assign the returned Stream to a binding, you must consume that binding linearly, i.e.
-- you should never consume it more than once, for it _will_ give you wrong results if you do that.
-- This is normal behaviour for IO Streams, but it's worth emphasizing.
--
-- Note on thread safety: it is important to note the same thread that runs this must
-- be the thread that consumes the returned Stream, and the returned Stream must be
-- consumed completely (up to the last row or a postgres error) before you are able
-- to run other queries.
queryS :: (FromPgRow a) => HPgConnection -> Query -> IO (Stream (Of a) IO ())
queryS = querySWith rowDecoder

-- | Runs a query and streams results directly from the connection's socket, i.e. without using cursors.
-- Once you assign the returned Stream to a binding, you must consume that binding linearly, i.e.
-- you should never consume it more than once, for it _will_ give you wrong results if you do that.
-- This is normal behaviour for IO Streams, but it's worth emphasizing.
--
-- Note on thread safety: it is important to note the same thread that runs this must
-- be the thread that consumes the returned Stream, and the returned Stream must be
-- consumed completely (up to the last row or a postgres error) before you are able
-- to run other queries.
querySWith :: RowDecoder a -> HPgConnection -> Query -> IO (Stream (Of a) IO ())
querySWith rparser = querySWithFI (const rparser)

-- | Just like `querySWith`, but allows you to build a row decoder from the result's
-- field definitions.
querySWithFI :: ([FieldInfo] -> RowDecoder a) -> HPgConnection -> Query -> IO (Stream (Of a) IO ())
querySWithFI rparser conn qry = join $ runPipeline conn $ pipelineSWithFI rparser qry

-- | Runs a query and streams results directly from the connection's socket, i.e. without using cursors.
--
-- Prefer to use 'queryS' and 'querySWith', because 'RowDecoder' can typecheck PostgreSQL results
-- even when no rows are returned by queries, and 'RowDecoderMonadic' cannot.
--
-- Once you assign the returned Stream to a binding, you must consume that binding linearly, i.e.
-- you should never consume it more than once, for it _will_ give you wrong results if you do that.
-- This is normal behaviour for IO Streams, but it's worth emphasizing.
--
-- Note on thread safety: it is important to note the same thread that runs this must
-- be the thread that consumes the returned Stream, and the returned Stream must be
-- consumed completely (up to the last row or a postgres error) before you are able
-- to run other queries.
querySMWith :: RowDecoderMonadic a -> HPgConnection -> Query -> IO (Stream (Of a) IO ())
querySMWith rparser conn qry = join $ runPipeline conn $ pipelineSMWith rparser qry

data SendPipelineHooks = SendPipelineHooks
  { -- | Runs once the control-msgs lock is acquired and any existing pipelines drained completely
    afterPipelineReadyForNewQuery :: STM (),
    -- | Runs when the protocol messages are sent to the socket
    onMsgsSentTxn :: STM (),
    -- | Runs when the pipeline being sent is fully consumed (when ReadyForQuery arrives)
    onPipelineConsumedTxn :: STM ()
  }

-- | Sends any number of queries to the backend atomically, or throws an irrecoverable exception
-- if it can't do that. Then runs the continuation.
-- DO NOT CALL THIS FUNCTION WHILE HOLDING THE CONTROL-MSGS-LOCK, because it needs to wait/block
-- until the pipeline is ready, which won't happen if we're holding the control-msgs-lock.
sendPipeline ::
  HPgConnection ->
  SendPipelineWaitSemantics ->
  -- | Once `sendPipeline` has the control-msgs lock acquired, it's time to compute things that depend
  -- on the `InternalConnectionState` and `EncodingContext`. Hence this function, called for every
  -- statement to be sent. The ability to fail through a `Left` value exists because
  -- it's reasonable to abort in case the TypeInfo cache does not have enough information in some cases, e.g.
  -- to build prepared statement names, which needs type OIDs for every type argument.
  (InternalConnectionState -> Either (ByteString, String) ([(ByteString, QueryProtocol, Maybe PreparedStatementName)], [SomeMessage])) ->
  SendPipelineHooks ->
  IO [QueryId]
sendPipeline conn waitSemantics mkQueryStateAndMsgs SendPipelineHooks {afterPipelineReadyForNewQuery, onMsgsSentTxn, onPipelineConsumedTxn} = do
  thisWeakThreadId <- getMyWeakThreadId
  waitUntilPipelineIsReadyForNewQuery conn waitSemantics (getUniqueQueryStatesForNewPipeline thisWeakThreadId) $ \(newPipeline, allMsgs) -> do
    STM.atomically afterPipelineReadyForNewQuery
    -- Note [Only modify nextQueryId]
    -- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    -- If this thread is interrupted now, it is ok: only `nextQueryId` was bumped, but `currentPipeline`
    -- is still empty (it will be modified once we send all control messages to postgres).
    atomicallySendControlMsgs_
      conn
      ( allMsgs,
        do
          st <- STM.readTVar (internalConnectionState conn)
          (_, txnStatusRightBeforeSendingPipeline) <- fullTransactionStatus (internalConnectionState conn)
          STM.writeTVar (internalConnectionState conn) $ st {currentPipeline = PipelineState newPipeline onPipelineConsumedTxn, transactionStatusBeforeCurrentPipeline = txnStatusRightBeforeSendingPipeline}
          onMsgsSentTxn -- Caller-supplied
      )
    debugPrint $ "+++ Sent pipeline with " ++ show (length newPipeline) ++ " statements"
    pure $ fmap queryIdentifier newPipeline
  where
    getUniqueQueryStatesForNewPipeline :: WeakThreadId -> STM ([QueryState], [SomeMessage])
    getUniqueQueryStatesForNewPipeline thisWeakThreadId = do
      st <- STM.readTVar conn.internalConnectionState
      -- Reserve N ids
      let nextId = QueryId st.nextQueryId
          mkQueryState queryIdentifier (queryText, queryProtocol, queryPrepStmtName) = QueryState {queryIdentifier, queryText, queryProtocol, queryPrepStmtName, queryOwner = thisWeakThreadId, responseMsgsState = NoMsgsReceived}
      (newPipeline, allMsgs) <- case mkQueryStateAndMsgs st of
        Left (problematicQuery, err) -> throwIrrecoverableErrorWithStatement problematicQuery (Text.pack err)
        Right (allStmts, allMsgs) -> pure (zipWith mkQueryState [nextId ..] allStmts, allMsgs)
      -- We only modify `nextQueryId` in our internal state in this STM transaction.
      -- Check why in Note [Only modify nextQueryId]
      let numQueries = length newPipeline
      STM.writeTVar conn.internalConnectionState (st {nextQueryId = st.nextQueryId + fromIntegral numQueries})
      pure (newPipeline, allMsgs)

data SendPipelineWaitSemantics = CallerGuaranteesWeAreReadyForNewQuery | WaitUntilPipelineReadyForNewQuery

-- | Checks there is no active pipeline and runs the supplied function with the control-msg lock when there
-- isn't one. If there is an active pipeline, waits until it's done executing (and cancels-drains it if it
-- has been orphaned) until it can run the supplied function.
-- The supplied STM transaction runs while the control-msg lock is held.
-- DO NOT CALL THIS FUNCTION WHILE HOLDING THE CONTROL-MSGS-LOCK, because it needs to wait/block
-- until the pipeline is ready, which won't happen if we're holding the control-msgs-lock.
waitUntilPipelineIsReadyForNewQuery :: forall a b. HPgConnection -> SendPipelineWaitSemantics -> STM a -> (a -> IO b) -> IO b
waitUntilPipelineIsReadyForNewQuery conn CallerGuaranteesWeAreReadyForNewQuery lockAcquireStm f = do
  -- This is just an assertion to make callers honor their promise for waiting semantics
  -- We need waiting semantics because of the mustIssueRollbackBeforeNextCommand feature,
  -- where this function calls `runPipeline`, and `runPipeline` calls this function. With
  -- CallerGuaranteesWeAreReadyForNewQuery, we can avoid an infinite loop.
  -- TODO: assert control-msgs lock was already acquired by this thread id?
  withControlMsgsLock
    conn
    (const $ pure ())
    (const $ pure ())
    $ \() -> do
      st <- STM.atomically $ STM.readTVar conn.internalConnectionState
      when (isLeft $ connectionReadyForNewPipeline st) $ throwIrrecoverableError $ "Internal bug in hpgsql: caller promised internal state was ready for new query to be sent but it was not. mustIssueRollbackBeforeNextCommand:" <> (Text.pack $ show (st.mustIssueRollbackBeforeNextCommand, st.currentPipeline.pipelineStmts))
      acquiredThing <- STM.atomically lockAcquireStm
      f acquiredThing
waitUntilPipelineIsReadyForNewQuery conn WaitUntilPipelineReadyForNewQuery lockAcquireStm f = do
  thisWeakThreadId <- getMyWeakThreadId
  queriesToDrain <- acquireOwnershipOfOrphanedQueries conn
  withControlMsgsLock
    conn
    ( \sttv -> do
        st <- STM.readTVar sttv
        (txnStatusBeforePipeline, _) <- fullTransactionStatus sttv
        pure
          ( txnStatusBeforePipeline,
            st.mustIssueRollbackBeforeNextCommand,
            case st.currentPipeline.pipelineStmts of
              [QueryState {queryProtocol = CopyQuery _, queryText}] -> Just queryText
              _ -> Nothing
          )
    )
    (const $ pure ())
    $ \(txnStatusBeforePipeline, mustIssueRollback0, isCopyCommand) -> do
      whenJust isCopyCommand $ \copyCmd ->
        when (not (null queriesToDrain) && txnStatusBeforePipeline == TransInTrans) $ throwIrrecoverableErrorWithStatement copyCmd "Hpgsql cannot resume execution from an interrupted COPY statement inside a transaction, because cancelling COPY would leave the transaction in an error state and completing it could partially complete it. There is no semantics-preserving action possible."
      -- We don't want to send cancellation requests if we're in an explicit transaction
      -- because that would put the transaction in TransInError, which is not semantics-preserving
      -- (so in that case we let statements complete and just drain them).
      -- We also don't cancel the ROLLBACK that we sent ourselves, of course: we let it run to completion
      -- instead.
      -- If we must send a ROLLBACK anyway, we do cancel the active pipeline (instead of just draining) to speed things up.
      let onlyDrainNotCancel = mustIssueRollback0 /= MustSendRollback && (txnStatusBeforePipeline == TransInTrans || mustIssueRollback0 == RollbackSent)
      debugPrint $ "mustIssueRollback0: " ++ show mustIssueRollback0
      debugPrint $ "Draining only: " ++ show onlyDrainNotCancel
      cancelActiveStatement conn onlyDrainNotCancel
      -- Check state again after draining and send a ROLLBACK
      -- if we must.
      st <- STM.atomically $ STM.readTVar conn.internalConnectionState
      let mustIssueRollback = st.mustIssueRollbackBeforeNextCommand
      debugPrint $ "mustIssueRollback: " ++ show mustIssueRollback
      case mustIssueRollback of
        RollbackSent ->
          -- This might be that:
          -- 1. Thread 1 had a `withTransaction` block interrupted by a `timeout` and set MustSendRollback.
          -- 2. Thread 1 tried to send a query with a `timeout` that waited until ROLLBACK was sent but interrupted before sending the actual query. So left state=RollbackSent.
          -- 3. Thread 2 tries to send a query and in this function concludes there is nothing to drain
          --    because the active ROLLBACK is part of a live thread (Thread 1).
          --
          -- The secret sauce here is that "RollbackSent" at this stage really is exactly the same as
          -- "some other query owned by a live thread is still running", and the right thing to do
          -- in that case is to just wait for the active pipeline to be consumed.
          -- If thread 1 refuses to use the connection further and make progress, this will be a deadlock,
          -- but it's the same as with any other queries; nothing to do with the automatic rollback
          -- feature.
          pure ()
        NeedNotRollback -> pure ()
        MustSendRollback -> do
          debugPrint "Executing ROLLBACK now that the pipeline is clear."
          let onRollbackSentTxn = do
                -- (traceShow "onRollbackSentTxn" -> st) <- STM.readTVar conn.internalConnectionState
                st <- STM.readTVar conn.internalConnectionState
                STM.writeTVar conn.internalConnectionState st {mustIssueRollbackBeforeNextCommand = RollbackSent}
              onRollbackProcessedTxn = do
                -- (traceShow "onRollbackProcessedTxn" -> st) <- STM.readTVar conn.internalConnectionState
                st <- STM.readTVar conn.internalConnectionState
                if all statementSucceeded st.currentPipeline.pipelineStmts
                  then
                    STM.writeTVar conn.internalConnectionState st {mustIssueRollbackBeforeNextCommand = NeedNotRollback}
                  else
                    -- This is if ROLLBACK was cancelled or failed.
                    -- The transaction will be in a failed state if that
                    -- happens, but the way out of that is still to send
                    -- another ROLLBACK.
                    STM.writeTVar conn.internalConnectionState st {mustIssueRollbackBeforeNextCommand = MustSendRollback}
          -- This uses the special CallerGuaranteesWeAreReadyForNewQuery value to
          -- assert to `runPipelineInternal` the pipeline is clear (we drained the active
          -- pipeline in the body of this very function) and avoid an infinite loop.
          -- If the pipeline isn't ready yet (possible if a live thread left an orphaned query
          -- with `timeout`, we just fall back to the STM-checking loop a few lines below where
          -- we wait until the pipeline is ready)
          when (isRight $ connectionReadyForNewPipeline st) $
            join $
              runPipelineInternal conn CallerGuaranteesWeAreReadyForNewQuery (pipelineExec_ "ROLLBACK") SendPipelineHooks {afterPipelineReadyForNewQuery = pure (), onMsgsSentTxn = onRollbackSentTxn, onPipelineConsumedTxn = onRollbackProcessedTxn}

  -- Different threads might be racing to send their pipelines,
  -- so we choose the winner with a mutex
  retOrRepeat <- withControlMsgsLock
    conn
    ( \sttv -> do
        st <- STM.readTVar sttv
        case connectionReadyForNewPipeline st of
          Left p -> pure $ Left p
          Right _ -> Right <$> lockAcquireStm
    )
    (const $ pure ())
    $ \case
      Left (QueryState {queryOwner} :| _) -> pure $ Left queryOwner
      Right acq -> do
        debugPrint "+++ No active pipeline found"
        Right <$> f acq
  case retOrRepeat of
    Left existingPipelineOwnerThread -> do
      -- If there is a pipeline, we must wait while _not_ holding
      -- the control-msgs lock so the other pipeline can reach
      -- completion. Also, we resume immediately if the pipeline
      -- state changes, as it's important to resume quickly to avoid introducing
      -- N * intervalMs delays for a concurrent workload with N
      -- threads blocked waiting on each other.
      let intervalMs = killedThreadPollIntervalMs $ connOpts conn
      debugPrint $ "There is a pipeline owned by a different thread (" ++ show existingPipelineOwnerThread ++ ") so we (" ++ show thisWeakThreadId ++ ") will try again in " ++ show intervalMs ++ "ms. Pipeline contains: "
      void $ timeout (1000 * intervalMs) $ STM.atomically $ do
        st <- STM.readTVar (internalConnectionState conn)
        when (isLeft $ connectionReadyForNewPipeline st) STM.retry
      waitUntilPipelineIsReadyForNewQuery conn WaitUntilPipelineReadyForNewQuery lockAcquireStm f
    Right ret -> pure ret

-- | Cancels any running statements in the current connection, including COPY, or returns if there
-- is no active query to cancel.
-- Make sure you do not try to consume results of queries you have already sent if you run this, or
-- behaviour is undefined. That means if you had a Stream result and you run this function, you should
-- not further inspect the Stream, and if you had sent a pipeline with multiple queries and you run this
-- function, you should not try to consume the results of any query in that pipeline.
-- Also, PostgreSQL's protocol specifies cancellation requests require opening a new connection to the
-- server, which means parallelism can introduce non-determinism, as such:
--
--     forkIO $ query conn "SELECT ..."
--     sendCancellationRequest conn
--
-- That the cancellation request _can_ arrive before the query even arrives, so it won't be cancelled,
-- and this _can_ happen even if all the messages of the "SELECT ..." query are sent first.
-- The cancellation request can also arrive after the active query finishes.
--
-- Modulo the race condition mentioned above, the database connection should be in a healthy
-- and usable state after this function returns, although keep in mind that cancelling a
-- query inside a transaction is equivalent to that query throwing an error, so this
-- can put transactions in an error state.
cancelActiveStatement ::
  HPgConnection ->
  -- | If True, this won't send cancellation requests to postgres and will just drain orphaned/interrupted queries until they complete, if any.
  Bool ->
  IO ()
cancelActiveStatement conn@HPgConnection {connOpts} onlyDrainNotCancel = do
  -- Drain results of orphaned queries if necessary
  queriesToDrain <- acquireOwnershipOfOrphanedQueries conn
  -- Acquire control-msg lock when draining to avoid a race condition where
  -- soon after draining the last query a different thread runs a new query.
  -- We want the supplied `f` function to run on a clean state/pipeline.
  unless (null queriesToDrain) $ do
    debugPrint $ "Going to take control-msg lock to drain " ++ show queriesToDrain
    withControlMsgsLock conn (const $ pure ()) (const $ pure ()) $ \() -> do
      -- It is possible not just in theory for the cancellation request to
      -- arrive/be processed by postgres _before_ the current pipeline has
      -- reached postgres, since cancellation requests go through a different
      -- connection, so there's no guarantee of ordered delivery.
      -- Even if the cancellation request arrives later at the server,
      -- the kernel can still deliver them in different order, and postgres
      -- itself can process them in different order, at least due to the
      -- kernel's scheduler not giving guarantees.
      -- We've seen it happen in our tests (i.e. "Exercise interruption safety"),
      -- so this is not merely hypothetical.
      -- What we do here is fire a cancellation request every few seconds to cover
      -- for that.
      debugPrint "Cancelling active pipeline to drain."
      unless onlyDrainNotCancel $ sendCancellationRequest conn
      -- debugPrint $ "Draining " ++ show queriesToDrain
      let drainUntilError [] = pure ()
          drainUntilError (q : qs) = do
            res <- consumeResults conn q (const $ pure Parser.takeDataRow)
            eErrorOrCmdComplete <- S.effects res
            -- If we get an error, we cannot continue to consume the results
            -- of other queries as the whole pipeline is trashed
            case eErrorOrCmdComplete of
              Right _cmdComplete -> drainUntilError qs
              Left _err -> pure ()
          alternateDrainingWithCancelReqs qs = do
            -- If the cancellationRequestResendIntervalMs is too short, draining
            -- will never complete...
            -- We could with `withAsync` to run these in parallel, but it feels overkill.
            -- So we recommend in the docs that people don't set this too low.
            drained <- timeout (1000 * cancellationRequestResendIntervalMs connOpts) $ drainUntilError qs
            case drained of
              Just () -> pure ()
              Nothing -> do
                debugPrint $ "Sending another cancellation request as orphaned pipeline still not completely drained: " ++ show queriesToDrain
                unless onlyDrainNotCancel $ sendCancellationRequest conn
                leftToDrain <- acquireOwnershipOfOrphanedQueries conn
                alternateDrainingWithCancelReqs leftToDrain
      alternateDrainingWithCancelReqs queriesToDrain

-- | Returns queries that have been taken possession of by this thread for cancellation and draining
-- or an empty list if there's no need for that.
acquireOwnershipOfOrphanedQueries :: HPgConnection -> IO [QueryId]
acquireOwnershipOfOrphanedQueries conn = do
  thisThreadId <- getMyWeakThreadId
  debugPrint $ "+++ I am " ++ show thisThreadId ++ " and will look for orphaned queries to drain"
  withControlMsgsLock
    conn
    STM.readTVar
    (const $ pure ())
    $ \st -> do
      if isRight (connectionReadyForNewPipeline st)
        then pure []
        else do
          -- TODO: We should either move the WeakThreadId owner into the full pipeline,
          -- or change this to a `takeWhile` because the internal model allows different
          -- queries to have different owners, even if in practice that shouldn't happen.
          let activeQueries = st.currentPipeline.pipelineStmts
          mustTakeOwnership <- fmap (List.foldl' (||) False) $ forM activeQueries $ \QueryState {queryOwner} ->
            -- See Note [`timeout` uses the same ThreadId] for why having the same ThreadId _still_ means
            -- we need to cancel and drain those queries
            if queryOwner == thisThreadId then pure True else threadDoesNotExist queryOwner
          if mustTakeOwnership
            then do
              STM.atomically $ STM.writeTVar conn.internalConnectionState $ st {currentPipeline = PipelineState (map (\qs -> qs {queryOwner = thisThreadId}) st.currentPipeline.pipelineStmts) st.currentPipeline.onPipelineConsumed}
              let owner = map queryOwner activeQueries
              debugPrint $ "We (" ++ show thisThreadId ++ ") took ownership of the pipeline orphaned by " ++ show owner
              pure $ map queryIdentifier activeQueries
            else pure []
  where
    threadDoesNotExist :: WeakThreadId -> IO Bool
    threadDoesNotExist (WeakThreadId wtid _) =
      deRefWeak wtid >>= \case
        Nothing -> pure True
        Just tid -> (`elem` [ThreadDied, ThreadFinished]) <$> threadStatus tid

-- | Fetches any number of rows by streaming them directly from the socket.
-- Once you assign the returned Stream to a binding, you must consume that binding linearly, i.e.
-- you should never consume it more than once, for it _will_ give you wrong results if you do that.
-- This is normal behaviour for IO Streams, but it's worth emphasizing.
pipelineS :: (FromPgRow a) => Query -> Pipeline (IO (Stream (Of a) IO ()))
pipelineS = pipelineSWith rowDecoder

-- | Fetches any number of rows by streaming them directly from the socket, with a custom row decoder.
-- Once you assign the returned Stream to a binding, you must consume that binding linearly, i.e.
-- you should never consume it more than once, for it _will_ give you wrong results if you do that.
-- This is normal behaviour for IO Streams, but it's worth emphasizing.
pipelineSWith :: RowDecoder a -> Query -> Pipeline (IO (Stream (Of a) IO ()))
pipelineSWith rowDec = pipelineSWithFI (const rowDec)

-- | Just like `pipelineSWith`, but allows you to build a row decoder from the result's
-- field definitions.
pipelineSWithFI ::
  -- | A function that takes the fields returned by the query and builds the row decoder.
  ([FieldInfo] -> RowDecoder a) ->
  Query ->
  Pipeline (IO (Stream (Of a) IO ()))
pipelineSWithFI rowDec (lastAndInitNE . breakQueryIntoStatements -> (firstQueriesToSend, lastQueryToSend)) =
  Pipeline
    (firstQueriesToSend ++ [lastQueryToSend])
    ( \conn qryIds -> do
        case lastAndInit qryIds of
          (firstQueries, mLastQry) -> do
            forM_ firstQueries $ consumeResultsIgnoreRows conn
            pure $ consumeStreamingResults (ApplicativeRowDecoder rowDec) conn (fromMaybe (error "pipelineS internal bug: no mLastQry") mLastQry)
    )

-- | Prefer to use 'pipelineS' and 'pipelineSWith', because 'RowDecoder' can typecheck PostgreSQL results
-- even when no rows are returned by queries, and 'RowDecoderMonadic' cannot.
-- Once you assign the returned Stream to a binding, you must consume that binding linearly, i.e.
-- you should never consume it more than once, for it _will_ give you wrong results if you do that.
-- This is normal behaviour for IO Streams, but it's worth emphasizing.
pipelineSMWith :: RowDecoderMonadic a -> Query -> Pipeline (IO (Stream (Of a) IO ()))
pipelineSMWith rowparser (lastAndInitNE . breakQueryIntoStatements -> (firstQueriesToSend, lastQueryToSend)) =
  Pipeline
    (firstQueriesToSend ++ [lastQueryToSend])
    ( \conn qryIds -> do
        case lastAndInit qryIds of
          (firstQueries, mLastQry) -> do
            forM_ firstQueries $ consumeResultsIgnoreRows conn
            pure $ consumeStreamingResults (MonadicRowDecoder rowparser) conn (fromMaybe (error "pipelineSMWith internal bug: no mLastQry") mLastQry)
    )

-- | Fetches any number of rows from a query.
pipeline :: (FromPgRow a) => Query -> Pipeline (IO [a])
pipeline = pipelineWith rowDecoder

-- | Fetches any number of rows from a query with a custom row decoder.
pipelineWith :: RowDecoder a -> Query -> Pipeline (IO [a])
pipelineWith rowparser = pipelineWithFI (const rowparser)

-- | Just like `pipelineWith`, but allows you to build a row decoder from the result's
-- field definitions.
pipelineWithFI :: ([FieldInfo] -> RowDecoder a) -> Query -> Pipeline (IO [a])
pipelineWithFI rowparser q = (S.toList_ =<<) <$> pipelineSWithFI rowparser q

-- | Prefer to use 'pipeline' and 'pipelineWith', because 'RowDecoder' can typecheck PostgreSQL results
-- even when no rows are returned by queries, and 'RowDecoderMonadic' cannot.
pipelineM :: RowDecoderMonadic a -> Query -> Pipeline (IO [a])
pipelineM rowparser q = (S.toList_ =<<) <$> pipelineSMWith rowparser q

-- | Fetch exactly one row (not zero, not more than one) or throw
-- an exception otherwise.
pipeline1 :: (FromPgRow a) => Query -> Pipeline (IO a)
pipeline1 = pipeline1With rowDecoder

-- | Fetch exactly one row (not zero, not more than one) or throw
-- an exception otherwise.
pipeline1With :: RowDecoder a -> Query -> Pipeline (IO a)
pipeline1With rowparser q = (toSingleRow =<<) <$> pipelineWith rowparser q
  where
    toSingleRow res = do
      let queryBs = queryToByteString q
      case res of
        [] -> throwIrrecoverableErrorWithStatement queryBs "Expected exactly one row in query/pipeline1 call, but got none."
        [singleRow] -> pure singleRow
        _ -> throwIrrecoverableErrorWithStatement queryBs "Expected exactly one row in query/pipeline1 call, but got more than one."

-- | Fetch one or zero rows (not more than one) or throw an exception otherwise.
pipelineMay :: (FromPgRow a) => Query -> Pipeline (IO (Maybe a))
pipelineMay = pipelineMayWith rowDecoder

-- | Fetch one or zero rows (not more than one) or throw an exception otherwise.
pipelineMayWith :: RowDecoder a -> Query -> Pipeline (IO (Maybe a))
pipelineMayWith rowparser q = (toMaybeRow =<<) <$> pipelineWith rowparser q
  where
    toMaybeRow res = do
      let queryBs = queryToByteString q
      case res of
        [] -> pure Nothing
        [singleRow] -> pure $ Just singleRow
        _ -> throwIrrecoverableErrorWithStatement queryBs "Expected zero or one row in query/pipelineMay call, but got more than one."

-- | Returns the count of affected rows of the given query.
pipelineExec :: Query -> Pipeline (IO Int64)
pipelineExec = pipelineExecInternal . breakQueryIntoStatements

pipelineExec_ :: Query -> Pipeline (IO ())
pipelineExec_ = fmap void . pipelineExecInternal . breakQueryIntoStatements

pipelineExecInternal :: NonEmpty SingleQuery -> Pipeline (IO Int64)
pipelineExecInternal qs =
  Pipeline
    (NE.toList qs)
    ( \conn qryIds -> do
        case lastAndInit qryIds of
          (firstQueries, mLastQry) -> do
            forM_ firstQueries $ consumeResultsIgnoreRows conn
            consumeResultsIgnoreRows conn (fromMaybe (error "pipelineExec internal bug: no mLastQry") mLastQry)
    )

-- | Runs a pipeline of statements, that is, sends multiple SQL statements in a single round-trip
-- to the server.
--
-- Note on thread safety: the thread that runs this must be the thread that consumes the
-- results of every query in the supplied pipeline _in order_, until all
-- query results are consumed or an error occurs.
-- Anything else is not officially supported by Hpgsql and may result in deadlocks or undefined behaviour.
runPipeline :: HPgConnection -> Pipeline a -> IO a
runPipeline conn pip = runPipelineInternal conn WaitUntilPipelineReadyForNewQuery pip SendPipelineHooks {afterPipelineReadyForNewQuery = pure (), onMsgsSentTxn = pure (), onPipelineConsumedTxn = pure ()}

-- | Sends a Pipeline coupled with an STM transaction that runs when
-- the messages cross the userspace/kernel frontier (aka "are sent").
runPipelineInternal ::
  HPgConnection ->
  SendPipelineWaitSemantics ->
  Pipeline a ->
  SendPipelineHooks ->
  IO a
runPipelineInternal conn waitSemantics (Pipeline queries run) sendPipelineHooks = do
  qryIds <-
    sendPipeline
      conn
      waitSemantics
      ( \st ->
          let computedPrepStmtName :: SingleQuery -> Either String (Maybe PreparedStatementName)
              computedPrepStmtName stmt = case stmt.preparedStmtHash of
                Nothing -> Right Nothing
                Just prepFn -> case prepFn st.encodingContext of
                  Left err -> Left err
                  Right pn -> Right $ Just pn
              toMessages alreadyParsed stmt prepName =
                let paramOidsAndValues = map ($ st.encodingContext) stmt.queryParams
                 in ( if alreadyParsed
                        then []
                        else
                          [SomeMessage $ Parse stmt.queryString (map fst paramOidsAndValues) (show <$> prepName)]
                    )
                      ++ [ SomeMessage $
                             Bind
                               { paramsValuesInOrder = map snd paramOidsAndValues,
                                 resultColumnFmts = 1,
                                 preparedStmtName = show <$> prepName
                               },
                           SomeMessage Describe,
                           SomeMessage Execute
                         ]
              toQry stmt mPrepStmtName = (stmt.queryString, ExtendedQuery, mPrepStmtName)
           in case foldM
                ( \(pnames, allStmts, allMsgs) qry ->
                    case computedPrepStmtName qry of
                      Right Nothing -> Right (pnames, allStmts ++ [toQry qry Nothing], allMsgs ++ toMessages False qry Nothing)
                      Right mPrepName@(Just prepStmtName) -> Right (Set.insert prepStmtName pnames, allStmts ++ [toQry qry mPrepName], allMsgs ++ toMessages (prepStmtName `Set.member` pnames) qry mPrepName)
                      Left err -> Left (qry.queryString, err)
                )
                (st.preparedStatementNames, [], [])
                queries of
                Left err -> Left err
                Right (_, allStmts, msgsPerStmt) -> if null allStmts then Right ([], []) else Right (allStmts, msgsPerStmt ++ [SomeMessage Sync])
      )
      sendPipelineHooks
  pure $ run conn qryIds

data WhichRowDecoder a = ApplicativeRowDecoder !([FieldInfo] -> RowDecoder a) | MonadicRowDecoder !(RowDecoderMonadic a)

consumeStreamingResults :: forall a. WhichRowDecoder a -> HPgConnection -> QueryId -> Stream (Of a) IO ()
consumeStreamingResults rp conn qryId = S.effect $ do
  qText <- lookupQueryText conn qryId
  rowsStream <- consumeResults conn qryId (buildRowDecoder qText)
  pure $ do
    errOrCmdComplete <- S.concat rowsStream
    S.effect $ case errOrCmdComplete of
      Left err -> throwPostgresError qText err
      Right _cmdComplete -> pure mempty
  where
    buildRowDecoder :: ByteString -> Either3 NoData RowDescription CopyInResponse -> IO (Parser.Parser a)
    buildRowDecoder qText mERowDesc =
      case mERowDesc of
        Left3 _noData -> throwIrrecoverableErrorWithStatement qText "You have sent a count-returning query but expected it to be a rows-returning query. This is not supported."
        Right3 _copyInResponse -> throwIrrecoverableErrorWithStatement qText "You have sent a COPY FROM STDIN query but expected it to be a rows-returning query. This is not supported."
        Middle3 (RowDescription coltypes) -> do
          encodingContext <- (.encodingContext) <$> STM.atomically (STM.readTVar conn.internalConnectionState)
          let numResultColumns = length coltypes
              mkColInfo (colName, oid) = FieldInfo oid (Just colName) encodingContext
              colInfos = map mkColInfo coltypes
          case rp of
            ApplicativeRowDecoder rdec -> do
              let (RowDecoder rparser rtypecheck expectedNumCols) = rdec colInfos
              let typecheckedColInfos = rtypecheck colInfos
              unless (numResultColumns == expectedNumCols) $ throwIrrecoverableErrorWithStatement qText $ "Query result contains " <> Text.pack (show numResultColumns) <> " columns but row parser expected " <> Text.pack (show expectedNumCols)
              unless (all snd typecheckedColInfos) $ throwIrrecoverableErrorWithStatement qText "Query result column types do not match expected column types"
              pure $ Parser.takeWholeDataRow (rparser colInfos)
            MonadicRowDecoder (RowDecoderMonadic rparser) ->
              pure $ do
                (!row, !numColsParsed) <- Parser.takeWholeDataRow $ rparser ConversionState {colsLeftToParse = colInfos}
                unless (numColsParsed == numResultColumns) $
                  fail $
                    "Query result contains " ++ show numResultColumns ++ " columns but the row parser only consumed " ++ show numColsParsed
                pure row

-- | Fetches any number of rows from a query.
--
-- > query conn "SELECT * FROM table"
query :: forall a. (FromPgRow a) => HPgConnection -> Query -> IO [a]
query = queryWith (rowDecoder @a)

-- | Fetches any number of rows from a query with a custom row decoder.
--
-- > queryWith rowDecoder conn "SELECT * FROM table"
queryWith :: RowDecoder a -> HPgConnection -> Query -> IO [a]
queryWith rparser = queryWithFI (const rparser)

-- | Just like `queryWith`, but allows you to build a row decoder from the result's
-- field definitions.
queryWithFI :: ([FieldInfo] -> RowDecoder a) -> HPgConnection -> Query -> IO [a]
queryWithFI rparser conn qry = join $ runPipeline conn $ pipelineWithFI rparser qry

-- | Prefer to use 'query' and 'queryWith', because 'RowDecoder' can typecheck PostgreSQL results
-- even when no rows are returned by queries, and 'RowDecoderMonadic' cannot.
queryMWith :: RowDecoderMonadic a -> HPgConnection -> Query -> IO [a]
queryMWith rparser conn qry = join $ runPipeline conn $ pipelineM rparser qry

-- | Fetch exactly one row (not zero, not more than one) or throw
-- an exception otherwise.
query1 :: forall a. (FromPgRow a) => HPgConnection -> Query -> IO a
query1 = query1With rowDecoder

-- | Fetch exactly one row (not zero, not more than one) or throw
-- an exception otherwise.
query1With :: RowDecoder a -> HPgConnection -> Query -> IO a
query1With rparser conn q = join $ runPipeline conn $ pipeline1With rparser q

-- | Fetch one or zero rows (not more than one) or throw an exception otherwise.
queryMay :: forall a. (FromPgRow a) => HPgConnection -> Query -> IO (Maybe a)
queryMay = queryMayWith rowDecoder

-- | Fetch one or zero rows (not more than one) or throw an exception otherwise.
queryMayWith :: RowDecoder a -> HPgConnection -> Query -> IO (Maybe a)
queryMayWith rparser conn q = join $ runPipeline conn $ pipelineMayWith rparser q

-- | Runs a COPY FROM STDIN statement, giving you the ability to pass a
-- row-inserting function.
--
-- > withCopy_ conn "COPY employee FROM STDIN WITH (FORMAT CSV)" $ do
-- >    putCopyData conn "5,Dracula\n"
-- >    putCopyData conn "6,The Grinch\n"
--
-- You can also use `copyFromS` for binary COPY.
--
-- Note on interruption safety: if this is interrupted by an asynchronous
-- exception while running inside a transaction, hpgsql will throw an exception
-- on the next statement. This happens because hpgsql would change semantics if
-- it aborted the COPY statement - because it would abort the entire transaction -,
-- and it couldn't "complete" the COPY either due to the risk of not all rows
-- having been inserted.
withCopy_ :: HPgConnection -> Query -> IO a -> IO Int64
withCopy_ conn copyQ copyFn = fst <$> withCopy conn copyQ copyFn

-- | Runs a COPY FROM STDIN statement, giving you the ability to pass a
-- row-inserting function.
--
-- > withCopy conn "COPY employee FROM STDIN WITH (FORMAT CSV)" $ do
-- >    putCopyData conn "5,Dracula\n"
-- >    putCopyData conn "6,The Grinch\n"
--
-- You can also use `copyFromS` for binary COPY.
--
-- Note on interruption safety: if this is interrupted by an asynchronous
-- exception while running inside a transaction, hpgsql will throw an exception
-- on the next statement. This happens because hpgsql would change semantics if
-- it aborted the COPY statement - because it would abort the entire transaction -,
-- and it couldn't "complete" the COPY either due to the risk of not all rows
-- having been inserted.
withCopy :: HPgConnection -> Query -> IO a -> IO (Int64, a)
withCopy conn copyQ copyFn = withCopyInternal conn copyQ $ \qryId -> do
  ret <- copyFn
  count <- copyEndInternal conn qryId
  pure (count, ret)

withCopyInternal :: HPgConnection -> Query -> (QueryId -> IO (Int64, a)) -> IO (Int64, a)
withCopyInternal conn (lastAndInitNE . breakQueryIntoStatements -> (firstQueries, SingleQuery {..})) copyFn = do
  -- We error here if the Query is more than just "COPY .." because if we
  -- ran the other statements in a separate pipeline, they would
  -- run in a different implicit transaction, which could be unexpected.
  whenNonEmpty firstQueries $ const $ throwIrrecoverableError "Query for COPY must not have other SQL statements"
  thisThreadId <- getMyWeakThreadId
  qryIds <-
    sendPipeline
      conn
      WaitUntilPipelineReadyForNewQuery
      ( \st ->
          let paramOidsAndValues = map ($ st.encodingContext) queryParams
           in Right
                ( [(queryString, CopyQuery StillCopying, Nothing)],
                  [ SomeMessage $ Parse queryString (map fst paramOidsAndValues) Nothing,
                    SomeMessage $ Bind {paramsValuesInOrder = map snd paramOidsAndValues, resultColumnFmts = 0, preparedStmtName = Nothing},
                    -- We don't send Msgs.Describe because we expect CopyInResponse in place of NoData
                    SomeMessage Execute,
                    SomeMessage Sync
                  ]
                )
      )
      SendPipelineHooks {afterPipelineReadyForNewQuery = pure (), onMsgsSentTxn = pure (), onPipelineConsumedTxn = pure ()}
  case qryIds of
    [qryId] -> do
      -- Keep receiving until we're either in copy-in mode (CopyInResponse) or Parse/Bind/
      -- Execute failed and we've drained all the way to ReadyForQuery
      let receiveUntilCopyReadyOrError = do
            (_, st) <- receiveOutstandingResponseMsgsAtomically thisThreadId conn qryId
            case st of
              RowDescriptionOrNoDataOrCopyInResponseReceived (Right3 CopyInResponse) -> pure Nothing
              RowDescriptionOrNoDataOrCopyInResponseReceived _notCopyInResponse -> throwIrrecoverableErrorWithStatement queryString "Got a response not for COPY statements from Postgres. Are you sure this is a valid COPY statement?"
              ReadyForQueryReceived (Left err) _ -> pure $ Just err
              ReadyForQueryReceived (Right _) _ -> pure Nothing
              ParseCompleteReceived _ -> receiveUntilCopyReadyOrError
              BindCompleteReceived _ -> receiveUntilCopyReadyOrError
              ErrorResponseReceived _ _ -> receiveUntilCopyReadyOrError -- We want to receive ReadyForQuery before continuing
              _ -> throwIrrecoverableErrorWithStatement queryString "Received unknown message from postgres after sending COPY statement"
      mErr <- receiveUntilCopyReadyOrError
      case mErr of
        Just err -> throwPostgresError queryString err
        Nothing ->
          -- We expect copyFn to send rows, Sync, and wait until ReadyForQuery.
          -- This is an internal method, and this expectation is part of
          -- our contract.
          copyFn qryId
    _ -> throwIrrecoverableErrorWithStatement queryString "Internal error in Hpgsql: expected one QueryId for a COPY statement"

-- | Copies rows into a table with the binary COPY protocol.
-- This must be a "COPY table FROM STDIN WITH (FORMAT BINARY)"-like statement.
-- Returns the Stream's result and the count of inserted rows.
--
-- > let rows :: Stream (Of Employee) IO ()
-- >     rows = someStreamOfEmployees
-- > copyFromS conn "COPY employee FROM STDIN WITH (FORMAT BINARY)" rows
--
-- Note on interruption safety: if this is interrupted by an asynchronous
-- exception while running inside a transaction, hpgsql will throw an exception
-- on the next statement. This happens because hpgsql would change semantics if
-- it aborted the COPY statement - because it would abort the entire transaction -,
-- and it couldn't "complete" the COPY either due to the risk of not all rows
-- having been inserted.
copyFromS :: forall r b. (ToPgRow r) => HPgConnection -> Query -> Stream (Of r) IO b -> IO (Int64, b)
copyFromS conn copyQ allRows =
  withCopyInternal conn copyQ $ \qryId -> do
    -- Take the controlMsgsLock and release it only to flush all buffers
    withControlMsgsLock conn (const $ pure ()) (const $ pure ()) (const $ pure ())
    encCtx <- (.encodingContext) <$> STM.atomically (STM.readTVar conn.internalConnectionState)
    let !toBinaryRow = rowEncoder.toBinaryCopyBytes encCtx
        numColsBs = Builder.int16BE $ fromIntegral $ length $ rowEncoder.toTypeOids (Proxy @r)
    rethrowAsIrrecoverable $ nonAtomicSendMsg conn $ CopyData $ Builder.byteString "PGCOPY\n\xff\r\n\0" <> Builder.int32BE 0 <> Builder.int32BE 0
    eHasRows <- S.inspect allRows
    ret <- case eHasRows of
      Left ret -> pure ret
      Right (firstRow :> otherRows) -> do
        let byteStream :: Stream (Of Builder.Builder) IO b
            byteStream = S.map (\row -> numColsBs <> toBinaryRow row) (S.cons firstRow otherRows)
            chunkedByteStream :: Stream (Of Builder.Builder) IO b
            chunkedByteStream = chunkBuildersBySize 16384 byteStream
        -- Using strict bytestrings reduces allocations a tiny little bit.. not sure why, but maybe
        -- fusion rules?
        S.mapM_
          ( \bs -> do
              rethrowAsIrrecoverable $ SocketBS.sendAll conn.socket $ Builder.toStrictByteString $ toPgMessage $ CopyData bs
          )
          chunkedByteStream
    rethrowAsIrrecoverable $ nonAtomicSendMsg conn $ CopyData $ Builder.int16BE (-1)
    count <- copyEndInternal conn qryId
    pure (count, ret)

-- | Copies rows into a table with the binary COPY protocol.
-- This must be a "COPY table FROM STDIN WITH (FORMAT BINARY)"-like statement.
-- Returns the Stream's result and the count of inserted rows.
--
-- > let rows :: [Employee]
-- >     rows = someListOfEmployees
-- > copyFrom conn "COPY employee FROM STDIN WITH (FORMAT BINARY)" rows
--
-- Note on interruption safety: if this is interrupted by an asynchronous
-- exception while running inside a transaction, hpgsql will throw an exception
-- on the next statement. This happens because hpgsql would change semantics if
-- it aborted the COPY statement - because it would abort the entire transaction -,
-- and it couldn't "complete" the COPY either due to the risk of not all rows
-- having been inserted.
copyFrom :: (ToPgRow r) => HPgConnection -> Query -> [r] -> IO Int64
copyFrom conn copyQ rows = fst <$> copyFromS conn copyQ (S.each rows)

-- | Accumulates builders until their combined length reaches or exceeds the
-- given size in bytes, then yields the accumulated builder and starts over.
chunkBuildersBySize :: (Monad m) => Int32 -> Stream (Of Builder.Builder) m r -> Stream (Of Builder.Builder) m r
chunkBuildersBySize maxSize = go mempty
  where
    go !acc !stream = do
      e <- S.lift $ S.next stream
      case e of
        Left r -> do
          when (Builder.builderLength acc > 0) $
            S.yield acc
          pure r
        Right (b, rest) ->
          let acc' = acc <> b
           in if Builder.builderLength acc' >= maxSize
                then S.yield acc' >> go mempty rest
                else go acc' rest

copyStart :: HPgConnection -> Query -> IO ()
copyStart conn copyQry = snd <$> withCopyInternal conn copyQry (\_qryId -> pure (0, ()))

putCopyData :: HPgConnection -> ByteString -> IO ()
putCopyData conn t = nonAtomicSendMsg conn $ CopyData (Builder.byteString t)

-- | Aborts an ongoing COPY operation with an abort message. This cannot be used
-- with `withCopy` and `withCopy_` yet.
putCopyError :: HPgConnection -> String -> IO ()
putCopyError conn causeForFailure = withControlMsgsLock conn (const $ pure ()) (const $ pure ()) $ const $ do
  mCopyState <-
    STM.atomically $
      STM.readTVar (internalConnectionState conn) >>= \st -> pure $ case st.currentPipeline.pipelineStmts of
        [QueryState {queryProtocol = CopyQuery copyState}] -> Just copyState
        _ -> Nothing
  case mCopyState of
    Just StillCopying -> do
      let markCopyFailSent = do
            let sttv = conn.internalConnectionState
            st <- STM.readTVar sttv
            case st.currentPipeline.pipelineStmts of
              [qs@QueryState {queryProtocol = CopyQuery StillCopying}] -> STM.writeTVar sttv $ st {currentPipeline = PipelineState [qs {queryProtocol = CopyQuery CopyFailAndSyncSent}] st.currentPipeline.onPipelineConsumed}
              _ -> throwIrrecoverableError "Impossible: when marking CopyFail state was invalid"
      atomicallySendControlMsgs_ conn ([SomeMessage $ Msgs.CopyFail causeForFailure, SomeMessage Sync], markCopyFailSent)
      -- Drain the backend's next messages, which should be ErrorResponse and ReadyForQuery
      cancelActiveStatement conn True
    Just copyState ->
      throwIrrecoverableError $ "Current COPY command is not in a cancellable state. Its current state is " <> Text.pack (show copyState)
    Nothing ->
      throwIrrecoverableError "There is no active COPY command to cancel"

copyEnd :: HPgConnection -> IO Int64
copyEnd conn = do
  thisThreadId <- getMyWeakThreadId
  qryId <- STM.atomically $ do
    st <- STM.readTVar conn.internalConnectionState
    case st.currentPipeline.pipelineStmts of
      [] -> throwIrrecoverableErrorWithStatement "Call to copyEnd" "No active COPY statement when running copyEnd"
      [qs] -> case qs.queryProtocol of
        ExtendedQuery -> throwIrrecoverableErrorWithStatement "Call to copyEnd" "No active COPY statement when running copyEnd, but rather there was a regular query"
        CopyQuery StillCopying -> if qs.queryOwner == thisThreadId then pure qs.queryIdentifier else throwIrrecoverableErrorWithStatement "Call to copyEnd" "Active COPY statement was issued by a different thread, and Hpgsql does not support multiple threads running/ending the same COPY statement"
        CopyQuery CopyDoneAndSyncSent -> throwIrrecoverableErrorWithStatement "Call to copyEnd" "Active COPY statement was already finished"
        CopyQuery CopyFailAndSyncSent -> throwIrrecoverableErrorWithStatement "Call to copyEnd" "Active COPY statement had previously failed"
      _ -> throwIrrecoverableErrorWithStatement "Call to copyEnd" "Active pipeline with other statements running when a copyEnd was attempted"

  copyEndInternal conn qryId

copyEndInternal :: HPgConnection -> QueryId -> IO Int64
copyEndInternal conn qryId = do
  atomicallySendControlMsgs_
    conn
    ( [SomeMessage CopyDone, SomeMessage Sync],
      do
        -- When CopyDone+Sync are sent, we must update the connection state
        let sttv = internalConnectionState conn
        st <- STM.readTVar sttv
        case st.currentPipeline.pipelineStmts of
          [q@QueryState {queryProtocol = CopyQuery StillCopying}] -> STM.writeTVar sttv $ st {currentPipeline = PipelineState [q {queryProtocol = CopyQuery CopyDoneAndSyncSent}] st.currentPipeline.onPipelineConsumed}
          _ -> throwIrrecoverableError "putCopyEnd called but there was no active COPY statement"
    )
  qText <- lookupQueryText conn qryId
  stream <- consumeResults conn qryId (onlyCopyEnd qText)
  res <- S.effects stream
  case res of
    Left err -> throwPostgresError qText err
    Right (CommandComplete n) -> pure n
  where
    onlyCopyEnd :: ByteString -> Either3 NoData RowDescription CopyInResponse -> IO (Parser.Parser ())
    onlyCopyEnd qText _ =
      throwIrrecoverableErrorWithStatement qText $ Text.pack "copyEndInternal is being asked to build a row decoder, which makes no sense. This is either a bug in hpgsql or very bad misuse of the library"

-- | A simpler version of `atomicallySendControlMsgs`.
atomicallySendControlMsgs_ :: HPgConnection -> ([SomeMessage], STM ()) -> IO ()
atomicallySendControlMsgs_ conn (msgs, stateUpdate) = atomicallySendControlMsgs conn (const $ pure ()) (const $ pure ()) (const ((), msgs, stateUpdate))

data SomeMessage = forall msg. (ToPgMessage msg) => SomeMessage msg

instance ToPgMessage SomeMessage where
  toPgMessage (SomeMessage msg) = toPgMessage msg

-- | Sends messages by running the supplied function in a way that is
-- semantically equivalent to being atomic, and guarantees the success
-- STM transaction will be applied when the messages were sent, even
-- if this thread is killed.
-- This is an essential message-sending primitive that guarantees that
-- if you send a series of messages, that the internal connection
-- state will be updated once they're sent, and other callers calling this
-- will wait for previous messages to be sent, so they see the same state
-- they would under normal/error-free operation.
atomicallySendControlMsgs :: HPgConnection -> (TVar InternalConnectionState -> STM a) -> (TVar InternalConnectionState -> STM ()) -> (a -> (b, [SomeMessage], STM ())) -> IO b
atomicallySendControlMsgs conn acquire release f = do
  withControlMsgsLock
    conn
    acquire
    release
    $ \acqValue ->
      let (!ret, !msgs, !afterSentTxn) = f acqValue
       in modifyMVar (sendBuffer conn) $ \msgsInBuffer ->
            -- Use a DList for appends? Probably not worth it since there are so few control messages.
            pure (msgsInBuffer ++ [(Builder.toLazyByteString (mconcat $ map toPgMessage msgs), afterSentTxn)], ret)

-- | This function is thread-and-interruption-safe, so you
-- can run it with the same connection in parallel to any other functions.
getNotificationNonBlocking :: HPgConnection -> IO (Maybe NotificationResponse)
getNotificationNonBlocking conn = STM.atomically $ updateConnStateTxn conn $ \sttv -> do
  st <- STM.readTVar sttv
  STM.tryReadTQueue (notificationsReceived st)

-- | Blocks until a new Notification arrives. This function is both thread-safe and
-- interruption-safe, so you can run it with the same connection in parallel to any
-- other functions.
getNotification :: HPgConnection -> IO NotificationResponse
getNotification conn =
  -- This implementation blocks concurrency in some cases, but should be optimised
  -- for the most common case of no concurrency, and should be correct.
  getNonBlockingOr $
    waitUntilPipelineIsReadyForNewQuery conn WaitUntilPipelineReadyForNewQuery (pure ()) $ \() ->
      -- Another query might have filled our internal notification queue while we were
      -- draining, so check that first.
      getNonBlockingOr $
        receiveNextMsgWithMaskedContinuation conn (msgParser @NotificationResponse) pure
  where
    getNonBlockingOr f = do
      mNotifFromQueue <- getNotificationNonBlocking conn
      case mNotifFromQueue of
        Just notif -> pure notif
        Nothing -> f

-- | Non-atomic because if it's interrupted, it can leave the socket in a state
-- where only part of the message's bytes were pushed across the userspace<->kernel
-- boundary, leaving the connection in a ruined state.
-- TODO: Maybe we should mark the connection as broken on exception?
nonAtomicSendMsg :: (ToPgMessage msg, Show msg) => HPgConnection -> msg -> IO ()
nonAtomicSendMsg HPgConnection {socket} msg = do
  SocketLBS.sendAll socket $ Builder.toLazyByteString $ toPgMessage msg
  debugPrint $ "Sent " ++ show msg

-- | Wraps an IO action to rethrow any exception as a IrrecoverableHpgsqlError.
rethrowAsIrrecoverable :: IO a -> IO a
rethrowAsIrrecoverable = handleJust isNotIrrec (throw . asIrrec)
  where
    isNotIrrec (ex :: SomeException) = case fromException ex of
      Just (_ :: IrrecoverableHpgsqlError) -> Nothing -- Let irrecoverable errors blow up
      Nothing -> Just ex -- Catch others to rethrow wrapped
    asIrrec (ex :: SomeException) = IrrecoverableHpgsqlError {hpgsqlDetails = "An inner exception was thrown", innerException = Just ex, relatedStatement = Nothing}

{-# NOINLINE _globalDebugLock #-}
_globalDebugLock :: MVar Bool
_globalDebugLock = unsafePerformIO $ newMVar True

debugPrint :: String -> IO ()
debugPrint _ = pure ()

-- debugPrint str = modifyMVar_ _globalDebugLock $ \p -> when p (putStrLn str) >> pure p

{-# INLINE timeDebugNonBlockingOperation #-}
timeDebugNonBlockingOperation :: String -> IO a -> IO a
timeDebugNonBlockingOperation _ f = f

-- timeDebugNonBlockingOperation opName f = do
--   t1 <- getMonotonicTime
--   ret <- f
--   t2 <- getMonotonicTime
--   when (t2 - t1 > 0.01) $ putStrLn $ opName ++ " took more than 10ms: " ++ show (t2 - t1)
--   pure ret

-- Note [Polling Weak ThreadId instead of finalizers]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- When a connection is shared across multiple threads, and one such thread
-- is interrupted by an asynchronous exception after sending a query to
-- postgres but before consuming its results, the other thread will still
-- be blocked in sending its query until it can know the first thread has died.
--
-- One way to implement this is by adding finalizers on `ThreadId` that would
-- then STM.writeTVar and set `queryOwner = Nothing`, so good old `STM.retry`
-- would make blocked threads retry promptly when that happens.
--
-- However, it is possible to `addFinalizer`, but not to `removeFinalizer`.
-- And that means every new sent query adds a new finalizer, and these accumulate
-- (leak).
-- There are strategies to only register a finalizer once, but that requires
-- keeping state that grows with the number of threads a connection is picked up by.
--
-- I did implement the strategy with finalizers at some point, but thought
-- it wasn't worth the risk, and then switched to polling `deRefWeak` instead.
--
-- One other interesting thing is that I've seen GHC's runtime take a while to
-- collect ThreadIds, so forcing a garbage collection in between waits helps
-- it realise more promptly.
-- This isn't done for users of the library; we do it only in our tests, because
-- we hope real world applications allocate memory a lot more than our tests, so
-- they trigger collections more often. Or one can hope.
