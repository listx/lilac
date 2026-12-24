module Lilac.Serve
  ( addTrailingSlash,
    fsWatcher,
    liveReloadMiddleware,
    resolvesInRoot,
    staysInRoot,
    urlPathToHtmlPath,
  )
where

import Control.Concurrent (forkIO, threadDelay, withMVar)
import Control.Concurrent.Async (race, withAsync)
import Control.Concurrent.STM
  ( TChan,
    TVar,
    dupTChan,
    isEmptyTChan,
    modifyTVar',
    readTChan,
    readTVar,
    writeTChan,
    writeTVar,
  )
import Control.Exception (IOException, catch, finally, try)
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as LBS
import Data.FileEmbed (embedFile)
import Data.Map.Strict (findWithDefault)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Text.IO qualified as T
import Data.Time (defaultTimeLocale, formatTime, getCurrentTime)
import Data.Time.LocalTime (getZonedTime)
import Network.HTTP.Types (status200, status301, urlDecode)
import Network.Wai (Middleware, rawPathInfo, rawQueryString, responseLBS)
import Network.Wai.Handler.WebSockets (websocketsOr)
import Network.WebSockets qualified as WS
import Relude
  ( Bool (False, True),
    ByteString,
    Either (Left, Right),
    FilePath,
    IO,
    Int,
    LByteString,
    MVar,
    Map,
    Maybe (Just),
    STM,
    Text,
    Type,
    any,
    atomically,
    isPrefixOf,
    newEmptyMVar,
    not,
    notElem,
    otherwise,
    pure,
    putMVar,
    readMVar,
    show,
    toLazy,
    tryPutMVar,
    void,
    when,
    ($),
    (&&),
    (+),
    (-),
    (.),
    (<$>),
    (<*>),
    (<>),
    (==),
    (||),
  )
import Relude.Extra.Map (delete, insert, lookup)
import System.Directory
  ( canonicalizePath,
    doesDirectoryExist,
    doesFileExist,
    getModificationTime,
  )
import System.FSNotify
  ( Event (Added, Modified, WatchedDirectoryRemoved),
    EventIsDirectory (IsDirectory),
    WatchManager,
    eventPath,
    watchTree,
    withManager,
  )
import System.FilePath
  ( dropTrailingPathSeparator,
    makeRelative,
    splitDirectories,
    takeExtension,
    (</>),
  )
import System.IO (stderr)

type GenMap :: Type
type GenMap = Map FilePath Int

liveReloadMiddleware :: FilePath -> TChan FilePath -> MVar () -> Bool -> Middleware
liveReloadMiddleware root fsChan logLock verbose baseApp req respond =
  websocketsOr
    WS.defaultConnectionOptions
    (wsHandler fsChan logLock verbose)
    backupApp
    req
    respond
  where
    backupApp req' resp' = do
      let rawPath = rawPathInfo req'
          relPath =
            T.unpack . urlPathToHtmlPath $ TE.decodeUtf8Lenient rawPath --
          fullPath = dropTrailingPathSeparator root </> relPath
      inRoot <-
        if staysInRoot relPath --
          then resolvesInRoot root relPath --
          else pure False
      isDirWithoutSlash <-
        if inRoot && not ("/" `BS.isSuffixOf` rawPath)
          then doesDirectoryExist fullPath
          else pure False
      isHtmlFile <-
        if inRoot && takeExtension fullPath == ".html"
          then doesFileExist fullPath
          else pure False
      if
        | isDirWithoutSlash -> --
            resp'
              $ responseLBS
                status301
                [("Location", addTrailingSlash rawPath <> rawQueryString req')]
                ""
        | isHtmlFile -> do
            content <- readStableHtmlFile fullPath logLock verbose --
            resp'
              $ responseLBS
                status200
                [("Content-Type", "text/html"), ("Cache-Control", "no-cache")] --
                (injectScript content)
        | otherwise -> baseApp req' resp'
    injectScript body =
      let (before, after) = BS.breakSubstring "</body>" (LBS.toStrict body)
          script :: LByteString
          script =
            "<script>"
              <> toLazy $(embedFile "src/Lilac/Serve/liveReload.js") --
              <> "</script>"
       in if BS.null after
            then body
            else LBS.fromStrict before <> script <> LBS.fromStrict after

addTrailingSlash :: ByteString -> ByteString
addTrailingSlash rawPath
  | BS.null path = "/"
  | otherwise = "/" <> path <> "/"
  where
    path = BS.dropWhile (== 47) rawPath --

staysInRoot :: FilePath -> Bool
staysInRoot = notElem ".." . splitDirectories

resolvesInRoot :: FilePath -> FilePath -> IO Bool
resolvesInRoot root relPath = do
  resolved <-
    try @IOException
      $ (,)
      <$> canonicalizePath root
      <*> canonicalizePath (root </> relPath) --
  pure $ case resolved of
    Right (realRoot, realPath) -> splitDirectories realRoot `isPrefixOf` splitDirectories realPath --
    Left _ -> False

urlPathToHtmlPath :: Text -> Text
urlPathToHtmlPath urlPath
  | T.null relPath || "/" `T.isSuffixOf` relPath = relPath <> "index.html"
  | otherwise = relPath
  where
    decoded = TE.decodeUtf8Lenient . urlDecode False $ TE.encodeUtf8 urlPath
    relPath = T.dropWhile (== '/') decoded

readStableHtmlFile :: FilePath -> MVar () -> Bool -> IO LByteString
readStableHtmlFile path logLock verbose = go (20 :: Int)
  where
    go 0 = LBS.readFile path
    go n = do
      before <- getModificationTime path
      content <- LBS.readFile path
      after <- getModificationTime path
      let looksComplete =
            not (LBS.null content)
              && "</html>"
              `BS.isInfixOf` LBS.toStrict content
          pathText = T.pack path
      if before == after && looksComplete
        then do
          logVerboseLn logLock verbose
            $ "[readStableHtmlFile] File stable: "
            <> pathText
          pure content
        else do
          logVerboseLn logLock verbose
            $ "[readStableHtmlFile] File unstable/incomplete, retrying "
            <> pathText
          threadDelay 200_000
          go (n - 1)

fsWatcher ::
  FilePath ->
  TChan FilePath ->
  TVar GenMap ->
  MVar () ->
  MVar () ->
  MVar () ->
  Bool ->
  IO ()
fsWatcher dir fsChan activePaths shutdownMVar fsWatcherDone logLock verbose = do
  let signalThreadExit = do
        logVerboseLn logLock verbose "done."
        putMVar fsWatcherDone ()
  withManager watchUntilShutdown `finally` signalThreadExit
  where
    normalizedDir = dropTrailingPathSeparator dir
    watchUntilShutdown :: WatchManager -> IO ()
    watchUntilShutdown mgr = do
      rootRemoved <- newEmptyMVar
      stopWatching <-
        watchTree --
          mgr
          normalizedDir
          (\e -> isRootRemoved e || isSiteFsEvent e)
          ( \e ->
              if isRootRemoved e
                then void $ tryPutMVar rootRemoved () --
                else --
                  debouncePerPath activePaths (signalFsEvent normalizedDir fsChan) e
          )
      logVerboseLn
        logLock
        verbose
        $ "[fsWatcher] Listening to "
        <> T.pack dir
        <> "..."
      removed <- untilShutdown $ readMVar rootRemoved --
      stopWatching
      when removed $ do
        logVerboseLn logLock True
          $ T.pack dir
          <> " was removed; live reload waits for it to come back."
        back <- untilShutdown waitForRoot --
        when back $ do
          logVerboseLn logLock True $ "Watching " <> T.pack dir <> " again."
          now <- getCurrentTime
          debouncePerPath --
            activePaths
            (signalFsEvent normalizedDir fsChan)
            (Added normalizedDir now IsDirectory)
          watchUntilShutdown mgr
    untilShutdown :: IO () -> IO Bool
    untilShutdown action = do
      result <- race (readMVar shutdownMVar) action
      case result of
        Left () -> do
          logVerboseLn logLock verbose "[fsWatcher] Received shutdown signal."
          logVerbose logLock verbose "[fsWatcher] Cleaning up resources... "
          pure False
        Right () -> pure True
    waitForRoot :: IO ()
    waitForRoot = do
      exists <- doesDirectoryExist normalizedDir
      when (not exists) $ do
        threadDelay 200_000
        waitForRoot
    isRootRemoved e = case e of
      WatchedDirectoryRemoved {} -> dropTrailingPathSeparator (eventPath e) == normalizedDir
      _ -> False
    --
    isSiteFsEvent e = case e of
      Added {} -> notHidden $ eventPath e
      Modified {} -> notHidden $ eventPath e
      _ -> False
    notHidden path =
      not . any ("." `isPrefixOf`) . splitDirectories $ makeRelative normalizedDir path --
    signalFsEvent :: FilePath -> TChan FilePath -> Event -> IO ()
    signalFsEvent watchedDir chan event = do
      let relPath = makeRelative watchedDir $ eventPath event
      logVerboseLn logLock verbose
        $ "[fsWatcher] Detected event: "
        <> T.pack relPath
        <> " ("
        <> show event
        <> ")"
      atomically $ writeTChan chan relPath --

debouncePerPath :: TVar GenMap -> (Event -> IO ()) -> Event -> IO ()
debouncePerPath genMap action e = do
  let path = eventPath e
  currentGen <- atomically $ do
    m <- readTVar genMap
    let nextGen = findWithDefault 0 path m + 1 --
    writeTVar genMap $ insert path nextGen m
    pure nextGen

  void . forkIO $ do
    threadDelay 500_000 --
    shouldFire <- atomically $ do
      m <- readTVar genMap
      case lookup path m of --
        Just latestGen | latestGen == currentGen -> do
          modifyTVar' genMap $ delete path
          pure True
        _ -> pure False --
    when shouldFire $ action e

wsHandler :: TChan FilePath -> MVar () -> Bool -> WS.ServerApp
wsHandler fsChan logLock verbose pending =
  f `catch` \(e :: WS.ConnectionException) ->
    logVerboseLn logLock verbose
      $ "[wsHandler] Connection dropped during handshake (Reason: "
      <> T.pack (show e)
      <> ")"
  where
    f = do
      conn <- WS.acceptRequest pending --
      msg <- WS.receiveData conn :: IO Text --
      if msg == "LILAC_WS_HEARTBEAT_FROM_JS_CLIENT"
        then do
          logVerboseLn logLock verbose $ "[wsHandler] Ignored heartbeat (ON INIT): " <> msg
          WS.sendClose conn ("Path expected" :: Text) --
        else handleClientConnection conn fsChan msg logLock verbose

drainChannel :: TChan a -> STM ()
drainChannel chan = do
  isEmpty <- isEmptyTChan chan
  when (not isEmpty) $ do
    _ <- readTChan chan
    drainChannel chan

handleClientConnection ::
  WS.Connection ->
  TChan FilePath ->
  Text ->
  MVar () ->
  Bool ->
  IO ()
handleClientConnection conn fsChan msg logLock verbose = do
  let browserLocation = urlPathToHtmlPath msg --
  logVerboseLn
    logLock
    verbose
    $ "[wsHandler] Browser connected: "
    <> browserLocation

  fsPathChan <- atomically $ do
    chan <- dupTChan fsChan --
    drainChannel chan
    pure chan

  --
  let fsListenerThread =
        waitForMatch conn fsPathChan browserLocation logLock verbose

  --
  let heartbeatHandlerThread = do
        heartbeat <- WS.receiveData conn :: IO Text
        logVerboseLn
          logLock
          verbose
          $ "[wsHandler] Ignored heartbeat: "
          <> heartbeat
        heartbeatHandlerThread --

  --
  (withAsync fsListenerThread $ \_ -> heartbeatHandlerThread)
    `catch` \(e :: WS.ConnectionException) -> do
      logVerboseLn logLock verbose
        $ "[wsHandler] Browser disconnected: "
        <> browserLocation
        <> " (Reason: "
        <> T.pack (show e)
        <> ")"

waitForMatch :: WS.Connection -> TChan FilePath -> Text -> MVar () -> Bool -> IO ()
waitForMatch conn fsPathChan browserLocation logLock _verbose = do
  modifiedFile <- T.pack <$> atomically (readTChan fsPathChan) --
  if browserLocation == modifiedFile || not (".html" `T.isSuffixOf` modifiedFile) --
    then do
      let announcement =
            "FS event detected, reloading "
              <> browserLocation
              <> "."
      logVerboseLn logLock True announcement
      WS.sendTextData conn ("reload" :: Text) --
    else
      waitForMatch conn fsPathChan browserLocation logLock _verbose --

getTimestamp :: IO Text
getTimestamp = do
  now <- getZonedTime
  let timeStr = formatTime defaultTimeLocale "%Y-%m-%dT%H:%M:%S%Ez" now
  pure $ T.pack timeStr

logVerbose :: MVar () -> Bool -> Text -> IO ()
logVerbose lock verbose msg = when verbose $ do
  t <- getTimestamp
  withMVar lock $ \_ ->
    T.hPutStr stderr $ "[" <> t <> "] " <> msg

logVerboseLn :: MVar () -> Bool -> Text -> IO ()
logVerboseLn lock verbose msg = when verbose $ do
  t <- getTimestamp
  withMVar lock $ \_ ->
    T.hPutStrLn stderr $ "[" <> t <> "] " <> msg
