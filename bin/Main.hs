module Main (main) where

import Citeproc qualified as CP
import Control.Concurrent (forkIO, myThreadId, throwTo)
import Control.Concurrent.Async (mapConcurrently)
import Control.Concurrent.STM
  ( newBroadcastTChanIO,
    newTVarIO,
  )
import Control.Exception (SomeException, catch, evaluate, finally, onException, throwIO, try)
import Data.Aeson (FromJSON, Value, eitherDecodeStrictText, encode)
import Data.ByteString.Lazy.Char8 qualified as LBS
import Data.FileEmbed (embedFile)
import Data.Map.Strict qualified as M
import Data.Set qualified as Set
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Text.IO qualified as T
import Data.Tree (Tree)
import Data.UUID (UUID)
import Data.UUID.V4 (nextRandom)
import GHC.IO.Encoding (setFileSystemEncoding, setLocaleEncoding)
import GHC.IO.Exception (IOException (ioe_description))
import Lilac.Compile qualified as LC
import Lilac.Parse qualified as LP
import Lilac.Serve (fsWatcher, liveReloadMiddleware, resolvesInRoot)
import Lilac.Tangle qualified as LT
import Lilac.Types
  ( Archive (objects, symbols),
    ArchiveOpts (ArchiveOpts, inputs, outFile),
    Block (meta),
    Cell (CBlock),
    CompileOpts (CompileOpts, inputs),
    GPath,
    GlobalOpts
      ( GlobalOpts,
        color,
        projectConf,
        subcommand,
        verbose
      ),
    InitOpts (InitOpts, onlyLocalImports),
    LinkOid,
    LintOpts (LintOpts, input, outDir),
    Object (orgDoc),
    OrgDoc (cells),
    ProjectConf
      ( ProjectConf,
        bibliography,
        citationStyle,
        homepage,
        htmlHead,
        name,
        nonTangledPathspecs,
        repo,
        repoFilePrefix,
        version
      ),
    Prose,
    RawProjectConf
      ( bibliography,
        citationStyle,
        homepage,
        htmlHead,
        name,
        nonTangledPathspecs,
        repo,
        repoFilePrefix,
        version
      ),
    ServeOpts (ServeOpts, dir, host, port),
    Subcommand
      ( ComArchive,
        ComCompile,
        ComInit,
        ComLint,
        ComServe,
        ComTangle,
        ComWeave
      ),
    TangleOpts (TangleOpts, input, outDir),
    WeaveConf
      ( WeaveConf,
        archive,
        citeprocResult,
        citeprocResults,
        hasFavicon,
        originObjectPath,
        projectConf,
        rootRelativePrefix
      ),
    WeaveOpts
      ( WeaveOpts,
        input,
        outDir,
        rootRelativePrefix,
        writeCss,
        writeJs
      ),
    decodeGPath,
    defaultOrgParserState,
    encodeGPath,
    gciToObjPath,
    getTangledBlocks,
  )
import Lilac.Util qualified as LU
import Lilac.Version (lilacVersion)
import Lilac.Weave qualified as LW
import Lilac.Weave.Css qualified as LWC
import Network.URI qualified as N
import Network.Wai.Application.Static (defaultFileServerSettings, staticApp)
import Network.Wai.Handler.Warp
  ( defaultSettings,
    runSettings,
    setBeforeMainLoop,
    setHost,
    setPort,
  )
import Options.Applicative
  ( Parser,
    ReadM,
    argument,
    command,
    customExecParser,
    eitherReader,
    flag,
    fullDesc,
    header,
    help,
    helper,
    hsubparser,
    info,
    infoOption,
    long,
    metavar,
    option,
    prefs,
    progDesc,
    readerError,
    short,
    showDefault,
    showHelpOnEmpty,
    some,
    str,
    strOption,
    subparserInline,
    value,
  )
import Options.Applicative.Builder (InfoMod)
import Relude
  ( Bool (False, True),
    ByteString,
    Either (Left, Right),
    FilePath,
    IO,
    Int,
    LByteString,
    Map,
    Maybe (Just, Nothing),
    MonadFail,
    Proxy (Proxy),
    String,
    Text,
    Type,
    catMaybes,
    concatMap,
    decodeUtf8,
    either,
    elem,
    fail,
    filter,
    filterM,
    first,
    fmap,
    forM,
    forM_,
    fromMaybe,
    fromString,
    fst,
    intercalate,
    isNothing,
    length,
    map,
    mapM,
    mapM_,
    mapMaybe,
    maybe,
    mempty,
    modifyIORef',
    newEmptyMVar,
    newIORef,
    newMVar,
    not,
    null,
    optional,
    ordNub,
    otherwise,
    pure,
    putLBS,
    putMVar,
    putStr,
    putStrLn,
    putTextLn,
    readIORef,
    readMaybe,
    runStateT,
    second,
    show,
    sort,
    stderr,
    stdin,
    stdout,
    takeMVar,
    toList,
    toStrict,
    toString,
    uncurry,
    unless,
    when,
    writeIORef,
    zip,
    ($),
    (&&),
    (-),
    (.),
    (/=),
    (<),
    (<$),
    (<$>),
    (<*>),
    (<>),
    (=<<),
    (==),
    (>),
    (||),
  )
import Relude.Extra.Map (lookup)
import System.Console.ANSI qualified as C
import System.Directory.OsPath qualified as D
import System.Environment (getExecutablePath, lookupEnv)
import System.Exit (ExitCode (ExitSuccess), die, exitFailure)
import System.FilePath (joinPath, normalise, splitDirectories)
import System.IO (hSetEncoding, mkTextEncoding, utf8)
import System.IO.Error (IOError, isAlreadyInUseError, isDoesNotExistError, isPermissionError)
import System.OsPath (OsPath)
import System.OsPath qualified as P
import System.Process.Typed (nullStream, proc, readProcessStdout, setStderr, setWorkingDir)
import Text.Megaparsec qualified as MP
import Toml (decode)
import Toml.Schema
  ( Result (Failure, Success),
  )
import WaiAppStatic.Types
  ( LookupResult (LRNotFound),
    MaxAge (NoCache),
    StaticSettings (ssLookupFile, ssMaxAge),
    fromPiece,
  )

readOsPath :: ReadM OsPath
readOsPath = f =<< str
  where
    f :: (MonadFail m) => FilePath -> m OsPath
    f maybeOsPath
      | Just osPath <- P.encodeUtf maybeOsPath,
        P.isValid osPath =
          pure osPath
      | otherwise = fail $ "invalid OsPath: " <> maybeOsPath

readGPath :: ReadM GPath
readGPath = encodeGPath . normalise =<< str --

readObjectPath :: ReadM GPath
readObjectPath = do
  gPath <- readGPath
  let fp = decodeGPath gPath
  when (LP.leavesDirectory fp) --
    . readerError
    $ "the path of an object must stay inside the current directory, not "
    <> show fp
  pure gPath

type OptionHandler :: Type -> Type
type OptionHandler = Options.Applicative.Parser

globalOptionsHandler :: OptionHandler GlobalOpts
globalOptionsHandler =
  GlobalOpts
    <$> subcommandHandler
    <*> ( option
            readOsPath
            ( long "project-conf"
                <> metavar "PROJECT_CONF"
                <> value (P.unsafeEncodeUtf "Lilac.toml")
                <> showDefault
                <> help
                  "Project configuration file, in TOML."
            )
        )
    <*> ( flag
            True
            False
            ( long "no-color"
                <> help
                  "Do not print in color (i.e., suppress ANSI escape codes)."
            )
        )
    <*> ( flag
            False
            True
            ( long "verbose"
                <> help
                  "Be more descriptive about what's happening."
            )
        )

subcommandHandler :: OptionHandler Subcommand
subcommandHandler =
  hsubparser --
    $ metavar "SUBCOMMAND"
    <> cmdCompile
    <> cmdArchive
    <> cmdTangle
    <> cmdWeave
    <> cmdServe
    <> cmdLint
    <> cmdInit
  where
    cmdCompile =
      command
        "compile"
        $ info
          (ComCompile <$> compileOptsHandler)
          (progDesc "Compile Org files into objects.")
    cmdArchive =
      command
        "archive"
        $ info
          (ComArchive <$> archiveOptsHandler)
          (progDesc "Combine objects into a single archive.")
    cmdTangle =
      command
        "tangle"
        $ info
          (ComTangle <$> tangleOptsHandler)
          (progDesc "Extract source code from an archive.")
    cmdWeave =
      command
        "weave"
        $ info
          (ComWeave <$> weaveOptsHandler)
          (progDesc "Generate HTML documentation from an archive.")
    cmdServe =
      command
        "serve"
        $ info
          (ComServe <$> serveOptsHandler)
          (progDesc "Serve a directory of HTML files.")
    cmdLint =
      command
        "lint"
        $ info
          (ComLint <$> lintOptsHandler)
          (progDesc "Check that Git tracks exactly the files that Lilac tangles.")
    cmdInit =
      command
        "init"
        $ info
          (ComInit <$> initOptsHandler)
          (progDesc "Initialize a new (empty) Lilac project.")

tangleOptsHandler :: OptionHandler TangleOpts
tangleOptsHandler =
  TangleOpts
    <$> argument
      readGPath
      (metavar "ARCHIVE" <> help "Archive to tangle.")
    <*> ( option
            readOsPath
            ( long "out-dir"
                <> metavar "DIR"
                <> value (P.unsafeEncodeUtf ".") --
                <> showDefault
                <> help
                  ( toString @String
                      $ decodeUtf8
                        $(embedFile "src/Lilac/cli/tangle/out-dir.txt")
                  )
            )
        )

weaveOptsHandler :: OptionHandler WeaveOpts
weaveOptsHandler =
  WeaveOpts
    <$> ( optional --
            $ argument
              readOsPath
              (metavar "ARCHIVE" <> help "Archive to weave.")
        )
    <*> ( option
            readOsPath
            ( long "out-dir"
                <> metavar "DIR"
                <> value (P.unsafeEncodeUtf ".")
                <> showDefault
                <> help --
                  ( toString @String
                      $ decodeUtf8
                        $(embedFile "src/Lilac/cli/weave/out-dir.txt")
                  )
            )
        )
    <*> ( option
            readRootRelativePrefix --
            ( long "root-relative-prefix"
                <> metavar "DIR"
                <> value (P.unsafeEncodeUtf "/")
                <> showDefault
                <> help --
                  ( toString @String
                      $ decodeUtf8
                        $(embedFile "src/Lilac/cli/weave/root-relative-prefix.txt")
                  )
            )
        )
    <*> ( flag
            False
            True
            ( long "write-css"
                <> help
                  "Write CSS file. This does not require Org mode input."
            )
        )
    <*> ( flag
            False
            True
            ( long "write-js"
                <> help
                  "Write JS file. This does not require Org mode input."
            )
        )

readRootRelativePrefix :: ReadM OsPath
readRootRelativePrefix = do
  prefix <- str :: ReadM String
  when ("://" `T.isInfixOf` T.pack prefix || elem ".." (splitDirectories prefix))
    . readerError
    $ "the prefix must be a path on the server, without a scheme such as \"https://\" and without \"..\": "
    <> prefix
  readOsPath

compileOptsHandler :: OptionHandler CompileOpts
compileOptsHandler =
  CompileOpts
    <$> ( some
            $ argument
              readOsPath
              (metavar "ORG_FILES..." <> help "Org files to compile.")
        )

archiveOptsHandler :: OptionHandler ArchiveOpts
archiveOptsHandler =
  ArchiveOpts
    <$> ( some
            $ argument
              readObjectPath
              ( metavar "OBJECTS..."
                  <> help
                    "Objects to combine into an archive."
              )
        )
    <*> ( option
            readOsPath
            ( long "out-file"
                <> metavar "FILE"
                <> value (P.unsafeEncodeUtf "out.larc")
                <> showDefault
                <> help
                  "Output file path for the archive."
            )
        )

lintOptsHandler :: OptionHandler LintOpts
lintOptsHandler =
  LintOpts
    <$> argument
      readOsPath
      (metavar "ARCHIVE" <> help "Archive to check.")
    <*> ( option
            readOsPath
            ( long "out-dir"
                <> metavar "DIR"
                <> value (P.unsafeEncodeUtf ".")
                <> showDefault
                <> help
                  "The directory that was given to the --out-dir option of lilac tangle. The tangle paths are relative to it, and only the files that Git tracks in it are checked."
            )
        )

serveOptsHandler :: OptionHandler ServeOpts
serveOptsHandler =
  ServeOpts
    <$> (argument readOsPath (metavar "DIR" <> help "Directory to serve."))
    <*> ( strOption
            ( long "host"
                <> metavar "HOST"
                <> value "127.0.0.1" --
                <> showDefault
                <> help
                  "Address to listen on. Use 0.0.0.0 to also serve to other machines on the network."
            )
        )
    <*> ( option
            portReader
            ( long "port"
                <> metavar "PORT"
                <> value 8080
                <> showDefault
                <> help
                  "Port to serve over."
            )
        )
  where
    portReader :: ReadM Int
    portReader = eitherReader $ \s ->
      case readMaybe s of
        Just n | n > 0 && n < 65536 -> Right n
        Just _ -> Left "Port must be between 1 and 65535"
        Nothing -> Left "Must be a valid integer"

initOptsHandler :: OptionHandler InitOpts
initOptsHandler =
  InitOpts
    <$> ( flag
            False
            True
            ( long "only-local-imports"
                <> help
                  ( toString @String
                      $ decodeUtf8
                        $(embedFile "src/Lilac/cli/init/only-local-imports.txt")
                  )
            )
        )

boldWhite :: [C.SGR]
boldWhite =
  [ C.SetColor C.Foreground C.Vivid C.White,
    C.SetConsoleIntensity C.BoldIntensity
  ]

main :: IO ()
main = do
  useUtf8 --
  opts <- customExecParser (prefs $ showHelpOnEmpty <> subparserInline) mainOptions --
  isTerminal <- C.hSupportsANSI stdout
  noColorEnv <- lookupEnv "NO_COLOR"
  let wantColor = isTerminal && maybe True null noColorEnv --
  lilac opts {color = opts.color && wantColor}
  where
    mainOptions =
      info
        (helper <*> versionOptionHandler <*> globalOptionsHandler)
        lilacDesc
    lilacDesc :: InfoMod a
    lilacDesc =
      fullDesc
        <> header
          "lilac - Literate programming with Orgmode and Noweb-style blocks."
    versionOptionHandler :: OptionHandler (a -> a)
    versionOptionHandler =
      infoOption
        $(lilacVersion)
        (long "version" <> short 'v' <> help "Show version.")

useUtf8 :: IO ()
useUtf8 = do
  setLocaleEncoding utf8
  setFileSystemEncoding =<< mkTextEncoding "UTF-8//ROUNDTRIP" --
  mapM_ (`hSetEncoding` utf8) [stdin, stdout, stderr] --

lilac :: GlobalOpts -> IO ()
lilac globalOpts = case globalOpts.subcommand of
  ComArchive archiveOpts -> lilacArchive archiveOpts
  ComCompile compileOpts -> lilacCompile globalOpts compileOpts
  ComTangle tangleOpts -> lilacTangle globalOpts tangleOpts
  ComWeave weaveOpts -> lilacWeave globalOpts weaveOpts
  ComLint lintOpts -> lilacLint globalOpts lintOpts
  ComServe serveOpts -> lilacServe globalOpts serveOpts
  ComInit initOpts -> lilacInit globalOpts initOpts

readProjectConf :: OsPath -> IO ProjectConf
readProjectConf path = do
  input <- LU.readFileOrDie path
  case parseProjectConf input of
    Left errMsg -> do
      fp <- P.decodeUtf path
      die $ "could not parse the project configuration " <> show fp <> ":\n" <> errMsg
    Right projectConf -> pure projectConf

parseProjectConf :: Text -> Either String ProjectConf
parseProjectConf input = do
  rawProjectConf <- parseRawProjectConf input
  homepage <- parseUriField "homepage" rawProjectConf.homepage
  repo <- case rawProjectConf.repo of
    Nothing -> Right Nothing
    Just uriText -> parseUriField "repo" uriText
  repoFilePrefix <- case rawProjectConf.repoFilePrefix of
    Nothing -> Right Nothing
    Just prefix -> (prefix <$) <$> parseUriField "repoFilePrefix" prefix
  Right
    ProjectConf
      { name = rawProjectConf.name,
        homepage = homepage,
        repo = repo,
        repoFilePrefix = repoFilePrefix,
        version =
          if T.null rawProjectConf.version
            then Nothing
            else Just rawProjectConf.version,
        nonTangledPathspecs = rawProjectConf.nonTangledPathspecs,
        bibliography = fmap T.unpack $ fromMaybe [] rawProjectConf.bibliography,
        citationStyle = fmap T.unpack $ rawProjectConf.citationStyle,
        htmlHead = rawProjectConf.htmlHead
      }
  where
    parseUriField :: String -> Text -> Either String (Maybe N.URI)
    parseUriField key uriText
      | T.null uriText = Right Nothing --
      | otherwise = case N.parseURIReference $ T.unpack uriText of --
          Just uri -> Right $ Just uri
          Nothing ->
            Left --
              $ "invalid value for "
              <> key
              <> " (not a URI reference): "
              <> show uriText

parseRawProjectConf :: Text -> Either String RawProjectConf
parseRawProjectConf input =
  case Toml.decode input of
    Failure errs -> Left ("TOML Error:\n" <> intercalate "\n" errs)
    Success [] c -> Right c
    Success warnings _ ->
      Left ("TOML Error:\n" <> intercalate "\n" warnings) --

lilacCompile :: GlobalOpts -> CompileOpts -> IO ()
lilacCompile _globalOpts compileOpts = do
  let inputs = ordNub $ map P.normalise compileOpts.inputs
  dieForSharedPaths --
    "Found input files that have the same object:"
    [(toObjectPath path, path) | path <- inputs]
  results <- mapConcurrently genObject inputs --
  case [err | Left err <- results] of
    [] -> LU.writeFilesRobustly =<< LU.changedFiles [output | Right output <- results] --
    errs -> die $ intercalate "\n" errs --
  where
    genObject inputPath = do
      input <- LU.readFileOrDie inputPath
      sourceName <- P.decodeUtf inputPath
      let wrongKind kind =
            show sourceName
              <> " is "
              <> kind
              <> ", not an Org file; \"lilac compile\" makes an object out of each Org file that it is given"
          parseResult =
            MP.runParser
              (runStateT LP.orgDocParser defaultOrgParserState) --
              sourceName --
              (LP.normalizeInput input) --
      case ( whenDecodesAs (Proxy @Object) "an object (from \"lilac compile\")" input, --
             whenDecodesAs (Proxy @Archive) "an archive (from \"lilac archive\")" input
           ) of
        (Just kind, _) -> pure . Left $ wrongKind kind
        (_, Just kind) -> pure . Left $ wrongKind kind
        _ -> case parseResult of
          Left errBundle -> pure . Left $ MP.errorBundlePretty errBundle
          Right (orgDoc, _) -> do
            json <-
              evaluate --
                . toStrict
                . encode
                $ LC.mkObject orgDoc --
            pure $ Right (toObjectPath inputPath, json)

toObjectPath :: OsPath -> OsPath
toObjectPath path = P.replaceExtension path $ P.unsafeEncodeUtf "lobj"

dieForSharedPaths :: String -> [(OsPath, OsPath)] -> IO ()
dieForSharedPaths explanation outputsWithNames = do
  problems <-
    mapM describe [group | group@(_, _ : _ : _) <- M.toList namesByOutput]
  unless (null problems)
    . die
    . intercalate "\n"
    $ explanation
    : problems
  where
    namesByOutput :: Map OsPath [OsPath]
    namesByOutput =
      M.fromListWith (\new old -> old <> new) $ map (second pure) outputsWithNames
    describe :: (OsPath, [OsPath]) -> IO String
    describe (output, names) = do
      outputFp <- P.decodeUtf output
      fps <- mapM P.decodeUtf names
      pure $ "  " <> outputFp <> ": " <> intercalate ", " fps

lilacArchive :: ArchiveOpts -> IO ()
lilacArchive archiveOpts = do
  let paths = ordNub archiveOpts.inputs --
  decoded <- mapM (decodeObject . P.unsafeEncodeUtf . decodeGPath) paths
  objects <- mapM (either die pure) $ LU.evaluateInParallel decoded --
  let pathsObjects = zip paths objects
  case LC.mkArchive pathsObjects of
    Left errMsg -> die errMsg
    Right archive -> do
      let cycles = LC.findCycles archive
      when (not $ null cycles) $ do
        die
          $ "Found Noweb references that form cycles, between these blocks:\n"
          <> intercalate "\n\n" (map (showCycle archive) cycles) --
      LU.writeFilesRobustly =<< LU.changedFiles [(archiveOpts.outFile, toStrict $ encode archive)] --
  where
    showCycle :: Archive -> Tree LinkOid -> String
    showCycle archive = intercalate "\n" . map (showBlock archive) . toList
    showBlock :: Archive -> LinkOid -> String
    showBlock archive linkOid =
      "  "
        <> show linkOid
        <> case gciToObjPath archive =<< lookup linkOid archive.symbols of
          Just gPath -> " (" <> decodeGPath gPath <> ")"
          Nothing -> ""

decodeFile :: (FromJSON a) => (Text -> Maybe String) -> OsPath -> IO (Either String a)
decodeFile explainWrongKind path = do
  text <- LU.readFileOrDie path
  fp <- P.decodeUtf path
  let explain errMsg = case explainWrongKind text of
        Just explanation -> show fp <> " is " <> explanation --
        Nothing ->
          "could not decode "
            <> show fp
            <> ": "
            <> errMsg
            <> "\nIf it was made by another version of Lilac, make it again."
  pure . first explain $ eitherDecodeStrictText text

decodeFileOrDie :: (FromJSON a) => (Text -> Maybe String) -> OsPath -> IO a
decodeFileOrDie explainWrongKind path =
  either die pure =<< decodeFile explainWrongKind path

decodeArchiveOrDie :: OsPath -> IO Archive
decodeArchiveOrDie path = do
  archive <- decodeFileOrDie explainWrongKind path
  dieForPathsOutside path archive --
  pure archive
  where
    explainWrongKind :: Text -> Maybe String
    explainWrongKind =
      orWhenNotJson
        ( "not an archive, nor JSON at all; if it is an Org file, compile it with \"lilac compile\","
            <> " and make an archive out of its object with \"lilac archive\""
        )
        . whenDecodesAs (Proxy @Object)
        $ "an object (from \"lilac compile\"), not an archive;"
        <> " make an archive out of objects with \"lilac archive\""

dieForPathsOutside :: OsPath -> Archive -> IO ()
dieForPathsOutside path archive =
  unless (null outside) $ do
    fp <- P.decodeUtf path
    die
      . intercalate "\n"
      $ ("Found paths in " <> show fp <> " that lead outside of --out-dir:")
      : outside
  where
    outside :: [String]
    outside =
      [ "  " <> objFp <> " (object)"
      | (objFp, _) <- objects,
        LP.leavesDirectory objFp
      ]
        <> [ "  " <> tangleFp <> " (tangle path in " <> objFp <> ")"
           | (objFp, obj) <- objects,
             tangleFp <- map (T.unpack . fst) $ getTangledBlocks obj.orgDoc.cells, --
             LP.leavesDirectory tangleFp
           ]
    objects :: [(FilePath, Object)]
    objects = map (first decodeGPath) $ M.toList archive.objects

decodeObject :: OsPath -> IO (Either String Object)
decodeObject =
  decodeFile
    . orWhenNotJson
      ( "not an object, nor JSON at all; if it is an Org file, compile it with \"lilac compile\","
          <> " and give its object to \"lilac archive\" instead"
      )
    . whenDecodesAs (Proxy @Archive)
    $ "an archive (from \"lilac archive\"), not an object;"
    <> " give \"lilac archive\" the objects (from \"lilac compile\") instead"

whenDecodesAs :: forall b. (FromJSON b) => Proxy b -> String -> Text -> Maybe String
whenDecodesAs _ explanation text =
  case eitherDecodeStrictText text :: Either String b of
    Right _ -> Just explanation
    Left _ -> Nothing

orWhenNotJson :: String -> (Text -> Maybe String) -> Text -> Maybe String
orWhenNotJson explanation explainOtherKind text =
  case explainOtherKind text of
    Just otherKind -> Just otherKind
    Nothing -> case eitherDecodeStrictText text :: Either String Value of
      Left _ -> Just explanation
      Right _ -> Nothing

lilacTangle :: GlobalOpts -> TangleOpts -> IO ()
lilacTangle globalOpts tangleOpts = do
  dieUnlessDirectory "tangle" tangleOpts.outDir --
  let fp = decodeGPath tangleOpts.input
  archive <- decodeArchiveOrDie $ P.unsafeEncodeUtf fp
  blocks <-
    either die (pure . sort) --
      $ LT.expandRootBlocks archive tangleOpts.outDir --
  let paths = map fst blocks
  dieForOutputPathsInTheWay paths --
  resolvedPaths <- mapM D.canonicalizePath paths
  dieForSharedPaths "Found tangle paths that lead to the same file:" --
    $ zip resolvedPaths paths
  when (globalOpts.verbose) $ do
    putStrLn' $ "Tangling " <> fp
  tangle globalOpts tangleOpts archive blocks
  when (globalOpts.verbose)
    $ putStrLn' "Finished tangling."
  where
    putStrLn' =
      if globalOpts.color
        then putStrLnColor boldWhite
        else putStrLn

dieUnlessDirectory :: String -> OsPath -> IO ()
dieUnlessDirectory subcommand dir = do
  exists <- D.doesPathExist dir
  isDir <- D.doesDirectoryExist dir
  when (exists && not isDir) $ do
    fp <- P.decodeUtf dir
    die $ "lilac " <> subcommand <> ": cannot write into " <> show fp <> ": not a directory"

dieForOutputPathsInTheWay :: [OsPath] -> IO ()
dieForOutputPathsInTheWay paths = do
  problems <- catMaybes <$> mapM inTheWay paths
  unless (null problems)
    . die
    . intercalate "\n"
    $ "Found output files that something on disk is in the way of:"
    : problems
  where
    inTheWay :: OsPath -> IO (Maybe String)
    inTheWay path = do
      fp <- P.decodeUtf path
      isDir <- D.doesDirectoryExist path
      filesAbove <- filterM D.doesFileExist $ parents path
      case filesAbove of
        _ | isDir -> pure . Just $ "  " <> fp <> ": is a directory"
        file : _ -> do
          fileFp <- P.decodeUtf file
          pure . Just $ "  " <> fp <> ": " <> fileFp <> " is a file, not a directory"
        [] -> pure Nothing
    parents :: OsPath -> [OsPath]
    parents path =
      let parent = P.takeDirectory path
       in if parent == path then [] else parent : parents parent

tangle :: GlobalOpts -> TangleOpts -> Archive -> [(OsPath, Text)] -> IO ()
tangle globalOpts tangleOpts archive blocks = do
  putStrLn' $ "Blocks to process: " <> (show $ length blocks)
  changed <- LU.changedFiles $ map (second TE.encodeUtf8) blocks --
  let scripts = LT.scriptPaths archive tangleOpts.outDir
  LU.writeFilesRobustlyThen (makeExecutable scripts) changed --
  putStrLn' $ "Tangled: " <> (show $ length changed)
  mapM_ (printTangled . fst) changed
  putStrLn' $ "Skipped: " <> (show $ length blocks - length changed)
  where
    printTangled :: OsPath -> IO ()
    printTangled path = do
      fp <- P.decodeUtf path
      putStrLn $ "  " <> fp
    putStrLn' =
      if globalOpts.color
        then putStrLnColor boldWhite
        else putStrLn

makeExecutable :: [OsPath] -> IO ()
makeExecutable paths = do
  oldPermissions <- newIORef []
  let makeOneExecutable :: OsPath -> IO ()
      makeOneExecutable path = do
        permissions <- D.getPermissions path
        unless (D.executable permissions) $ do
          modifyIORef' oldPermissions ((path, permissions) :)
          D.setPermissions path $ D.setOwnerExecutable True permissions
      failFor :: OsPath -> IOException -> IO ()
      failFor path e = die $ "could not make " <> show path <> " executable: " <> show e --
      undo = mapM_ (try @IOException . uncurry D.setPermissions) =<< readIORef oldPermissions --
  forM_ paths (\path -> makeOneExecutable path `catch` failFor path) `onException` undo

lilacWeave :: GlobalOpts -> WeaveOpts -> IO ()
lilacWeave globalOpts weaveOpts = do
  when (isNothing weaveOpts.input && not (weaveOpts.writeCss || weaveOpts.writeJs)) --
    $ die "Nothing to do: give an archive, --write-css, or --write-js."
  dieUnlessDirectory "weave" weaveOpts.outDir --
  cssPath <- do
    cssDir <- P.encodeUtf "css"
    css <- P.encodeUtf "default.css" --
    pure $ P.joinPath [weaveOpts.outDir, cssDir, css]
  jsPath <- do
    jsDir <- P.encodeUtf "js"
    js <- P.encodeUtf "lilac.js"
    pure $ P.joinPath [weaveOpts.outDir, jsDir, js]
  let assets =
        [(cssPath, LWC.genCss) | weaveOpts.writeCss]
          <> [(jsPath, lilacJs) | weaveOpts.writeJs]
  (pages, images) <-
    fromMaybe ([], [])
      <$> mapM
        ( \inputPath -> do
            projectConf <- readProjectConf globalOpts.projectConf --
            weaveArchiveFile projectConf weaveOpts.outDir inputPath
        )
        weaveOpts.input
  dieForOutputPathsInTheWay --
    $ [path | (path, _) <- assets]
    <> [outPath | (_, outPath, _) <- pages]
    <> [destPath | (_, destPath) <- images]
  sharedPages <- forM pages $ \(pageFp, outPath, _) ->
    (,) <$> D.canonicalizePath outPath <*> P.encodeUtf pageFp
  dieForSharedPaths "Found documents that have the same page:" sharedPages --
  imageFiles <- readFigureImages images --
  changed <- --
    LU.changedFiles
      $ [(path, TE.encodeUtf8 content) | (path, content) <- assets]
      <> [(outPath, TE.encodeUtf8 html) | (_, outPath, html) <- pages]
      <> imageFiles
  LU.writeFilesRobustly changed --
  when (globalOpts.verbose && not (isNothing weaveOpts.input))
    $ putStrLn "Finished weaving."
  where
    weaveArchiveFile projectConf outDir inputPath = do
      archive <- decodeArchiveOrDie inputPath
      externalFiles <- --
        either die pure =<< LC.readExternalFiles projectConf archive
      fp <- P.decodeUtf inputPath
      outDir' <- encodeGPath =<< P.decodeUtf outDir
      rootRelativePrefix <-
        encodeGPath =<< P.decodeUtf weaveOpts.rootRelativePrefix
      when globalOpts.verbose $ putStrLn $ "Weaving " <> fp --
      hasFavicon <- --
        D.doesFileExist $ P.combine outDir (P.unsafeEncodeUtf "favicon.png")
      citeprocResults <- --
        M.fromList
          <$> mapConcurrently
            ( \(objPath, obj) ->
                fmap (objPath,)
                  . evaluate --
                  =<< LW.prepareCitations projectConf objPath obj externalFiles
            )
            (M.toList archive.objects)
      pages <-
        mapConcurrently --
          ( uncurry
              $ weavePage projectConf outDir' rootRelativePrefix archive citeprocResults hasFavicon
          )
          . M.toList
          $ M.intersectionWith (,) archive.objects citeprocResults
      let duplicates =
            [ "  " <> pageFp <> ": " <> T.unpack htmlId
            | (pageFp, _, html) <- pages,
              htmlId <- LW.findDuplicateHtmlIds html --
            ]
      unless (null duplicates)
        . die
        . intercalate "\n"
        $ "Found HTML ids used by more than one element (this is a bug in Lilac):"
        : duplicates
      images <- figureImageCopies outDir archive
      pure (pages, images)

figureImageCopies :: OsPath -> Archive -> IO [(OsPath, OsPath)]
figureImageCopies outDir archive =
  ordNub
    . catMaybes
    <$> mapM
      copyOf
      [ (objPath, image)
      | (objPath, obj) <- M.toList archive.objects,
        image <- LW.figureImages objPath obj
      ]
  where
    copyOf :: (GPath, (FilePath, FilePath)) -> IO (Maybe (OsPath, OsPath))
    copyOf (objPath, (source, sitePath))
      | LP.leavesDirectory sitePath = do
          T.hPutStrLn stderr --
            . T.pack
            $ "warning: "
            <> decodeGPath objPath
            <> ": the image "
            <> show source
            <> " of a figure is outside of the current directory, so it can't be copied into --out-dir"
          pure Nothing
      | otherwise = do
          sourcePath <- P.encodeUtf source
          destPath <- P.combine outDir <$> P.encodeUtf sitePath
          pure $ Just (sourcePath, destPath)

readFigureImages :: [(OsPath, OsPath)] -> IO [(OsPath, ByteString)]
readFigureImages images =
  catMaybes <$> forM images readImage
  where
    readImage :: (OsPath, OsPath) -> IO (Maybe (OsPath, ByteString))
    readImage (sourcePath, destPath) = do
      same <-
        (==) <$> D.canonicalizePath sourcePath <*> D.canonicalizePath destPath
      if same --
        then pure Nothing
        else Just . (destPath,) <$> LU.readBytesOrDie sourcePath

weavePage ::
  ProjectConf ->
  GPath ->
  GPath ->
  Archive ->
  Map GPath (CP.Result Prose) ->
  Bool ->
  GPath ->
  (Object, CP.Result Prose) ->
  IO (FilePath, P.OsPath, Text)
weavePage projectConf outDir rootRelativePrefix archive citeprocResults hasFavicon objPath (obj, result) = do
  let fp = decodeGPath objPath
      ext = P.unsafeEncodeUtf "html"
      outPath = P.replaceExtension (P.unsafeEncodeUtf fp) ext
  outDirOsPath <- P.encodeUtf $ decodeGPath outDir
  forM_ (LW.citationWarnings obj result) $ \warning ->
    T.hPutStrLn stderr $ "warning: " <> T.pack fp <> ": " <> warning --
  let weaveConf =
        WeaveConf
          { projectConf = projectConf,
            archive = archive,
            originObjectPath = objPath,
            rootRelativePrefix = rootRelativePrefix,
            citeprocResult = result,
            citeprocResults = citeprocResults,
            hasFavicon = hasFavicon
          }
  html <- evaluate . LW.renderAsText weaveConf $ LW.weaveObject obj --
  pure (fp, P.combine outDirOsPath outPath, html)

lilacJs :: Text
lilacJs = TE.decodeUtf8 $(embedFile "lilac.js.injectme")

lilacServe :: GlobalOpts -> ServeOpts -> IO ()
lilacServe globalOpts serveOpts = do
  dirArg <- P.decodeUtf serveOpts.dir
  exists <- D.doesPathExist serveOpts.dir
  isDir <- D.doesDirectoryExist serveOpts.dir
  unless isDir --
    . die
    $ "lilac serve: cannot serve "
    <> show dirArg
    <> if exists then ": not a directory" else ": no such directory"
  targetDir <- P.decodeUtf =<< D.makeAbsolute serveOpts.dir
  fsChan <- newBroadcastTChanIO
  activePaths <- newTVarIO mempty
  shutdownSignal <- newEmptyMVar
  fsWatcherDone <- newEmptyMVar
  logLock <- newMVar ()
  mainThread <- myThreadId

  _ <-
    forkIO
      $ fsWatcher --
        targetDir
        fsChan
        activePaths
        shutdownSignal
        fsWatcherDone
        logLock
        globalOpts.verbose
      `catch` \(e :: SomeException) -> throwTo mainThread e --
  serving <- newIORef False

  let address = showAddress serveOpts.host serveOpts.port
      settings =
        setBeforeMainLoop announce --
          . setHost (fromString $ toString serveOpts.host) --
          $ setPort serveOpts.port defaultSettings
      announce = do
        writeIORef serving True
        putTextLn $ "Serving Lilac at http://" <> address
        putTextLn "Press Ctrl-C to shut down."
      server =
        liveReloadMiddleware
          targetDir
          fsChan
          logLock
          globalOpts.verbose
          $ staticApp
            staticSettings
              { ssMaxAge = NoCache, --
                ssLookupFile = lookupInRoot --
              }
      staticSettings = defaultFileServerSettings targetDir
      lookupInRoot pieces = do
        inRoot <-
          resolvesInRoot targetDir
            . joinPath
            $ map (toString . fromPiece) pieces
        if inRoot
          then ssLookupFile staticSettings pieces
          else pure LRNotFound
      teardown = do
        wasServing <- readIORef serving
        when wasServing $ putTextLn "\nLilac server has stopped."
        putMVar shutdownSignal ()
        takeMVar fsWatcherDone
        when wasServing $ putTextLn "Bye!"
      cannotServe :: IOError -> IO ()
      cannotServe e = do
        wasServing <- readIORef serving
        when wasServing $ throwIO e --
        die
          . toString
          $ "lilac serve: cannot serve at "
          <> address
          <> ": "
          <> if
            | isAlreadyInUseError e ->
                "the port is already in use (choose another one with --port)"
            | isDoesNotExistError e -> --
                T.pack e.ioe_description
                  <> " (give --host a name or address of this machine)"
            | isPermissionError e ->
                T.pack e.ioe_description
                  <> " (ports below 1024 need special rights; choose another one with --port)"
            | otherwise -> T.pack e.ioe_description

  ( runSettings settings server --
      `finally` teardown --
    )
    `catch` cannotServe --

showAddress :: Text -> Int -> Text
showAddress host port
  | T.any (== ':') host = "[" <> host <> "]:" <> show port
  | otherwise = host <> ":" <> show port

lilacInit :: GlobalOpts -> InitOpts -> IO ()
lilacInit globalOpts initOpts = do
  let filesToWrite =
        [ "index.org",
          "Lilac.toml",
          "Makefile",
          ".gitignore",
          ".gitattributes",
          ".git-orderfile"
        ]
          <> if initOpts.onlyLocalImports
            then ["vendor-mathjax.sh", "vendor-source-fonts.sh"]
            else []
      generatedPaths :: [FilePath]
      generatedPaths =
        ["index.lobj", "hello-world.larc", ".objects", "site"] --
          <> ["vendor" | initOpts.onlyLocalImports] --
  existingFiles <-
    filterM (D.doesPathExist . P.unsafeEncodeUtf) $ filesToWrite <> generatedPaths
  unless (null existingFiles) --
    . die
    . intercalate "\n"
    $ "lilac init would overwrite these existing files and directories, so it did not write anything:"
    : map ("  " <>) existingFiles
  uuid <- nextRandom --
  when (globalOpts.verbose) $ do
    putStrLn $ "Using UUID " <> show uuid <> " for index.org"
  let indexOrg = mkIndexOrg initOpts uuid --
  let lilacToml =
        decodeUtf8 @Text @ByteString $(embedFile "src/Lilac/init/Lilac.toml")
          <> if initOpts.onlyLocalImports
            then
              "\n"
                <> decodeUtf8
                  @Text
                  @ByteString
                  $(embedFile "src/Lilac/init/Lilac.toml.htmlHead.toml")
                <> "\n"
            else ""
  when (globalOpts.verbose) $ do
    putStrLn "Writing index.org and Lilac.toml"
  LU.writeFilesRobustly --
    [ (P.unsafeEncodeUtf "index.org", TE.encodeUtf8 indexOrg),
      (P.unsafeEncodeUtf "Lilac.toml", TE.encodeUtf8 lilacToml)
    ]
  when (globalOpts.verbose) $ do
    putStrLn "Tangling files out of index.org"
  bootstrapLilac initOpts --

mkIndexOrg :: InitOpts -> UUID -> Text
mkIndexOrg initOpts uuid =
  ":PROPERTIES:\n:ID:       "
    <> show uuid
    <> "\n:END:\n"
    <> decodeUtf8
      @Text
      @ByteString
      $(embedFile "src/Lilac/init/index.org")
    <> maybeHtmlHead
    <> decodeUtf8
      @Text
      @ByteString
      $(embedFile "src/Lilac/init/index.org-after-Lilac.toml")
    <> maybeVendorScripts
  where
    maybeHtmlHead =
      if initOpts.onlyLocalImports
        then
          "\n"
            <> decodeUtf8
              @Text
              @ByteString
              $(embedFile "src/Lilac/init/Lilac.toml.htmlHead.toml")
            <> "\n"
        else ""
    maybeVendorScripts =
      if initOpts.onlyLocalImports
        then
          "\n* Vendored assets\n\n" --
            <> decodeUtf8
              @Text
              @ByteString
              $(embedFile "src/Lilac/init/vendor-mathjax.org")
            <> "\n\n"
            <> decodeUtf8
              @Text
              @ByteString
              $(embedFile "src/Lilac/init/vendor-source-fonts.org")
            <> "\n"
        else ""

bootstrapLilac :: InitOpts -> IO ()
bootstrapLilac initOpts = do
  self <- getExecutablePath --
  let run :: String -> FilePath -> [String] -> IO ()
      run description program args = do
        (exitCode, outputLBS) <-
          startOrDie --
            ( "lilac init: could not start "
                <> program
                <> ", after the new files were written; once it is installed, run "
                <> show description
            )
            . readProcessStdout
            $ proc program args
        putLBS outputLBS
        unless (exitCode == ExitSuccess) --
          . die
          $ "lilac init: "
          <> show description
          <> " failed, after the new files were written; fix the error above, and then run make"
      runLilac :: [String] -> IO ()
      runLilac args = run (intercalate " " $ "lilac" : args) self args
  runLilac ["compile", "index.org"]
  runLilac ["archive", "index.lobj", "--out-file", "hello-world.larc"]
  runLilac ["tangle", "hello-world.larc", "--out-dir", "."] --
  when initOpts.onlyLocalImports $ do
    run "bash vendor-mathjax.sh" "bash" ["vendor-mathjax.sh"]
    run "bash vendor-source-fonts.sh" "bash" ["vendor-source-fonts.sh"]
  run "make tangle weave" "make" ["LILAC=" <> self, "tangle", "weave"] --
  insideGit <- isInsideGitWorkTree
  putTextLn
    $ "Done. Run "
    <> (if insideGit then "" else "`git init`, then ") --
    <> "`git add` on the generated files, and then run `make` to tangle, weave, and lint."

isInsideGitWorkTree :: IO Bool
isInsideGitWorkTree = do
  result <-
    try @IOException
      . readProcessStdout
      . setStderr nullStream
      $ proc "git" ["rev-parse", "--is-inside-work-tree"]
  pure $ case result of
    Right (ExitSuccess, _) -> True
    _ -> False

lilacLint :: GlobalOpts -> LintOpts -> IO ()
lilacLint globalOpts lintOpts = do
  projectConf <- readProjectConf globalOpts.projectConf
  failIfNotExcluding globalOpts.projectConf projectConf.nonTangledPathspecs --
  trackedFiles <- listTracked projectConf.nonTangledPathspecs
  allTrackedFiles <- listTracked [] --
  lintArchive trackedFiles allTrackedFiles
  where
    listTracked :: [Text] -> IO [Text]
    listTracked pathspecs = do
      rawOutput <- gitLsFiles globalOpts.projectConf lintOpts.outDir pathspecs
      pure
        . sort
        . map (TE.decodeUtf8Lenient . LBS.toStrict)
        . filter (not . LBS.null)
        $ LBS.split '\0' rawOutput --
    lintArchive :: [Text] -> [Text] -> IO ()
    lintArchive trackedFiles allTrackedFiles = do
      tangledFiles <- sort <$> getTangledPathsFromArchive lintOpts.input --
      let allTracked = Set.fromList allTrackedFiles
          diff =
            filter
              (\(isTracked, path) -> isTracked || Set.notMember path allTracked) --
              $ diffSorted tangledFiles trackedFiles
      when (not $ null diff) $ do
        T.hPutStrLn stderr "Tangled files and tracked files do not match." --
        T.hPutStrLn stderr "---------------------------------------------"
        forM_ diff $ \(b, path) -> do
          let prefix =
                if b
                  then "tracked but not tangled: "
                  else "tangled but not tracked: "
          T.hPutStrLn stderr $ prefix <> path
        exitFailure
    getTangledPathsFromArchive :: OsPath -> IO [Text]
    getTangledPathsFromArchive inputPath = do
      archive <- decodeArchiveOrDie inputPath
      let getTangledPaths :: Object -> [Text]
          getTangledPaths obj = mapMaybe getTangledPath obj.orgDoc.cells
      pure $ concatMap getTangledPaths archive.objects
    getTangledPath :: Cell -> Maybe Text
    getTangledPath = \case
      CBlock b -> lookup "tangle" b.meta
      _ -> Nothing

failIfNotExcluding :: OsPath -> [Text] -> IO ()
failIfNotExcluding projectConfPath pathspecs = do
  confPath <- P.decodeUtf projectConfPath
  let notExcluding = filter (not . isExcludingPathspec) pathspecs
  unless (null notExcluding)
    . die
    . intercalate "\n"
    $ ( "lilac lint: these nonTangledPathspecs of "
          <> show confPath
          <> " leave nothing out, because they don't have the \"exclude\" magic word:"
      )
    : map showPathspec notExcluding
  where
    showPathspec :: Text -> String
    showPathspec pathspec =
      "  "
        <> show pathspec
        <> " (write it as "
        <> show (withExclude pathspec)
        <> ")"
    withExclude :: Text -> Text
    withExclude pathspec
      | Just rest <- T.stripPrefix ":(" pathspec = ":(exclude," <> rest
      | Just rest <- T.stripPrefix ":" pathspec = ":!" <> rest
      | otherwise = ":(exclude)" <> pathspec

isExcludingPathspec :: Text -> Bool
isExcludingPathspec pathspec
  | Just rest <- T.stripPrefix ":(" pathspec =
      elem "exclude" . T.splitOn "," $ T.takeWhile (/= ')') rest --
  | Just rest <- T.stripPrefix ":" pathspec =
      T.any (`elem` ['!', '^']) $ T.takeWhile (`elem` ['!', '^', '/']) rest --
  | otherwise = False

gitLsFiles :: OsPath -> OsPath -> [Text] -> IO LByteString
gitLsFiles projectConfPath outDir pathspecs = do
  let args = ["ls-files", "-z", "--", "."] <> (map T.unpack pathspecs) --
  dir <- P.decodeUtf outDir
  isDir <- D.doesDirectoryExist outDir
  unless (null dir || isDir) --
    . die
    $ "lilac lint: cannot check "
    <> show dir
    <> ": not a directory"
  let config
        | null dir = proc "git" args
        | otherwise = setWorkingDir dir $ proc "git" args --
  (exitCode, out) <-
    startOrDie "lilac lint: could not start git, to list the files that it tracks" --
      $ readProcessStdout config
  confPath <- P.decodeUtf projectConfPath
  unless (exitCode == ExitSuccess)
    . die --
    $ "lilac lint: could not list the files that Git tracks; run it inside a Git working tree, and check that Git can read the nonTangledPathspecs of "
    <> show confPath
  pure out

startOrDie :: String -> IO a -> IO a
startOrDie errMsg start =
  either (\e -> die $ errMsg <> ": " <> show e) pure =<< try @IOException start

diffSorted :: [Text] -> [Text] -> [(Bool, Text)]
diffSorted [] [] = []
diffSorted xs [] = map (False,) xs
diffSorted [] ys = map (True,) ys
diffSorted (x : xs) (y : ys)
  | x == y = diffSorted xs ys
  | x < y = (False, x) : diffSorted xs (y : ys)
  | otherwise = (True, y) : diffSorted (x : xs) ys

putStrColor :: [C.SGR] -> String -> IO ()
putStrColor sgrs s = do
  C.setSGR sgrs
  putStr s
  C.setSGR [C.Reset]

putStrLnColor :: [C.SGR] -> String -> IO ()
putStrLnColor sgrs s = do
  putStrColor sgrs s
  putStrLn ""
