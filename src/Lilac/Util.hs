module Lilac.Util
  ( evaluateInParallel,
    readFrom,
    readFileOrDie,
    readBytesOrDie,
    changedFiles,
    writeFilesRobustly,
  )
where

import Control.Exception (IOException, catch, onException, try)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import GHC.Conc (par, pseq)
import Relude
  ( Bool (True),
    ByteString,
    Either (Left, Right),
    FilePath,
    IO,
    IORef,
    Int,
    Text,
    const,
    either,
    filterM,
    fmap,
    foldr,
    fromMaybe,
    mapM,
    mapM_,
    modifyIORef',
    newIORef,
    otherwise,
    pure,
    readIORef,
    sequence_,
    show,
    zip,
    ($),
    (.),
    (/=),
    (<$>),
    (<>),
    (=<<),
    (==),
    (>>),
    (||),
  )
import System.Directory.OsPath qualified as D
import System.Exit (die)
import System.File.OsPath qualified as P.IO
import System.IO (IOMode (AppendMode))
import System.IO.Error (IOError)
import System.OsPath (OsPath, (</>))
import System.OsPath qualified as P
import System.Posix.Files (getFileStatus, isDirectory, isRegularFile)
import System.Posix.Process (getProcessID)

evaluateInParallel :: [a] -> [a]
evaluateInParallel xs = foldr par () xs `pseq` xs

readFrom :: FilePath -> FilePath -> IO Text
readFrom prefix path = do
  let fullPath = P.unsafeEncodeUtf $ prefix <> path
  TE.decodeUtf8 <$> P.IO.readFile' fullPath

readFileOrDie :: OsPath -> IO Text
readFileOrDie path = do
  bytes <- readBytesOrDie path
  case TE.decodeUtf8' bytes of --
    Left err ->
      die $ "could not read " <> show path <> ": it is not valid UTF-8 (" <> show err <> ")"
    Right text -> pure . fromMaybe text $ T.stripPrefix "\xFEFF" text --

readBytesOrDie :: OsPath -> IO ByteString
readBytesOrDie path = catch (P.IO.readFile' path) readHandler
  where
    readHandler :: IOError -> IO ByteString
    readHandler e = die $ "could not read " <> show path <> ": " <> show e

changedFiles :: [(OsPath, ByteString)] -> IO [(OsPath, ByteString)]
changedFiles = filterM $ \(path, bytes) -> do
  isRegular <- try @IOException $ fmap isRegularFile . getFileStatus =<< P.decodeUtf path
  if isRegular == Right True --
    then either (const True) (/= bytes) <$> try @IOException (P.IO.readFile' path)
    else pure True

writeFilesRobustly :: [(OsPath, ByteString)] -> IO ()
writeFilesRobustly files = do
  temporaryPaths <- newIORef []
  let removeTemporaryFiles =
        mapM_ (try @IOException . D.removeFile) =<< readIORef temporaryPaths
  ( do
      finishers <- mapM (prepareWrite temporaryPaths) $ zip [0 ..] files --
      sequence_ finishers --
    )
    `onException` removeTemporaryFiles --

prepareWrite :: IORef [OsPath] -> (Int, (OsPath, ByteString)) -> IO (IO ())
prepareWrite temporaryPaths (n, (path, bytes)) = orDie $ do
  D.createDirectoryIfMissing True $ P.takeDirectory path --
  target <- D.canonicalizePath path --
  existing <- try @IOException $ getFileStatus =<< P.decodeUtf path
  pid <- getProcessID
  let temporaryPath =
        P.takeDirectory target
          </> P.unsafeEncodeUtf (".lilac-" <> show pid <> "-" <> show n <> ".tmp") --
      writeTemporaryFile = do
        modifyIORef' temporaryPaths (temporaryPath :)
        P.IO.writeFile' temporaryPath bytes
      finish = pure . orDie $ D.renameFile temporaryPath target
  case existing of
    Left _ -> writeTemporaryFile >> finish
    Right status
      | isRegularFile status || isDirectory status -> do
          P.IO.withBinaryFile target AppendMode $ \_ -> pure () --
          writeTemporaryFile
          D.copyPermissions target temporaryPath --
          finish
      | otherwise -> pure . orDie $ P.IO.writeFile' path bytes --
  where
    orDie :: IO a -> IO a
    orDie action = catch action writeHandler
    writeHandler :: IOError -> IO a
    writeHandler e = die $ "could not write " <> show path <> ": " <> show e
