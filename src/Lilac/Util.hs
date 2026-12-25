module Lilac.Util
  ( evaluateInParallel,
    readFrom,
    readFileOrDie,
    readBytesOrDie,
    changedFiles,
    writeFilesRobustly,
    writeFilesRobustlyThen,
  )
where

import Control.Exception (IOException, catch, onException, try)
import Data.Kind (Type)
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
    Maybe (Just, Nothing),
    Text,
    const,
    either,
    filterM,
    fmap,
    foldr,
    for_,
    fromMaybe,
    mapM,
    mapM_,
    mapMaybe,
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
import System.Posix.Files (createLink, getFileStatus, isDirectory, isRegularFile)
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
writeFilesRobustly = writeFilesRobustlyThen $ pure ()

writeFilesRobustlyThen :: IO () -> [(OsPath, ByteString)] -> IO ()
writeFilesRobustlyThen lastStep files = do
  temporaryPaths <- newIORef []
  replacements <- newIORef []
  let removeFiles :: [OsPath] -> IO ()
      removeFiles = mapM_ $ try @IOException . D.removeFile
      cleanUp = do
        undoReplacements =<< readIORef replacements --
        removeFiles =<< readIORef temporaryPaths --
  ( do
      finishers <- mapM (prepareWrite temporaryPaths replacements) $ zip [0 ..] files --
      sequence_ finishers --
      lastStep --
    )
    `onException` cleanUp
  removeFiles . mapMaybe (.oldFile) =<< readIORef replacements --

type Replacement :: Type
data Replacement = Replacement
  { target :: OsPath,
    oldFile :: Maybe OsPath
  }

undoReplacements :: [Replacement] -> IO ()
undoReplacements = mapM_ $ \replacement ->
  try @IOException $ case replacement.oldFile of
    Just oldFile -> do
      D.renameFile oldFile replacement.target --
      D.removeFile oldFile --
    Nothing -> D.removeFile replacement.target

prepareWrite :: IORef [OsPath] -> IORef [Replacement] -> (Int, (OsPath, ByteString)) -> IO (IO ())
prepareWrite temporaryPaths replacements (n, (path, bytes)) = orDie $ do
  D.createDirectoryIfMissing True $ P.takeDirectory path --
  target <- D.canonicalizePath path --
  existing <- try @IOException $ getFileStatus =<< P.decodeUtf path
  pid <- getProcessID
  let temporaryName extension =
        P.takeDirectory target
          </> P.unsafeEncodeUtf (".lilac-" <> show pid <> "-" <> show n <> extension) --
      temporaryPath = temporaryName ".tmp"
      oldPath = temporaryName ".old"
      writeTemporaryFile = do
        modifyIORef' temporaryPaths (temporaryPath :)
        P.IO.writeFile' temporaryPath bytes
      finish oldFile = pure . orDie $ do
        modifyIORef' replacements (Replacement {target, oldFile} :) --
        for_ oldFile $ \old -> try @IOException $ do
          targetName <- P.decodeFS target
          createLink targetName =<< P.decodeFS old --
        D.renameFile temporaryPath target
  case existing of
    Left _ -> writeTemporaryFile >> finish Nothing
    Right status
      | isRegularFile status || isDirectory status -> do
          P.IO.withBinaryFile target AppendMode $ \_ -> pure () --
          writeTemporaryFile
          D.copyPermissions target temporaryPath --
          finish $ Just oldPath
      | otherwise -> pure . orDie $ P.IO.writeFile' path bytes --
  where
    orDie :: IO a -> IO a
    orDie action = catch action writeHandler
    writeHandler :: IOError -> IO a
    writeHandler e = die $ "could not write " <> show path <> ": " <> show e
