module Lilac.Util
  ( readFrom,
    readFileOrDie,
    readFileRobustly,
    writeFileRobustly,
    writeBytesRobustly,
    copyFileIfChanged,
  )
where

import Control.Exception (catch)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Relude
  ( Bool (True),
    ByteString,
    Either (Left, Right),
    FilePath,
    IO,
    Maybe (Just, Nothing),
    Text,
    fromMaybe,
    otherwise,
    pure,
    show,
    when,
    ($),
    (.),
    (/=),
    (<$>),
    (<>),
    (==),
  )
import System.Directory.OsPath qualified as D
import System.Exit (die)
import System.File.OsPath qualified as P.IO
import System.IO.Error (IOError)
import System.OsPath (OsPath)
import System.OsPath qualified as P

readFrom :: FilePath -> FilePath -> IO Text
readFrom prefix path = do
  let fullPath = P.unsafeEncodeUtf $ prefix <> path
  TE.decodeUtf8 <$> P.IO.readFile' fullPath

readFileOrDie :: OsPath -> IO Text
readFileOrDie path = do
  bytes <- catch (P.IO.readFile' path) readHandler
  case TE.decodeUtf8' bytes of --
    Left err ->
      die $ "could not read " <> show path <> ": it is not valid UTF-8 (" <> show err <> ")"
    Right text -> pure . fromMaybe text $ T.stripPrefix "\xFEFF" text --
  where
    readHandler :: IOError -> IO ByteString
    readHandler e = die $ "could not read " <> show path <> ": " <> show e

readFileRobustly :: OsPath -> IO Text
readFileRobustly path
  | P.unpack path == [] = pure ""
  | otherwise = do
      catch
        (TE.decodeUtf8Lenient <$> P.IO.readFile' path) --
        readHandler
  where
    readHandler :: IOError -> IO Text
    readHandler _ = pure ""

writeFileRobustly :: OsPath -> Text -> IO ()
writeFileRobustly path = writeBytesRobustly path . TE.encodeUtf8

writeBytesRobustly :: OsPath -> ByteString -> IO ()
writeBytesRobustly path bytes = do
  catch (D.createDirectoryIfMissing True $ P.takeDirectory path) writeHandler --
  catch (P.IO.writeFile' path bytes) writeHandler
  where
    writeHandler :: IOError -> IO ()
    writeHandler e = die $ "could not write " <> show path <> ": " <> show e

copyFileIfChanged :: OsPath -> OsPath -> IO ()
copyFileIfChanged source dest = do
  bytes <- catch (P.IO.readFile' source) readHandler
  existing <- catch (Just <$> P.IO.readFile' dest) absentHandler
  let changed = existing /= Just bytes --
  when changed $ do
    catch (D.createDirectoryIfMissing True $ P.takeDirectory dest) writeHandler
    catch (P.IO.writeFile' dest bytes) writeHandler
  where
    readHandler :: IOError -> IO ByteString
    readHandler e = die $ "could not read " <> show source <> ": " <> show e
    absentHandler :: IOError -> IO (Maybe ByteString)
    absentHandler _ = pure Nothing
    writeHandler :: IOError -> IO ()
    writeHandler e = die $ "could not write " <> show dest <> ": " <> show e
