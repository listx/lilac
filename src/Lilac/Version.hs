module Lilac.Version
  ( lilacVersion,
  )
where

import Language.Haskell.TH (Exp, Q, runIO, stringE)
import Language.Haskell.TH.Syntax (addDependentFile)
import Relude
  ( FilePath,
    IO,
    String,
    filter,
    fromMaybe,
    not,
    null,
    pure,
    unless,
    ($),
    (.),
    (/=),
    (<$>),
    (<>),
  )
import Relude qualified as R
import System.Directory (doesFileExist)
import System.Environment (lookupEnv)
import System.IO (readFile')

lilacVersion :: Q Exp
lilacVersion = do
  nixVersion <- runIO $ getEnv "LILAC_GIT_VERSION" --
  version <-
    if not (null nixVersion)
      then pure nixVersion
      else readGitVersionFile
  stringE $ filter (/= '\n') version

gitVersionFile :: FilePath
gitVersionFile = ".lilac-git-version"

readGitVersionFile :: Q String
readGitVersionFile = do
  exists <- runIO $ doesFileExist gitVersionFile
  unless exists
    . R.fail
    $ gitVersionFile
    <> " not found; run lilac-git-version (from the Nix development shell) first"
  addDependentFile gitVersionFile --
  runIO $ readFile' gitVersionFile

getEnv :: String -> IO String
getEnv env = fromMaybe "" <$> lookupEnv env
