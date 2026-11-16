module Lilac.Version
  ( lilacVersion,
  )
where

import Control.Monad.Trans.Cont
  ( ContT,
    callCC,
    evalContT,
  )
import Data.List (stripPrefix)
import Language.Haskell.TH (Exp, Q, runIO, stringE)
import Language.Haskell.TH.Syntax (addDependentFile)
import Relude
  ( FilePath,
    IO,
    Maybe (Just, Nothing),
    MonadTrans,
    String,
    filter,
    fromMaybe,
    lift,
    mapM_,
    not,
    null,
    pure,
    when,
    ($),
    (/=),
    (<$>),
    (=<<),
    (||),
  )
import System.Directory (doesFileExist)
import System.Environment (lookupEnv)
import System.FilePath ((</>))
import System.IO (readFile')
import System.Process (readProcess)

lilacVersion :: Q Exp
lilacVersion = do
  mapM_ addDependentFile =<< runIO gitHeadFiles --
  stringE =<< runIO (filter (/= '\n') <$> getGitVersion)

gitHeadFiles :: IO [FilePath]
gitHeadFiles = do
  projectRoot <- getEnv "LILAC_PROJECT_ROOT"
  let gitDir = projectRoot </> ".git"
      headFile = gitDir </> "HEAD"
  headExists <- doesFileExist headFile
  if null projectRoot || not headExists
    then pure []
    else do
      contents <- readFile' headFile
      case stripPrefix "ref: " $ filter (/= '\n') contents of
        Nothing -> pure [headFile]
        Just ref -> do
          let refFile = gitDir </> ref
          refExists <- doesFileExist refFile
          pure $ if refExists then [headFile, refFile] else [headFile]

getGitVersion :: IO String
getGitVersion = evalContT $ callCC $ \escapeWith -> do
  tryLilacGitVersion escapeWith
  tryLilacProjectRoot escapeWith
  versionFallback

tryLilacGitVersion :: (MonadTrans t) => (String -> t IO ()) -> t IO ()
tryLilacGitVersion escapeWith = do
  gitVersion <- lift $ getEnv "LILAC_GIT_VERSION"
  when (not $ null gitVersion) $ escapeWith gitVersion

tryLilacProjectRoot :: (MonadTrans t) => (String -> t IO ()) -> t IO ()
tryLilacProjectRoot escapeWith = do
  projectRoot <- lift $ getEnv "LILAC_PROJECT_ROOT"
  when (not $ null projectRoot) $ do
    gitOutput <-
      lift
        $ readProcess
          "git"
          ["-C", projectRoot, "describe", "--abbrev=10", "--always", "--dirty"]
          ""
    escapeWith gitOutput

versionFallback :: ContT String IO String
versionFallback = pure "unknown-build-env"

getEnv :: String -> IO String
getEnv env = fromMaybe "" <$> lookupEnv env
