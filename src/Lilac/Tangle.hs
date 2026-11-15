module Lilac.Tangle (expandRootBlocks) where

import Data.Text qualified as T
import Lilac.Types
  ( Archive (objects, symbols),
    BToken (BTokenLinkTarget, BTokenPadding, BTokenString),
    Block (body, meta),
    Cell (CBlock),
    LCI (unLCI),
    LinkOid (name),
    LinkTarget (LinkTargetLineLabel, LinkTargetOid),
    Object (orgDoc, symbols),
    OrgDoc (cells),
    gciToObjCell,
  )
import Relude
  ( Bool (False, True),
    Either (Left, Right),
    Maybe (Just),
    String,
    Text,
    concat,
    fmap,
    foldl',
    foldlM,
    fromMaybe,
    fst,
    map,
    mapM,
    not,
    otherwise,
    reverse,
    show,
    when,
    (!!?),
    ($),
    (&&),
    (.),
    (/=),
    (<>),
    (==),
  )
import Relude.Extra.Map (lookup)
import System.OsPath (OsPath)
import System.OsPath qualified as P

expandRootBlocks :: Archive -> OsPath -> Either String [(OsPath, Text)]
expandRootBlocks archive outDir =
  mapM (expandRootBlock archive) rootBlocks
  where
    rootBlocks =
      concat $ foldl' getRootBlocksFromObject [] archive.objects
    getRootBlocksFromObject ::
      [[(OsPath, Block)]] ->
      Object ->
      [[(OsPath, Block)]]
    getRootBlocksFromObject acc object =
      foldl' (getRootBlock object.orgDoc.cells) [] object.symbols : acc
    getRootBlock cells acc lci --
      | Just (CBlock b) <- cells !!? lci.unLCI,
        Just tPath <- lookup "tangle" b.meta,
        Just tOsPath <- P.encodeUtf $ T.unpack tPath =
          (P.combine outDir tOsPath, b) : acc
      | otherwise = acc

expandRootBlock :: Archive -> (OsPath, Block) -> Either String (OsPath, Text)
expandRootBlock archive (tanglePath, rootBlock) = do
  expanded <- expandBlock archive rootBlock ""
  Right
    ( tanglePath,
      maybeAddShebang rootBlock --
        . trimTrailingSpaces --
        $ expanded
    )
  where
    trimTrailingSpaces :: Text -> Text
    trimTrailingSpaces text =
      T.unlines
        . map (T.dropWhileEnd (== ' '))
        $ T.lines text
    maybeAddShebang :: Block -> Text -> Text
    maybeAddShebang block text
      | Just shebang <- lookup "shebang" block.meta =
          shebang <> "\n" <> text
      | otherwise = text

expandBlock :: Archive -> Block -> Text -> Either String Text
expandBlock archive block existingPrefix =
  let acc = "" :: Text
      prefix = "" :: Text
      linkOnLine = False
   in fmap (\(text, _, _) -> text)
        $ foldlM expand (acc, prefix, linkOnLine) block.body
  where
    expand (acc, _, _) BTokenPadding =
      Right (acc <> "\n", "", False)
    expand (acc, _, linkOnLine) (BTokenString text) =
      Right
        ( acc <> prependExistingPrefix existingPrefix text,
          getPrefix text, --
          linkOnLine && not (T.any (== '\n') text) --
        )
    expand (acc, prefix, linkOnLine) (BTokenLinkTarget (LinkTargetOid linkOid)) --
      | Just gci <- lookup linkOid archive.symbols,
        Just (_, (CBlock targetBlock)) <- gciToObjCell archive gci = do
          expanded <- expandBlock archive targetBlock $ existingPrefix <> prefix
          when (linkOnLine && T.any (== '\n') expanded) --
            . Left
            $ "block "
            <> show (fromMaybe "(anonymous)" $ lookup "name" block.meta)
            <> ": the Noweb reference "
            <> show linkOid.name
            <> " expands to more than one line, but only the first Noweb"
            <> " reference on a line may do that"
          Right (acc <> expanded, prefix, True)
      | otherwise = Right (acc, prefix, linkOnLine) --
    expand (acc, prefix, linkOnLine) (BTokenLinkTarget (LinkTargetLineLabel lineLabel))
      | Just "tangle" <- lookup "line-label" block.meta =
          Right
            ( acc <> "(ref:" <> (T.drop 1 $ T.dropEnd 1 lineLabel.name) <> ")",
              prefix,
              linkOnLine
            )
      | otherwise = Right (acc, prefix, linkOnLine)
    expand state _ = Right state

getPrefix :: Text -> Text
getPrefix text = T.takeWhileEnd (/= '\n') text

prependExistingPrefix :: Text -> Text -> Text
prependExistingPrefix existingPrefix text =
  T.intercalate "\n"
    . reverse
    . fst
    . foldl' (prefixTailLines existingPrefix) ([], True)
    $ T.split (== '\n') text

prefixTailLines :: Text -> ([Text], Bool) -> Text -> ([Text], Bool)
prefixTailLines existingPrefix (acc, isFirstLine) line
  | isFirstLine = (line : acc, False)
  | otherwise = (T.append existingPrefix line : acc, False)
