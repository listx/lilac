module Lilac.Tangle (expandRootBlocks, scriptPaths) where

import Data.Text qualified as T
import Lilac.Types
  ( Archive (objects, symbols),
    BToken (BTokenLinkTarget, BTokenPadding, BTokenString),
    Block (body, meta),
    Cell (CBlock),
    GPath,
    LinkOid (name),
    LinkTarget (LinkTargetLineLabel, LinkTargetOid),
    Object (orgDoc),
    OrgDoc (cells),
    decodeGPath,
    gciToObjCell,
    gciToObjPath,
    getTangledBlocks,
  )
import Relude
  ( Bool (False, True),
    Either (Left, Right),
    Maybe (Just),
    String,
    Text,
    first,
    fmap,
    foldlM,
    isJust,
    mapM,
    maybe,
    not,
    otherwise,
    show,
    when,
    ($),
    (&&),
    (.),
    (/=),
    (<>),
    (==),
    (||),
  )
import Relude.Extra.Map (lookup, toPairs)
import System.OsPath (OsPath)
import System.OsPath qualified as P

expandRootBlocks :: Archive -> OsPath -> Either String [(OsPath, Text)]
expandRootBlocks archive outDir =
  mapM (expandRootBlock archive) $ getRootBlocks archive outDir

getRootBlocks :: Archive -> OsPath -> [(Text, OsPath, GPath, Block)]
getRootBlocks archive outDir =
  [ (tPath, P.combine outDir tOsPath, gpath, b)
  | (gpath, object) <- toPairs archive.objects,
    (tPath, b) <- getTangledBlocks object.orgDoc.cells, --
    Just tOsPath <- [P.encodeUtf $ T.unpack tPath]
  ]

scriptPaths :: Archive -> OsPath -> [OsPath]
scriptPaths archive outDir =
  [ tanglePath
  | (_, tanglePath, _, b) <- getRootBlocks archive outDir,
    isJust $ lookup "shebang" b.meta
  ]

expandRootBlock :: Archive -> (Text, OsPath, GPath, Block) -> Either String (OsPath, Text)
expandRootBlock archive (tPath, tanglePath, gpath, rootBlock) = do
  (expanded, trimEnd) <-
    first (\errMsg -> T.unpack tPath <> ": " <> errMsg) --
      $ expandBlock archive gpath rootBlock ""
  Right
    ( tanglePath,
      maybeAddShebang rootBlock --
        . withFinalNewline
        $ trimIf trimEnd expanded --
    )
  where
    withFinalNewline :: Text -> Text
    withFinalNewline text
      | T.null text = text --
      | otherwise = text <> "\n"
    maybeAddShebang :: Block -> Text -> Text
    maybeAddShebang block text
      | Just shebang <- lookup "shebang" block.meta =
          shebang <> "\n" <> text
      | otherwise = text

expandBlock :: Archive -> GPath -> Block -> Text -> Either String (Text, Bool)
expandBlock archive gpath block existingPrefix =
  let acc = "" :: Text
      prefix = "" :: Text
      linkOnLine = False
      trimEnd = False
   in fmap (\(text, _, _, trim) -> (text, trim)) --
        $ foldlM expand (acc, prefix, linkOnLine, trimEnd) block.body
  where
    expand (acc, _, _, trimEnd) BTokenPadding =
      Right
        ( trimIf trimEnd acc
            <> "\n"
            <> trimTrailingWhitespace existingPrefix, --
          "",
          False,
          False
        )
    expand (acc, prefix, linkOnLine, trimEnd) (BTokenString text) =
      let endsLine = T.any (== '\n') text
       in Right
            ( trimIf (trimEnd && T.isPrefixOf "\n" text) acc --
                <> prependExistingPrefix existingPrefix text,
              if endsLine
                then getPrefix text --
                else prefix <> text, --
              linkOnLine && not endsLine, --
              if endsLine
                then T.null $ getPrefix text --
                else trimEnd && T.null text
            )
    expand (acc, prefix, linkOnLine, _) (BTokenLinkTarget (LinkTargetOid linkOid)) --
      | Just gci <- lookup linkOid archive.symbols,
        Just (_, (CBlock targetBlock)) <- gciToObjCell archive gci,
        Just targetGPath <- gciToObjPath archive gci = do
          (expanded, trimEnd) <-
            expandBlock archive targetGPath targetBlock $ existingPrefix <> prefix
          let endsLine = T.any (== '\n') expanded
          when (linkOnLine && endsLine) --
            . Left
            $ "the Noweb reference "
            <> show linkOid.name
            <> " in "
            <> maybe "the root block" (\name -> "block " <> show name) (lookup "name" block.meta) --
            <> " ("
            <> decodeGPath gpath
            <> ") expands to more than one line, but only the first Noweb"
            <> " reference on a line may do that"
          Right
            ( trimIf (endsLine && T.isPrefixOf "\n" expanded) acc --
                <> expanded,
              prefix,
              True,
              trimEnd || (T.null $ getPrefix expanded) --
            )
      | otherwise = Right (acc, prefix, linkOnLine, False) --
    expand (acc, prefix, linkOnLine, _) (BTokenLinkTarget (LinkTargetLineLabel lineLabel))
      | Just "tangle" <- lookup "line-label" block.meta =
          let label = "(ref:" <> (T.drop 1 $ T.dropEnd 1 lineLabel.name) <> ")"
           in Right
                ( acc <> label,
                  prefix <> label, --
                  linkOnLine,
                  False
                )
      | otherwise = Right (acc, prefix, linkOnLine, True) --
    expand state _ = Right state

getPrefix :: Text -> Text
getPrefix text = T.takeWhileEnd (/= '\n') text

prependExistingPrefix :: Text -> Text -> Text
prependExistingPrefix existingPrefix text =
  case T.split (== '\n') text of
    [] -> ""
    firstLine : tailLines ->
      T.intercalate "\n" $ firstLine : prefixTailLines existingPrefix tailLines

prefixTailLines :: Text -> [Text] -> [Text]
prefixTailLines _ [] = []
prefixTailLines existingPrefix [lastLine] =
  [existingPrefix <> lastLine] --
prefixTailLines existingPrefix (line : tailLines)
  | T.null line =
      trimTrailingWhitespace existingPrefix --
        : prefixTailLines existingPrefix tailLines
  | otherwise =
      existingPrefix <> line : prefixTailLines existingPrefix tailLines

trimIf :: Bool -> Text -> Text
trimIf trim text
  | trim = trimTrailingWhitespace text
  | otherwise = text

trimTrailingWhitespace :: Text -> Text
trimTrailingWhitespace = T.dropWhileEnd (\c -> c == ' ' || c == '\t')
