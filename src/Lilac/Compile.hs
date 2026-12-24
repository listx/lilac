module Lilac.Compile
  ( ExternalFiles (..),
    cumulativeOffsets,
    findCycles,
    findExternalOids,
    gciToName,
    makeRelativeToObjectPath,
    mkArchive,
    mkGTOC,
    mkObject,
    readExternalFiles,
    readObjectsFrom,
  )
where

import Citeproc qualified as CP
import Citeproc.CslJson (CslJson)
import Data.Aeson (eitherDecodeStrictText)
import Data.Graph qualified as G
import Data.IntMap.Strict (IntMap)
import Data.IntMap.Strict qualified as IntMap
import Data.Map.Strict qualified as M
import Data.Set qualified as Set
import Data.Text qualified as T
import Data.Tree
  ( Tree (Node),
    unfoldTreeM,
  )
import Lilac.Parse qualified as LP
import Lilac.Types
  ( Archive
      ( Archive,
        ancestry,
        backlinks,
        glossary,
        gtoc,
        objects,
        offsets,
        oidAliases,
        preciseBacklinks,
        symbols
      ),
    BToken (BTokenLinkTarget, BTokenString),
    Block (body, meta, parentOid),
    Cell
      ( CBlock,
        CCommand,
        CFigure,
        CFootnote,
        CGlossaryTerm,
        CHeading,
        CListItem,
        CMathFragment,
        CParagraph,
        CRichBlock,
        CTable
      ),
    Citation (cites, prefix, suffix),
    Cite (id, prefix, suffix),
    Command (PrintBibliography),
    Figure (caption, link, meta, parentOid),
    Footnote (body, name),
    GCI (GCI, unGCI),
    GPath,
    GTOC (GTOC),
    GlossaryTerm (definition, term),
    Heading (body, meta),
    LCI (LCI, unLCI),
    Link (Link, target),
    LinkOid (LinkOid, name, oid),
    LinkTarget
      ( LinkTargetFilePath,
        LinkTargetLineLabel,
        LinkTargetOid
      ),
    MathFragment (meta, parentOid),
    OID,
    Object (Object, externalOids, orgDoc, symbols),
    OrgDoc (bibPaths, cells, citations, cslPath, glossary, headingOids, oid, pseudoEdges),
    PToken
      ( PTokenLink,
        PTokenStyledText
      ),
    ProjectConf (bibliography, citationStyle),
    Prose (Prose, unProse),
    PseudoEdge (PseudoEdge),
    RichBlock (marker, meta, parentOid),
    RichBlockDelimiter (RBStart),
    Style (Verbatim),
    Table (caption, grid, meta, parentOid),
    decodeGPath,
    emptyGPath,
    encodeGPath,
    gciToObjCell,
    getHeadingStyledText,
    getSectionNumber,
    getTangledBlocks,
    ptext,
    stripLinks,
    withoutFootnoteLinks,
  )
import Lilac.Util qualified as LU
import Relude
  ( Bool (False, True),
    Either (Left, Right),
    FilePath,
    IO,
    Int,
    Map,
    Maybe (Just, Nothing),
    Set,
    State,
    String,
    Text,
    Type,
    abs,
    any,
    catMaybes,
    concat,
    concatMap,
    elem,
    filter,
    filterM,
    fmap,
    foldl',
    foldlM,
    fromList,
    fst,
    get,
    hashNub,
    intercalate,
    isNothing,
    length,
    map,
    mapAccumL,
    mapM,
    mapMaybe,
    maybeToList,
    mempty,
    modify,
    not,
    null,
    ordNub,
    otherwise,
    pure,
    reverse,
    runState,
    show,
    snd,
    sort,
    take,
    zip,
    (!!?),
    ($),
    (&&),
    (+),
    (-),
    (.),
    (/=),
    (<),
    (<$>),
    (<>),
    (=<<),
    (==),
    (>),
    (||),
  )
import Relude.Extra.Map (elems, insert, insertWith, lookup, lookupDefault, member)
import System.Directory.OsPath qualified as D
import System.Exit (die)
import System.FilePath (dropExtension, dropTrailingPathSeparator, normalise, splitDirectories, takeDirectory, takeExtension, takeFileName, (</>))
import System.OsPath qualified as P

mkObject :: OrgDoc -> Object
mkObject orgDoc =
  Object
    { orgDoc = orgDoc,
      symbols = mkSymbols orgDoc, --
      externalOids = findExternalOids orgDoc --
    }

mkSymbols :: OrgDoc -> Map LinkOid LCI
mkSymbols orgDoc =
  fromList
    . concatMap f
    $ zip
      (map LCI [0 ..]) --
      orgDoc.cells
  where
    f (lci, cell) = case cell of --
      CHeading heading
        | Just oidText <- lookup "ID" heading.meta,
          Just oid <- LP.validateOidText oidText ->
            [ ( LinkOid
                  { oid = oid,
                    name = T.empty
                  },
                lci
              )
            ]
        | otherwise -> []
      CBlock block ->
        ( getSymbols
            orgDoc.oid
            block.parentOid
            block.meta
            lci
        )
          <> (getLineLabels orgDoc.oid block.parentOid lci block) --
      CFigure figure ->
        getSymbols
          orgDoc.oid
          figure.parentOid
          figure.meta
          lci
      CMathFragment mathFragment ->
        getSymbols
          orgDoc.oid
          mathFragment.parentOid
          mathFragment.meta
          lci
      CTable table ->
        getSymbols
          orgDoc.oid
          table.parentOid
          table.meta
          lci
      CRichBlock richBlock
        | RBStart <- richBlock.marker -> --
            getSymbols
              orgDoc.oid
              richBlock.parentOid
              richBlock.meta
              lci
      _ -> [] --

getLineLabels :: OID -> OID -> LCI -> Block -> [(LinkOid, LCI)]
getLineLabels docOid parentOid lci block = foldl' f [] block.body
  where
    f acc bToken = case bToken of
      (BTokenLinkTarget (LinkTargetLineLabel linkOid)) ->
        (LinkOid docOid linkOid.name, lci)
          : (LinkOid parentOid linkOid.name, lci)
          : acc
      _ -> acc

getSymbols :: OID -> OID -> Map Text Text -> LCI -> [(LinkOid, LCI)]
getSymbols docOid parentOid cellMeta lci =
  let oids =
        if parentOid /= docOid --
          then [parentOid, docOid]
          else [docOid]
   in mapMaybe extractName oids
  where
    extractName oid --
      | Just name <- lookup "name" cellMeta =
          Just
            ( LinkOid
                { oid = oid,
                  name = name
                },
              lci
            )
      | Just tanglePath <- lookup "tangle" cellMeta --
        =
          Just
            ( LinkOid
                { oid = oid,
                  name = tanglePath <> "\NUL"
                },
              lci
            )
      | Just anonBlockNumber <- lookup "__anon_block_number" cellMeta --
        =
          Just
            ( LinkOid
                { oid = oid,
                  name = anonBlockNumber <> "\NUL__anon_block_number"
                },
              lci
            )
      | otherwise = Nothing

mkArchive :: [(GPath, Object)] -> Either String Archive
mkArchive pathObjs = do
  let pathObjsNonEmpty =
        filter (\(_, obj) -> length obj.orgDoc.cells > 0) pathObjs --
      (symbols, glossary) = combineSymbolsAndGlossary pathObjs --
      offsets = mkOffsets pathObjsNonEmpty
      backlinks = mkBacklinks pathObjs symbols offsets --
      preciseBacklinks = mkPreciseBacklinks pathObjsNonEmpty oidAliases
      oidAliases = mkOidAliases pathObjsNonEmpty
      brokenLinks = findBrokenLinks pathObjsNonEmpty symbols --
      brokenNowebLinks = findBrokenNowebLinks pathObjs symbols --
      nowebLinksToNonBlocks = findNowebLinksToNonBlocks pathObjs symbols --
      linksToHiddenIndexBlocks = findLinksToHiddenIndexBlocks pathObjs symbols --
      fileLinksToDocuments = findFileLinksToDocuments pathObjs --
      duplicateTanglePaths = findDuplicateTanglePaths pathObjsNonEmpty --
      tanglePathsAsDirectories = findTanglePathsAsDirectories pathObjsNonEmpty --
      duplicateOids = findDuplicateOids pathObjs --
      misplacedBibliographies = findMisplacedBibliographies pathObjsNonEmpty --
  if
    | duplicateOids /= [] ->
        Left
          $ "Found duplicate OIDs:\n"
          <> intercalate
            "\n"
            (map showDuplicateOids duplicateOids)
    | brokenNowebLinks /= [] ->
        Left
          $ "Found Noweb references to blocks that don't exist:\n"
          <> intercalate
            "\n"
            (map showBrokenNowebLink brokenNowebLinks) --
          <> "\nIf one of them is code that only looks like a Noweb reference, write \"@<<\" for its \"<<\", or turn off the Noweb references of its block with \"#+header: :noweb off\"."
    | brokenLinks /= [] ->
        Left
          $ "Found broken links:\n"
          <> intercalate
            "\n"
            (map (showBrokenLinkElsewhere symbols) brokenLinks) --
          <> if any (hasUnknownId symbols . snd) brokenLinks --
            then
              "\nNo document or heading in the archive has the ID of a link marked above."
                <> " If it is the ID of another document, compile that document, and give its object to \"lilac archive\" too"
                <> " (the Makefile of \"lilac init\" compiles every Org file of the project, but not those in site, vendor, or hidden directories)."
            else ""
    | nowebLinksToNonBlocks /= [] ->
        Left
          $ "Found Noweb references to something other than a source block:\n"
          <> intercalate
            "\n"
            (map showNowebLink nowebLinksToNonBlocks)
    | linksToHiddenIndexBlocks /= [] ->
        Left
          $ "Found links to index blocks, which are not woven unless they have \"#+header: :hidden false\":\n"
          <> intercalate
            "\n"
            (map (showBrokenLink symbols) linksToHiddenIndexBlocks)
    | fileLinksToDocuments /= [] ->
        Left
          $ "Found \"[[file:...]]\" links to Lilac documents, which can only be linked to by their ID:\n"
          <> intercalate
            "\n"
            (map showFileLinkToDocument fileLinksToDocuments)
    | duplicateTanglePaths /= [] ->
        Left
          $ "Found duplicate tangle paths:\n"
          <> intercalate
            "\n"
            (map showDuplicateTanglePaths duplicateTanglePaths)
    | tanglePathsAsDirectories /= [] ->
        Left
          $ "Found tangle paths that other tangle paths need as a directory:\n"
          <> intercalate
            "\n"
            (map showTanglePathAsDirectory tanglePathsAsDirectories)
    | misplacedBibliographies /= [] ->
        Left
          $ "Found documents that need exactly one \"#+print_bibliography:\" line, where the bibliography of their citations goes:\n"
          <> intercalate
            "\n"
            (map showMisplacedBibliography misplacedBibliographies)
    | otherwise -> do
        gtoc <- mkGTOC pathObjs
        let archive =
              Archive
                { objects = fromList pathObjs,
                  symbols = symbols,
                  ancestry = mempty,
                  glossary = glossary,
                  backlinks = backlinks,
                  preciseBacklinks = preciseBacklinks,
                  oidAliases = oidAliases,
                  offsets = offsets,
                  gtoc = gtoc
                }
            ancestry =
              mkBlockAncestry archive
                $ getBlockGCIsFromArchive archive --
        pure archive {ancestry = ancestry}
  where
    showBrokenLink :: Map LinkOid GCI -> (GPath, LinkOid) -> String
    showBrokenLink symbols (gPath, link) =
      "  "
        <> (T.unpack $ show link)
        <> " ("
        <> (decodeGPath gPath)
        <> ")"
        <> if
          | hasUnknownId symbols link -> ": no document or heading has this ID"
          | Just linkType <- orgmodeLinkType link -> --
              ": \""
                <> T.unpack linkType
                <> ":\" is a type of link in Orgmode, which Lilac doesn't support, so this is taken as the name of a cell"
          | Just kind <- headingLinkKind link.name -> --
              ": a link to a heading by its "
                <> kind
                <> " in Orgmode, which Lilac doesn't support; link to the :ID: of the heading instead"
          | otherwise -> ""
    headingLinkKind :: Text -> Maybe String
    headingLinkKind name
      | T.isPrefixOf "*" name = Just "text"
      | T.isPrefixOf "#" name = Just "CUSTOM_ID"
      | otherwise = Nothing
    orgmodeLinkType :: LinkOid -> Maybe Text
    orgmodeLinkType link =
      case T.breakOn ":" link.name of
        (linkType, rest)
          | not (T.null rest),
            linkType `elem` orgmodeLinkTypes ->
              Just linkType
        _ -> Nothing
    orgmodeLinkTypes :: [Text]
    orgmodeLinkTypes =
      [ "attachment",
        "bbdb",
        "bibtex",
        "docview",
        "doi",
        "elisp",
        "eww",
        "file+emacs",
        "file+sys",
        "gnus",
        "help",
        "info",
        "irc",
        "mhe",
        "news",
        "rmail",
        "shell"
      ]
    hasUnknownId :: Map LinkOid GCI -> LinkOid -> Bool
    hasUnknownId symbols link =
      isNothing $ lookup (LinkOid {oid = link.oid, name = ""}) symbols
    showNowebLink :: (GPath, Text, LinkOid) -> String
    showNowebLink (gPath, blockDescription, link) =
      "  "
        <> (T.unpack $ show link)
        <> " in "
        <> T.unpack blockDescription
        <> " ("
        <> (decodeGPath gPath)
        <> ")"
    showBrokenNowebLink :: (GPath, Text, LinkOid) -> String
    showBrokenNowebLink brokenLink@(_, _, link) =
      showNowebLink brokenLink
        <> concatMap showBlockElsewhere (findBlocksNamedElsewhere pathObjs link)
    showBrokenLinkElsewhere :: Map LinkOid GCI -> (GPath, LinkOid) -> String
    showBrokenLinkElsewhere symbols brokenLink@(_, link) =
      showBrokenLink symbols brokenLink
        <> concatMap showCellElsewhere (findCellsNamedElsewhere pathObjs symbols link)
    showCellElsewhere :: (GPath, LinkOid) -> String
    showCellElsewhere (gPath, link) =
      "\n    "
        <> (if T.isPrefixOf "(" link.name then "a line label" else "a cell")
        <> " of that name is in "
        <> decodeGPath gPath
        <> "; link to it as [["
        <> T.unpack (show link)
        <> "]]"
    showBlockElsewhere :: (GPath, LinkOid) -> String
    showBlockElsewhere (gPath, link) =
      "\n    a block of that name is in "
        <> decodeGPath gPath
        <> "; refer to it as <<"
        <> T.unpack (show link)
        <> ">>"
    showFileLinkToDocument :: (GPath, FilePath, OID) -> String
    showFileLinkToDocument (gPath, filePath, oid) =
      "  "
        <> filePath
        <> " ("
        <> decodeGPath gPath
        <> "): link to it as [[id:"
        <> show oid
        <> "]]"
    showDuplicateTanglePaths :: (Text, [GPath]) -> String
    showDuplicateTanglePaths (tanglePath, gPaths) =
      "  " <> T.unpack tanglePath <> " (" <> showGPaths gPaths <> ")"
    showTanglePathAsDirectory :: ((Text, GPath), (Text, GPath)) -> String
    showTanglePathAsDirectory ((filePath, fileGPath), (insidePath, insideGPath)) =
      "  "
        <> T.unpack filePath
        <> " ("
        <> decodeGPath fileGPath
        <> ") is the directory of "
        <> T.unpack insidePath
        <> " ("
        <> decodeGPath insideGPath
        <> ")"
    showDuplicateOids :: (OID, [GPath]) -> String
    showDuplicateOids (oid, gPaths) =
      "  " <> show oid <> " (" <> showGPaths gPaths <> ")"
    showGPaths :: [GPath] -> String
    showGPaths = intercalate ", " . map decodeGPath --
    showMisplacedBibliography :: (GPath, Int) -> String
    showMisplacedBibliography (gPath, 0) =
      "  " <> decodeGPath gPath <> ": has citations, but no such line"
    showMisplacedBibliography (gPath, n) =
      "  " <> decodeGPath gPath <> ": has " <> show n <> " such lines"

type ExternalFiles :: Type
data ExternalFiles = ExternalFiles
  { csls :: Map FilePath (CP.Style (CslJson Text)), --
    bibs :: Map FilePath [CP.Reference (CslJson Text)] --
  }

readExternalFiles :: ProjectConf -> Archive -> IO (Either String ExternalFiles)
readExternalFiles projectConf archive = do
  let pathObjs = M.toList archive.objects
      citationsWithoutStyle = findCitationsWithoutStyle projectConf pathObjs
  brokenFileLinks <- findBrokenFileLinks pathObjs
  (csls, bibs) <- getCitationDeps projectConf pathObjs
  unknownCitationKeys <- findUnknownCitationKeys projectConf bibs pathObjs
  pure
    $ if
      | brokenFileLinks /= [] -> --
          Left
            $ "Found broken file paths (from \"[[file:...]]\" links):\n"
            <> intercalate
              "\n"
              (map showBrokenFileLink brokenFileLinks)
      | citationsWithoutStyle /= [] -> --
          Left
            $ "Found citations without a CSL style (set citationStyle in the project configuration, or use #+cite_export):\n"
            <> intercalate
              "\n"
              (map (\gPath -> "  " <> decodeGPath gPath) citationsWithoutStyle)
      | unknownCitationKeys /= [] -> --
          Left
            $ "Found citation keys that are in no bibliography:\n"
            <> intercalate
              "\n"
              (map showUnknownCitationKey unknownCitationKeys)
      | otherwise -> Right ExternalFiles {csls = csls, bibs = bibs}
  where
    showBrokenFileLink :: (GPath, FilePath) -> String
    showBrokenFileLink (gPath, filePath) =
      "  " <> (filePath) <> " (" <> (decodeGPath gPath) <> ")"
    showUnknownCitationKey :: (GPath, Text) -> String
    showUnknownCitationKey (gPath, key) =
      "  @" <> T.unpack key <> " (" <> decodeGPath gPath <> ")"

combineSymbolsAndGlossary ::
  [(GPath, Object)] ->
  (Map LinkOid GCI, Map (Text, GPath) (LCI, LCI))
combineSymbolsAndGlossary pathObjs =
  foldl' f (docOidsToSymbols pathObjs, mempty) $ prependOffsets pathObjs
  where
    f ::
      (Map LinkOid GCI, Map (Text, GPath) (LCI, LCI)) ->
      (Int, (GPath, Object)) ->
      (Map LinkOid GCI, Map (Text, GPath) (LCI, LCI))
    f (accSyms, accGloss) (offset, (path, obj)) =
      ( (M.map (\lci -> GCI $ lci.unLCI + offset) obj.symbols) --
          <> accSyms,
        (M.mapKeys (\term -> (term, path)) obj.orgDoc.glossary) <> accGloss
      )

docOidsToSymbols :: [(GPath, Object)] -> Map LinkOid GCI
docOidsToSymbols pathObjs =
  let topLevelLinkOids =
        fromList
          $ zip
            (map (objToLinkOid . snd) $ sort pathObjs)
            (map GCI [-1, -2 ..])
      objToLinkOid :: Object -> LinkOid
      objToLinkOid obj =
        LinkOid
          { oid = obj.orgDoc.oid,
            name = ""
          }
   in topLevelLinkOids

mkOffsets :: [(GPath, Object)] -> IntMap GPath
mkOffsets pathObjs =
  IntMap.fromList
    . map (\(offset, (path, _obj)) -> (offset, path))
    $ prependOffsets pathObjs

prependOffsets :: [(GPath, Object)] -> [(Int, (GPath, Object))]
prependOffsets pathObjs =
  cumulativeOffsets
    . map (\(path, obj) -> (length obj.orgDoc.cells, (path, obj)))
    $ sort pathObjs

findBrokenLinks ::
  [(GPath, Object)] ->
  Map LinkOid GCI ->
  [(GPath, LinkOid)]
findBrokenLinks pathObjs symbols =
  Set.toList --
    $ Set.fromList
      [ (gPath, linkOid)
      | (gPath, obj) <- pathObjs,
        linkOid <- obj.externalOids,
        not $ member linkOid symbols --
      ]

findNowebLinksToNonBlocks ::
  [(GPath, Object)] ->
  Map LinkOid GCI ->
  [(GPath, Text, LinkOid)]
findNowebLinksToNonBlocks pathObjs symbols =
  Set.toList --
    $ Set.fromList
      [ (gPath, describeBlock block, linkOid)
      | (gPath, obj) <- pathObjs,
        CBlock block <- obj.orgDoc.cells,
        BTokenLinkTarget (LinkTargetOid linkOid) <- block.body,
        Just gci <- [lookup linkOid symbols],
        isLineLabel linkOid || (not $ member gci blockGCIs)
      ]
  where
    isLineLabel :: LinkOid -> Bool
    isLineLabel linkOid = T.isPrefixOf "(" linkOid.name --
    blockGCIs :: Set GCI
    blockGCIs =
      fromList --
        [ GCI $ offset + i
        | (offset, (_, obj)) <- prependOffsets pathObjs,
          (i, CBlock block) <- zip [0 ..] obj.orgDoc.cells,
          lookup "__block_type" block.meta == Just "src" --
        ]

findLinksToHiddenIndexBlocks ::
  [(GPath, Object)] ->
  Map LinkOid GCI ->
  [(GPath, LinkOid)]
findLinksToHiddenIndexBlocks pathObjs symbols =
  Set.toList
    $ Set.fromList
      [ (gPath, linkOid)
      | (gPath, obj) <- pathObjs,
        linkOid <- findLinkOids obj.orgDoc,
        Just gci <- [lookup linkOid symbols],
        member gci hiddenIndexGCIs
      ]
  where
    hiddenIndexGCIs :: Set GCI
    hiddenIndexGCIs =
      fromList
        [ GCI $ offset + i
        | (offset, (_, obj)) <- prependOffsets pathObjs,
          (i, CBlock block) <- zip [0 ..] obj.orgDoc.cells,
          lookup "name" block.meta == Just "index",
          lookup "hidden" block.meta == Just "true"
        ]

findBrokenNowebLinks ::
  [(GPath, Object)] ->
  Map LinkOid GCI ->
  [(GPath, Text, LinkOid)]
findBrokenNowebLinks pathObjs symbols =
  Set.toList --
    $ Set.fromList
      [ (gPath, describeBlock block, linkOid)
      | (gPath, obj) <- pathObjs,
        CBlock block <- obj.orgDoc.cells,
        BTokenLinkTarget (LinkTargetOid linkOid) <- block.body,
        not $ member linkOid symbols
      ]

describeBlock :: Block -> Text
describeBlock block
  | Just name <- lookup "name" block.meta = "block " <> show name
  | Just tanglePath <- lookup "tangle" block.meta = "the block tangled to " <> show tanglePath
  | otherwise = "a block without a name"

findBlocksNamedElsewhere :: [(GPath, Object)] -> LinkOid -> [(GPath, LinkOid)]
findBlocksNamedElsewhere pathObjs link =
  [ (gPath, LinkOid {oid = obj.orgDoc.oid, name = link.name})
  | (gPath, obj) <- pathObjs,
    obj.orgDoc.oid /= link.oid,
    any isBlockWithLinkName obj.orgDoc.cells
  ]
  where
    isBlockWithLinkName :: Cell -> Bool
    isBlockWithLinkName = \case
      CBlock block -> lookup "name" block.meta == Just link.name
      _ -> False

findCellsNamedElsewhere :: [(GPath, Object)] -> Map LinkOid GCI -> LinkOid -> [(GPath, LinkOid)]
findCellsNamedElsewhere pathObjs symbols link =
  [ (gPath, elsewhere)
  | not $ T.null link.name, --
    (gPath, obj) <- pathObjs,
    obj.orgDoc.oid /= link.oid,
    let elsewhere = LinkOid {oid = obj.orgDoc.oid, name = link.name},
    member elsewhere symbols
  ]

findDuplicateTanglePaths :: [(GPath, Object)] -> [(Text, [GPath])]
findDuplicateTanglePaths pathObjs =
  [ (tanglePath, gPaths)
  | (tanglePath, gPaths) <- M.toList groupedByTanglePath,
    length gPaths > 1
  ]
  where
    groupedByTanglePath :: Map Text [GPath]
    groupedByTanglePath =
      M.fromListWith
        (<>)
        [ (tanglePath, [gPath])
        | (gPath, obj) <- pathObjs,
          tanglePath <- map fst $ getTangledBlocks obj.orgDoc.cells
        ]

findTanglePathsAsDirectories :: [(GPath, Object)] -> [((Text, GPath), (Text, GPath))]
findTanglePathsAsDirectories pathObjs =
  [ (file, inside)
  | file@(filePath, _) <- tanglePaths,
    inside@(insidePath, _) <- tanglePaths,
    (filePath <> "/") `T.isPrefixOf` insidePath
  ]
  where
    tanglePaths :: [(Text, GPath)]
    tanglePaths =
      [ (tanglePath, gPath)
      | (gPath, obj) <- pathObjs,
        tanglePath <- map fst $ getTangledBlocks obj.orgDoc.cells
      ]

findDuplicateOids :: [(GPath, Object)] -> [(OID, [GPath])]
findDuplicateOids pathObjs =
  [ (oid, gPaths)
  | (oid, gPaths) <- M.toList groupedByOid,
    length gPaths > 1
  ]
  where
    groupedByOid :: Map OID [GPath]
    groupedByOid =
      M.fromListWith
        (<>)
        [ (oid, [gPath])
        | (gPath, obj) <- pathObjs,
          oid <- obj.orgDoc.oid : obj.orgDoc.headingOids
        ]

findBrokenFileLinks ::
  [(GPath, Object)] ->
  IO [(GPath, FilePath)]
findBrokenFileLinks =
  filterM isBroken . Set.toList . Set.fromList . fileLinks --
  where
    isBroken :: (GPath, FilePath) -> IO Bool
    isBroken (objPath, filePath) = do
      objOsPath <- P.encodeUtf $ decodeGPath objPath
      let objDirOsPath = P.takeDirectory objOsPath
      osPath <- P.encodeUtf filePath
      not <$> D.doesPathExist (P.combine objDirOsPath osPath)

fileLinks :: [(GPath, Object)] -> [(GPath, FilePath)]
fileLinks pathObjs =
  [ (gPath, filePath)
  | (gPath, obj) <- pathObjs,
    filePath <-
      concatMap extractFilesFromCell obj.orgDoc.cells
        <> concatMap (concatMap extractFilesFromProse . citationProse) obj.orgDoc.citations
  ]
  where
    extractFilesFromCell :: Cell -> [FilePath]
    extractFilesFromCell = \case
      CHeading heading -> extractFilesFromProse heading.body
      CParagraph prose -> extractFilesFromProse prose
      CGlossaryTerm glossaryTerm ->
        concatMap
          extractFilesFromProse
          [ glossaryTerm.term,
            glossaryTerm.definition
          ]
      CFigure figure ->
        extractFilesFromProse
          figure.caption
          <> (maybeToList $ extractFileFromLink figure.link)
      CTable table ->
        extractFilesFromProse
          table.caption
          <> (concatMap extractFilesFromProse $ elems table.grid)
      CFootnote footnote -> extractFilesFromProse footnote.body
      _ -> []
    extractFilesFromProse :: Prose -> [FilePath]
    extractFilesFromProse prose = mapMaybe extractFileFromPToken prose.unProse
    extractFileFromPToken :: PToken -> Maybe FilePath
    extractFileFromPToken = \case
      PTokenLink link _ -> extractFileFromLink link
      _ -> Nothing
    extractFileFromLink :: Link -> Maybe FilePath
    extractFileFromLink (Link _ (LinkTargetFilePath filePath)) = Just filePath
    extractFileFromLink _ = Nothing

findFileLinksToDocuments :: [(GPath, Object)] -> [(GPath, FilePath, OID)]
findFileLinksToDocuments pathObjs =
  ordNub --
    [ (gPath, filePath, obj.orgDoc.oid)
    | (gPath, filePath) <- fileLinks pathObjs,
      takeExtension filePath == ".org",
      let docPath = withoutExtension $ takeDirectory (decodeGPath gPath) </> filePath,
      Just obj <- [lookup docPath objectsByPath]
    ]
  where
    objectsByPath :: Map FilePath Object
    objectsByPath =
      fromList [(withoutExtension $ decodeGPath gPath, obj) | (gPath, obj) <- pathObjs]
    withoutExtension :: FilePath -> FilePath
    withoutExtension = dropExtension . normalise

getCitationDeps ::
  ProjectConf ->
  [(GPath, Object)] ->
  IO (Map FilePath (CP.Style (CslJson Text)), Map FilePath [CP.Reference (CslJson Text)])
getCitationDeps projectConf pathObjs = do
  csls <- getCitationStyles projectConf pathObjs
  bibs <- getBibliographies projectConf pathObjs
  pure (csls, bibs)

finalizeEdges ::
  Map LinkOid GCI ->
  [(GCI, GCI)] ->
  (Int, (GPath, Object)) ->
  [(GCI, GCI)]
finalizeEdges symbols acc (offset, (_, obj)) =
  let f (PseudoEdge (lci, linkOid)) = case lookup linkOid symbols of --
        Nothing -> Nothing
        Just targetGCI -> Just (GCI $ lci.unLCI + offset, targetGCI) --
   in (catMaybes $ map f obj.orgDoc.pseudoEdges) <> acc

mkBacklinks ::
  [(GPath, Object)] ->
  Map LinkOid GCI ->
  IntMap GPath ->
  Map GPath (Map GPath [(GCI, GCI)])
mkBacklinks pathObjs symbols offsets =
  M.map (M.fromListWith (<>)) $ foldl' f mempty symbolEdges
  where
    symbolEdges :: [(GCI, GCI)]
    symbolEdges =
      foldl'
        (finalizeEdges symbols) --
        []
        $ prependOffsets pathObjs
    sortedPaths :: [GPath]
    sortedPaths = sort $ map fst pathObjs
    f acc (from, to)
      | Just (_, fromPath) <- IntMap.lookupLE from.unGCI offsets,
        Just (_, toPath) <- IntMap.lookupLE to.unGCI offsets,
        fromPath /= toPath =
          M.insertWith (<>) toPath [(fromPath, [(from, to)])] acc
      | Just (_, fromPath) <- IntMap.lookupLE from.unGCI offsets,
        to.unGCI < 0,
        Just toPath <- sortedPaths !!? (abs to.unGCI - 1),
        fromPath /= toPath =
          M.insertWith (<>) toPath [(fromPath, [(from, to)])] acc
      | otherwise = acc

mkPreciseBacklinks ::
  [(GPath, Object)] ->
  Map OID OID ->
  Map LinkTarget [(Maybe GCI, GCI, Int)]
mkPreciseBacklinks pathObjs oidAliases =
  fst . foldl' f (mempty, 0) $ sort pathObjs
  where
    f ::
      (Map LinkTarget [(Maybe GCI, GCI, Int)], Int) ->
      (GPath, Object) ->
      (Map LinkTarget [(Maybe GCI, GCI, Int)], Int)
    f (acc, gciNum) (_, obj) =
      let (_, finalAcc) =
            foldl' g (Nothing, acc) $ zip [gciNum ..] obj.orgDoc.cells
       in (finalAcc, gciNum + length obj.orgDoc.cells)
    g ::
      (Maybe GCI, Map LinkTarget [(Maybe GCI, GCI, Int)]) ->
      (Int, Cell) ->
      (Maybe GCI, Map LinkTarget [(Maybe GCI, GCI, Int)])
    g (maybeHeadingGci, acc) (gciNum, cell) = case cell of
      CHeading heading ->
        let newHeading = Just (GCI gciNum)
            newAcc =
              foldl'
                (processLinkFromPToken newHeading (GCI gciNum))
                acc
                heading.body.unProse
         in (newHeading, newAcc)
      _ ->
        let h = processLinkFromPToken maybeHeadingGci (GCI gciNum)
            newAcc = case cell of
              CParagraph prose ->
                foldl' h acc prose.unProse
              CGlossaryTerm glossaryTerm ->
                foldl' h acc $ glossaryTerm.term.unProse <> glossaryTerm.definition.unProse
              CTable table ->
                let gridAcc =
                      foldl'
                        (\a prose -> foldl' h a prose.unProse)
                        acc
                        table.grid
                 in foldl' h gridAcc table.caption.unProse
              CFigure figure ->
                foldl' h acc figure.caption.unProse
              CFootnote footnote ->
                foldl' h acc footnote.body.unProse
              _ -> acc
         in (maybeHeadingGci, newAcc)
    processLinkFromPToken ::
      Maybe GCI ->
      GCI ->
      Map LinkTarget [(Maybe GCI, GCI, Int)] ->
      PToken ->
      Map LinkTarget [(Maybe GCI, GCI, Int)]
    processLinkFromPToken activeHeading cellGci acc pToken = case pToken of
      PTokenLink link idx
        | idx > 0 ->
            let resolvedLinkOid (LinkOid oid name) =
                  let resolvedOid = lookupDefault oid oid oidAliases
                   in LinkOid resolvedOid name
                resolvedLinkTarget = case link.target of
                  LinkTargetOid linkOid ->
                    LinkTargetOid $ resolvedLinkOid linkOid
                  LinkTargetLineLabel linkOid ->
                    LinkTargetLineLabel $ resolvedLinkOid linkOid
                  _ -> link.target
             in insertWith
                  (\old new -> old <> new)
                  resolvedLinkTarget
                  [(activeHeading, cellGci, idx)]
                  acc
        | otherwise -> acc
      _ -> acc

mkOidAliases :: [(GPath, Object)] -> Map OID OID
mkOidAliases pathObjs =
  foldl' f mempty pathObjs
  where
    f ::
      Map OID OID ->
      (GPath, Object) ->
      Map OID OID
    f acc (_, obj) =
      foldl' g acc obj.orgDoc.headingOids
      where
        g ::
          Map OID OID ->
          OID ->
          Map OID OID
        g acc' headingOid = insert headingOid obj.orgDoc.oid acc'

readObjectsFrom :: FilePath -> [FilePath] -> IO [(GPath, Object)]
readObjectsFrom parentDir = foldlM f []
  where
    f :: [(GPath, Object)] -> FilePath -> IO [(GPath, Object)]
    f acc path = do
      parentDirEncoded <- P.encodeUtf parentDir
      p <- P.encodeUtf path
      let relPath = P.combine parentDirEncoded p
      input <- LU.readFileOrDie relPath
      case LP.parseOrgDoc input of
        Left errTxt -> die $ T.unpack errTxt
        Right od -> do
          relPath' <- encodeGPath =<< P.decodeUtf relPath
          pure $ (relPath', mkObject od) : acc

buildGraph ::
  [(OID, Block)] -> --
  ( G.Graph,
    G.Vertex -> (Block, LinkOid, [LinkOid]),
    LinkOid -> Maybe G.Vertex
  )
buildGraph = G.graphFromEdges . foldl' f []
  where
    f ::
      [(Block, LinkOid, [LinkOid])] ->
      (OID, Block) ->
      [(Block, LinkOid, [LinkOid])]
    f acc (docOid, block)
      | Just name <- lookup "name" block.meta =
          let selfLinkByParentOid = LinkOid block.parentOid name
              selfLinkByDocOid = LinkOid docOid name
              addVertices outLinks =
                if block.parentOid == docOid
                  then (block, selfLinkByDocOid, outLinks) : acc
                  else
                    (block, selfLinkByParentOid, outLinks) --
                      : (block, selfLinkByDocOid, outLinks)
                      : acc
           in addVertices . catMaybes $ map getOutLinks block.body
      | otherwise = acc
    getOutLinks = \case
      BTokenLinkTarget (LinkTargetOid linkOid) -> Just linkOid
      _ -> Nothing

getBlocksFromArchive :: Archive -> [(OID, Block)]
getBlocksFromArchive archive =
  foldl' f [] . hashNub $ elems archive.symbols --
  where
    f :: [(OID, Block)] -> GCI -> [(OID, Block)]
    f acc gci
      | Just (obj, cell) <- gciToObjCell archive gci =
          case cell of
            CBlock b -> (obj.orgDoc.oid, b) : acc
            _ -> acc
      | otherwise = acc

getBlockGCIsFromArchive :: Archive -> [GCI]
getBlockGCIsFromArchive archive = foldl' f [] $ elems archive.symbols
  where
    f :: [GCI] -> GCI -> [GCI]
    f acc gci
      | Just (_, cell) <- gciToObjCell archive gci =
          case cell of
            CBlock {} -> gci : acc
            _ -> acc
      | otherwise = acc

mkBlockAncestry :: Archive -> [GCI] -> Map GCI [GCI]
mkBlockAncestry archive blockGCIs = foldl' f mempty $ hashNub blockGCIs --
  where
    f :: Map GCI [GCI] -> GCI -> Map GCI [GCI]
    f acc blockGCI
      | Just (_, CBlock block) <- gciToObjCell archive blockGCI =
          ( \childLinks ->
              foldl'
                ( \acc' childLink ->
                    case lookup childLink archive.symbols of
                      Just childGCI ->
                        insertWith
                          (<>)
                          childGCI
                          [blockGCI]
                          acc'
                      Nothing -> acc'
                )
                acc
                childLinks
          )
            . catMaybes
            $ map getChildLinks block.body
      | otherwise = acc
    getChildLinks = \case
      BTokenLinkTarget (LinkTargetOid linkOid) -> Just linkOid
      _ -> Nothing

findCycles :: Archive -> [G.Tree LinkOid]
findCycles archive = map (fmap toLinkOid) . foldl' f [] $ G.scc graph
  where
    (graph, vertexToNode, _) = buildGraph $ getBlocksFromArchive archive
    toLinkOid vertex =
      let (_, selfLink, _) = vertexToNode vertex
       in selfLink
    f acc tree@(G.Node vertex _) --
      | length tree > 1 = tree : acc
      | (_, selfLink, outLinks) <- vertexToNode vertex,
        elem selfLink outLinks =
          tree : acc
      | otherwise = acc

cumulativeOffsets :: [(Int, a)] -> [(Int, a)]
cumulativeOffsets xs = snd (mapAccumL f 0 xs)
  where
    f :: Int -> (Int, a) -> (Int, (Int, a))
    f currentSum (offset, x) =
      let newSum = currentSum + offset
       in (newSum, (currentSum, x))

findExternalOids :: OrgDoc -> [LinkOid]
findExternalOids orgDoc =
  filter (\linkOid -> not $ member linkOid symbols) $ findLinkOids orgDoc --
  where
    symbols = mkSymbols orgDoc --

findLinkOids :: OrgDoc -> [LinkOid]
findLinkOids orgDoc =
  sort
    . Set.toList
    . fromList
    $ concatMap searchInsideProse orgDoc.cells
    <> concatMap (foldl' getLinksFromProse [] . citationProse) orgDoc.citations --
  where
    searchInsideProse cell = case cell of --
      CBlock block -> foldl' getLinkFromBToken [] block.body
      CHeading heading -> getLinksFromProse [] heading.body
      CParagraph prose -> getLinksFromProse [] prose
      CGlossaryTerm glossaryTerm ->
        getLinksFromProse
          (getLinksFromProse [] glossaryTerm.term)
          glossaryTerm.definition
      CTable table ->
        getLinksFromProse
          (foldl' getLinksFromProse [] table.grid)
          table.caption
      CFigure figure -> getLinksFromProse [] figure.caption
      CFootnote footnote -> getLinksFromProse [] footnote.body
      _ -> []
    getLinksFromProse :: [LinkOid] -> Prose -> [LinkOid]
    getLinksFromProse acc prose = foldl' getLinkFromPToken acc prose.unProse
    getLinkFromBToken :: [LinkOid] -> BToken -> [LinkOid]
    getLinkFromBToken acc bToken = case bToken of --
      BTokenLinkTarget linkTarget -> keepLinkOid acc linkTarget
      _ -> acc
    getLinkFromPToken :: [LinkOid] -> PToken -> [LinkOid]
    getLinkFromPToken acc pToken = case pToken of --
      PTokenLink link _ -> keepLinkOid acc link.target
      _ -> acc
    keepLinkOid :: [LinkOid] -> LinkTarget -> [LinkOid]
    keepLinkOid acc linkTarget = case linkTarget of
      LinkTargetOid linkOid -> linkOid : acc
      LinkTargetLineLabel linkOid -> linkOid : acc
      _ -> acc

citationProse :: Citation -> [Prose]
citationProse citation =
  citation.prefix
    : citation.suffix
    : concatMap (\cite -> [cite.prefix, cite.suffix]) citation.cites

type PathState :: Type
data PathState = PathState
  { objMap :: Map GPath Object, --
    badEntries :: [Text] --
  }

mkGTOC :: [(GPath, Object)] -> Either String GTOC
mkGTOC pathObjs
  | Just pathObj <- findRootIndex pathObjs =
      let objMap = fromList pathObjs
          initialState = PathState objMap []
          (gtoc, finalState) = runState (f pathObj) initialState
       in if null finalState.badEntries
            then Right gtoc
            else
              Left
                . T.unpack
                . T.intercalate "\n"
                $ "Found bad entries in index blocks:"
                : map ("  " <>) finalState.badEntries --
  | otherwise = Right . GTOC $ Node emptyGPath []
  where
    f :: (GPath, Object) -> State PathState GTOC
    f pathObj = GTOC <$> unfoldTreeM generator pathObj --
    generator ::
      (GPath, Object) ->
      State PathState (GPath, [(GPath, Object)])
    generator (path, obj)
      | isIndexObjPath path = do
          childPaths <- getChildPaths (path, obj)
          pure (path, childPaths)
      | otherwise = pure (path, [])

findRootIndex :: [(GPath, Object)] -> Maybe (GPath, Object)
findRootIndex pathObjs =
  let result = foldl' f Nothing pathObjs
   in snd <$> result
  where
    f ::
      Maybe (Int, (GPath, Object)) ->
      (GPath, Object) ->
      Maybe (Int, (GPath, Object))
    f acc (curGPath, obj) =
      let pathStr = decodeGPath curGPath
       in if isIndexObjPath curGPath
            then
              let curDepth = length $ splitDirectories pathStr
               in case acc of
                    Nothing -> Just (curDepth, (curGPath, obj))
                    Just (shallowestDepth, _)
                      | curDepth < shallowestDepth ->
                          Just (curDepth, (curGPath, obj))
                      | otherwise -> acc
            else acc

isIndexObjPath :: GPath -> Bool
isIndexObjPath gpath = takeFileName (decodeGPath gpath) == "index.lobj"

getChildPaths :: (GPath, Object) -> State PathState [(GPath, Object)]
getChildPaths (path, obj) = foldlM f [] obj.orgDoc.cells
  where
    f :: [(GPath, Object)] -> Cell -> State PathState [(GPath, Object)]
    f acc = \case
      CBlock b
        | Just "index" <- lookup "name" b.meta -> do
            let rawText = T.concat $ map extractBTokenStringOnly b.body
                indexPath = T.pack $ decodeGPath path --
                startingPath = T.dropEnd 10 indexPath --
                entries =
                  filter (not . T.null) . map T.strip $ T.lines rawText --
            (_, children) <- foldlM (addEntry startingPath) (mempty, []) entries
            pure $ acc <> children
      _ -> pure acc
    addEntry ::
      Text ->
      (Set GPath, [(GPath, Object)]) ->
      Text ->
      State PathState (Set GPath, [(GPath, Object)])
    addEntry startingPath (seen, children) entry
      | childPath == "index.org" =
          bad "an index cannot list itself" --
      | "/" `T.isPrefixOf` childPath || ".." `elem` splitDirectories (T.unpack childPath) =
          bad "it has to be a path inside the directory of its index, without \"..\"" --
      | Just gPath <- toGPath startingPath childPath =
          if Set.member gPath seen --
            then bad "it is listed more than once"
            else do
              st <- get
              case lookup gPath st.objMap of
                Just o -> pure (Set.insert gPath seen, children <> [(gPath, o)])
                Nothing ->
                  bad $ "the archive has no object " <> T.pack (decodeGPath gPath)
      | otherwise = bad "it is not a valid path"
      where
        childPath =
          T.pack . dropTrailingPathSeparator . normalise $ T.unpack entry --
        bad reason = do
          let message =
                show entry <> " in " <> T.pack (decodeGPath path) <> ": " <> reason
          modify $ \s -> s {badEntries = s.badEntries <> [message]}
          pure (seen, children)
    toGPath :: Text -> Text -> Maybe GPath
    toGPath startingPath textPath =
      let joinedPath = startingPath <> textPath --
          constructedPath =
            --
            if ".org" `T.isSuffixOf` joinedPath
              then (T.dropEnd 3 joinedPath) <> "lobj"
              else joinedPath <> "/index.lobj"
       in encodeGPath $ T.unpack constructedPath
    extractBTokenStringOnly :: BToken -> Text
    extractBTokenStringOnly = \case
      BTokenString text -> text
      _ -> ""

getCitationStyles :: ProjectConf -> [(GPath, Object)] -> IO (Map FilePath (CP.Style (CslJson Text)))
getCitationStyles projectConf pathObjs = do
  allCslPaths <-
    concat
      <$> mapM
        ( \(gPath, obj) ->
            makeRelativeToObjectPath gPath --
              $ maybeToList obj.orgDoc.cslPath
        )
        pathObjs
  styles <- mapM getCitationStyle allCslPaths
  let m = fromList $ zip allCslPaths styles
  case projectConf.citationStyle of
    Just cslPath -> do
      style <- getCitationStyle cslPath
      pure $ insert cslPath style m --
    Nothing -> do
      pure m

findCitationsWithoutStyle :: ProjectConf -> [(GPath, Object)] -> [GPath]
findCitationsWithoutStyle projectConf pathObjs
  | Just _ <- projectConf.citationStyle = []
  | otherwise =
      [ gPath
      | (gPath, obj) <- pathObjs,
        not $ null obj.orgDoc.citations,
        isNothing obj.orgDoc.cslPath
      ]

getCitationStyle :: FilePath -> IO (CP.Style (CslJson Text))
getCitationStyle filePath = do
  p <- P.encodeUtf filePath
  input <- LU.readFileOrDie p
  case parseCitationStyle input of
    Left errMsg -> die $ "could not parse the CSL style " <> show (normalise filePath) <> ": " <> errMsg
    Right style -> pure style

parseCitationStyle :: Text -> Either String (CP.Style (CslJson Text))
parseCitationStyle input = do
  result <- CP.parseStyle (Left . dependentStyle) input --
  case result of
    Left citeprocError -> Left . T.unpack $ CP.prettyCiteprocError citeprocError --
    Right style -> Right style
  where
    dependentStyle :: Text -> String
    dependentStyle parent =
      "this is a dependent style, which only names another style to use: "
        <> T.unpack parent
        <> "; download that one, and use it instead"

getBibliographies ::
  ProjectConf ->
  [(GPath, Object)] ->
  IO (Map FilePath [CP.Reference (CslJson Text)])
getBibliographies projectConf pathObjs = do
  bibPaths <-
    concat
      <$> mapM
        (\(gPath, obj) -> makeRelativeToObjectPath gPath obj.orgDoc.bibPaths)
        pathObjs
  let allBibPaths = projectConf.bibliography <> bibPaths
  fromList <$> mapM (\p -> fmap (\b -> (p, b)) (getBibliography p)) allBibPaths

getBibliography :: FilePath -> IO [CP.Reference (CslJson Text)]
getBibliography filePath = do
  p <- P.encodeUtf filePath
  input <- LU.readFileOrDie p
  case parseBibliography input of
    Left errMsg -> die $ "could not parse the bibliography " <> show (normalise filePath) <> ": " <> errMsg
    Right references -> pure references

parseBibliography :: Text -> Either String [CP.Reference (CslJson Text)]
parseBibliography = eitherDecodeStrictText

findUnknownCitationKeys ::
  ProjectConf ->
  Map FilePath [CP.Reference (CslJson Text)] ->
  [(GPath, Object)] ->
  IO [(GPath, Text)]
findUnknownCitationKeys projectConf bibs pathObjs =
  concat <$> mapM f pathObjs
  where
    f :: (GPath, Object) -> IO [(GPath, Text)]
    f (gPath, obj) = do
      bibPaths <- makeRelativeToObjectPath gPath obj.orgDoc.bibPaths
      let knownKeys =
            Set.fromList
              [ ref.referenceId.unItemId
              | bibPath <- projectConf.bibliography <> bibPaths,
                ref <- lookupDefault [] bibPath bibs
              ]
          citedKeys =
            Set.fromList
              [ cite.id
              | citation <- obj.orgDoc.citations,
                cite <- citation.cites
              ]
      pure
        . map (\key -> (gPath, key))
        . Set.toList
        $ Set.difference citedKeys knownKeys

findMisplacedBibliographies :: [(GPath, Object)] -> [(GPath, Int)]
findMisplacedBibliographies pathObjs =
  [ (gPath, n)
  | (gPath, obj) <- pathObjs,
    let n = length $ filter isPrintBibliography obj.orgDoc.cells,
    n > 1 || (n == 0 && not (null obj.orgDoc.citations))
  ]
  where
    isPrintBibliography :: Cell -> Bool
    isPrintBibliography = \case
      CCommand PrintBibliography -> True
      _ -> False

makeRelativeToObjectPath :: GPath -> [FilePath] -> IO [FilePath]
makeRelativeToObjectPath objGPath fps = do
  let objPath = decodeGPath objGPath
  objOsp <- P.encodeUtf objPath
  let objDir = P.takeDirectory objOsp
  mapM (f objDir) fps
  where
    f :: P.OsPath -> FilePath -> IO FilePath
    f objDir fp = do
      p <- P.encodeUtf fp
      let relPath = P.combine objDir p
      P.decodeUtf relPath

gciToName :: Archive -> Int -> GCI -> Maybe Prose
gciToName archive offset gci
  | Just (obj, cell) <- gciToObjCell archive gci =
      case cell of
        CHeading heading -> Just $ headingName heading
        CParagraph _
          | Just heading <- headingBefore obj -> --
              Just $ Prose [ptext "¶ in " []] <> headingName heading
          | otherwise -> plain "¶ at the top of the page"
        CGlossaryTerm glossaryTerm ->
          Just
            $ Prose [ptext "✿ " []]
            <> stripLinks (withoutFootnoteLinks glossaryTerm.term) --
        CFigure figure
          | Just name <- lookup "name" figure.meta -> verbatim name
          | Just figureNum <- lookup "__figure_number" figure.meta ->
              plain $ "Figure " <> figureNum
          | otherwise -> plain "Figure"
        CTable table
          | Just name <- lookup "name" table.meta -> verbatim name
          | Just tableNum <- lookup "__table_number" table.meta ->
              plain $ "Table " <> tableNum
          | otherwise -> plain "Table"
        CFootnote footnote ->
          Just
            $ Prose
              [ ptext "Footnote (" [],
                ptext ("fn:" <> footnote.name) [Verbatim],
                ptext ")" []
              ]
        CBlock block
          | Just name <- lookup "name" block.meta ->
              verbatim name
          | Just tanglePath <- lookup "tangle" block.meta -> --
              Just $ Prose [ptext "🎯 " [], ptext tanglePath [Verbatim]]
          | otherwise -> plain $ "Anonymous Block " <> cellRef
        CMathFragment mathFragment
          | Just name <- lookup "name" mathFragment.meta ->
              verbatim name
          | Just eqNum <- lookup "__equation_number" mathFragment.meta ->
              plain $ "Equation " <> eqNum
          | Just eqNum <- lookup "__equation_anon_number" mathFragment.meta ->
              plain $ "Anonymous Equation " <> eqNum
          | otherwise -> plain "Math Fragment"
        CListItem {} -> Nothing
        CRichBlock richBlock
          | Just name <- lookup "name" richBlock.meta -> verbatim name
          | otherwise -> Nothing
        CCommand {} -> Nothing
  | otherwise = Nothing
  where
    headingName :: Heading -> Prose
    headingName heading =
      LP.compressProse --
        . Prose
        $ ptext ("§ " <> getSectionNumber heading <> " ") []
        : map PTokenStyledText (getHeadingStyledText heading)
    headingBefore :: Object -> Maybe Heading
    headingBefore obj = do
      (objOffset, _) <- IntMap.lookupLE gci.unGCI archive.offsets
      [ heading
        | CHeading heading <- reverse $ take (gci.unGCI - objOffset) obj.orgDoc.cells
        ]
        !!? 0
    cellRef = "Cell " <> (T.show $ gci.unGCI - offset)
    plain body = Just $ Prose [ptext body []]
    verbatim body = Just $ Prose [ptext body [Verbatim]]
