module Lilac.Weave
  ( citationWarnings,
    encodeHtmlIdPart,
    figureImages,
    findDuplicateHtmlIds,
    isGtocAncestor,
    prepareCitations,
    renderAsText,
    weaveObject,
  )
where

import Citeproc
  ( ItemId (unItemId),
    Reference (referenceId),
    Result (resultBibliography, resultCitations),
  )
import Citeproc qualified as CP
import Citeproc.CslJson
  ( CslJson
      ( CslBaseline,
        CslBold,
        CslConcat,
        CslDiv,
        CslEmpty,
        CslItalic,
        CslLink,
        CslNoCase,
        CslNoDecoration,
        CslNormal,
        CslQuoted,
        CslSmallCaps,
        CslSub,
        CslSup,
        CslText,
        CslUnderline
      ),
    parseCslJson,
  )
import Data.Aeson (encode)
import Data.ByteString qualified as BS
import Data.ByteString.Lazy.Char8 qualified as LBS
import Data.Char (isAsciiLower, isAsciiUpper, isDigit)
import Data.FileEmbed (embedFile)
import Data.IntMap.Strict qualified as IntMap
import Data.List (groupBy)
import Data.Map.Strict qualified as M
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Text.Lazy qualified as TL
import Data.Text.Lazy.Encoding qualified as TLE
import Data.Tree
  ( Forest,
    Tree (Node),
  )
import Lilac.Compile (ExternalFiles (bibs, csls), gciToName, makeRelativeToObjectPath)
import Lilac.Parse
  ( compressProse,
    compressStyledText,
    isNumericText,
    maskToStyles,
    normaliseTanglePath,
    parseTitle,
    styleMaskFrom,
    tableHorizontalLine,
    unparseLink,
    unparseMathFragment,
  )
import Lilac.Types
  ( Archive
      ( ancestry,
        backlinks,
        glossary,
        gtoc,
        objects,
        offsets,
        preciseBacklinks,
        symbols
      ),
    BToken (BTokenLinkTarget, BTokenPadding, BTokenString),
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
    Citation (cites, noteNumber, prefix, styleVariation, suffix),
    Cite (id, locator, prefix, suffix),
    Command (PrintBibliography, PrintGlossary),
    Figure (caption, link, meta),
    Footnote (body, name),
    GCI (GCI, unGCI),
    GPath,
    GTOC (unGTOC),
    GlossaryTerm (definition, term),
    Heading (Heading, body, level, meta, section),
    HtmlHead
      ( injection,
        onlyLocalImports
      ),
    LCI (LCI, unLCI),
    Link (Link, name, target),
    LinkOid (LinkOid, name, oid),
    LinkTarget
      ( LinkTargetFilePath,
        LinkTargetFootnote,
        LinkTargetLineLabel,
        LinkTargetOid,
        LinkTargetURI
      ),
    ListMarker
      ( LGlossaryGroupEnd,
        LGlossaryGroupStart,
        LGlossaryItemEnd,
        LGlossaryItemStart,
        LItemEnd,
        LItemStart,
        LOrderedEnd,
        LOrderedStart,
        LUnorderedEnd,
        LUnorderedStart
      ),
    MathFragment (body, meta),
    Object (orgDoc),
    OrgDoc
      ( bibPaths,
        cells,
        citations,
        cslPath,
        footnoteRefs,
        glossary,
        lineLabels,
        meta,
        oid
      ),
    PToken
      ( PTokenCitation,
        PTokenDivEnd,
        PTokenDivStart,
        PTokenLink,
        PTokenMathFragment,
        PTokenStyledText
      ),
    ProjectConf
      ( bibliography,
        citationStyle,
        homepage,
        htmlHead,
        name,
        repo,
        repoFilePrefix,
        version
      ),
    Prose (Prose, unProse),
    RichBlock (marker, meta),
    RichBlockDelimiter (RBEnd, RBStart),
    Style
      ( Bold,
        Code,
        Italic,
        Smallcaps,
        Subscript,
        Superscript,
        Underline,
        Verbatim
      ),
    StyleMask,
    StyledText (StyledText, body, style),
    Table (caption, grid, meta, textAlign),
    TextAlign (TextAlignCenter, TextAlignLeft, TextAlignRight),
    WeaveConf
      ( archive,
        citeprocResult,
        citeprocResults,
        hasFavicon,
        originObjectPath,
        projectConf,
        rootRelativePrefix
      ),
    decodeGPath,
    emptyGPath,
    encodeGPath,
    gciToObjCell,
    gciToObjPath,
    getBlock,
    getHeadingStyledText,
    getHeadingText,
    getNamedCells,
    getProseContents,
    getSectionNumber,
    getTangled,
    getTangledBlocks,
    isTableCookie,
    markingChars,
    markingCharsInvisible,
    ptext,
    stext,
    stripLinks,
    stripStyles,
    withoutFootnoteLinks,
  )
import Lucid
  ( Attributes,
    HtmlT,
    a_,
    alt_,
    async_,
    body_,
    br_,
    button_,
    charset_,
    class_,
    code_,
    col_,
    colgroup_,
    content_,
    crossorigin_,
    data_,
    dd_,
    div_,
    doctype_,
    dt_,
    figcaption_,
    figure_,
    footer_,
    h1_,
    h2_,
    h3_,
    h4_,
    h5_,
    h6_,
    head_,
    height_,
    hr_,
    href_,
    html_,
    id_,
    img_,
    lang_,
    li_,
    link_,
    main_,
    meta_,
    name_,
    nav_,
    ol_,
    p_,
    pre_,
    rel_,
    renderText,
    script_,
    span_,
    src_,
    style_,
    sup_,
    table_,
    target_,
    tbody_,
    td_,
    th_,
    thead_,
    title_,
    toHtml,
    toHtmlRaw,
    tr_,
    type_,
    ul_,
    width_,
  )
import Lucid.Base (hoistHtmlT, makeAttributes)
import Network.URI
  ( uriAuthority,
    uriPath,
    uriScheme,
  )
import Network.URI qualified as N
import Relude
  ( Bool (False, True),
    ByteString,
    Char,
    Either (Left, Right),
    FilePath,
    IO,
    Identity,
    Int,
    Map,
    Maybe (Just, Nothing),
    ReaderT,
    String,
    Text,
    Type,
    Word8,
    all,
    any,
    ask,
    break,
    catMaybes,
    comparing,
    concat,
    concatMap,
    decodeUtf8,
    divMod,
    drop,
    dropWhile,
    elem,
    error,
    filter,
    flip,
    foldMap',
    foldl',
    foldlM,
    foldr,
    forM_,
    fromIntegral,
    fromMaybe,
    fst,
    id,
    inits,
    intersperse,
    isJust,
    isPrefixOf,
    length,
    listToMaybe,
    map,
    mapMaybe,
    max,
    maxBound,
    maybe,
    maybeAt,
    maybeToList,
    mempty,
    negate,
    not,
    notElem,
    null,
    on,
    otherwise,
    pure,
    replicate,
    reverse,
    runReaderT,
    sequence_,
    show,
    snd,
    sort,
    sortBy,
    sortOn,
    swap,
    take,
    takeWhile,
    unless,
    when,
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
    (<=),
    (<>),
    (=<<),
    (==),
    (>),
    (>>=),
    (||),
  )
import Relude.Extra.Map (insert, keys, lookup, lookupDefault, toPairs)
import Skylighting qualified as Sky
import System.FilePath (dropExtension, normalise, takeDirectory, (</>))
import System.IO (utf8)
import System.OsPath qualified as P
import Text.Blaze.Html.Renderer.Text (renderHtml)

type HtmlWeaver :: Type -> Type
type HtmlWeaver a = HtmlT (ReaderT WeaveConf Identity) a

weaveObject :: Object -> HtmlWeaver ()
weaveObject object = do
  doctype_
  html_ [lang_ $ getDocLanguage object] $ do
    weaveConf <- ask
    head_ $ do
      meta_ [charset_ "utf-8"]
      meta_ [name_ "viewport", content_ "width=device-width, initial-scale=1.0"]
      title_ --
        . toHtml --
        . maybe "Untitled" getProseContents --
        $ getDocTitle weaveConf weaveConf.originObjectPath
      cssPath <- getRootRelativePath "css/default.css" --
      link_ [rel_ "stylesheet", href_ cssPath]

      when weaveConf.hasFavicon $ do
        faviconPath <- getRootRelativePath "favicon.png"
        link_ [rel_ "shortcut icon", type_ "image/png", href_ faviconPath]
      let onlyLocalImports'
            | Just htmlHead <- weaveConf.projectConf.htmlHead =
                htmlHead.onlyLocalImports
            | otherwise = False
      let fontsLink =
            T.intercalate
              ""
              $ ["https://fonts.googleapis.com/css2?display=swap"]
              <> map (\(name, weights) -> name <> weights) fonts
          fonts :: [(Text, Text)]
          fonts =
            [ ( "&family=Source+Code+Pro:ital",
                ",wght@0,200..900;1,200..900"
              ),
              ( "&family=Source+Sans+3:ital",
                ",wght@0,200..900;1,200..900"
              ),
              ( "&family=Source+Serif+4:ital,opsz",
                ",wght@0,8..60,200..900;1,8..60,200..900"
              )
            ]
          defaultGoogleFonts :: HtmlWeaver ()
          defaultGoogleFonts = do
            link_ [rel_ "preconnect", href_ "https://fonts.googleapis.com"]
            link_
              [ rel_ "preconnect",
                href_ "https://fonts.gstatic.com",
                crossorigin_ "anonymous"
              ]
            link_ [rel_ "stylesheet", href_ fontsLink]
      when (not onlyLocalImports') $ defaultGoogleFonts --

      --
      let defaultMathJaxSettings :: Text
          defaultMathJaxSettings =
            decodeUtf8
              @Text
              @ByteString
              $(embedFile "src/Lilac/Weave/defaultMathJaxSettings.js")
      when (not onlyLocalImports') $ script_ [] defaultMathJaxSettings

      let defaultMathJaxImport :: HtmlWeaver ()
          defaultMathJaxImport =
            script_
              [ id_ "MathJax-script",
                async_ "",
                src_ "https://cdn.jsdelivr.net/npm/mathjax@4/tex-mml-chtml.js"
              ]
              ("" :: Text)
      when (not onlyLocalImports') $ defaultMathJaxImport --

      --
      if
        | Just htmlHead <- weaveConf.projectConf.htmlHead,
          Just injectMe <- htmlHead.injection ->
            toHtmlRaw @Text injectMe
        | otherwise -> pure ()
    body_ $ do
      let lciCellPairs = sortFootnoteCells object
      weaveNavbar
      weaveAllTocs lciCellPairs
      weaveMain object.orgDoc.meta lciCellPairs
      weaveHeadingAncestry lciCellPairs
      jsPath <- getRootRelativePath "js/lilac.js" --
      script_
        [ id_ "lilac-fe-script",
          src_ jsPath
        ]
        ("" :: Text)

getDocLanguage :: Object -> Text
getDocLanguage object = case T.strip <$> lookup "language" object.orgDoc.meta of
  Just lang | not (T.null lang) -> lang
  _ -> "en"

sortFootnoteCells :: Object -> [(LCI, Cell)]
sortFootnoteCells object =
  beforeFootnotes
    <> sortedFootnotes
    <> afterFootnotes
  where
    lciCellPairs = zip (map LCI [0 :: Int ..]) object.orgDoc.cells
    beforeFootnotes = takeWhile (not . isFootnote) lciCellPairs
    afterFootnotes =
      dropWhile isFootnote
        $ dropWhile (not . isFootnote) lciCellPairs
    sortedFootnotes =
      sortOn (\(_, cell) -> getFootnoteNumber cell)
        $ takeWhile isFootnote
        $ dropWhile (not . isFootnote) lciCellPairs
    getFootnoteNumber cell --
      | (CFootnote footnote) <- cell,
        Just (n, _) <- lookup footnote.name object.orgDoc.footnoteRefs =
          n
      | otherwise = maxBound :: Int
    isFootnote :: (LCI, Cell) -> Bool
    isFootnote (_, cell) = case cell of
      CFootnote {} -> True
      _ -> False

weaveCell :: (LCI, Cell) -> HtmlWeaver ()
weaveCell (lci, cell) = case cell of
  CHeading heading -> weaveHeading lci heading
  CListItem listMarkers -> sequence_ $ map weaveListMarker listMarkers
  CParagraph prose -> p_ [] $ wrapWith lci $ weaveProse prose
  CBlock block
    | isHiddenIndexBlock block -> pure () --
    | otherwise -> weaveBlock lci block
  CRichBlock richBlock -> weaveRichBlock lci richBlock
  CMathFragment mathFragment -> weaveMathFragmentStandalone lci mathFragment
  CFigure figure -> weaveFigure lci figure
  CTable table -> weaveTable lci table
  CFootnote footnote -> weaveFootnote lci footnote
  CGlossaryTerm glossaryTerm -> weaveGlossaryTerm lci glossaryTerm
  CCommand cmd -> case cmd of
    PrintBibliography -> weaveBibliography lci
    PrintGlossary isGlobal -> weaveGlossary isGlobal

isHiddenIndexBlock :: Block -> Bool
isHiddenIndexBlock block =
  (lookup "name" block.meta, lookup "hidden" block.meta)
    == (Just "index", Just "true")

toSafeHtmlId :: Text -> Text
toSafeHtmlId = T.map onlyKeepSomeChars
  where
    onlyKeepSomeChars c
      | isAsciiLower c || isAsciiUpper c = c
      | isDigit c = c
      | T.elem c "-_:." = c
      | otherwise = '-'

weaveDocMeta :: M.Map Text Text -> HtmlWeaver ()
weaveDocMeta m = do
  weaveConf <- ask
  let title =
        fromMaybe (plainProse "") --
          $ getDocTitle weaveConf weaveConf.originObjectPath
  h1_ [id_ "top"] $ weaveProse title --
  f "subtitle" $ p_ [class_ "doc-meta-subtitle"]
  hr_ [class_ "title-underline"]
  f "author" $ p_ [class_ "doc-meta-author"]
  f "date" $ p_ [class_ "doc-meta-date"]
  where
    f k element = case lookup k m of
      Nothing -> pure ()
      Just x -> element . weaveProse $ titleProse x --

titleProse :: Text -> Prose
titleProse title = case parseTitle title of
  Right prose -> prose
  Left _ -> plainProse title

getDocTitle :: WeaveConf -> GPath -> Maybe Prose
getDocTitle weaveConf path
  | Just obj <- lookup path weaveConf.archive.objects,
    Just title <- lookup "title" obj.orgDoc.meta =
      Just $ titleProse title
  | Just (docName, _) <- getRootRelativeOrgDocLink weaveConf path =
      Just $ plainProse docName --
  | otherwise = Nothing

plainProse :: Text -> Prose
plainProse t = Prose [PTokenStyledText StyledText {body = t, style = styleMaskFrom []}]

weaveHeading :: LCI -> Heading -> HtmlWeaver ()
weaveHeading lci heading = do
  when (heading.section /= [1]) $ toHtmlRaw @Text "</div>" --
  let containerId = "heading-container-" <> linkAnchor
  toHtmlRaw
    $ "<div id=\""
    <> containerId
    <> "\" class=\"heading-container\">" --
  hN [id_ linkAnchor] $ do
    wrapWith lci $ do
      forM_ (zip [0 :: Int ..] runs) $ \case
        (i, Left pTokens) -> do
          a_ [href_ $ "#" <> linkAnchor] $ do
            when (i == 0) $ do
              toHtml $ getSectionNumber heading --
              toHtmlRaw ("&ensp;" :: Text)
            weaveProse $ Prose pTokens --
        (_, Right link) -> weavePToken link --
  where
    runs = case splitAtLinks heading.body.unProse of
      runs'@(Left _ : _) -> runs'
      runs' -> Left [] : runs' --
    splitAtLinks :: [PToken] -> [Either [PToken] PToken]
    splitAtLinks = foldr f []
      where
        f pToken@(PTokenLink {}) acc = Right pToken : acc
        f pToken (Left pTokens : acc) = Left (pToken : pTokens) : acc
        f pToken acc = Left [pToken] : acc
    hN = case heading.level of
      1 -> h2_ --
      2 -> h3_
      3 -> h4_
      4 -> h5_
      _ -> h6_
    linkAnchor = getLinkAnchor Nothing $ CHeading heading

getLinkAnchor :: Maybe LCI -> Cell -> Text
getLinkAnchor maybeLCI = \case
  CHeading heading ->
    T.intercalate
      "-"
      [ "h",
        getSectionNumber heading, --
        toSafeHtmlId $ getHeadingText heading --
      ]
  CListItem {} -> ""
  CParagraph {} -> case maybeLCI of
    Just lci -> "c-" <> T.show lci.unLCI --
    Nothing -> ""
  CBlock block
    | Just name <- lookup "name" block.meta ->
        "b-" <> encodeHtmlIdPart name
    | Just anonBlockNum <- lookup "__anon_block_number" block.meta ->
        "ba-" <> anonBlockNum
    | otherwise -> error "getLinkAnchor: block has no name and no number" --
  CRichBlock richBlock
    | Just name <- lookup "name" richBlock.meta ->
        "rb-" <> encodeHtmlIdPart name
    | Just anonRichBlockNum <- lookup "__anon_rich_block_number" richBlock.meta ->
        "rba-" <> anonRichBlockNum
    | otherwise -> error "getLinkAnchor: rich block has no name and no number"
  CMathFragment mathFragment
    | Just name <- lookup "name" mathFragment.meta,
      Just eqNum <- lookup "__equation_number" mathFragment.meta ->
        "eq-" <> eqNum <> "-" <> encodeHtmlIdPart name
    | Just eqNum <- lookup "__equation_number" mathFragment.meta ->
        "eq-" <> eqNum
    | Just name <- lookup "name" mathFragment.meta ->
        "eqn-" <> encodeHtmlIdPart name --
    | Just eqNum <- lookup "__equation_anon_number" mathFragment.meta ->
        "eqa-" <> eqNum
    | otherwise -> error "getLinkAnchor: equation has no name and no number"
  CFigure figure
    | Just name <- lookup "name" figure.meta,
      Just figureNum <- lookup "__figure_number" figure.meta ->
        "fig-" <> figureNum <> "-" <> encodeHtmlIdPart name
    | Just figureNum <- lookup "__figure_number" figure.meta ->
        "fig-" <> figureNum
    | otherwise -> error "getLinkAnchor: figure has no number"
  CTable table
    | Just name <- lookup "name" table.meta,
      Just tableNum <- lookup "__table_number" table.meta ->
        "tbl-" <> tableNum <> "-" <> encodeHtmlIdPart name
    | Just tableNum <- lookup "__table_number" table.meta ->
        "tbl-" <> tableNum
    | otherwise -> error "getLinkAnchor: table has no number"
  CFootnote footnote -> getFootnoteAnchor footnote.name
  CGlossaryTerm glossaryTerm -> case maybeLCI of
    Just lci ->
      let ref =
            "glossary-"
              <> "c-"
              <> T.show lci.unLCI
              <> "-"
              <> toSafeHtmlId
                (CP.toText @Prose . stripLinks $ withoutFootnoteLinks glossaryTerm.term)
       in toSafeHtmlId ref
    Nothing -> ""
  CCommand {} -> ""

encodeHtmlIdPart :: Text -> Text
encodeHtmlIdPart = T.concatMap encodeChar
  where
    encodeChar c
      | isAsciiLower c || isAsciiUpper c || isDigit c = T.singleton c
      | T.elem c "-.:" = T.singleton c
      | otherwise =
          T.concat . map escapeByte . BS.unpack . TE.encodeUtf8 $ T.singleton c --
    escapeByte :: Word8 -> Text
    escapeByte byte =
      let (high, low) = byte `divMod` 16
       in T.pack ['_', hexDigit high, hexDigit low]
    hexDigit :: Word8 -> Char
    hexDigit n = T.index "0123456789ABCDEF" $ fromIntegral n

getFootnoteAnchor :: Text -> Text
getFootnoteAnchor name = "footnote-" <> encodeHtmlIdPart name

getLineLabelAnchor :: Text -> Text
getLineLabelAnchor name
  | Just inner <- T.stripPrefix "(" name >>= T.stripSuffix ")" =
      "ll--" <> encodeHtmlIdPart inner <> "-"
  | otherwise = error $ "getLineLabelAnchor: no parentheses in " <> name

getBibRefAnchor :: Text -> Text
getBibRefAnchor key = "ref-" <> encodeHtmlIdPart key

getChildLinkId :: Text -> Text -> Int -> Text
getChildLinkId parentAnchor childAnchor occurrence
  | occurrence > 1 = linkId <> "~" <> show occurrence
  | otherwise = linkId
  where
    linkId = "lb-" <> parentAnchor <> "~" <> childAnchor

qualifyChildAnchor :: GPath -> GPath -> Text -> Text
qualifyChildAnchor parentPath childPath childAnchor
  | parentPath == childPath = childAnchor
  | otherwise =
      encodeHtmlIdPart (T.pack . dropExtension $ decodeGPath childPath)
        <> "~"
        <> childAnchor

getChildLinkAnchor :: WeaveConf -> LinkTarget -> Text
getChildLinkAnchor weaveConf = \case
  LinkTargetOid linkOid
    | Just gci <- lookup linkOid weaveConf.archive.symbols,
      Just (_, cell) <- gciToObjCell weaveConf.archive gci,
      Just childPath <- gciToObjPath weaveConf.archive gci ->
        qualifyChildAnchor weaveConf.originObjectPath childPath
          $ getLinkAnchor Nothing cell
  _ -> ""

findDuplicateHtmlIds :: Text -> [Text]
findDuplicateHtmlIds html =
  M.keys
    . M.filter (> 1)
    . M.fromListWith (+)
    . map (\(_, rest) -> (getIdValue rest, 1 :: Int))
    $ T.breakOnAll htmlIdStart html
  where
    getIdValue = T.takeWhile (/= '"') . T.drop (T.length htmlIdStart)

lciAttrs :: LCI -> [Attributes]
lciAttrs lci = [id_ ("c-" <> T.show lci.unLCI), class_ "cell-idx"]

wrapWith :: LCI -> HtmlWeaver () -> HtmlWeaver ()
wrapWith lci wrapMe = do
  span_ (lciAttrs lci) $ do
    wrapMe

wrapWithDiv :: LCI -> HtmlWeaver () -> HtmlWeaver ()
wrapWithDiv lci wrapMe = do
  div_ (lciAttrs lci) $ do
    wrapMe

weaveProse :: Prose -> HtmlWeaver ()
weaveProse prose = sequence_ $ map weavePToken prose.unProse

weavePToken :: PToken -> HtmlWeaver ()
weavePToken = \case
  PTokenStyledText styledText -> weaveStyledText styledText
  PTokenLink link linkNumber -> case link.target of
    LinkTargetFootnote {} -> do
      sup_ [class_ "footnote-link"] $ do
        weaveLink Nothing link linkNumber
    _ -> weaveLink Nothing link linkNumber
  PTokenMathFragment mathFragment -> weaveMathFragmentInline mathFragment
  PTokenCitation n -> weaveCitation n
  PTokenDivStart t -> toHtmlRaw ("<div class=\"csl-" <> t <> "\">" :: Text)
  PTokenDivEnd -> toHtmlRaw ("</div>" :: Text)

isExternalLink :: LinkTarget -> Bool
isExternalLink = \case
  LinkTargetFilePath path -> not . T.isSuffixOf ".html" $ T.pack path
  LinkTargetURI uri
    | "" <- uri.uriScheme,
      Nothing <- uri.uriAuthority,
      "#ref-" `isPrefixOf` uri.uriPath ->
        False
    | otherwise -> True
  _ -> False

weaveStyledText :: StyledText -> HtmlWeaver ()
weaveStyledText styledText = do
  weaveConf <- ask
  let b = toHtmlRaw $ T.intercalate "<br>" parts
      parts =
        map
          (\x -> renderAsText weaveConf $ toHtml x)
          $ T.splitOn "\n" styledText.body
  if styles == []
    then b
    else span_ [class_ $ T.unwords styles] b
  where
    styles = map (T.toLower . T.show) $ maskToStyles styledText.style

weaveListMarker :: ListMarker -> HtmlWeaver ()
weaveListMarker =
  toHtmlRaw . \case
    LOrderedStart -> "<ol>" :: Text
    LOrderedEnd -> "</ol>"
    LUnorderedStart -> "<ul>"
    LUnorderedEnd -> "</ul>"
    LItemStart -> "<li>"
    LItemEnd -> "</li>"
    LGlossaryGroupStart -> "<dl>"
    LGlossaryGroupEnd -> "</dl>"
    LGlossaryItemStart -> "" --
    LGlossaryItemEnd -> "</dd></div>" --

weaveBlock :: LCI -> Block -> HtmlWeaver ()
weaveBlock lci block = do
  wrapWithDiv lci $ do
    let blockType = fromMaybe "" $ lookup "__block_type" block.meta
    div_ [class_ $ "block-container " <> blockType, id_ linkAnchor] $ do
      div_ [class_ "block-controls"] $ do
        --
        button_
          [ class_ "toggle-block-meta-other",
            data_ "action" "toggle-block-meta-other",
            makeAttributes "aria-label" "Other metadata", --
            makeAttributes "aria-expanded" "false"
          ]
          $ pure ()
        a_ [href_ $ "#" <> linkAnchor] $ do
          toHtmlRaw ("&#x1F517;" :: String)
      weaveImportantMetadata block --
      let (rawBorder, bodyBorder)
            | Nothing <- lookup "name" block.meta,
              Nothing <- lookup "tangle" block.meta =
                case lookup "collapsed" block.meta of
                  Just "true" -> (" top-rounded", " anonymous bottom-rounded")
                  _ -> (" top-rounded", " anonymous fully-rounded") --
            | otherwise = ("", "")
      div_ [class_ $ "block-meta-other hidden" <> rawBorder] $ do
        weaveBlockAncestry block
        --
        p_ [] $ do
          toHtml @Text "Other metadata key/value pairs:"
        ul_ [] $ do
          sequence_
            . map weaveBlockMeta
            . filter (\(k, _) -> k `notElem` ["name", "tangle"])
            $ M.toList block.meta
      weaveInlineBlockControls block --
      weaveBlockBody block bodyBorder
  where
    linkAnchor = getLinkAnchor Nothing $ CBlock block

weaveImportantMetadata :: Block -> HtmlWeaver ()
weaveImportantMetadata block
  | Nothing <- lookup "name" block.meta,
    Nothing <- lookup "tangle" block.meta =
      pure ()
  | otherwise = do
      div_ [class_ "block-meta"] $ do
        if
          | Just name <- lookup "name" block.meta,
            Just path <- lookup "tangle" block.meta -> do
              code_ $ toHtml name
              br_ []
              code_ $ do
                span_ [class_ "bold"] $ do
                  toHtmlRaw @Text "&#x1F3AF; " --
                  toHtml path
          | Just name <- lookup "name" block.meta -> do
              code_ $ toHtml name
          | Just path <- lookup "tangle" block.meta -> do
              code_ $ do
                span_ [class_ "bold"] $ do
                  toHtmlRaw @Text "&#x1F3AF; "
                  toHtml path

weaveInlineBlockControls :: Block -> HtmlWeaver ()
weaveInlineBlockControls block
  | Just "true" <- lookup "collapsed" block.meta = do
      let border
            | Nothing <- lookup "name" block.meta,
              Nothing <- lookup "tangle" block.meta =
                " fully-rounded"
            | otherwise = " bottom-rounded"
      div_ [class_ $ "block-controls-inline" <> border] $ do
        --
        button_
          [ class_ "toggle-block-body",
            data_ "action" "toggle-block-body",
            makeAttributes "aria-expanded" "false" --
          ]
          $ pure ()
  | otherwise = pure ()

weaveBlockBody :: Block -> Text -> HtmlWeaver ()
weaveBlockBody block bodyBorder = do
  let maybeCollapsed
        | Just "true" <-
            lookup "collapsed" block.meta =
            " collapsed collapsible" --
        | otherwise = ""
  pre_ [class_ $ "block-body" <> bodyBorder <> maybeCollapsed] $ do
    weaveConf <- ask
    let bodyText = getBlockContentsWithoutLinks block.body
        colorizedBody =
          renderAsText weaveConf $ case lookup "__src_language" block.meta of --
            Just lang -> colorizeText lang bodyText
            Nothing -> weavePlainText bodyText --
        getLink = \case
          BTokenLinkTarget lt ->
            let styledName = case lt of
                  LinkTargetOid (LinkOid _oid n) ->
                    [ StyledText
                        { body = n,
                          style = styleMaskFrom []
                        }
                    ]
                  _ -> []
             in Just
                  $ Link
                    { target = lt,
                      name = styledName
                    }
          BTokenString {} -> Nothing
          BTokenPadding {} -> Nothing
        links = catMaybes $ map getLink block.body
    toHtmlRaw =<< spliceLinks colorizedBody links block

getBlockContentsWithoutLinks :: [BToken] -> Text
getBlockContentsWithoutLinks = T.concat . map bTokenToText
  where
    bTokenToText :: BToken -> Text
    bTokenToText = \case
      BTokenString text -> text
      BTokenPadding -> "" --
      BTokenLinkTarget (LinkTargetOid _) -> "\NUL"
      BTokenLinkTarget (LinkTargetLineLabel _) -> "\NUL"
      BTokenLinkTarget {} -> ""

weaveBlockAncestry :: Block -> HtmlWeaver ()
weaveBlockAncestry block = case lookup "name" block.meta of
  Nothing -> pure () --
  Just name -> do
    weaveConf <- ask
    let archive = weaveConf.archive
        selfLinkOid = LinkOid block.parentOid name
        parentGCIs = do
          selfGCI <- lookup selfLinkOid archive.symbols
          lookup selfGCI archive.ancestry
        parents =
          sortOn getName
            . mapMaybe f
            . M.toList
            . M.fromListWith (+) --
            . map (,1)
            $ fromMaybe [] parentGCIs
        f :: (GCI, Int) -> Maybe (GCI, Int, GPath, Block, Prose)
        f (parentGCI, numLinks) = do
          (_, cell) <- gciToObjCell archive parentGCI
          parentBlock <-
            case cell of
              CBlock b -> Just b
              _ -> Nothing
          (offset, path) <- IntMap.lookupLE parentGCI.unGCI archive.offsets
          prose <- gciToName archive offset parentGCI
          pure (parentGCI, numLinks, path, parentBlock, prose)
        getName :: (GCI, Int, GPath, Block, Prose) -> Text
        getName (_, _, _, b, _) =
          T.toLower
            . fromMaybe (fromMaybe "" $ lookup "tangle" b.meta) --
            $ lookup "name" b.meta
    when (not $ null parents) $ do
      p_ [] $ do
        toHtml @Text "Used by "
        sequence_
          $ intersperse (toHtml @Text ", ")
          $ map (weaveParentBlock block) parents
        toHtml @Text "."

weaveParentBlock ::
  Block ->
  (GCI, Int, GPath, Block, Prose) ->
  HtmlWeaver ()
weaveParentBlock childBlock (gci, numLinks, objPath, _, name) = do
  weaveConf <- ask
  case getLinkToGCI weaveConf gci of
    Nothing -> pure ()
    Just (docName, linkAnchor, _) -> do
      let (pagePath, parentAnchor) = T.breakOnEnd "#" linkAnchor --
          childAnchor =
            qualifyChildAnchor objPath weaveConf.originObjectPath --
              . getLinkAnchor Nothing
              $ CBlock childBlock
          isElsewhere = objPath /= weaveConf.originObjectPath
          linkTo :: Int -> HtmlWeaver () -> HtmlWeaver ()
          linkTo occurrence =
            a_
              [ href_
                  $ (if isElsewhere then pagePath else "#")
                  <> getChildLinkId parentAnchor childAnchor occurrence, --
                class_ "internal-link"
              ]
      when isElsewhere $ do
        toHtml docName
        toHtml @Text "→"
      linkTo 1 $ weaveProse name
      when (numLinks > 1) $ do
        toHtml @Text " (" --
        sequence_
          $ intersperse (toHtml @Text ", ")
          $ map (\n -> linkTo n . toHtml $ T.show n) [1 .. numLinks]
        toHtml @Text ")"

getLinkToGCI :: WeaveConf -> GCI -> Maybe (Text, Text, Prose)
getLinkToGCI weaveConf gci
  | Just (offset, gpath) <-
      IntMap.lookupLE gci.unGCI weaveConf.archive.offsets,
    Just (_, cell) <- gciToObjCell weaveConf.archive gci,
    Just cellName <- gciToName weaveConf.archive offset gci =
      let lci = LCI $ gci.unGCI - offset
       in if gpath == weaveConf.originObjectPath
            then do
              let linkAnchor = getLinkAnchor (Just lci) cell
              Just ("", linkAnchor, cellName)
            else do
              (linkAnchor, docName) <-
                getRootRelativeOrgDocCellLink weaveConf gpath lci cell
              Just (docName, linkAnchor, cellName)
  | otherwise = Nothing

weaveBlockMeta :: (Text, Text) -> HtmlWeaver ()
weaveBlockMeta (k, v) = do
  li_ [] $ do
    p_ [] $ do
      span_ [class_ "code"] $ do
        toHtml k
      toHtmlRaw @Text " = "
      span_ [class_ "code"] $ do
        toHtml v

colorizeText :: Text -> Text -> HtmlWeaver ()
colorizeText lang txt
  | Just syntax <- Sky.lookupSyntax targetLang Sky.defaultSyntaxMap,
    Just lines <-
      foldMap' Just
        $ Sky.tokenize defaultTokeniserConfig syntax txt =
      toHtmlRaw
        . Text.Blaze.Html.Renderer.Text.renderHtml
        $ Sky.formatHtmlInline Sky.defaultFormatOpts lines
  | otherwise = weavePlainText txt --
  where
    targetLang
      | lowerLang `elem` ["emacs-lisp", "elisp"] = "lisp" --
      | lowerLang `elem` ["gitconfig", "desktop"] = "ini" --
      | lowerLang `elem` orgmodeShells = "bash" --
      | lowerLang `elem` ["sqlite"] = "sql"
      | lowerLang `elem` ["beamer"] = "latex"
      | otherwise = lowerLang
    orgmodeShells :: [Text]
    orgmodeShells =
      [ "ash",
        "bash2",
        "dash",
        "dtksh",
        "es",
        "itcsh",
        "jcsh",
        "jsh",
        "ksh",
        "ksh88",
        "mksh",
        "oash",
        "pdksh",
        "posix",
        "screen",
        "shell",
        "wksh",
        "wsh"
      ]
    lowerLang = T.toLower lang --
    defaultTokeniserConfig = Sky.TokenizerConfig Sky.defaultSyntaxMap False

weavePlainText :: Text -> HtmlWeaver ()
weavePlainText =
  code_
    . sequence_
    . intersperse (toHtmlRaw @Text "\NUL") --
    . map toHtml
    . T.splitOn "\NUL"

spliceLinks :: Text -> [Link] -> Block -> HtmlWeaver Text
spliceLinks colorized links block = do
  weaveConf <- ask
  let colorizedStrs = T.splitOn "\NUL" colorized
      f :: ([Text], [Link], [Text]) -> Text -> ([Text], [Link], [Text])
      f (acc, [], seen) colorizedStr = (colorizedStr : acc, [], seen)
      f (acc, link : links', seen) colorizedStr =
        let childAnchor = getChildLinkAnchor weaveConf link.target
            occurrence = 1 + length (filter (== childAnchor) seen) --
         in ( colorizedStr
                : (renderAsText weaveConf $ weaveLink (Just (block, occurrence)) link (-1))
                : acc,
              links',
              childAnchor : seen
            )
      firstOf3 :: ([Text], [Link], [Text]) -> [Text]
      firstOf3 (x, _, _) = x
  pure
    . T.intercalate ""
    . reverse
    . firstOf3
    . foldl' f (take 1 colorizedStrs, links, [])
    $ drop 1 colorizedStrs

weaveRichBlock :: LCI -> RichBlock -> HtmlWeaver ()
weaveRichBlock lci richBlock = case richBlock.marker of
  RBStart -> do
    let linkAnchor = getLinkAnchor Nothing $ CRichBlock richBlock
        richBlockType :: Text
        richBlockType = case lookup "__rich_block_type" richBlock.meta of
          Nothing -> "Note"
          Just word -> T.toTitle word
        recognizedRichBlockType = richBlockType `elem` ["Note", "Warning"]
        openingDivs :: Text
        openingDivs =
          T.concat
            [ "<div id=\"c-",
              T.show lci.unLCI,
              "\" class=\"cell-idx\">",
              "<div id=\"",
              linkAnchor,
              "\" class=\"rich-block-container ",
              fromMaybe "" $ lookup "__rich_block_type" richBlock.meta,
              if recognizedRichBlockType then "" else " unrecognized-rich-block-type",
              "\">"
            ]
    toHtmlRaw openingDivs
    div_ [class_ "rich-block-meta"] $ do
      a_ [href_ $ "#" <> linkAnchor] $ do
        span_ [class_ "rich-block-title"] $ do
          toHtml richBlockType
    toHtmlRaw @Text "<div class=\"rich-block-body\">"
  RBEnd -> toHtmlRaw @Text "</div></div></div>"

weaveLink :: Maybe (Block, Int) -> Link -> Int -> HtmlWeaver ()
weaveLink maybeParent link linkNumber = do
  weaveConf <- ask
  wovenLinkTarget <- case link.target of
    LinkTargetFilePath path -> weaveFileLinkTarget path --
    _ -> weaveLinkTarget (isJust maybeParent) link.target
  linkDisplayName <- weaveLinkDisplayName link
  let attrs =
        [href_ wovenLinkTarget]
          <> linkCategory wovenLinkTarget
          <> linkId
      --
      linkId =
        case link.target of
          LinkTargetLineLabel lineLabel ->
            if isJust maybeParent
              then [id_ $ getLineLabelAnchor lineLabel.name] --
              else proseLinkId
          _ -> case maybeParent of
            Just (parentBlock, occurrence) ->
              let parentBlockId = getLinkAnchor Nothing $ CBlock parentBlock
                  childBlockId = getChildLinkAnchor weaveConf link.target
               in [id_ $ getChildLinkId parentBlockId childBlockId occurrence]
            Nothing -> proseLinkId
      proseLinkId
        | linkNumber < 0 = [] --
        | otherwise = [id_ $ "linkNumber-" <> show linkNumber]
  a_
    attrs
    $ sequence_
    $ map weaveStyledText linkDisplayName
  if
    | LinkTargetLineLabel _ <- link.target,
      Just _ <- maybeParent -> do
        toHtml (" " :: Text)
        embedPreciseBacklinks weaveConf link.target
    | otherwise -> pure ()
  where
    linkCategory target
      | isExternalLink link.target =
          [ class_ "external-link"
          ]
      | "#ref-" `T.isPrefixOf` target = [] --
      | otherwise = [class_ "internal-link"]

weaveLinkTarget :: Bool -> LinkTarget -> HtmlWeaver T.Text
weaveLinkTarget insideBlock linkTarget = do
  weaveConf <- ask
  case linkTarget of
    LinkTargetOid linkOid -> weaveLinkTargetLinkOid linkOid
    LinkTargetLineLabel linkOid
      | True <- insideBlock -> do
          pure internalLineLabelTarget --
      | Just originObj <-
          lookup weaveConf.originObjectPath weaveConf.archive.objects,
        originObj.orgDoc.oid == linkOid.oid ->
          pure internalLineLabelTarget --
      | Just gci <- lookup linkOid weaveConf.archive.symbols,
        Just objPath <- gciToObjPath weaveConf.archive gci ->
          pure
            $ getExternalRelPath weaveConf linkOid objPath
            <> internalLineLabelTarget --
      | otherwise -> pure $ showBrokenLink linkOid
      where
        internalLineLabelTarget =
          "#" <> getLineLabelAnchor linkOid.name --
    LinkTargetFootnote name -> pure $ "#" <> getFootnoteAnchor name --
    LinkTargetFilePath path -> pure $ escapeUrlPath path --
    LinkTargetURI uri -> pure . T.pack $ N.uriToString id uri ""

weaveFileLinkTarget :: FilePath -> HtmlWeaver T.Text
weaveFileLinkTarget path = do
  weaveConf <- ask
  let objDir = takeDirectory $ decodeGPath weaveConf.originObjectPath
      repoPath = normalise $ objDir </> path
  case weaveConf.projectConf.repoFilePrefix of
    Just prefix
      | not $ T.isSuffixOf ".html" (T.pack path) -> --
          pure
            $ prefix
            <> escapeUrlPath repoPath --
    _ -> weaveLinkTarget False (LinkTargetFilePath path)

escapeUrlPath :: FilePath -> Text
escapeUrlPath = T.pack . N.escapeURIString isPathChar
  where
    isPathChar c = N.isUnreserved c || c `elem` ("/!$&'()*+,;=@" :: String)

weaveLinkTargetLinkOid :: LinkOid -> HtmlWeaver T.Text
weaveLinkTargetLinkOid linkOid = do
  weaveConf <- ask
  if
    | Just gci <- lookup linkOid weaveConf.archive.symbols,
      gci.unGCI < 0,
      Just objPath <- gciToObjPath weaveConf.archive gci ->
        pure
          $ if objPath == weaveConf.originObjectPath
            then "#top"
            else getExternalRelPath weaveConf linkOid objPath
    | Just gci <- lookup linkOid weaveConf.archive.symbols,
      Just (docName, linkAnchor, _) <- getLinkToGCI weaveConf gci ->
        if docName == "" --
          then pure $ "#" <> linkAnchor
          else pure linkAnchor
    | otherwise -> pure $ showBrokenLink linkOid

weaveLinkDisplayName :: Link -> HtmlWeaver [StyledText]
weaveLinkDisplayName link = do
  weaveConf <- ask
  let displayName =
        case link.target of
          LinkTargetLineLabel lineLabel
            | link.name /= [] -> link.name
            | Just gci <- lookup lineLabel weaveConf.archive.symbols,
              Just (obj, _) <- gciToObjCell weaveConf.archive gci,
              Just (num, _) <-
                lookup
                  lineLabel.name
                  obj.orgDoc.lineLabels ->
                if
                  | Just originObj <-
                      lookup
                        weaveConf.originObjectPath
                        weaveConf.archive.objects,
                    originObj /= obj,
                    Just (offset, _) <-
                      IntMap.lookupLE
                        gci.unGCI
                        weaveConf.archive.offsets,
                    Just prose <- gciToName weaveConf.archive offset gci ->
                      (extractStyledText prose) --
                        <> [stext " → " [], stext (T.show num) [Bold]]
                  | otherwise ->
                      [stext (T.show num) [Bold]] --
            | otherwise ->
                [stext "weaveLink error (line label display name)" []]
          LinkTargetOid linkOid
            | T.null linkOid.name,
              [implicitName] <- link.name,
              implicitName.body == "id:" <> T.show linkOid.oid, --
              Just title <- getOidTitle linkOid ->
                map (addStyle implicitName.style) title
          _ -> link.name --
      getOidTitle :: LinkOid -> Maybe [StyledText]
      getOidTitle linkOid = do
        gci <- lookup linkOid weaveConf.archive.symbols
        if gci.unGCI < 0
          then do
            objPath <- gciToObjPath weaveConf.archive gci
            extractStyledText <$> getDocTitle weaveConf objPath --
          else case gciToObjCell weaveConf.archive gci of
            Just (_, CHeading heading) ->
              Just $ getHeadingStyledText heading --
            _ -> Nothing
      addStyle :: StyleMask -> StyledText -> StyledText
      addStyle mask styledText =
        StyledText
          { body = styledText.body,
            style = styleMaskFrom $ maskToStyles mask <> maskToStyles styledText.style
          }
      extractStyledText :: Prose -> [StyledText]
      extractStyledText prose = reverse $ foldl' f [] prose.unProse
        where
          f acc (PTokenStyledText styledText) = styledText : acc
          f acc _ = acc
  pure displayName

getExternalRelPath :: WeaveConf -> LinkOid -> GPath -> Text
getExternalRelPath weaveConf linkOid extPath
  | Just (_, docPath) <- getRootRelativeOrgDocLink weaveConf extPath = docPath
  | otherwise = showBrokenLink linkOid

showBrokenLink :: LinkOid -> Text
showBrokenLink linkOid = "#LILAC_BROKEN_LINK-" <> show linkOid

weaveFigure :: LCI -> Figure -> HtmlWeaver ()
weaveFigure lci figure = do
  wovenLinkTarget <- weaveLinkTarget False figure.link.target
  let captionPrefix =
        "Figure "
          <> lookupDefault "figure-number-error" "__figure_number" figure.meta
  figure_ [id_ linkAnchor] $ do
    figcaption_ [] $ do
      wrapWith lci $ do
        a_
          [ href_ $ "#" <> linkAnchor,
            class_ "self-link",
            class_ "caption-prefix"
          ]
          $ toHtml captionPrefix
        toHtml $ case figure.caption.unProse of
          [] -> "." :: Text
          _ -> ". " :: Text
        weaveProse figure.caption
    img_
      $ [ src_ wovenLinkTarget,
          class_ "figure-image"
        ]
      <> ( catMaybes
             $ map
               (\(attr, metaKey) -> attr <$> lookup metaKey figure.meta)
               [ (title_, "name")
               ]
         )
      <> sizeAttrs --
      <> altAttr --
  where
    sizes =
      [ (key, value)
      | key <- ["width", "height"],
        Just value <- [lookup key figure.meta]
      ]
    isPixels value = not (T.null value) && T.all isDigit value
    sizeAttrs =
      [ (if key == "width" then width_ else height_) value
      | (key, value) <- sizes,
        isPixels value
      ]
        <> case [key <> ": " <> value | (key, value) <- sizes, not $ isPixels value] of
          [] -> []
          styles -> [style_ $ T.intercalate "; " styles]
    linkAnchor = getLinkAnchor Nothing $ CFigure figure
    altText = getProseContents $ withoutFootnoteLinks figure.caption
    altAttr
      | T.null altText = []
      | otherwise = [alt_ altText]

figureImages :: GPath -> Object -> [(FilePath, FilePath)]
figureImages objPath obj =
  [ (normalise $ objDir </> path, normaliseTanglePath $ objDir </> path)
  | CFigure figure <- obj.orgDoc.cells,
    LinkTargetFilePath path <- [figure.link.target]
  ]
  where
    objDir = takeDirectory $ decodeGPath objPath

weaveMathFragmentStandalone :: LCI -> MathFragment -> HtmlWeaver ()
weaveMathFragmentStandalone lci mathFragment = do
  let (begMarker, endMarker)
        | Just _ <- lookup "__equation_number" mathFragment.meta =
            ("\\begin{equation}", "\\end{equation}")
        | otherwise = ("\\[", "\\]")
  p_ [id_ linkAnchor] $ do
    wrapWith lci $ do
      a_ [href_ $ "#" <> linkAnchor, class_ "self-link"] $ do
        begMarker <> toHtml mathFragment.body <> endMarker
  where
    linkAnchor = getLinkAnchor Nothing $ CMathFragment mathFragment

weaveMathFragmentInline :: MathFragment -> HtmlWeaver ()
weaveMathFragmentInline mathFragment =
  "\\(" <> toHtml mathFragment.body <> "\\)"

weaveTable :: LCI -> Table -> HtmlWeaver ()
weaveTable lci table = do
  --
  figure_ [id_ linkAnchor] $ do
    weaveTableCaption lci table linkAnchor
    --
    div_ [class_ "table-wrapper"] $ do
      table_ [] $ do
        weaveTableColumnGroups table
        weaveTableRows table
  where
    linkAnchor = getLinkAnchor Nothing $ CTable table

weaveTableCaption :: LCI -> Table -> Text -> HtmlWeaver ()
weaveTableCaption lci table linkAnchor = do
  figcaption_ [] $ do
    wrapWith lci $ do
      a_
        [ href_ $ "#" <> linkAnchor,
          class_ "self-link",
          class_ "caption-prefix"
        ]
        $ do
          let captionPrefix =
                "Table "
                  <> lookupDefault
                    "table-number-error"
                    "__table_number"
                    table.meta
          toHtml captionPrefix
      toHtml $ case table.caption.unProse of
        [] -> "." :: Text
        _ -> ". " :: Text
      weaveProse table.caption

weaveTableColumnGroups :: Table -> HtmlWeaver ()
weaveTableColumnGroups table = do
  forM_ (zip [1 :: Int ..] getColgroups) $ \(groupIdx, numCols) -> do
    colgroup_ [] $ do
      --
      forM_ [1 .. numCols] $ \colNum -> do
        let attrs
              | colNum == 1 && groupIdx > 1 =
                  [class_ "table-vertical-thick-line-colgroup"]
              | colNum > 1 =
                  [class_ "table-vertical-thin-line-col"]
              | otherwise = []
        col_ attrs
  where
    getColgroups :: [Int] --
    getColgroups =
      maybe
        [wovenCols]
        ( colgroupSizes --
            . padMarkers --
            . map tableCellText
            . getTableCellsFromRow table
        )
        getColgroupsRow
    wovenCols :: Int --
    wovenCols = getMaxCol table - getGridColOffset table
    padMarkers :: [Text] -> [Text]
    padMarkers markers =
      take wovenCols $ markers <> replicate (wovenCols - length markers) ""
    getColgroupsRow =
      listToMaybe --
        [ row
        | ((row, _col), prose) <- getFirstColumnCells table,
          tableCellText prose == "/"
        ]
    colgroupSizes :: [Text] -> [Int] --
    colgroupSizes markers =
      reverse . foldl' addColumn [] $ zip ("" : markers) markers
      where
        addColumn :: [Int] -> (Text, Text) -> [Int]
        addColumn sizes (markerBefore, marker) = case sizes of
          latest : rest
            | not $ startsGroup markerBefore marker -> latest + 1 : rest
          _ -> 1 : sizes
        startsGroup :: Text -> Text -> Bool
        startsGroup markerBefore marker =
          elem marker ["<", "<>"] || elem markerBefore [">", "<>"] --

getTableCellsFromRow :: Table -> Int -> [Prose]
getTableCellsFromRow table n =
  hideMarkingCharInFirstColumn
    . M.toList
    $ M.filterWithKey (\(row, _col) _ -> row == n) table.grid
  where
    hideMarkingCharInFirstColumn :: [((Int, Int), Prose)] -> [Prose]
    hideMarkingCharInFirstColumn = \case
      [] -> []
      (((_row, _col), prose) : cells)
        | prose == tableHorizontalLine -> [prose] --
        | hasMarkingColumn table -> map snd cells
        | otherwise -> prose : map snd cells

hasMarkingColumn :: Table -> Bool
hasMarkingColumn table =
  any isMarkingCell cells --
    && all (\cell -> isMarkingCell cell || isBlank cell) cells --
  where
    cells :: [((Int, Int), Prose)]
    cells = getFirstColumnCells table
    isMarkingCell :: ((Int, Int), Prose) -> Bool
    isMarkingCell = not . tableCellLacks markingChars
    isBlank :: ((Int, Int), Prose) -> Bool
    isBlank (_, prose) = null prose.unProse || prose == tableHorizontalLine

getFirstColumnCells :: Table -> [((Int, Int), Prose)]
getFirstColumnCells table =
  M.toList
    $ M.filterWithKey (\(_row, col) _ -> col == 1) table.grid

tableCellLacks :: [Char] -> ((Int, Int), Prose) -> Bool
tableCellLacks chars (_, prose) = case prose.unProse of
  [] -> True
  [PTokenStyledText styledText] ->
    notElem styledText.body $ map T.singleton chars
  _ -> True

getMaxRow :: Table -> Int
getMaxRow table = foldl' max 0 . map fst $ keys table.grid

getMaxCol :: Table -> Int
getMaxCol table = foldl' max 0 . map snd $ keys table.grid

tableCellText :: Prose -> Text
tableCellText prose = case prose.unProse of
  [PTokenStyledText styledText]
    | maskToStyles styledText.style == [] -> styledText.body
  _ -> ""

weaveTableRows :: Table -> HtmlWeaver ()
weaveTableRows table = do
  let (headRows, bodyRows) = splitTableHead table $ getWovenRows table
  unless (null headRows) $ weaveTableHead table headRows
  weaveTableBody table bodyRows

getWovenRows :: Table -> [Int]
getWovenRows table =
  filter isWoven [1 .. getMaxRow table]
  where
    isWoven row =
      notElem row invisibleRows && not (rowHasCookies row)
    invisibleRows =
      [ row
      | tableCell@((row, _col), _) <- getFirstColumnCells table,
        not (tableCellLacks "/" tableCell) --
          || ( hasMarkingColumn table
                 && not (tableCellLacks markingCharsInvisible tableCell)
             )
      ]
    rowHasCookies row =
      any isTableCookie $ getTableCellsFromRow table row

splitTableHead :: Table -> [Int] -> ([Int], [Int])
splitTableHead table rows
  | any (not . isLine) afterHead = (headRows, afterHead)
  | otherwise = ([], rowsAfterLeadingLines)
  where
    rowsAfterLeadingLines = dropWhile isLine rows
    (headRows, afterHead) = break isLine rowsAfterLeadingLines
    isLine row = getTableCellsFromRow table row == [tableHorizontalLine]

weaveTableHead :: Table -> [Int] -> HtmlWeaver ()
weaveTableHead table rows = do
  thead_ [] $ do
    forM_ rows $ \row -> do
      tr_ [] $ do
        forM_ (zip [1 ..] $ getTableCellsFromRow table row) $ \(colNum, prose) -> do
          th_ (getTextAlignAttrs table colNum) $ weaveProse prose

weaveTableBody :: Table -> [Int] -> HtmlWeaver ()
weaveTableBody table rows = do
  tbody_ [] $ do
    forM_ (map (getTableCellsFromRow table) rows) $ \row -> do
      case row of
        --
        [cell] | cell == tableHorizontalLine -> do
          tr_ [class_ "table-horizontal-line"] $ do
            forM_ [1 .. numCols] $ \_ -> do
              td_ [] $ toHtml @Text ""
        _ -> do
          tr_ [class_ "table-body-row"] $ do
            forM_ (zip [1 ..] row) $ \(colNum, prose) -> do
              let tdAttrs
                    --
                    | attrs@(_ : _) <- getTextAlignAttrs table colNum = attrs
                    --
                    | mostlyNumeric prose = [class_ "table-cell-numeric"]
                    | otherwise = []
              td_ tdAttrs $ weaveProse prose
  where
    numCols :: Int --
    numCols = getMaxCol table - getGridColOffset table
    mostlyNumeric :: Prose -> Bool
    mostlyNumeric prose =
      let rawText = T.concat $ map extractText prose.unProse
          extractText = \case
            PTokenStyledText styledText -> styledText.body
            _ -> ""
       in isNumericText rawText

getTextAlignAttrs :: Table -> Int -> [Attributes]
getTextAlignAttrs table colNum =
  case lookup (colNum + getGridColOffset table) table.textAlign of
    Just TextAlignLeft -> [class_ "table-cell-text-align-left"]
    Just TextAlignCenter -> [class_ "table-cell-text-align-center"]
    Just TextAlignRight -> [class_ "table-cell-text-align-right"]
    Nothing -> []

getGridColOffset :: Table -> Int
getGridColOffset table = if hasMarkingColumn table then 1 else 0

getRootRelativePath :: Text -> HtmlWeaver Text
getRootRelativePath path = do
  weaveConf <- ask
  let rootRelRaw =
        T.dropAround (== '/')
          . T.pack
          . decodeGPath
          $ weaveConf.rootRelativePrefix
      rootRelPrefix
        | rootRelRaw == "" = "/"
        | otherwise = "/" <> rootRelRaw <> "/"
  pure $ rootRelPrefix <> path

weaveFootnote :: LCI -> Footnote -> HtmlWeaver ()
weaveFootnote lci footnote = do
  weaveConf <- ask
  if
    | Just originObj <-
        lookup weaveConf.originObjectPath weaveConf.archive.objects,
      Just (footnoteNumber, referrerLCI) <-
        lookup footnote.name originObj.orgDoc.footnoteRefs -> do
        p_
          [ class_ "footnote-definition",
            id_ (getLinkAnchor (Just lci) (CFootnote footnote)) --
          ]
          $ do
            wrapWith lci $ do
              span_
                [class_ "footnote-number"]
                . toHtml
                $ T.show footnoteNumber
                <> ". "
              weaveProse footnote.body
              weaveFootnoteBacklink referrerLCI --
    | otherwise -> pure ()

weaveFootnoteBacklink :: LCI -> HtmlWeaver ()
weaveFootnoteBacklink lci = do
  weaveConf <- ask
  if
    | Just offset <-
        lookup weaveConf.originObjectPath
          . M.fromList
          . map swap
          $ IntMap.toList weaveConf.archive.offsets,
      Just (_, linkAnchor, name) <-
        getLinkToGCI weaveConf (GCI $ lci.unLCI + offset) -> do
        toHtml @Text " "
        a_ [href_ $ "#" <> linkAnchor, class_ "footnote-backlink"] $ do
          toHtml @Text "↑ "
          weaveProse name
    | otherwise -> pure ()

weaveGlossaryTerm :: LCI -> GlossaryTerm -> HtmlWeaver ()
weaveGlossaryTerm lci glossaryTerm = do
  let openingDiv :: Text --
      openingDiv =
        T.concat
          [ "<div id=\"",
            linkAnchor,
            "\" class=\"glossary-term cell-idx\">"
          ]
      cellId :: Text
      cellId = "c-" <> T.show lci.unLCI --
  toHtmlRaw openingDiv
  dt_ [id_ cellId] $ do
    weaveProse glossaryTerm.term
  toHtmlRaw @Text "<dd>"
  a_ [href_ $ "#" <> linkAnchor, class_ "glossary-term-anchor"] $ do
    toHtmlRaw @Text "&#x1F517;"
  weaveProse glossaryTerm.definition
  where
    linkAnchor = getLinkAnchor (Just lci) $ CGlossaryTerm glossaryTerm

renderAsText :: WeaveConf -> HtmlWeaver a -> Text
renderAsText weaveConf weaver =
  TL.toStrict
    . renderText
    $ hoistHtmlT (flip runReaderT weaveConf) weaver

proseToCslJsonText :: Prose -> CslJson Text
proseToCslJsonText prose = foldl' f CslEmpty prose.unProse
  where
    f :: CslJson Text -> PToken -> CslJson Text
    f acc pToken = case pToken of
      PTokenStyledText styledText ->
        let styles = maskToStyles styledText.style
            body = parseCslJson mempty styledText.body
         in acc <> applyStyles body styles
      PTokenLink link _ ->
        --
        let encoded = CslLink ("LILAC_LINK\NUL" <> unparseLink link) CslEmpty
         in acc <> encoded
      PTokenMathFragment mathFragment ->
        let encoded =
              --
              CslDiv
                ("LILAC_MATH_FRAGMENT\NUL" <> unparseMathFragment mathFragment)
                CslEmpty
         in acc <> encoded
      _ -> acc
    applyStyles :: CslJson Text -> [Style] -> CslJson Text
    applyStyles cslBody styles = foldl' applyStyle cslBody styles
    applyStyle :: CslJson Text -> Style -> CslJson Text
    applyStyle acc = \case
      Bold -> CslBold acc
      Italic -> CslItalic acc
      Underline -> CslUnderline acc
      --
      Verbatim -> CslDiv "LILAC_STYLE_VERBATIM\NUL" acc
      Code -> CslDiv "LILAC_STYLE_CODE\NUL" acc
      Smallcaps -> CslSmallCaps acc
      Subscript -> CslSub acc
      Superscript -> CslSup acc

proseToMaybeCslJsonText :: Prose -> Maybe (CslJson Text)
proseToMaybeCslJsonText prose =
  case proseToCslJsonText prose of
    CslEmpty -> Nothing
    cslJson -> Just cslJson

affixBeforeCite :: Prose -> Maybe (CslJson Text)
affixBeforeCite prose =
  (`CslConcat` CslText " ") <$> proseToMaybeCslJsonText (trimProse prose)

affixAfterCite :: Prose -> Maybe (CslJson Text)
affixAfterCite prose =
  (CslText " " `CslConcat`) <$> proseToMaybeCslJsonText (trimProse prose)

trimProse :: Prose -> Prose
trimProse prose =
  Prose
    . reverse
    . trimFirst T.stripEnd
    . reverse
    . trimFirst T.stripStart
    $ prose.unProse
  where
    trimFirst :: (Text -> Text) -> [PToken] -> [PToken]
    trimFirst strip = \case
      (PTokenStyledText styledText : rest)
        | T.null $ strip styledText.body -> trimFirst strip rest
        | otherwise ->
            PTokenStyledText
              StyledText
                { body = strip styledText.body,
                  style = styledText.style
                }
              : rest
      tokens -> tokens

citationToCiteprocCitation :: Citation -> CP.Citation (CslJson Text)
citationToCiteprocCitation citation =
  CP.Citation
    { CP.citationId = Nothing,
      CP.citationNoteNumber = citation.noteNumber,
      CP.citationPrefix = affixBeforeCite citation.prefix,
      CP.citationSuffix = affixAfterCite citation.suffix,
      CP.citationItems =
        concatMap (citeToCiteprocCitationItems sv) citation.cites,
      CP.citationResetPosition = False
    }
  where
    (sv, _) = citation.styleVariation --

citeToCiteprocCitationItems ::
  Maybe Text ->
  Cite ->
  [CP.CitationItem (CslJson Text)]
citeToCiteprocCitationItems sv cite =
  let citationItem =
        CP.CitationItem
          { CP.citationItemId = CP.ItemId cite.id,
            CP.citationItemLabel = term,
            CP.citationItemLocator = coord,
            CP.citationItemType = CP.NormalCite,
            CP.citationItemPrefix = affixBeforeCite cite.prefix,
            CP.citationItemSuffix = affixAfterCite cite.suffix,
            CP.citationItemData = Nothing
          }
   in if
        | Just "t" <- sv ->
            [ citationItem
                { CP.citationItemType = CP.AuthorOnly,
                  CP.citationItemSuffix = Nothing
                },
              citationItem
                { CP.citationItemType = CP.SuppressAuthor,
                  CP.citationItemPrefix = Nothing
                }
            ]
        | Just "na" <- sv ->
            [citationItem {CP.citationItemType = CP.SuppressAuthor}]
        | otherwise -> [citationItem]
  where
    (term, coord) = case cite.locator of
      Just (t, c) -> (Just t, Just c)
      Nothing -> (Nothing, Nothing)

cslJsonTextToProse :: CslJson Text -> Prose
cslJsonTextToProse cslJsonText = compressProse . Prose $ f [] cslJsonText
  where
    f :: [Style] -> CslJson Text -> [PToken]
    f s = \case
      CslEmpty -> []
      CslText t ->
        [ PTokenStyledText
            StyledText {body = t, style = styleMaskFrom s}
        ]
      CslConcat a CslEmpty -> f s a
      CslConcat (CslConcat a b) c -> f s (CslConcat a (CslConcat b c))
      CslConcat a b -> f s a <> f s b
      CslQuoted a -> f s a
      CslItalic a -> f (Italic : s) a
      CslNormal a -> f [] a
      CslBold a -> f (Bold : s) a
      CslUnderline a -> f (Underline : s) a
      CslNoDecoration a -> f (filter (/= Underline) s) a
      CslSmallCaps a -> f (Smallcaps : s) a
      CslBaseline a -> f (filter (`notElem` [Subscript, Superscript]) s) a
      CslSup a -> f (Superscript : s) a
      CslSub a -> f (Subscript : s) a
      CslNoCase a -> f s a --
      CslDiv t a
        | t == "LILAC_STYLE_CODE\NUL" -> f (Code : s) a
        | t == "LILAC_STYLE_VERBATIM\NUL" -> f (Verbatim : s) a
        | "LILAC_MATH_FRAGMENT\NUL" `T.isPrefixOf` t ->
            (CP.fromText (T.drop 20 t) :: Prose).unProse
        | otherwise -> [PTokenDivStart t] <> f s a <> [PTokenDivEnd]
      CslLink t a
        | "LILAC_LINK\NUL" `T.isPrefixOf` t ->
            (CP.fromText (T.drop 11 t) :: Prose).unProse
        | Just key <- T.stripPrefix "#ref-" t ->
            let uri =
                  N.URI
                    { N.uriScheme = "",
                      N.uriAuthority = Nothing,
                      N.uriPath = T.unpack $ "#" <> getBibRefAnchor key, --
                      N.uriQuery = "",
                      N.uriFragment = ""
                    }
                target = LinkTargetURI uri
                name = compressStyledText . getStyledText $ f s a
             in [PTokenLink Link {target = target, name = name} (-1)]
        | otherwise -> case (N.parseURI $ T.unpack t) of
            Nothing -> []
            Just uri ->
              let target = LinkTargetURI uri
                  name = compressStyledText . getStyledText $ f s a
               in [PTokenLink Link {target = target, name = name} (-1)]
    getStyledText [] = []
    getStyledText (pToken : rest) = case pToken of
      PTokenStyledText styledText -> styledText : getStyledText rest
      _ -> []

prepareCitations ::
  ProjectConf ->
  GPath ->
  Object ->
  ExternalFiles ->
  IO (CP.Result Prose)
prepareCitations projectConf objGPath object externalFiles = do
  bibPathsRelative <- makeRelativeToObjectPath objGPath object.orgDoc.bibPaths
  cslPathRelative <-
    listToMaybe
      <$> ( makeRelativeToObjectPath objGPath
              $ maybeToList object.orgDoc.cslPath
          )
  let finalCslPath
        | Just _ <- cslPathRelative = cslPathRelative
        | Just _ <- projectConf.citationStyle = projectConf.citationStyle
        | otherwise = Nothing
      bibRefsFromOrgDoc =
        filter neededByCitations
          . concat
          . catMaybes
          . map (\bp -> lookup bp externalFiles.bibs)
          $ projectConf.bibliography
          <> bibPathsRelative
      CP.Result citations bibliography warnings =
        f bibRefsFromOrgDoc finalCslPath
      resultWithProse =
        CP.Result
          { CP.resultCitations = map cslJsonTextToProse citations,
            CP.resultBibliography =
              map
                (\(k, cslJsonText) -> (k, cslJsonTextToProse cslJsonText))
                bibliography,
            CP.resultWarnings = warnings
          }
  pure resultWithProse
  where
    citeprocOptions =
      CP.CiteprocOptions
        { linkCitations = True,
          linkBibliography = True
        }
    blankResult :: CP.Result (CslJson Text)
    blankResult =
      CP.Result
        { CP.resultCitations = [],
          CP.resultBibliography = [],
          CP.resultWarnings = ["BLANK CITATION RESULT"]
        }
    f bibRefs finalCslPath
      | Just cslPath' <- finalCslPath,
        Just citeprocStyle <- lookup cslPath' externalFiles.csls =
          CP.citeproc
            citeprocOptions
            citeprocStyle
            Nothing
            bibRefs
            (map citationToCiteprocCitation object.orgDoc.citations)
      | otherwise = blankResult
    neededByCitations bibRef =
      let citeIds =
            concatMap
              (\c -> map (\cite -> cite.id) c.cites)
              object.orgDoc.citations
       in bibRef.referenceId.unItemId `elem` citeIds

citationWarnings :: Object -> CP.Result a -> [Text]
citationWarnings object result
  | null object.orgDoc.citations = []
  | otherwise = result.resultWarnings

weaveCitation :: Int -> HtmlWeaver ()
weaveCitation n = do
  weaveConf <- ask
  let result = weaveConf.citeprocResult
      citations = result.resultCitations
  case maybeAt n citations of
    Just prose -> span_ [class_ "citation"] $ weaveProse prose
    Nothing -> pure ()

weaveBibliography :: LCI -> HtmlWeaver ()
weaveBibliography lci = do
  weaveConf <- ask
  let result = weaveConf.citeprocResult
      bibliography = result.resultBibliography
  div_ [class_ "bibliography"] $ do
    wrapWithDiv lci $ do
      forM_ bibliography $ \(key, prose) -> do
        let linkAnchor = getBibRefAnchor key
        div_ [class_ "bib-ref", id_ linkAnchor] $ do
          weaveProse prose

weaveGlossary :: Bool -> HtmlWeaver ()
weaveGlossary isGlobal = do
  weaveConf <- ask
  if
    | Just originObj <-
        lookup weaveConf.originObjectPath weaveConf.archive.objects -> do
        let terms :: [((LCI, LCI), GPath)]
            terms
              | isGlobal =
                  map (\((_term, path), lciPair) -> (lciPair, path))
                    $ sortBy
                      ( comparing (toNormalizedText . CP.fromText . fst . fst)
                          <> comparing (snd . fst)
                      )
                    $ M.toList weaveConf.archive.glossary
              | otherwise =
                  map (\(_term, lciPair) -> (lciPair, weaveConf.originObjectPath))
                    $ sortBy
                      (comparing (toNormalizedText . CP.fromText . fst)) --
                    $ M.toList originObj.orgDoc.glossary
        when (terms /= []) $ toHtmlRaw @Text "<dl class=\"global-glossary\">"
        toHtmlRaw
          . withoutEquationNumbers --
          . withoutHtmlIds --
          . renderAsText weaveConf
          $ forM_ terms weaveCollectedGlossaryTerm
        when (terms /= []) $ toHtmlRaw @Text "</dl>"
    | otherwise -> pure ()

withoutHtmlIds :: Text -> Text
withoutHtmlIds html = case T.breakOn htmlIdStart html of
  (before, "") -> before
  (before, rest) ->
    before
      <> withoutHtmlIds
        ( T.drop 1 --
            . T.dropWhile (/= '"')
            $ T.drop (T.length htmlIdStart) rest
        )

withoutEquationNumbers :: Text -> Text
withoutEquationNumbers =
  T.replace "\\end{equation}</a>" "\\]</a>"
    . T.replace "class=\"self-link\">\\begin{equation}" "class=\"self-link\">\\["

htmlIdStart :: Text
htmlIdStart = " id=\""

weaveCollectedGlossaryTerm :: ((LCI, LCI), GPath) -> HtmlWeaver ()
weaveCollectedGlossaryTerm (lciPair@(lciStart, _), objPath) = do
  weaveConf <- ask
  if
    | True <- objPath == weaveConf.originObjectPath, --
      Just originObj <-
        lookup weaveConf.originObjectPath weaveConf.archive.objects,
      Just internalCell <- originObj.orgDoc.cells !!? lciStart.unLCI,
      CGlossaryTerm glossaryTerm <- internalCell -> do
        let linkAnchor = getLinkAnchor (Just lciStart) internalCell
        div_ [class_ "glossary-term"] $ do
          dt_ [] $ do
            weaveProse glossaryTerm.term
          dd_ $ do
            a_ [href_ $ "#" <> linkAnchor] $ do
              toHtml @Text "↑"
            weaveProse glossaryTerm.definition
            weaveRemainingGlossaryDefinition lciPair originObj.orgDoc.cells
    | True <- objPath /= weaveConf.originObjectPath, --
      Just extObj <- lookup objPath weaveConf.archive.objects,
      Just externalCell <- extObj.orgDoc.cells !!? lciStart.unLCI,
      CGlossaryTerm glossaryTerm <- externalCell,
      Just (externalLinkAnchor, externalOrgDocName) <-
        getRootRelativeOrgDocCellLink
          weaveConf
          objPath
          lciStart
          externalCell -> do
        let externalConf =
              weaveConf
                { citeprocResult =
                    lookupDefault (CP.Result [] [] []) objPath weaveConf.citeprocResults
                }
            weaveExternal :: HtmlWeaver () -> HtmlWeaver ()
            weaveExternal =
              toHtmlRaw
                . pointPageAnchorsTo (T.takeWhile (/= '#') externalLinkAnchor) --
                . renderAsText externalConf --
        div_ [class_ "glossary-term"] $ do
          dt_ [] $ do
            weaveExternal $ weaveProse glossaryTerm.term --
          dd_ $ do
            a_ [href_ externalLinkAnchor] $ do
              span_ [class_ "glossary-external-source"] $ do
                weaveProse
                  $ Prose
                    [ PTokenStyledText
                        StyledText
                          { body = "[" <> externalOrgDocName <> "]", --
                            style = styleMaskFrom []
                          }
                    ]
            weaveExternal $ do
              weaveProse glossaryTerm.definition
              weaveRemainingGlossaryDefinition lciPair extObj.orgDoc.cells
    | otherwise -> toHtml @Text "error: glossary term processing error"

pointPageAnchorsTo :: Text -> Text -> Text
pointPageAnchorsTo docPath =
  T.replace "href=\"#ref-" ("href=\"" <> docPath <> "#ref-")
    . T.replace "href=\"#footnote-" ("href=\"" <> docPath <> "#footnote-")

weaveRemainingGlossaryDefinition :: (LCI, LCI) -> [Cell] -> HtmlWeaver ()
weaveRemainingGlossaryDefinition (lciStart, lciEnd) cells = do
  let start = lciStart.unLCI
      end = lciEnd.unLCI
      selected = take (end - start + 1) $ drop start cells
      remaining = drop 1 $ zip (map LCI [start .. end]) selected
  forM_ remaining weaveCell
  forM_ (closeOpenLists selected) weaveListMarker --

closeOpenLists :: [Cell] -> [ListMarker]
closeOpenLists cells =
  foldl' update [] [marker | CListItem markers <- cells, marker <- markers]
  where
    update :: [ListMarker] -> ListMarker -> [ListMarker]
    update open = \case
      LOrderedStart -> LOrderedEnd : open
      LUnorderedStart -> LUnorderedEnd : open
      LItemStart -> LItemEnd : open
      LGlossaryGroupStart -> LGlossaryGroupEnd : open
      LGlossaryItemStart -> LGlossaryItemEnd : open
      _ -> drop 1 open --

getRootRelativeOrgDocCellLink ::
  WeaveConf ->
  GPath ->
  LCI ->
  Cell ->
  Maybe (Text, Text)
getRootRelativeOrgDocCellLink weaveConf objPath lci externalCell
  | Just (externalOrgDocName, externalOrgDocPath) <-
      getRootRelativeOrgDocLink weaveConf objPath =
      let externalLinkAnchor =
            externalOrgDocPath
              <> "#"
              <> (getLinkAnchor (Just lci) externalCell)
       in Just (externalLinkAnchor, externalOrgDocName)
  | otherwise = Nothing

getRootRelativeOrgDocLink :: WeaveConf -> GPath -> Maybe (Text, Text)
getRootRelativeOrgDocLink weaveConf objPath
  | Just toObjPath <- P.encodeUtf $ decodeGPath objPath,
    Just serveRoot <- P.encodeUtf "/",
    Just rootRelativePrefixOsPath <-
      P.encodeUtf $ decodeGPath weaveConf.rootRelativePrefix,
    Right externalOrgDocName <-
      P.decodeWith utf8 utf8
        $ P.replaceExtension
          toObjPath
          (P.unsafeEncodeUtf "org"),
    Right externalOrgDocPath <-
      P.decodeWith utf8 utf8
        . P.combine serveRoot
        . P.combine rootRelativePrefixOsPath
        $ P.replaceExtension
          toObjPath
          (P.unsafeEncodeUtf "html") =
      Just (T.pack externalOrgDocName, escapeUrlPath externalOrgDocPath) --
  | otherwise = Nothing

toNormalizedText :: Prose -> Text
toNormalizedText prose =
  T.toLower
    . CP.toText @Prose
    . stripStyles
    . stripLinks
    $ withoutFootnoteLinks prose

weaveAllTocs :: [(LCI, Cell)] -> HtmlWeaver ()
weaveAllTocs lciCellPairs = do
  nav_ [id_ "tocs"] $ do
    weaveConf <- ask
    weaveGtoc weaveConf.archive.gtoc
    weaveToc $ map snd lciCellPairs

weaveToc :: [Cell] -> HtmlWeaver ()
weaveToc cells = do
  --
  let pageMetricsCells =
        let haveTangled = not . null $ getTangledBlocks cells
            haveNamedCells = not . null $ getNamedCells cells
            defaultMetricsEntries =
              [ CHeading
                  Heading
                    { level = 1,
                      section = [],
                      body = Prose [ptext "Page metrics" []],
                      meta = mempty
                    },
                CHeading
                  Heading
                    { level = 2,
                      section = [],
                      body = Prose [ptext "Backlinks" []],
                      meta = mempty
                    }
              ]
            tangledFilesEntry =
              if haveTangled
                then
                  [ CHeading
                      Heading
                        { level = 2,
                          section = [],
                          body = Prose [ptext "Tangled files" []],
                          meta = mempty
                        }
                  ]
                else []
            namedCellsEntry =
              if haveNamedCells
                then
                  [ CHeading
                      Heading
                        { level = 2,
                          section = [],
                          body = Prose [ptext "Named cells" []],
                          meta = mempty
                        }
                  ]
                else []
         in defaultMetricsEntries <> tangledFilesEntry <> namedCellsEntry
      cellsWithPageMetrics = cells <> pageMetricsCells
  p_ [class_ "widget-title toc-title"] $ do
    toHtml @Text "Page contents"
  nav_ [class_ "toc"] $ do
    div_ [class_ "toc-entries"] $ do
      closeHeadingLevels =<< foldlM f 0 cellsWithPageMetrics --
  where
    f :: Int -> Cell -> HtmlWeaver Int
    f prevLevel = \case
      CHeading heading -> do
        if
          | prevLevel < heading.level -> weaveListMarker LOrderedStart
          | prevLevel > heading.level -> do
              closeHeadingLevels (prevLevel - heading.level) --
              weaveListMarker LItemEnd
          | otherwise -> weaveListMarker LItemEnd
        weaveTocHeading heading
        pure heading.level
      _ -> pure prevLevel
    closeHeadingLevels :: Int -> HtmlWeaver ()
    closeHeadingLevels levels =
      forM_ [1 .. levels] $ \_ -> do
        weaveListMarker LItemEnd
        weaveListMarker LOrderedEnd

weaveTocHeading :: Heading -> HtmlWeaver ()
weaveTocHeading heading = do
  weaveConf <- ask
  toHtmlRaw
    ( "<li class=\"toc-level-"
        <> show heading.level
        <> "\">" ::
        Text
    )
  div_ [class_ "toc-entry"] $ do
    if null heading.section
      then pure ()
      else do
        span_ [class_ "toc-counter"] $ do
          toHtml sectionText
    a_ [href_ $ "#" <> linkAnchor] $ do
      toHtmlRaw
        . withoutHtmlIds --
        . renderAsText weaveConf
        . weaveProse
        . stripLinks --
        $ withoutFootnoteLinks heading.body
  where
    sectionText = getSectionNumber heading
    linkAnchor = getLinkAnchor Nothing $ CHeading heading

weaveGtoc :: GTOC -> HtmlWeaver ()
weaveGtoc gtoc
  | rootNode == emptyGPath = pure () --
  | otherwise = do
      p_ [class_ "widget-title gtoc-title"] $ do
        toHtml @Text "Site contents" --
      nav_ [class_ "gtoc"] $ do
        ul_ [] $ do
          weaveGtocForest (Node rootNode [] : forest) --
  where
    (Node rootNode forest) = gtoc.unGTOC

weaveGtocTree :: Tree GPath -> HtmlWeaver ()
weaveGtocTree (Node path children) = do
  weaveConf <- ask
  li_ [] $ do
    let (docName, docPath) =
          case getRootRelativeOrgDocLink weaveConf path of
            Nothing ->
              ( "LILAC_ERROR_DOC_NAME_NOT_FOUND",
                "LILAC_ERROR_DOC_LINK_NOT_FOUND"
              )
            Just res -> res
        docLabel = fromMaybe (plainProse docName) $ getDocTitle weaveConf path --
        boldAttr =
          if path == weaveConf.originObjectPath
            then [class_ "bold"]
            else []
    a_ ([href_ docPath] <> boldAttr) $ do
      weaveProse docLabel
    let isAncestor = path `isGtocAncestor` weaveConf.originObjectPath
    when (isAncestor && (not $ null children)) $ do
      ul_ [] $ weaveGtocForest children --

weaveGtocForest :: Forest GPath -> HtmlWeaver ()
weaveGtocForest nodes = forM_ nodes weaveGtocTree

isGtocAncestor :: GPath -> GPath -> Bool
isGtocAncestor path originObjectPath =
  let pathDirOsp =
        reverse
          . drop 1
          . reverse
          . P.splitPath
          . P.unsafeEncodeUtf
          $ decodeGPath path
      originOsp =
        P.splitPath
          . P.unsafeEncodeUtf
          $ decodeGPath originObjectPath
   in pathDirOsp `isPrefixOf` originOsp

genHeadingAncestry :: [Cell] -> Map Text [Text]
genHeadingAncestry = snd . foldl' f ([], mempty)
  where
    f ::
      ([Heading], Map Text [Text]) ->
      Cell ->
      ([Heading], Map Text [Text])
    f ([], m) cell@(CHeading heading) =
      let updatedAncestry = [heading]
          key = getLinkAnchor Nothing cell
          val = [] :: [Text]
       in (updatedAncestry, insert key val m)
    f (ancestry@(a : as), m) cell@(CHeading heading) =
      let updatedAncestry
            | heading.level < a.level --
              =
                heading
                  : (dropWhile (\a' -> heading.level <= a'.level) ancestry)
            | heading.level > a.level = heading : ancestry --
            | otherwise = heading : as --
          key = getLinkAnchor Nothing cell
          val =
            map
              (getLinkAnchor Nothing . CHeading)
              $ ancestorsOf heading ancestry
       in (updatedAncestry, insert key val m)
    f acc _ = acc
    ancestorsOf :: Heading -> [Heading] -> [Heading]
    ancestorsOf leafHeading ancestry --
      | null ancestry = []
      | otherwise = dropWhile (\a' -> leafHeading.level <= a'.level) ancestry

weaveHeadingAncestry :: [(LCI, Cell)] -> HtmlWeaver ()
weaveHeadingAncestry lciCellPairs = do
  let headingAncestry = genHeadingAncestry $ map snd lciCellPairs
      --
      pageMetricsAncestry :: Map Text [Text]
      pageMetricsAncestry =
        M.fromList
          [ ("h--Page-metrics", []),
            ("h--Tangled-files", ["h--Page-metrics"]),
            ("h--Backlinks", ["h--Page-metrics"]),
            ("h--Named-cells", ["h--Page-metrics"])
          ]
  script_ [id_ "heading-ancestry", type_ "application/json"] $ do
    toHtmlRaw . TLE.decodeUtf8 . encode $ headingAncestry <> pageMetricsAncestry

weaveNavbar :: HtmlWeaver ()
weaveNavbar = do
  div_ [class_ "navbar"] $ do
    --
    button_
      [ id_ "hamburger",
        class_ "tocs-toggle-button",
        makeAttributes "aria-label" "Toggle table of contents sidebar",
        makeAttributes "aria-expanded" "false" --
      ]
      $ toHtmlRaw ("&#x2630;" :: Text)
    div_ [class_ "breadcrumbs"] $ do
      weaveBreadcrumbs

weaveBreadcrumbs :: HtmlWeaver ()
weaveBreadcrumbs = do
  weaveConf <- ask
  weaveProjectName weaveConf.projectConf --
  weaveProjectRepo weaveConf.projectConf --
  weaveProjectVersion weaveConf.projectConf --
  let breadcrumbsMiddle =
        (\parts -> take (length parts - 2) (drop 1 parts)) --
          . inits --
          . P.splitDirectories
          . P.unsafeEncodeUtf
          $ decodeGPath weaveConf.originObjectPath
      breadcrumbLast =
        osPathDecoder
          . flip P.replaceExtension (P.unsafeEncodeUtf "org")
          . P.takeFileName
          . P.unsafeEncodeUtf
          $ decodeGPath weaveConf.originObjectPath
  --
  forM_ breadcrumbsMiddle $ \dirs -> do
    let dirName =
          osPathDecoder
            . fromMaybe (P.unsafeEncodeUtf "LILAC_ERROR_EMPTY_OSPATH_DIR")
            . listToMaybe
            . take 1
            $ reverse dirs
        indexPath =
          fromMaybe emptyGPath
            . encodeGPath
            . T.unpack
            . osPathDecoder
            $ P.combine (P.joinPath dirs) (P.unsafeEncodeUtf "index.lobj") --
    weaveBreadcrumbSeparator
    if
      --
      | Just _ <- lookup indexPath weaveConf.archive.objects -> do
          let (_, docPath) =
                fromMaybe ("", "LILAC_ERROR_RELATIVE_LINK_ERROR")
                  $ getRootRelativeOrgDocLink weaveConf indexPath
          a_ [href_ docPath] $ do
            weaveBreadcrumb dirName
      | otherwise -> weaveBreadcrumb dirName
  --
  weaveBreadcrumbSeparator
  a_ [href_ "#top"] $ do
    weaveBreadcrumb breadcrumbLast
  where
    osPathDecoder osp = case P.decodeUtf osp :: Maybe FilePath of
      Nothing -> "LILAC_ERROR_INVALID_OSPATH"
      Just fp -> T.pack fp
    weaveProjectName :: ProjectConf -> HtmlWeaver ()
    weaveProjectName projectConf = case projectConf.homepage of
      Nothing -> do
        weaveBreadcrumb projectConf.name
      Just uri -> do
        let homepageLinkTarget = T.pack $ N.uriToString id uri ""
        a_ [href_ homepageLinkTarget] $ do
          weaveBreadcrumb projectConf.name
    weaveProjectRepo :: ProjectConf -> HtmlWeaver ()
    weaveProjectRepo projectConf = case projectConf.repo of
      Nothing -> pure ()
      Just uri -> do
        toHtml @Text " "
        a_
          [ href_ . T.pack $ N.uriToString id uri "",
            class_ "repo-link",
            title_ "Source repository",
            makeAttributes "aria-label" "Source repository"
          ]
          . toHtmlRaw
          $ decodeUtf8 @Text @ByteString $(embedFile "src/Lilac/Weave/repo-link.svg")
    weaveProjectVersion :: ProjectConf -> HtmlWeaver ()
    weaveProjectVersion projectConf = case projectConf.version of
      Nothing -> pure ()
      Just version -> toHtml $ " " <> version
    weaveBreadcrumb :: Text -> HtmlWeaver ()
    weaveBreadcrumb breadcrumb = do
      span_ [class_ "breadcrumb"] $ do
        toHtml breadcrumb
    weaveBreadcrumbSeparator :: HtmlWeaver ()
    weaveBreadcrumbSeparator = do
      toHtml @Text " "
      span_ [class_ "breadcrumb-separator"] $ do
        toHtml @Text "/"
      toHtml @Text " "

weaveFooter :: HtmlWeaver ()
weaveFooter = do
  footer_ $ do
    div_ [class_ "lilac-stamp"] $ do
      toHtml @Text "Generated by "
      a_
        [ href_ "https://lilac.funloop.org",
          class_ "external-link",
          target_ "_blank",
          rel_ "noopener noreferrer"
        ]
        $ do
          toHtml @Text "Lilac"

weaveMain :: Map Text Text -> [(LCI, Cell)] -> HtmlWeaver ()
weaveMain docMeta lciCellPairs = do
  main_ [] $ do
    weaveDocMeta docMeta
    forM_ lciCellPairs weaveCell
    let isHeading = \case
          CHeading {} -> True
          _ -> False
    when (any isHeading $ map snd lciCellPairs)
      $ toHtmlRaw @Text "</div>" --
    weavePageMetrics lciCellPairs

weavePageMetrics :: [(LCI, Cell)] -> HtmlWeaver ()
weavePageMetrics lciCellPairs = do
  let blocks = catMaybes $ map (getBlock . snd) lciCellPairs
      tangledBlocks = catMaybes $ map getTangled blocks
  div_
    [ id_ "heading-container-h--Page-metrics",
      class_ "heading-container page-metrics"
    ]
    $ do
      h2_ [id_ "h--Page-metrics"] $ do
        a_ [href_ $ "#h--Page-metrics"] $ do
          toHtml ("Page metrics" :: Text)
  weaveBacklinks
  weaveTangledBlocksList tangledBlocks
  weaveNamedCellsIndex $ map snd lciCellPairs
  weaveFooter

weaveTangledBlocksList :: [(Text, Block)] -> HtmlWeaver ()
weaveTangledBlocksList tangledBlocks = do
  when (not $ null tangledBlocks) $ do
    div_
      [ id_ "heading-container-h--Tangled-files",
        class_ "heading-container tangled-blocks"
      ]
      $ do
        h3_ [id_ "h--Tangled-files"] $ do
          a_ [href_ $ "#h--Tangled-files"] $ do
            toHtml @Text "Tangled files ("
            toHtml . T.show $ length tangledBlocks
            toHtml @Text ")"
        ol_ [] $ do
          forM_ (sort tangledBlocks) $ \(path, block) -> do
            li_ [] $ do
              let linkAnchor = getLinkAnchor Nothing $ CBlock block
              if isHiddenIndexBlock block
                then span_ [class_ "verbatim"] $ toHtml path --
                else a_ [href_ $ "#" <> linkAnchor, class_ "verbatim"] $ do
                  toHtml path

weaveBacklinks :: HtmlWeaver ()
weaveBacklinks = do
  weaveConf <- ask
  --
  let backlinksByPath =
        lookup weaveConf.originObjectPath weaveConf.archive.backlinks
      numBacklinks =
        foldl'
          (\acc list -> acc + length list)
          0
          $ fromMaybe mempty backlinksByPath
  div_
    [ id_ "heading-container-h--Backlinks",
      class_ "heading-container backlinks"
    ]
    $ do
      h3_ [id_ "h--Backlinks"] $ do
        a_ [href_ $ "#h--Backlinks"] $ do
          toHtml @Text "Backlinks ("
          toHtml $ T.show numBacklinks
          toHtml @Text ")"
      when (numBacklinks > 0) $ do
        ol_ [] $ do
          let sorted =
                sortOn (\(_, links) -> -(length links)) --
                  . toPairs
                  $ fromMaybe mempty backlinksByPath
          sequence_ $ map weaveBacklinksForExternalObj sorted

weaveBacklinksForExternalObj :: (GPath, [(GCI, GCI)]) -> HtmlWeaver ()
weaveBacklinksForExternalObj (_, []) = toHtmlRaw @Text ""
weaveBacklinksForExternalObj (externalObjGPath, edges) = do
  weaveConf <- ask
  --
  case getRootRelativeOrgDocLink weaveConf externalObjGPath of
    Nothing -> pure ()
    Just (externalOrgDocName, externalOrgDocPath) -> do
      li_ [] $ do
        a_ [href_ externalOrgDocPath] $ do
          let weight = T.show $ length edges
          toHtml $ externalOrgDocName <> " (" <> weight <> ")"
        ol_ [] $ do
          let archive = weaveConf.archive
          forM_ (groupedByTarget archive edges) (weaveBacklink archive)
  where
    --
    groupedByTarget :: Archive -> [(GCI, GCI)] -> [([GCI], GCI)]
    groupedByTarget archive =
      let coalesce :: [(GCI, GCI)] -> [([GCI], GCI)]
          coalesce [] = []
          coalesce group@((_, target) : _) =
            [(reverse $ map fst group, target)]
       in sortBy --
            ( comparing (negate . length . fst)
                <> comparing ((toNormalizedText <$>) . gciToName archive 0 . snd)
                <> comparing (gciToName archive 0 . snd)
            )
            . concatMap coalesce
            . groupBy ((==) `on` snd)
            . sortOn snd

weaveBacklink :: Archive -> ([GCI], GCI) -> HtmlWeaver ()
weaveBacklink _ ([], _) = pure ()
weaveBacklink archive (externalGCIs@(externalGCI : _), internalGCI) = do
  let (internalLinkAnchor, internalName) =
        ( getInternalLinkAnchor internalGCI,
          getInternalName internalGCI
        )
  li_ [] $ do
    if (length externalGCIs > 1)
      then do
        a_ [href_ internalLinkAnchor] $ do
          weaveProse internalName
          toHtml @Text $ " (" <> (T.show $ length externalGCIs) <> ")"
        ol_ [] $ do
          sequence_ $ map (linkToExternalCell True) externalGCIs
      else do
        a_ [href_ internalLinkAnchor] $ do
          weaveProse internalName
        span_ [class_ "verbatim"] $ do
          toHtmlRaw @Text " &#x2190; "
        linkToExternalCell False externalGCI
  where
    getInternalLinkAnchor gci
      | Just (_, internalCell) <- gciToObjCell archive gci =
          "#" <> (getLinkAnchor Nothing internalCell) --
      | gci.unGCI < 0 = "#top"
      | otherwise = "#LINK_ERROR"
    getInternalName gci
      | Just name <- gciToName archive 0 gci =
          name
      | gci.unGCI < 0 = Prose [ptext "^ Top" []]
      | otherwise = Prose [ptext "???" []]
    linkToExternalCell :: Bool -> GCI -> HtmlWeaver ()
    linkToExternalCell asListItem gci = do
      weaveConf <- ask
      case getLinkToGCI weaveConf gci of
        Nothing -> pure ()
        Just (_, externalLinkAnchor, externalCellName) -> do
          let externalLink =
                a_ [href_ externalLinkAnchor] $ do
                  weaveProse externalCellName
          if asListItem
            then li_ [] $ externalLink
            else externalLink

embedPreciseBacklinks :: WeaveConf -> LinkTarget -> HtmlWeaver ()
embedPreciseBacklinks weaveConf linkTarget = do
  let attrsBacklinkPopup =
        [ type_ "button",
          class_ "button-popup-backlinks",
          makeAttributes "aria-label" "Links to this line", --
          makeAttributes "aria-expanded" "false",
          data_ "backlinks" backlinksJSON
        ]
      backlinksJSON = TE.decodeUtf8 . LBS.toStrict $ encode backlinks
      backlinks :: [(Text, Text)] --
      backlinks =
        map (renderPreciseBacklink weaveConf)
          $ lookupDefault [] linkTarget weaveConf.archive.preciseBacklinks
  button_ attrsBacklinkPopup "←" --

renderPreciseBacklink :: WeaveConf -> (Maybe GCI, GCI, Int) -> (Text, Text)
renderPreciseBacklink weaveConf (maybeHeadingGci, cellGci, linkNumber) =
  (backlinkHref, backlinkDisplayName)
  where
    backlinkHref =
      case getLinkToGCI weaveConf cellGci of
        Just (_, linkAnchorToGCI, _) ->
          let anchorWithoutHash gci
                | gciIsInternal weaveConf.originObjectPath weaveConf.archive gci = ""
                | otherwise = T.takeWhile (/= '#') linkAnchorToGCI
           in anchorWithoutHash cellGci
                <> "#linkNumber-"
                <> T.show linkNumber
        Nothing -> "???"
    gciIsInternal :: GPath -> Archive -> GCI -> Bool
    gciIsInternal originObjectPath archive gci =
      case gciToObjPath archive gci of
        Just path -> path == originObjectPath
        Nothing -> False
    backlinkDisplayName =
      case maybeHeadingGci of
        Just headingGci
          | headingGci == cellGci -> displayName cellGci
          | otherwise ->
              displayName headingGci
                <> " ~ "
                <> displayName cellGci
        Nothing -> displayName cellGci
    displayName gci =
      renderAsText weaveConf
        . weaveProse
        . fromMaybe (Prose [])
        $ gciToName weaveConf.archive offset gci
    offset =
      case IntMap.lookupLE cellGci.unGCI weaveConf.archive.offsets of
        Just (o, _) -> o
        Nothing -> 0

weaveNamedCellsIndex :: [Cell] -> HtmlWeaver ()
weaveNamedCellsIndex cells = do
  let namedCells =
        sortOn (\pair@(prose, _) -> (toNormalizedText prose, pair)) --
          $ getNamedCells cells --
      lenNamedCells = T.show $ length namedCells
  when (length namedCells > 0) $ do
    div_
      [ id_ "heading-container-h--Named-cells",
        class_ "heading-container named-cells"
      ]
      $ do
        h3_ [id_ "h--Named-cells"] $ do
          a_ [href_ $ "#h--Named-cells"] $ do
            toHtml @Text $ "Named cells (" <> lenNamedCells <> ")"
        ol_ [] $ do
          forM_ namedCells $ \(prose, cell) -> do
            li_ [] $ do
              let linkAnchor = "#" <> getLinkAnchor Nothing cell
              a_ [href_ linkAnchor] $ do
                weaveProse prose
