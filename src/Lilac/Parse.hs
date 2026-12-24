{-# OPTIONS_GHC -fno-warn-orphans #-}

module Lilac.Parse
  ( compressProse,
    compressStyledText,
    defaultOrgDoc,
    defaultOrgParserConf,
    genSectionNumber,
    genHeadingOidStack,
    isLineLabel,
    isNumericText,
    leavesDirectory,
    maskToStyles,
    normaliseTanglePath,
    normalizeInput,
    orgDocParser,
    parseOrgDoc,
    parseTitle,
    styleMaskFrom,
    tableHorizontalLine,
    unparseLink,
    unparseMathFragment,
    validateOidText,
  )
where

import Citeproc
  ( CiteprocOutput,
    addDisplay,
    addFontStyle,
    addFontVariant,
    addFontWeight,
    addHyperlink,
    addQuotes,
    addTextCase,
    addTextDecoration,
    addVerticalAlign,
    dropTextWhile,
    dropTextWhileEnd,
    fromText,
    inNote,
    localizeQuotes,
    mapText,
    movePunctuationInsideQuotes,
    toText,
  )
import Citeproc.Types
  ( DisplayStyle
      ( DisplayBlock,
        DisplayIndent,
        DisplayLeftMargin,
        DisplayRightInline
      ),
    FontStyle
      ( ItalicFont,
        NormalFont,
        ObliqueFont
      ),
    FontVariant
      ( NormalVariant,
        SmallCapsVariant
      ),
    FontWeight
      ( BoldWeight,
        LightWeight,
        NormalWeight
      ),
    TextCase
      ( CapitalizeAll,
        CapitalizeFirst,
        Lowercase,
        PreserveCase,
        SentenceCase,
        TitleCase,
        Uppercase
      ),
    TextDecoration
      ( NoDecoration,
        UnderlineDecoration
      ),
    VerticalAlign
      ( BaselineAlign,
        SubAlign,
        SupAlign
      ),
  )
import Data.Bits (setBit, testBit, (.^.))
import Data.Bits.Bitwise (toListLE)
import Data.Char
  ( GeneralCategory (CurrencySymbol),
    generalCategory,
    isAlphaNum,
    isAscii,
    isAsciiLower,
    isAsciiUpper,
    isDigit,
    isHexDigit,
    isSpace,
  )
import Data.List (groupBy)
import Data.Map.Strict qualified as M
import Data.Set qualified as Set
import Data.Text qualified as T
import Lilac.Types
  ( BToken (BTokenLinkTarget, BTokenPadding, BTokenString),
    Block (Block, body, meta, parentOid),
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
    Citation (Citation, cites, noteNumber, prefix, styleVariation, suffix),
    Cite (Cite, id, locator, prefix, suffix),
    Command (PrintBibliography, PrintGlossary),
    Figure (Figure, caption, link, meta, parentOid),
    Footnote (Footnote, body, name),
    GlossaryTerm (GlossaryTerm, definition, term),
    Heading (Heading, body, level, meta, section),
    LCI (LCI, unLCI),
    Level (Level, indent, number, onlyGlossaryTerms),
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
    MathFragment (MathFragment, body, meta, parentOid),
    OID,
    OrgDoc
      ( OrgDoc,
        bibPaths,
        cells,
        citations,
        cslPath,
        footnoteRefs,
        glossary,
        headingOids,
        lineLabels,
        meta,
        oid,
        pseudoEdges
      ),
    OrgParser,
    OrgParserConf (maxHeadingLevel, maxListLevel),
    PToken
      ( PTokenCitation,
        PTokenLink,
        PTokenMathFragment,
        PTokenStyledText
      ),
    Prose (Prose, unProse),
    PseudoEdge (PseudoEdge),
    RichBlock (RichBlock),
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
    StyleMask (StyleMask),
    StyledText (StyledText, body, style),
    Table (Table, caption, grid, meta, parentOid, textAlign),
    TextAlign,
    defaultOrgParserConf,
    defaultOrgParserState,
    fromText,
    isTableCookie,
    isTextAlignMarker,
    markingChars,
    nilOid,
    protocolsEmacs,
    protocolsWeb,
    styleMaskFrom,
  )
import Lilac.Types as OrgParserState
  ( OrgParserState
      ( activeRichBlock,
        anonBlockNumber,
        anonEquationNumber,
        anonRichBlockNumber,
        bibPaths,
        bracketBalance,
        cellNames,
        cellNumber,
        citations,
        continuationIndent,
        cslPath,
        docOid,
        equationNumber,
        figureNumber,
        footnoteDefinitions,
        footnoteNumber,
        footnoteOffsets,
        footnoteRefs,
        glossary,
        glossaryTermLevel,
        glossaryTermOffset,
        headingLevel,
        headingOidStack,
        headingOids,
        headingSectionNumber,
        insideBlock,
        insideCitation,
        insideCitePrefix,
        insideFootnoteDefinition,
        insideHeading,
        insideLinkDisplayName,
        insideParagraph,
        insideTableCell,
        lineLabelNumber,
        lineLabels,
        linkNumber,
        listLevels,
        listMarkers,
        orgParserConf,
        prevCellHasListHeadMarker,
        prevCellIsFootnote,
        pseudoEdges,
        styleMarkerOffsets,
        styleMask,
        tableNumber,
        tanglePaths,
        todoKeywords
      ),
  )
import Network.URI qualified as N
import Relude
  ( Bool (False, True),
    Char,
    Either (Left, Right),
    FilePath,
    Int,
    Map,
    Maybe (Just, Nothing),
    MonadFail,
    Ord,
    String,
    Text,
    abs,
    all,
    any,
    catMaybes,
    concatMap,
    div,
    drop,
    elem,
    error,
    fail,
    filter,
    find,
    flip,
    fmap,
    foldl',
    forM_,
    fromEnum,
    fromList,
    fromMaybe,
    fst,
    get,
    id,
    isJust,
    isNothing,
    length,
    many,
    map,
    mapM_,
    maybe,
    maybeToList,
    mempty,
    modify,
    not,
    notElem,
    null,
    odd,
    optional,
    or,
    otherwise,
    pure,
    put,
    readMaybe,
    repeat,
    replicate,
    reverse,
    runStateT,
    show,
    snd,
    sort,
    take,
    toEnum,
    toList,
    void,
    when,
    zip,
    (!!?),
    ($),
    (&&),
    (*),
    (+),
    (-),
    (.),
    (/=),
    (<),
    (<$),
    (<$>),
    (<*),
    (<*>),
    (<=),
    (<>),
    (<|>),
    (=<<),
    (==),
    (>),
    (>=),
    (>>),
    (||),
  )
import Relude.Extra.Map
  ( delete,
    insert,
    keys,
    lookup,
    member,
    notMember,
  )
import Relude.Unsafe (fromJust)
import System.FilePath (hasTrailingPathSeparator, isAbsolute, joinPath, normalise, splitDirectories, takeFileName)
import System.OsPath qualified as P
import Text.Megaparsec qualified as MP
import Text.Megaparsec.Char (char, string, string')
import Text.Megaparsec.Char.Lexer qualified as L

skipNewlinesAndComments :: OrgParser ()
skipNewlinesAndComments =
  L.space whiteSpaceParser singleLineCommentParser blockCommentParser --
  where
    whiteSpaceParser :: OrgParser ()
    whiteSpaceParser = do
      newlines <- MP.takeWhile1P (Just "newline") (== '\n') --
      failIfLineOfSpaces --
      pState <- get
      when (not (null pState.listLevels) && T.length newlines > 2) $ do
        listGoesOn <- --
          MP.option False . MP.lookAhead $ do
            MP.skipMany $ void (char '\n') <|> commentLine --
            True <$ char ' '
        when listGoesOn
          . fail
          $ "two empty lines in a row end a list in Orgmode, so what comes after them is not in the list above;"
          <> " use one empty line inside a list, and put something else, such as a paragraph, between two lists"
      _ <-
        MP.optional
          . MP.try --
          . MP.label "indentation for next thing"
          $ MP.count pState.continuationIndent (char ' ')
      pure ()
    commentLine :: OrgParser ()
    commentLine = do
      commentLineStart
      _ <- MP.takeWhileP Nothing (/= '\n')
      void (char '\n')
    singleLineCommentParser :: OrgParser ()
    singleLineCommentParser = do
      commentLineStart --
      void $ MP.takeWhileP (Just "comment character") (/= '\n')
    blockCommentParser :: OrgParser ()
    blockCommentParser =
      void
        $ endLineParser "#+begin_comment"
        >> MP.manyTill MP.anySingle (endLineParser "#+end_comment") --

failIfLineOfSpaces :: OrgParser ()
failIfLineOfSpaces = do
  isLineOfSpaces <- MP.option False . MP.try . MP.lookAhead $ do
    _ <- MP.takeWhile1P Nothing (\c -> c == ' ' || c == '\t')
    True <$ (void (char '\n') <|> MP.eof)
  when isLineOfSpaces $ do
    _ <- MP.takeWhile1P Nothing (\c -> c == ' ' || c == '\t') --
    fail "this line has only spaces or tabs in it; make it empty, as Orgmode reads it as an empty line"

commentLineStart :: OrgParser ()
commentLineStart =
  MP.choice
    [ void $ string "# ",
      void . MP.try $ char '#' >> MP.lookAhead (void (char '\n') <|> MP.eof)
    ]

lexeme :: OrgParser a -> OrgParser a
lexeme = L.lexeme skipNewlinesAndComments

parseOrgDoc :: Text -> Either Text OrgDoc
parseOrgDoc input = case MP.runParser
  (runStateT orgDocParser defaultOrgParserState) --
  ""
  (normalizeInput input) of
  Left err -> Left . T.pack $ MP.errorBundlePretty err
  Right (orgDoc, _pState) -> Right orgDoc

normalizeInput :: Text -> Text
normalizeInput =
  addFinalNewline . T.replace "\r\n" "\n" . dropByteOrderMark
  where
    dropByteOrderMark t = fromMaybe t $ T.stripPrefix "\xFEFF" t
    addFinalNewline t
      | T.null t || T.isSuffixOf "\n" t = t
      | otherwise = t <> "\n"

orgDocParser :: OrgParser OrgDoc
orgDocParser = do
  failIfNul --
  _ <- optional skipNewlinesAndComments --
  (docOid, cslPath, bibPaths, meta) <- docMetaParser --
  cells <- many cellParser
  failIfActiveRichBlock --
  MP.eof
  footnoteRefs <- reconcileFootnotes
  citations <- collectCitations
  pState <- get
  resetState
  let meaningfulCell :: Cell -> Bool
      meaningfulCell = \case
        CListItem [] -> False
        _ -> True
  let meaningfulCells = filter meaningfulCell cells --
  when (pState.cellNumber.unLCI /= length meaningfulCells)
    $ fail
      ( "mismatch: cellNumber: "
          <> show pState.cellNumber
          <> " len meaningfulCells: "
          <> (show $ length meaningfulCells)
      )
  pure
    $ OrgDoc
      { oid = docOid,
        headingOids = pState.headingOids,
        cells = meaningfulCells,
        pseudoEdges = pState.pseudoEdges,
        footnoteRefs = footnoteRefs,
        glossary = pState.glossary,
        lineLabels = pState.lineLabels,
        cslPath = cslPath,
        bibPaths = bibPaths,
        citations = citations,
        meta = deleteRedundantKeys meta ["cite_export"] --
      }

failIfNul :: OrgParser ()
failIfNul = do
  input <- MP.getInput
  forM_ (T.findIndex (== '\NUL') input) $ \i -> do
    MP.setOffset i
    fail "a document cannot have a NUL character in it"

defaultOrgDoc :: OID -> [(Text, Text)] -> OrgDoc
defaultOrgDoc oid metas =
  OrgDoc
    { oid = oid,
      headingOids = [],
      cells = [],
      pseudoEdges = [],
      footnoteRefs = M.empty,
      glossary = M.empty,
      lineLabels = M.empty,
      cslPath = Nothing,
      bibPaths = [],
      citations = [],
      meta = fromList metas'
    }
  where
    metas' =
      if oid == nilOid
        then ("ID", "00000000-0000-0000-0000-000000000000") : metas
        else metas

docMetaEntryParser :: OrgParser (Text, Text)
docMetaEntryParser = do
  avoidParsingBlockMetadata --
  avoidParsingLilacExtensions --
  _ <- MP.notFollowedBy $ string "#+__" --
  _ <- string "#+"
  o <- MP.getOffset
  key <- T.toLower <$> MP.takeWhile1P (Just "(doc meta) keyword letter") isKeywordLetter
  failIfUnsupportedKeyword o key --
  keywordSeparatorParser "(doc meta) separator"
  _ <- many $ char ' '
  valueOffset <- MP.getOffset
  value <-
    T.dropWhileEnd (\c -> c == ' ' || c == '\t') --
      <$> MP.takeWhile1P (Just "(doc meta) value letter") (\c -> c /= '\n')
  when (key == "property") $ failIfHeaderArgs valueOffset value --
  when (key `elem` ["title", "subtitle", "author", "date"]) $ case parseTitle value of --
    Left (titleOffset, err) -> MP.setOffset (valueOffset + titleOffset) >> fail err
    Right _ -> pure ()
  when (key == "language" && not (isLanguageTag value)) $ do
    MP.setOffset valueOffset
    fail "\"#+language:\" takes a language tag, such as en, de, or pt-BR" --
  pure (key, value)
  where
    isKeywordLetter c = or $ map ($ c) [isAsciiLower, isAsciiUpper, (== '_')]
    isLanguageTag :: Text -> Bool
    isLanguageTag value =
      all (\part -> not (T.null part) && T.all (\c -> isAscii c && isAlphaNum c) part)
        $ T.splitOn "-" value
    avoidParsingBlockMetadata :: OrgParser ()
    avoidParsingBlockMetadata =
      mapM_
        MP.notFollowedBy
        $ map
          string'
          [ "#+begin_",
            "#+name: ",
            "#+header: ",
            "#+caption:", --
            "#+type:",
            "#+width:",
            "#+height:",
            "#+print_bibliography:",
            "#+print_glossary:"
          ]
    avoidParsingLilacExtensions :: OrgParser ()
    avoidParsingLilacExtensions = MP.notFollowedBy $ string' "#+lilac_"

keywordSeparatorParser :: String -> OrgParser ()
keywordSeparatorParser label = do
  hasNoValue <-
    MP.option False . MP.try . MP.lookAhead $ do
      _ <- char ':'
      spacesToEndOfLine
      True <$ char '\n'
  when hasNoValue $ fail "a keyword needs a value after its \":\"" --
  MP.label label (() <$ string ": ") <|> tabSeparator <|> noSpace
  where
    tabSeparator :: OrgParser ()
    tabSeparator = do
      o <- MP.getOffset
      _ <- MP.hidden $ string ":\t"
      MP.setOffset $ o + 1
      fail "a keyword line cannot have a tab after its \":\"; use a space instead" --
    noSpace :: OrgParser ()
    noSpace = do
      o <- MP.getOffset
      _ <- MP.hidden $ char ':'
      MP.setOffset $ o + 1
      fail "a keyword line needs a space after its \":\"" --

parseTitle :: Text -> Either (Int, String) Prose
parseTitle title =
  case MP.runParser (runStateT titleParser defaultOrgParserState) "" title of
    Left bundle -> case toList $ MP.bundleErrors bundle of
      (err : _) ->
        Left
          ( MP.errorOffset err,
            T.unpack . T.stripEnd . T.pack $ MP.parseErrorTextPretty err
          )
      [] -> Left (0, "the title could not be read")
    Right (prose, _) -> Right prose
  where
    titleParser :: OrgParser Prose
    titleParser = do
      prose <- captionParser
      MP.eof
      when (any (not . isStyledText) prose.unProse) $ do
        MP.setOffset 0
        fail "a title, a subtitle, an author, or a date can only have text and style markers, not links, citations, or math" --
      pure $ compressProse prose
    isStyledText = \case
      PTokenStyledText _ -> True
      _ -> False

failIfUnsupportedKeyword :: Int -> Text -> OrgParser ()
failIfUnsupportedKeyword offset key =
  forM_ (lookup key reasons) $ \reason -> do
    MP.setOffset offset
    fail
      $ "#+"
      <> T.unpack key
      <> " is not supported, because "
      <> reason
  where
    reasons :: Map Text String
    reasons =
      fromList
        [ ("include", fileReason),
          ("setupfile", fileReason),
          ("exclude_tags", tagsReason), --
          ("select_tags", tagsReason),
          ("macro", "Lilac doesn't expand macros"), --
          ("link", "Lilac doesn't expand link abbreviations; write the whole link instead"), --
          ("html_head", htmlHeadReason), --
          ("html_head_extra", htmlHeadReason),
          ("html", exportReason), --
          ("ascii", exportReason),
          ("beamer", exportReason),
          ("latex", exportReason),
          ("man", exportReason),
          ("markdown", exportReason),
          ("md", exportReason),
          ("odt", exportReason),
          ("texinfo", exportReason),
          ("attr_html", attrHtmlReason), --
          ("begin", "Lilac doesn't support dynamic blocks, such as \"#+begin: clocktable\""), --
          ("call", "Lilac doesn't run blocks"), --
          ("results", resultsReason),
          ("result", resultsReason),
          ("toc", "Lilac puts the table of contents of a page in its sidebar"),
          ("headers", spellingOf "header"), --
          ("data", spellingOf "name"),
          ("label", spellingOf "name"),
          ("resname", spellingOf "name"),
          ("source", spellingOf "name"),
          ("srcname", spellingOf "name"),
          ("tblname", spellingOf "name")
        ]
    fileReason, tagsReason, resultsReason, htmlHeadReason, exportReason, attrHtmlReason :: String
    fileReason = "Lilac only reads the content of the document itself"
    tagsReason = "Lilac weaves every heading, whatever its tags"
    resultsReason =
      "Lilac doesn't run blocks, and Orgmode leaves the results of a block out of what it exports by default"
    htmlHeadReason =
      "Lilac doesn't put it into the <head> of the page; use the \"injection\" of the \"htmlHead\" table of Lilac.toml instead, which goes into every page"
    exportReason =
      "Lilac has no use for text that is written for one export format, such as raw HTML; leave out the line, or write its text in Org instead"
    attrHtmlReason =
      "Lilac doesn't put HTML attributes onto the page; for a figure, use \"#+width:\" and \"#+height:\" for its size, and \"#+caption:\" for its alt text"
    spellingOf :: String -> String
    spellingOf newKey =
      "it is an old spelling of \"#+" <> newKey <> ":\"; write that instead"

failIfHeaderArgs :: Int -> Text -> OrgParser ()
failIfHeaderArgs offset text =
  when (T.isPrefixOf "header-args" $ T.toLower text) $ do
    MP.setOffset offset
    fail
      $ "header arguments can't be given as a property, because Lilac only reads "
      <> "them from the \"#+header:\" lines above each block"

docMetaParser :: OrgParser (OID, Maybe FilePath, [FilePath], Map Text Text)
docMetaParser = do
  topLevelDrawerProps <- propertiesDrawerParser
  _ <- optional skipNewlinesAndComments
  metaKVsList <-
    catMaybes
      <$> many
        ( lexeme
            $ MP.choice
              [ Nothing <$ lilacExtensionsParser, --
                Just <$> ((,) <$> MP.getOffset <*> docMetaEntryParser)
              ]
        )
  failIfRepeatedKey (\key -> "#+" <> key <> ":") --
    $ filter ((`elem` ["title", "subtitle", "language", "cite_export", "author", "date"]) . fst . snd) metaKVsList
  let (bibPathsText, remainingKVs) = collectValsFor "bibliography" $ map snd metaKVsList
      metaKVs = fromList remainingKVs
      bibPaths = map T.unpack bibPathsText
  let conflictingKeys = keys $ M.intersection topLevelDrawerProps metaKVs
  when (not $ null conflictingKeys)
    $ fail
    $ "conflicting keys in the top-level PROPERTIES drawer "
    <> "and document metadata key/values: "
    <> (show conflictingKeys)
  case lookup "ID" topLevelDrawerProps of
    Nothing -> fail $ "required document ID property not found"
    Just oidText -> do
      oid <- validateOidText oidText --
      cslPath <- case lookup "cite_export" metaKVs of
        Just maybeCslPath -> validateCslPath maybeCslPath
        Nothing -> pure Nothing
      let declaredTodoKeywords =
            [ T.takeWhile (/= '(') word
            | (_, (key, value)) <- metaKVsList,
              key `elem` ["todo", "seq_todo", "typ_todo"], --
              word <- T.words value,
              word /= "|"
            ]
      modify $ \s ->
        s
          { OrgParserState.bibPaths = bibPaths,
            OrgParserState.cslPath = cslPath,
            docOid = oid,
            todoKeywords =
              if null declaredTodoKeywords
                then s.todoKeywords
                else declaredTodoKeywords
          }
      pure (oid, cslPath, bibPaths, topLevelDrawerProps <> metaKVs)

lilacExtensionsParser :: OrgParser ()
lilacExtensionsParser =
  MP.choice
    [ maxHeadingLevelParser,
      maxListLevelParser,
      failIfUnknownLilacExtension --
    ]

failIfUnknownLilacExtension :: OrgParser ()
failIfUnknownLilacExtension = do
  name <-
    MP.try . MP.lookAhead $ do
      _ <- string' "#+lilac_"
      MP.takeWhileP (Just "Lilac extension letter") (\c -> isAsciiLower c || isAsciiUpper c)
  when (T.toLower name `notElem` ["maxheadinglevel", "maxlistlevel"]) $ do
    _ <- string' "#+lilac_"
    fail
      $ "Lilac has no extension named "
      <> show ("lilac_" <> name)
      <> "; the extensions are \"lilac_maxHeadingLevel\" and \"lilac_maxListLevel\""
  fail "a known Lilac extension that the other parsers could not read"

maxHeadingLevelParser :: OrgParser ()
maxHeadingLevelParser = do
  pState <- get
  _ <- string' "#+lilac_maxHeadingLevel: "
  _ <- many $ char ' '
  val <- signedIntParser "lilac_maxHeadingLevel"
  let opc = pState.orgParserConf {maxHeadingLevel = val}
  put pState {orgParserConf = opc}

maxListLevelParser :: OrgParser ()
maxListLevelParser = do
  pState <- get
  _ <- string' "#+lilac_maxListLevel: "
  _ <- many $ char ' '
  val <- signedIntParser "lilac_maxListLevel"
  let opc = pState.orgParserConf {maxListLevel = val}
  put pState {orgParserConf = opc}

signedIntParser :: Text -> OrgParser Int
signedIntParser key = do
  o <- MP.getOffset
  sign <- MP.option "" $ string "-" <|> ("" <$ string "+")
  digits <- MP.takeWhileP (Just "digit") isDigit
  spacesToEndOfLine
  atEndOfLine <- MP.option False $ True <$ MP.lookAhead (char '\n') --
  case readMaybe . T.unpack $ sign <> digits of
    Just val
      | atEndOfLine,
        T.length digits <= 9 -> --
          val <$ skipNewlinesAndComments
    _ -> do
      MP.setOffset o
      fail
        $ "only a whole number of at most 9 digits, such as 5, 0, or -1, can come after \"#+"
        <> T.unpack key
        <> ":\""

cellParser :: OrgParser Cell
cellParser = do
  cell <-
    lexeme
      $ MP.choice
        [ failIfLineOfSpaces >> MP.empty, --
          toggle False True False $ listItemStartParser,
          toggle False False False $ listItemsEndParser,
          failIfBlockInsideListItem,
          toggle False False True $ resetIndent headingParser,
          toggle False False True $ resetIndent richBlockStartParser,
          toggle False False True $ resetIndent richBlockEndParser,
          toggle False False True $ resetIndent blockParser,
          failIfBlockHeadersWithoutBlock,
          toggle False False True $ resetIndent figureParser,
          toggle False False True $ resetIndent tableParser,
          failIfKeywordsWithoutCell,
          toggle False False True $ resetIndent mathFragmentStandaloneParser,
          toggle True False True $ resetIndent footnoteDefinitionParser,
          toggle False False True $ resetIndent bibliographyLocationParser,
          toggle False False True $ resetIndent glossaryLocationParser,
          toggle False False False $ resetIndent paragraphParser,
          detectInvalidIndentation
        ]
  modify (\s -> s {bracketBalance = 0}) --
  when (cell /= CListItem [])
    $ modify (\s -> s {cellNumber = LCI $ s.cellNumber.unLCI + 1})
  pure cell
  where
    resetIndent :: OrgParser a -> OrgParser a --
    resetIndent p = do
      a <- p
      modify (\s -> s {continuationIndent = 0})
      pure a
    toggle :: Bool -> Bool -> Bool -> OrgParser a -> OrgParser a
    toggle prevCellIsFootnote prevCellHasListHeadMarker nonGlossaryTermAssertion p = do
      a <- p
      when nonGlossaryTermAssertion $ failIfUnexpectedNonGlossaryTerm
      modify $ \s ->
        s
          { prevCellIsFootnote = prevCellIsFootnote,
            prevCellHasListHeadMarker = prevCellHasListHeadMarker
          }
      pure a

detectInvalidIndentation :: OrgParser Cell
detectInvalidIndentation = do
  _ <- MP.hidden $ onlySpaces
  bullet <- MP.optional . MP.try . MP.lookAhead $ do
    c <- MP.oneOf ['+', '*'] --
    _ <- char ' '
    pure c
  void
    $ MP.fancyFailure --
    . Set.singleton
    . MP.ErrorFail
    $ case bullet of
      Just '*' ->
        "a heading cannot have spaces before its \"*\", and Lilac only takes \"-\" as the bullet of an unordered list"
      Just c -> "Lilac only takes \"-\" as the bullet of an unordered list, not " <> show [c]
      Nothing -> "invalid indentation" --
  pure $ CListItem [] --

headingParser :: OrgParser Cell
headingParser = do
  pState <- get
  _ <- MP.try $ MP.lookAhead (starsParser >> char ' ')
  let opc = pState.orgParserConf
  stars <- starsParser
  o <- MP.getOffset
  when (opc.maxHeadingLevel < 0) $ do
    fail
      $ "headings prohibited because lilac_maxHeadingLevel < 0"
  let lenStars = T.length stars
      currentHeadingLevel = pState.headingLevel
  when (opc.maxHeadingLevel > 0 && lenStars > opc.maxHeadingLevel) $ do
    fail
      $ "found "
      <> show lenStars
      <> " asterisks for this heading, but "
      <> "lilac_maxHeadingLevel = "
      <> show opc.maxHeadingLevel
  failIfHeadingNestsWithoutDirectParent currentHeadingLevel lenStars
  _ <- char ' '
  hasNoText <- --
    MP.option False . MP.try . MP.lookAhead $ do
      spacesToEndOfLine
      True <$ char '\n'
  when hasNoText $ fail "a heading needs text after its \"*\""
  failIfLeftOutHeading --
  modify (\s -> s {insideHeading = True})
  prose <- proseParser $ whitespaceCompressor spacesInsideHeading --
  spacesToEndOfLine
  _ <- char '\n'
  failIfLeftoverActiveStyles
  when (pState.activeRichBlock /= "") $ do
    MP.setOffset o
    fail "headings are not allowed inside rich blocks"
  failIfPlanningLine --
  props <- propertiesDrawerParser
  let maybeHeadingOid = lookup "ID" props
      newHeadingSection = genSectionNumber lenStars pState.headingSectionNumber
      newHeadingOidStack =
        genHeadingOidStack
          maybeHeadingOid
          lenStars
          pState.headingOidStack
      recordHeadingOid maybeText oids
        | Just headingOidText <- maybeText,
          Just headingOid <- Lilac.Types.fromText headingOidText =
            headingOid : oids
        | otherwise = oids
  modify
    ( \s ->
        s
          { headingLevel = lenStars,
            headingSectionNumber = newHeadingSection,
            headingOidStack = newHeadingOidStack,
            headingOids = recordHeadingOid maybeHeadingOid s.headingOids,
            insideHeading = False --
          }
    )
  pure
    $ CHeading
      Heading
        { level = lenStars,
          section = newHeadingSection,
          body = compressProse prose,
          meta = props
        }
  where
    starsParser :: OrgParser Text
    starsParser = MP.takeWhile1P (Just "heading star") (\c -> c == '*')
    spacesInsideHeading :: OrgParser Text
    spacesInsideHeading = do
      _ <- MP.try . MP.lookAhead $ onlySpaces >> MP.satisfy (\c -> c /= '\n' && c /= '\t')
      onlySpaces

failIfLeftOutHeading :: OrgParser ()
failIfLeftOutHeading = do
  o <- MP.getOffset
  pState <- get
  text <- T.stripEnd <$> MP.lookAhead (MP.takeWhileP Nothing (/= '\n'))
  let afterKeyword = dropPriority $ dropKeyword pState.todoKeywords text --
      firstWord = T.takeWhile (not . isSpaceOrTab) afterKeyword
      lastWord = T.takeWhileEnd (not . isSpaceOrTab) text
      tags = filter (not . T.null) $ T.splitOn ":" lastWord
      hasRoomForTag = T.length lastWord > 2
      isTagGroup =
        hasRoomForTag
          && T.isPrefixOf ":" lastWord
          && T.isSuffixOf ":" lastWord
          && not (null tags)
          && all (T.all isTagChar) tags
      tagOffset = o + T.length text - T.length lastWord
  when (firstWord == "COMMENT") $ do
    MP.setOffset $ o + T.length text - T.length afterKeyword
    fail
      "\"COMMENT\" at the start of a heading would be woven as text, along with everything under the heading, but Orgmode leaves all of it out of what it exports and tangles; to leave text out of the page, put it in a \"#+begin_comment\" block"
  when isTagGroup $ do
    when ("ARCHIVE" `elem` tags) $ do
      MP.setOffset tagOffset
      fail
        "the tag \":ARCHIVE:\" would be woven as text, along with everything under the heading, but Orgmode leaves out what is under it, and doesn't tangle its blocks; take out the tag, or move the heading to a document that isn't woven"
    when ("noexport" `elem` tags) $ do
      MP.setOffset tagOffset
      fail
        "the tag \":noexport:\" would be woven as text, along with everything under the heading, but Orgmode leaves all of it out of what it exports; take out the tag, and leave out of the document what isn't meant to be woven"
  where
    isSpaceOrTab c = c == ' ' || c == '\t'
    isTagChar c = isAlphaNum c || c `elem` ['_', '@', '#', '%']
    dropKeyword :: [Text] -> Text -> Text
    dropKeyword keywords t =
      let word = T.takeWhile (not . isSpaceOrTab) t
       in if word `elem` keywords
            then T.dropWhile isSpaceOrTab $ T.drop (T.length word) t
            else t
    dropPriority :: Text -> Text
    dropPriority t
      | Just afterOpening <- T.stripPrefix "[#" t,
        (priority, afterPriority) <- T.span isAlphaNum afterOpening,
        not (T.null priority),
        Just rest <- T.stripPrefix "]" afterPriority,
        T.null rest || T.any isSpaceOrTab (T.take 1 rest) =
          T.dropWhile isSpaceOrTab rest
      | otherwise = t

failIfHeadingNestsWithoutDirectParent :: Int -> Int -> OrgParser ()
failIfHeadingNestsWithoutDirectParent current found =
  when (found > current + 1) $ do
    fail
      $ "headings may not skip levels (expected level "
      <> expected
      <> ", not "
      <> show found
      <> ")"
  where
    expected
      | current == 0 = "1" --
      | otherwise = "1 to " <> show (current + 1)

genSectionNumber :: Int -> [Int] -> [Int]
genSectionNumber level prevSection
  | null prevSection = 1 : (take (level - 1) $ repeat 0)
  | length prevSection == level = bumpDeepestSection prevSection
  | length prevSection > level =
      bumpDeepestSection
        $ drop (length prevSection - level) prevSection
  | otherwise =
      let levelDiff = (level - length prevSection - 1)
       in (1 : (take levelDiff $ repeat 0)) <> prevSection --
  where
    bumpDeepestSection :: [Int] -> [Int]
    bumpDeepestSection [] = []
    bumpDeepestSection (x : xs) = x + 1 : xs

genHeadingOidStack :: Maybe Text -> Int -> [Maybe OID] -> [Maybe OID]
genHeadingOidStack maybeId level old
  | length old == 0 = [newId]
  | length old == level = newId : drop 1 old
  | length old < level =
      let nothings = take (levelDiff - 1) $ repeat Nothing
       in (newId : nothings) <> old
  | otherwise = newId : (drop (abs levelDiff + 1) old)
  where
    levelDiff = level - length old
    newId = Lilac.Types.fromText =<< maybeId

propertiesDrawerParser :: OrgParser (Map Text Text)
propertiesDrawerParser = propertiesParser <|> (pure $ fromList [])

propertiesParser :: OrgParser (Map Text Text)
propertiesParser = do
  lexeme $ endLineParser ":PROPERTIES:" --
  entries <- many $ (,) <$> MP.getOffset <*> lexeme propertiesEntryParser
  endLineParser ":END:"
  failIfRepeatedKey --
    (\key -> "the property \":" <> key <> ":\"")
    [(offset, (T.toUpper key, value)) | (offset, (key, value)) <- entries]
  pure . fromList $ map snd entries

failIfMisplacedPropertiesDrawer :: OrgParser ()
failIfMisplacedPropertiesDrawer = do
  o <- MP.getOffset
  isDrawer <- MP.option False $ True <$ endLineParser ":PROPERTIES:" --
  when isDrawer $ do
    MP.setOffset o
    fail
      "a properties drawer has to come right after its heading line, with nothing between them, or else it is woven as text and the heading doesn't get its properties"

failIfFixedWidthLine :: OrgParser ()
failIfFixedWidthLine = do
  o <- MP.getOffset
  isFixedWidth <-
    MP.option False . MP.try $ do
      _ <- MP.takeWhileP Nothing (== ' ')
      _ <- char ':'
      True <$ (void (char ' ') <|> MP.lookAhead (void (char '\n') <|> MP.eof))
  when isFixedWidth $ do
    MP.setOffset o
    fail
      "fixed-width lines, such as \": text\", are not supported; put the text in a \"#+begin_example\" block instead"

failIfTableElTable :: OrgParser ()
failIfTableElTable = do
  o <- MP.getOffset
  isTableEl <-
    MP.option False . MP.try $ do
      _ <- string "+-" <|> string "+="
      _ <- MP.takeWhileP Nothing (`elem` ['+', '-', '='])
      spacesToEndOfLine
      True <$ MP.lookAhead (char '\n')
  when isTableEl $ do
    MP.setOffset o
    fail
      "tables of the table.el package, which start with a line such as \"+---+---+\", are not supported; write an Org table, with a \"|\" at the start of each row, instead"

failIfPlanningLine :: OrgParser ()
failIfPlanningLine = do
  o <- MP.getOffset
  keyword <-
    MP.optional . MP.try . MP.lookAhead $ do
      _ <- MP.takeWhileP Nothing (== ' ')
      MP.choice $ map (MP.try . string) ["SCHEDULED:", "DEADLINE:", "CLOSED:", "CLOCK:"]
  forM_ keyword $ \k -> do
    _ <- MP.takeWhileP Nothing (/= '\n')
    MP.setOffset o
    fail
      $ "Orgmode leaves a \""
      <> T.unpack k
      <> "\" line out of what it exports, but Lilac would weave it as text; leave it out of the document"

propertiesEntryParser :: OrgParser (Text, Text)
propertiesEntryParser = do
  MP.notFollowedBy $ string' ":END:"
  _ <- char ':'
  keyOffset <- MP.getOffset
  rawKey <- MP.label "property key" . MP.some $ MP.noneOf ['\n', ':', ' ']
  let key
        | T.toUpper (T.pack rawKey) == "ID" = "ID" --
        | otherwise = T.pack rawKey
  failIfHeaderArgs keyOffset key --
  _ <- char ':'
  _ <- onlySpaces
  valueOffset <- MP.getOffset
  value <-
    T.dropWhileEnd isSpaceOrTab --
      . T.pack
      <$> MP.manyTill
        (MP.label "property value" MP.anySingle)
        (char '\n')
  when (key == "ID" && isNothing (Lilac.Types.fromText value)) $ do
    MP.setOffset valueOffset
    fail $ "ID " <> show value <> " is not a UUID" --
  case Lilac.Types.fromText value of
    Just oid | key == "ID" -> failIfRepeatedHeadingOid valueOffset value oid --
    _ -> pure ()
  pure (key, value)
  where
    isSpaceOrTab c = c == ' ' || c == '\t'

failIfRepeatedHeadingOid :: Int -> Text -> OID -> OrgParser ()
failIfRepeatedHeadingOid offset value oid = do
  pState <- get
  let owner
        | oid == pState.docOid = Just "the document"
        | oid `elem` pState.headingOids = Just "another heading"
        | otherwise = Nothing
  when pState.insideHeading
    . forM_ owner
    $ \ownerName -> do
      MP.setOffset offset
      fail $ "ID " <> show value <> " is already the ID of " <> ownerName

proseParser :: OrgParser Text -> OrgParser Prose
proseParser spaceConsumer = do
  pState <- get
  let avoidCitations = pState.insideCitation
  a <- MP.choice $ baseParsers avoidCitations --
  b <-
    MP.many
      $ MP.choice (spacePTokenParser : baseParsers avoidCitations) --
  pure . Prose . filter nonEmpty $ a : b
  where
    spacePTokenParser = do
      s <- spaceConsumer
      st <- get
      pure
        $ PTokenStyledText
          StyledText {body = s, style = st.styleMask}
    baseParsers avoidCitations
      | avoidCitations =
          [ PTokenStyledText <$> plainWordsParser, --
            parseLink,
            PTokenMathFragment <$> mathFragmentInlineParser spaceConsumer,
            PTokenStyledText <$> styleMarkerParser,
            PTokenStyledText <$> styledTextParser
          ]
      | otherwise =
          [ PTokenStyledText <$> plainWordsParser,
            PTokenCitation <$> citationParser,
            parseLink,
            PTokenMathFragment <$> mathFragmentInlineParser spaceConsumer,
            PTokenStyledText <$> styleMarkerParser,
            PTokenStyledText <$> styledTextParser
          ]
    nonEmpty :: PToken -> Bool
    nonEmpty = \case
      PTokenStyledText styledText -> not $ T.null styledText.body
      _ -> True
    parseLink :: OrgParser PToken
    parseLink = do
      link <- linkParser
      s <- get
      pure $ PTokenLink link s.linkNumber

proseSpaceConsumer :: Int -> OrgParser Text
proseSpaceConsumer expectedIndentLen = do
  _ <- beLessGreedy
  spaceConsumer
  where
    spaceConsumer :: OrgParser Text
    spaceConsumer =
      MP.choice
        [ onlySpaces, --
          newlineAndIndentParser expectedIndentLen
        ]
    beLessGreedy :: OrgParser ()
    beLessGreedy = do
      pState <- get
      let toAvoid =
            [ (pState.insideCitePrefix, spaceConsumer >> citeIdParser)
            ]
      forM_
        toAvoid
        $ \(condition, p) -> when condition $ MP.notFollowedBy p

whitespaceCompressor :: OrgParser Text -> OrgParser Text
whitespaceCompressor spaceConsumer = do
  _ <- spaceConsumer --
  MP.lookAhead
    $ MP.choice
      [ MP.eof >> pure "",
        footnoteReferenceParser >> pure "", --
        MP.anySingle >> pure " "
      ]

onlySpaces :: OrgParser Text
onlySpaces = MP.takeWhile1P (Just "space") (== ' ') --

styleMarkers :: Map Char Style
styleMarkers =
  fromList
    [ ('*', Bold),
      ('/', Italic),
      ('_', Underline),
      ('=', Verbatim),
      ('~', Code)
    ]

failIfLeftoverActiveStyles :: OrgParser ()
failIfLeftoverActiveStyles = do
  pState <- get
  let (StyleMask mask) = pState.styleMask
  when (mask /= 0) $ do
    case reverse pState.styleMarkerOffsets of
      ((c, o) : _) -> do
        MP.setOffset o --
        fail
          $ "this "
          <> quote [c]
          <> " turns on a style that is not turned off again;"
          <> " write "
          <> quote ['\\', c]
          <> " for a plain "
          <> quote [c]
      [] ->
        fail
          $ "leftover active styles: "
          <> (show $ maskToStyles $ StyleMask mask)
  where
    quote :: String -> String
    quote s = "\"" <> s <> "\""

styleMarkerParser :: OrgParser StyledText
styleMarkerParser = do
  pState <- get

  let mask = pState.styleMask
  o <- MP.getOffset
  c <- MP.satisfy $ isStyleMarker mask
  style <- charToStyle c
  emptyPair <-
    if style `elem` maskToStyles mask
      then pure False
      else MP.option False $ True <$ char c --
  if emptyPair
    then pure StyledText {body = T.pack [c, c], style = mask}
    else do
      styleMask <- toStyleMask c
      let newMask = styleMaskFlip mask styleMask --
      put
        pState
          { styleMask = newMask,
            styleMarkerOffsets =
              if style `elem` maskToStyles mask --
                then filter ((/= c) . fst) pState.styleMarkerOffsets
                else (c, o) : pState.styleMarkerOffsets
          }
      pure
        StyledText
          { body = "",
            style = newMask
          }

isStyleMarker :: StyleMask -> Char -> Bool
isStyleMarker styleMask c
  | isVerbatim styleMask = c == '='
  | isCode styleMask = c == '~'
  | otherwise = member c styleMarkers

styledTextParser :: OrgParser StyledText
styledTextParser = do
  pState <- get

  let mask = pState.styleMask
  text <- textParser mask

  pure
    StyledText
      { body = text,
        style = mask
      }

textParser :: StyleMask -> OrgParser Text
textParser styleMask
  | isVerbatim styleMask || isCode styleMask = verbatimCodeParser styleMask
  | otherwise = do
      o <- MP.getOffset
      word <-
        MP.choice
          [ inlineSourceBlockParser, --
            macroParser, --
            targetParser, --
            exportSnippetParser, --
            MP.try $ slashSeparatedWords,
            MP.label "normal characters" normalChars,
            escapedSymbolParser styleMask, --
            tabParser --
          ]
      pState <- get
      let haveNotSeenGlossaryTermDelimiterYet =
            pState.insideParagraph && pState.glossaryTermOffset == 0
          wordIsGlossaryTermDelimiter = word == "::" && isEmptyMask styleMask
          glossaryTermDefined =
            haveNotSeenGlossaryTermDelimiterYet
              && wordIsGlossaryTermDelimiter
              && pState.prevCellHasListHeadMarker
      when glossaryTermDefined $ do
        if
          | Just (term, _) <- pState.glossaryTermLevel ->
              fail
                $ "cannot nest glossary terms; finish your definition of "
                <> show term
                <> " first"
          | (level : _) <- pState.listLevels,
            Nothing <- level.number ->
              modify (\s -> s {glossaryTermOffset = o}) --
          | otherwise -> pure ()
      pure word
  where
    normalChars :: OrgParser Text
    normalChars = do
      c <- normalChar
      cs <- normalCharsAfter c
      pure . T.pack $ c : cs
    normalCharsAfter :: Char -> OrgParser [Char]
    normalCharsAfter prev =
      MP.option [] $ do
        pState <- get
        when
          ( not (isAlphaNumChar prev) --
              && not pState.insideCitation
              && not pState.insideCitePrefix
              && not pState.insideLinkDisplayName
          )
          $ MP.notFollowedBy rawLinkStartParser
        when (not pState.insideLinkDisplayName) --
          . MP.notFollowedBy
          $ char '<'
          >> MP.choice (map (MP.try . string) protocolsWeb)
        c <- normalChar
        (c :) <$> normalCharsAfter c
    normalChar :: OrgParser Char
    normalChar = do
      pState <- get
      let toAvoid =
            [ ( pState.insideTableCell && not pState.insideLinkDisplayName,
                string "|" --
              ),
              (pState.insideCitation, string ";"),
              (pState.insideCitePrefix, citeIdParser),
              ( pState.insideCitation
                  && (pState.bracketBalance == 0),
                string "]"
              ),
              (pState.insideLinkDisplayName, string "]]"),
              ( not pState.insideCitation
                  && not pState.insideCitePrefix
                  && not pState.insideLinkDisplayName,
                string "[["
              ),
              ( not pState.insideCitation
                  && not pState.insideCitePrefix
                  && not pState.insideLinkDisplayName,
                footnoteReferenceParser --
              )
            ]
      forM_
        toAvoid
        $ \(condition, p) -> when condition $ MP.notFollowedBy p
      c <- MP.satisfy isNormalChar
      let bracketBalanceDiff
            | c == '[' = 1
            | c == ']' = -1
            | otherwise = 0
      modify (\s -> s {bracketBalance = s.bracketBalance + bracketBalanceDiff})
      pure c
    isNormalChar c =
      notMember c styleMarkers
        && (not (isSpace c) || not (isAscii c)) --
        && (not $ c == '\\')
    tabParser :: OrgParser Text
    tabParser = do
      o <- MP.getOffset
      _ <- MP.hidden $ char '\t'
      MP.setOffset o
      fail "prose cannot have a tab in it; use spaces instead"

escapedSymbolParser :: StyleMask -> OrgParser Text
escapedSymbolParser styleMask = do
  _ <- char '\\'
  s <-
    MP.choice
      [ do
          c <- MP.satisfy (\c -> isStyleMarker styleMask c || c == '\\')
          pure $ T.singleton c,
        string "n",
        string "vert{}",
        failForMathInProse, --
        failForUnknownEscape --
      ]
  pure $ case s of
    "vert{}" -> "|"
    "n" -> "\n"
    _ -> s
  where
    failForUnknownEscape :: OrgParser Text
    failForUnknownEscape =
      fail
        $ "a backslash can only come before one of *, /, _, =, ~, or \\ (to write that character),"
        <> " \"n\" (to write a newline), or \"vert{}\" (to write a \"|\")"
    failForMathInProse :: OrgParser Text
    failForMathInProse = do
      o <- MP.getOffset
      start <-
        MP.choice
          [ do
              _ <- string "begin{"
              env <- MP.takeWhile1P Nothing (`notElem` ['}', '\n'])
              _ <- char '}'
              pure env,
            string "["
          ]
      MP.setOffset o --
      fail $ case start of
        "[" ->
          "a \"\\[\" must start a line of its own, after an empty line;"
            <> " for math inside a paragraph, write \"\\( ... \\)\""
        "equation" ->
          "a \"\\begin{equation}\" must start a line of its own, after an empty line"
        env ->
          "Lilac does not support \"\\begin{"
            <> T.unpack env
            <> "}\"; the only LaTeX environment it reads is \"\\begin{equation}\","
            <> " so put others inside it or inside \"\\[ ... \\]\""
            <> " (for example, \"\\begin{aligned}\" instead of \"\\begin{align}\")"

verbatimCodeParser :: StyleMask -> OrgParser Text
verbatimCodeParser styleMask = do
  pState <- get
  let insideTableCell = pState.insideTableCell
  parts <-
    MP.some
      $ MP.choice
        [ escapedSymbol insideTableCell, --
          MP.takeWhile1P Nothing $ isNotClosingOrEscape insideTableCell
        ]
  pure $ T.concat parts
  where
    escapedSymbol :: Bool -> OrgParser Text
    escapedSymbol insideTableCell = do
      _ <- char '\\'
      vert <-
        if insideTableCell
          then MP.optional $ string "vert{}" --
          else pure Nothing
      if isJust vert then pure "|" else escapedChar
    escapedChar :: OrgParser Text
    escapedChar =
      MP.option "\\" $ do
        c <- MP.satisfy (\c -> not $ isSpace c) --
        if
          | isVerbatim styleMask && c `elem` ['=', '\\'] -> pure $ T.singleton c
          | isCode styleMask && c `elem` ['~', '\\'] -> pure $ T.singleton c
          | otherwise -> pure $ "\\" <> T.singleton c
    isNotClosingOrEscape :: Bool -> Char -> Bool
    isNotClosingOrEscape insideTableCell c
      | c == '\n' = False --
      | insideTableCell && c == '|' = False --
      | isVerbatim styleMask = c /= '=' && c /= '\\'
      | otherwise = c /= '~' && c /= '\\'

slashSeparatedWords :: OrgParser Text
slashSeparatedWords = do
  pState <- get
  let pipeEndsWord =
        pState.insideTableCell && not pState.insideLinkDisplayName
      wordParser :: OrgParser Text
      wordParser = do
        _ <- cannotStartWithClosingPunc
        MP.takeWhile1P (Just "slash-separated words") $ isWordChar pipeEndsWord
  firstWord <- wordParser
  remainingWords <-
    MP.some $ do
      _ <- MP.notFollowedBy $ MP.choice [string "/ ", string "/\n"]
      _ <- char '/'
      word <- wordParser
      pure $ "/" <> word
  when (lastWordIsMeaningless $ reverse remainingWords)
    $ fail "last word is not meaningful; unlikely to be intended as a slash-separated-word"
  let allWords = firstWord : remainingWords
  when (hasLinkDelimiter allWords)
    $ fail "has link delimiter \"[[\"; unlikely to be intended as a slash-separated-word"
  pure $ T.concat allWords
  where
    cannotStartWithClosingPunc :: OrgParser ()
    cannotStartWithClosingPunc =
      MP.notFollowedBy
        $ MP.choice
          [ string "]",
            string "}",
            string ")",
            string "]]"
          ]
    isWordChar :: Bool -> Char -> Bool
    isWordChar pipeEndsWord c =
      not (isSpace c)
        && notElem c (keys styleMarkers <> "\\]})") --
        && not (pipeEndsWord && c == '|') --
    lastWordIsMeaningless :: [Text] -> Bool
    lastWordIsMeaningless = \case
      [] -> True
      (lastWord : [])
        | lastWord `elem` ["/.", "/,", "/:"] -> True
        | otherwise -> False
      _ -> False
    hasLinkDelimiter :: [Text] -> Bool
    hasLinkDelimiter = or . map ("[[" `T.isInfixOf`)

maskToStyles :: StyleMask -> [Style]
maskToStyles (StyleMask mask) = foldl' f [] $ zip [0 ..] $ toListLE mask
  where
    f :: [Style] -> (Int, Bool) -> [Style]
    f acc (idx, b) =
      if b
        then (toEnum idx) : acc
        else acc

toStyleMask :: (MonadFail m) => Char -> m StyleMask
toStyleMask cs = pure =<< styleToStyleMask =<< charToStyle cs

charToStyle :: (MonadFail m) => Char -> m Style
charToStyle c = case lookup c styleMarkers of
  Just style -> pure style
  Nothing -> fail $ "programmer error: unrecognized style marker " <> (show c)

styleToStyleMask :: (MonadFail m) => Style -> m StyleMask
styleToStyleMask s = pure $ StyleMask (setBit 0 $ fromEnum s)

styleMaskFlip :: StyleMask -> StyleMask -> StyleMask
styleMaskFlip (StyleMask a) (StyleMask b) = StyleMask $ a .^. b

isVerbatim :: StyleMask -> Bool
isVerbatim (StyleMask a) = testBit a (fromEnum Verbatim)

isCode :: StyleMask -> Bool
isCode (StyleMask a) = testBit a (fromEnum Code)

isEmptyMask :: StyleMask -> Bool
isEmptyMask (StyleMask a) = a == 0

compressProse :: Prose -> Prose
compressProse prose =
  Prose
    . reverse
    . dropUnnecessary --
    $ foldl' f [] prose.unProse
  where
    f :: [PToken] -> PToken -> [PToken]
    f [] token = token : []
    f
      ((t1@(PTokenStyledText (StyledText body1 style1))) : rest)
      t2@(PTokenStyledText (StyledText body2 style2))
        | style1 == style2 =
            (PTokenStyledText $ StyledText (T.concat [body1, body2]) style1)
              : rest
        | otherwise = t2 : t1 : rest
    f acc token = token : acc
    dropUnnecessary [] = []
    dropUnnecessary (((PTokenStyledText (StyledText " " _))) : rest) = rest
    dropUnnecessary (((PTokenStyledText (StyledText "" _))) : rest) = rest
    dropUnnecessary tokens = tokens

compressStyledText :: [StyledText] -> [StyledText]
compressStyledText = reverse . dropUnnecessary . foldl' f []
  where
    f :: [StyledText] -> StyledText -> [StyledText]
    f [] styledText = styledText : []
    f
      ((t1@(StyledText body1 style1)) : rest)
      t2@(StyledText body2 style2)
        | style1 == style2 =
            (StyledText (T.concat [body1, body2]) style1) : rest
        | otherwise = t2 : t1 : rest
    dropUnnecessary [] = []
    dropUnnecessary ((StyledText " " _) : rest) = rest
    dropUnnecessary ((StyledText "" _) : rest) = rest
    dropUnnecessary styledTexts = styledTexts

assertUniqueCellName :: Int -> Text -> OrgParser ()
assertUniqueCellName offset cellName = do
  pState <- get
  when (Set.member cellName pState.cellNames) $ do
    MP.setOffset offset --
    fail
      $ "cell name "
      <> show cellName
      <> " is not unique"
  put
    pState
      { cellNames = Set.insert cellName pState.cellNames
      }

assertUniqueLineLabel :: Text -> Int -> OrgParser ()
assertUniqueLineLabel lineLabel offset = do
  pState <- get
  when (member lineLabel pState.lineLabels) $ do
    MP.setOffset offset
    fail
      $ "line label "
      <> (show . T.drop 1 $ T.dropEnd 1 lineLabel)
      <> " is not unique"
  let num = pState.lineLabelNumber + 1
  put
    pState
      { lineLabels =
          insert
            lineLabel
            (num, Nothing)
            pState.lineLabels,
        lineLabelNumber = num
      }

linkParser :: OrgParser Link
linkParser = do
  failIfVerbatimOrCode
  failIfInlineFootnote

  o <- MP.getOffset
  (linkText, link) <-
    MP.match
      $ MP.choice
        [ MP.try oidLinkParser,
          protocolWebLinkParser, --
          angleLinkParser, --
          MP.try fileLinkParser,
          MP.try footnoteLinkParser,
          MP.try rawLinkParser
        ]
  pState <- get
  when pState.insideTableCell --
    . forM_ (T.findIndex (== '|') linkText)
    $ \i ->
      MP.registerParseError
        . MP.FancyError (o + i)
        . Set.singleton
        . MP.ErrorFail
        $ "a \"|\" ends a table cell, even inside a link, as in Orgmode;"
        <> " write \"%7C\" for a \"|\" in the target of a link, and \"\\vert{}\" in its description"

  modify
    ( \s ->
        s
          { linkNumber = s.linkNumber + 1
          }
    )

  pure link

linkDisplayNameParser :: OrgParser [StyledText]
linkDisplayNameParser = do
  pState <- get
  modify (\s -> s {insideLinkDisplayName = True})
  linkDisplayName <-
    MP.between
      (string "[")
      (string "]]")
      (proseParser' $ proseSpaceConsumer pState.continuationIndent)
  modify (\s -> s {insideLinkDisplayName = False})
  pure linkDisplayName
  where
    proseParser' :: OrgParser Text -> OrgParser [StyledText] --
    proseParser' spaceConsumer = do
      a <- MP.choice baseParsers
      b <- MP.many $ MP.choice (spaceParser : baseParsers)
      pure . filter nonEmpty $ a : b
      where
        spaceParser = do
          s <- whitespaceCompressor spaceConsumer
          pure StyledText {body = s, style = styleMaskFrom []}
        baseParsers =
          [ styleMarkerParser,
            styledTextParser
          ]
        nonEmpty :: StyledText -> Bool
        nonEmpty styledText = not $ T.null styledText.body

failIfVerbatimOrCode :: OrgParser ()
failIfVerbatimOrCode = do
  pState <- get
  let mask = pState.styleMask
  when (isVerbatim mask || isCode mask)
    $ fail "aborting because verbatim or code style is active"

protocolWebLinkParser :: OrgParser Link
protocolWebLinkParser = do
  _ <- MP.try . MP.lookAhead $ string "[[" >> protocolParser --
  _ <- string "[["
  o <- MP.getOffset
  maybeUri <- uriParser
  _ <- string "]"

  pState <- get
  let mask = pState.styleMask
      implicitName = maybeUri
      implicitNameStyledText =
        StyledText
          { body = implicitName,
            style = mask
          }
  displayName <-
    MP.choice
      [ MP.try $ string "]" >> pure [implicitNameStyledText],
        MP.try linkDisplayNameParser
      ]
  case N.parseURI (T.unpack $ encodeWebTarget maybeUri) of --
    Nothing -> do
      MP.setOffset o
      fail $ "the target of this link is not a valid URL: " <> T.unpack maybeUri
    Just uri ->
      pure
        $ Link
          { target = LinkTargetURI uri,
            name = displayName
          }
  where
    protocolParser :: OrgParser Text
    protocolParser = MP.choice $ map (MP.try . string) protocolsWeb
    uriParser :: OrgParser Text
    uriParser = do
      protocol <- protocolParser
      rest <- MP.some uriChunkParser
      pure $ protocol <> T.concat rest
    uriChunkParser :: OrgParser Text
    uriChunkParser =
      MP.choice
        [ do
            backslashes <- MP.takeWhile1P Nothing (== '\\') --
            let n = T.length backslashes
                halved = T.replicate (n `div` 2) "\\"
            bracket <- MP.optional . MP.lookAhead $ MP.oneOf ['[', ']']
            case bracket of
              Just b | odd n -> halved <> T.singleton b <$ MP.anySingle
              Just _ -> pure halved
              Nothing -> pure backslashes,
          MP.takeWhile1P (Just "name character") (\c -> c /= ']' && c /= '\\')
        ]

encodeWebTarget :: Text -> Text
encodeWebTarget =
  T.pack
    . encodeStrayPercents --
    . N.escapeURIString (\c -> N.isAllowedInURI c && c `notElem` ['[', ']']) --
    . T.unpack
    . T.intercalate " "
    . map T.strip
    . T.splitOn "\n"
  where
    encodeStrayPercents :: String -> String
    encodeStrayPercents = \case
      '%' : a : b : rest
        | isHexDigit a && isHexDigit b -> '%' : a : b : encodeStrayPercents rest
      '%' : rest -> "%25" <> encodeStrayPercents rest
      c : rest -> c : encodeStrayPercents rest
      [] -> []

angleLinkParser :: OrgParser Link
angleLinkParser = do
  _ <- MP.hidden . MP.try . MP.lookAhead $ char '<' >> MP.choice (map (MP.try . string) protocolsWeb)
  _ <- char '<'
  o <- MP.getOffset
  target <- MP.takeWhile1P (Just "angle link character") (\c -> c /= '>' && c /= '<' && c /= '\n')
  _ <- char '>'
  pState <- get
  case N.parseURI . T.unpack $ encodeWebTarget target of
    Nothing -> do
      MP.setOffset o
      fail $ "the target of this link is not a valid URL: " <> T.unpack target
    Just uri ->
      pure
        Link
          { target = LinkTargetURI uri,
            name = [StyledText {body = target, style = pState.styleMask}]
          }

fileLinkParser :: OrgParser Link
fileLinkParser = do
  maybeFilePath <-
    MP.between
      (string "[[")
      (string "]")
      filePathParser

  pState <- get
  let mask = pState.styleMask
      implicitName = maybeFilePath
      implicitNameStyledText =
        StyledText
          { body = implicitName,
            style = mask
          }
      filePath = T.unpack maybeFilePath
  displayName <-
    MP.choice
      [ MP.try $ string "]" >> pure [implicitNameStyledText],
        MP.try linkDisplayNameParser
      ]
  if
    | Just osPath <- P.encodeUtf filePath,
      P.isValid osPath ->
        pure
          $ Link
            { target = LinkTargetFilePath filePath,
              name = displayName
            }
    | otherwise -> fail $ "not a valid file path: " <> filePath
  where
    filePathParser :: OrgParser Text
    filePathParser = do
      _ <- string "file:"
      o <- MP.getOffset
      fp <- MP.takeWhile1P (Just "name character") (/= ']')
      registerFilePathErrors o fp --
      pure fp

registerFilePathErrors :: Int -> Text -> OrgParser ()
registerFilePathErrors offset path
  | "/" `T.isPrefixOf` path || "~" `T.isPrefixOf` path =
      register offset "a \"file:\" link needs a path relative to its document, because the site has no other files"
  | (beforeSearch, search) <- T.breakOn "::" path, --
    not $ T.null search =
      register (offset + T.length beforeSearch)
        $ "Lilac doesn't support search options in \"file:\" links; to link to a part of a Lilac document,"
        <> " use the ID of the document or of a heading, as in \"[[id:UUID::name]]\""
  | otherwise = pure ()
  where
    register :: Int -> String -> OrgParser ()
    register o =
      MP.registerParseError
        . MP.FancyError o
        . Set.singleton
        . MP.ErrorFail

rawLinkStartParser :: OrgParser ()
rawLinkStartParser =
  MP.choice
    [ MP.try $ do
        _ <- MP.takeWhile1P (Just "(raw link) protocol") isAlphaChar
        void $ string "://",
      MP.hidden . MP.try $ do
        _ <- string "mailto:" --
        void $ MP.satisfy isRawLinkChar
    ]

isRawLinkChar :: Char -> Bool
isRawLinkChar c = N.isAllowedInURI c && c `notElem` ['[', ']'] --

rawLinkParser :: OrgParser Link
rawLinkParser = do
  _ <- MP.try $ MP.lookAhead rawLinkStartParser
  candidate <-
    urlPrefix
      <$> MP.lookAhead (MP.takeWhile1P Nothing isRawLinkChar) --
  _ <- MP.takeP Nothing $ length candidate
  pState <- get
  case N.parseURI candidate of
    Nothing -> fail $ "(raw link) not a valid URI: " <> candidate
    Just uri ->
      pure
        Link
          { target = LinkTargetURI uri,
            name =
              [ StyledText
                  { body = T.pack candidate,
                    style = pState.styleMask --
                  }
              ]
          }
  where
    urlPrefix :: Text -> String
    urlPrefix = T.unpack . T.dropWhileEnd isTrailing . T.pack . takeBalanced 0 . T.unpack --
    takeBalanced :: Int -> String -> String
    takeBalanced _ [] = []
    takeBalanced depth (c : cs)
      | c == ')' && depth == 0 = [] --
      | c == '(' = c : takeBalanced (depth + 1) cs
      | c == ')' = c : takeBalanced (depth - 1) cs
      | otherwise = c : takeBalanced depth cs
    isTrailing :: Char -> Bool
    isTrailing c = isPunctuation c && c `notElem` ['/', ')'] --

inlineSourceBlockParser :: OrgParser Text
inlineSourceBlockParser = do
  o <- MP.getOffset
  text <-
    MP.hidden . MP.try $ do
      prefix <- string "src_" <|> string "call_"
      name <- MP.takeWhile1P Nothing (\c -> c `notElem` (" \t\n[]{}()" :: String))
      _ <- MP.lookAhead . MP.oneOf $ if prefix == "src_" then ['{', '['] else ['(', '[']
      pure $ prefix <> name
  MP.registerParseError
    . MP.FancyError o
    . Set.singleton
    . MP.ErrorFail
    $ "inline source blocks, such as \"src_sh{echo hi}\", and inline calls, such as \"call_square(4)\", are not supported;"
    <> " write the code as ~code~, or in a source block"
  pure text

macroParser :: OrgParser Text
macroParser = do
  o <- MP.getOffset
  text <-
    MP.hidden . MP.try $ do
      _ <- string "{{{"
      first <- MP.satisfy isAsciiLetter
      rest <- MP.takeWhileP Nothing (\c -> isAsciiLetter c || isDigit c || c == '-' || c == '_')
      arguments <- MP.option "" $ do
        _ <- char '('
        inside <- MP.takeWhileP Nothing (\c -> c /= ')' && c /= '\n')
        _ <- char ')'
        pure $ "(" <> inside <> ")"
      _ <- string "}}}"
      pure $ "{{{" <> T.cons first rest <> arguments <> "}}}"
  MP.registerParseError
    . MP.FancyError o
    . Set.singleton
    . MP.ErrorFail
    $ "macros, such as \"{{{title}}}\", are not supported, because Lilac doesn't expand them; write the text that it stands for instead"
  pure text
  where
    isAsciiLetter c = isAsciiLower c || isAsciiUpper c

targetParser :: OrgParser Text
targetParser = do
  o <- MP.getOffset
  text <-
    MP.hidden . MP.try $ do
      opening <- string "<<<" <|> string "<<"
      name <- MP.takeWhile1P Nothing (\c -> c `notElem` ['<', '>', '\n'])
      _ <- string $ T.replicate (T.length opening) ">"
      when (T.strip name /= name) $ fail "not a target"
      pure $ opening <> name <> T.replicate (T.length opening) ">"
  MP.registerParseError
    . MP.FancyError o
    . Set.singleton
    . MP.ErrorFail
    $ "targets, such as \"<<here>>\" and \"<<<here>>>\", are not supported;"
    <> " link to a named cell, or to a heading by its ID, instead"
  pure text

exportSnippetParser :: OrgParser Text
exportSnippetParser = do
  o <- MP.getOffset
  text <-
    MP.hidden . MP.try $ do
      _ <- string "@@"
      backend <- MP.takeWhile1P Nothing (\c -> isAsciiLower c || isAsciiUpper c || isDigit c || c == '-')
      _ <- char ':'
      value <- MP.manyTill (MP.satisfy (/= '\n')) (string "@@")
      pure $ "@@" <> backend <> ":" <> T.pack value <> "@@"
  MP.registerParseError
    . MP.FancyError o
    . Set.singleton
    . MP.ErrorFail
    $ "export snippets, such as \"@@html:<b>@@\", are not supported, because Lilac weaves the text of a document as it is"
  pure text

mathFragmentInlineParser :: OrgParser Text -> OrgParser MathFragment
mathFragmentInlineParser spaceConsumer = do
  failIfVerbatimOrCode

  pState <- get
  o <- MP.getOffset
  _ <- string "\\("
  latex <-
    MP.observing
      $ MP.manyTill (latexPiece pState.insideTableCell) (string "\\)")
  case latex of
    Left _ -> do
      MP.setOffset o --
      fail
        $ "this \"\\(\" starts inline math that is not closed by a \"\\)\""
        <> " in the same paragraph, heading, or table cell"
    Right pieces ->
      pure
        MathFragment
          { parentOid =
              firstParentOid pState.docOid pState.headingOidStack,
            meta = fromList [], --
            body = T.concat pieces
          }
  where
    latexPiece :: Bool -> OrgParser Text
    latexPiece insideTableCell =
      MP.choice
        [ T.singleton <$> MP.satisfy (isLatexChar insideTableCell),
          spaceConsumer
        ]
    isLatexChar :: Bool -> Char -> Bool
    isLatexChar insideTableCell c
      | c == '\n' = False --
      | otherwise = not (insideTableCell && c == '|') --

paragraphParser :: OrgParser Cell
paragraphParser = do
  MP.notFollowedBy
    . MP.choice
    $ map
      string'
      [ "#+end_", --
        "#+begin" --
      ]
  failIfMisplacedPropertiesDrawer --
  failIfFixedWidthLine --
  failIfTableElTable --
  pState <- get
  modify (\s -> s {insideParagraph = True, glossaryTermOffset = 0})
  prose <-
    proseParser
      . whitespaceCompressor
      $ proseSpaceConsumer pState.continuationIndent --
  failIfLeftoverActiveStyles --
  pState' <- get
  modify (\s -> s {insideParagraph = False})
  let isUnorderedList = case pState.listLevels of
        (level : _) -> isNothing level.number --
        [] -> False
  if pState'.glossaryTermOffset > 0 && isUnorderedList
    then convertToGlossaryTerm prose pState'.glossaryTermOffset --
    else do
      failIfUnexpectedNonGlossaryTerm
      pure . CParagraph $ compressProse prose

failIfUnexpectedNonGlossaryTerm :: OrgParser ()
failIfUnexpectedNonGlossaryTerm = do
  pState <- get
  let expectingOnlyGlossaryTerm =
        (((.onlyGlossaryTerms) =<< (pState.listLevels !!? 0)) == Just True)
  when (pState.prevCellHasListHeadMarker && expectingOnlyGlossaryTerm) $ do
    fail $ "all list items at this level must be a glossary term, because the first list item is a glossary term"
  let updatedListLevels =
        case pState.listLevels of
          (level : rest)
            | pState.prevCellHasListHeadMarker && level.onlyGlossaryTerms == Nothing ->
                level {onlyGlossaryTerms = Just False} : rest
            | otherwise -> pState.listLevels
          [] -> []
  modify (\s -> s {listLevels = updatedListLevels})

newlineAndIndentParser :: Int -> OrgParser Text
newlineAndIndentParser expectedIndentLen = do
  input <- MP.getInput
  if startsPlainLine expectedIndentLen input --
    then " " <$ MP.takeP Nothing (T.length "\n" + expectedIndentLen)
    else checkedNewlineAndIndentParser expectedIndentLen

startsPlainLine :: Int -> Text -> Bool
startsPlainLine expectedIndentLen input = case T.stripPrefix "\n" input of
  Nothing -> False
  Just line ->
    let (indent, rest) = T.splitAt expectedIndentLen line
     in T.all (== ' ') indent && T.any isAlphaChar (T.take 1 rest)

checkedNewlineAndIndentParser :: Int -> OrgParser Text
checkedNewlineAndIndentParser expectedIndentLen = do
  MP.notFollowedBy cellBoundary --
  pState <- get
  --
  when (pState.activeRichBlock /= "") $ do
    let richBlockEnd = "\n#+end_" <> pState.activeRichBlock
    MP.notFollowedBy $ string' richBlockEnd
  MP.notFollowedBy $ do
    _ <- string' "\n#+end_" --
    _ <- MP.takeWhileP Nothing (\c -> isAlphaNum c || c == '_' || c == '-')
    spacesToEndOfLine
    void (char '\n') <|> MP.eof
  MP.notFollowedBy $ string "\n" >> MP.optional onlySpaces >> commentLineStart --
  MP.notFollowedBy $ string "\n" >> footnoteReferenceParser --
  _ <- string "\n"
  failIfLineOfSpaces --
  failForListItemWithoutEmptyLine --
  failForCellWithoutEmptyLine --
  maybeIndent --
  failIfMisplacedPropertiesDrawer --
  failIfFixedWidthLine --
  pure " "
  where
    failForListItemWithoutEmptyLine :: OrgParser ()
    failForListItemWithoutEmptyLine = do
      o <- MP.getOffset
      indent <- MP.lookAhead $ MP.takeWhileP Nothing (== ' ')
      startsListItem <-
        MP.option False . MP.try . MP.lookAhead $ do
          _ <- string indent
          _ <- string "- " <|> (MP.takeWhile1P Nothing isDigit >> string ") ")
          pure True
      when (startsListItem && not (T.null indent)) $ do
        MP.setOffset $ o + T.length indent
        fail "a list item needs an empty line before it"
    failForCellWithoutEmptyLine :: OrgParser ()
    failForCellWithoutEmptyLine = do
      o <- MP.getOffset
      line <- MP.lookAhead $ MP.takeWhileP Nothing (/= '\n')
      let indent = T.takeWhile (== ' ') line
          rest = T.drop (T.length indent) line
          key = T.takeWhile isKeywordChar $ T.drop 2 rest
          blockType = T.takeWhile isKeywordChar . T.drop 8 $ T.toLower rest
          afterBlockType = T.drop (8 + T.length blockType) rest
          stars = T.takeWhile (== '*') rest
          kind :: Maybe String
          kind
            | "#+begin_" `T.isPrefixOf` T.toLower rest,
              not (T.null blockType),
              T.null afterBlockType || " " `T.isPrefixOf` afterBlockType =
                Just "a block"
            | "#+" `T.isPrefixOf` rest,
              not (T.null key),
              ":" `T.isPrefixOf` T.drop (2 + T.length key) rest =
                Just "a keyword line"
            | "|" `T.isPrefixOf` rest = Just "a table"
            | T.null indent,
              not (T.null stars),
              " " `T.isPrefixOf` T.drop (T.length stars) rest =
                Just "a heading"
            | otherwise = Nothing
      forM_ kind $ \k -> do
        MP.setOffset $ o + T.length indent
        fail $ k <> " needs an empty line before it"
    isKeywordChar c = isAlphaNum c || c == '_' || c == '-'
    maybeIndent = do
      failIfIndentMismatch --
      if (expectedIndentLen == 0)
        then nonSpace
        else MP.eof <|> exactIndent
    failIfIndentMismatch :: OrgParser ()
    failIfIndentMismatch = do
      o <- MP.getOffset
      indent <- MP.lookAhead $ MP.takeWhileP Nothing (== ' ')
      hasText <- MP.option False . MP.try . MP.lookAhead $ do
        _ <- string indent
        True <$ MP.satisfy (/= '\n')
      when (hasText && T.length indent /= expectedIndentLen) $ do
        MP.setOffset $ o + T.length indent
        fail
          $ "this line goes on the paragraph above it, so it must start "
          <> ( if expectedIndentLen == 0
                 then "at the start of the line"
                 else "after " <> show expectedIndentLen <> " spaces"
             )
          <> ", as the lines of that paragraph do; put an empty line before it if it starts something else"
    nonSpace :: OrgParser ()
    nonSpace = MP.notFollowedBy (char ' ')
    exactIndent :: OrgParser ()
    exactIndent = do
      _ <-
        MP.label "indentation for paragraph continuation"
          $ MP.count expectedIndentLen (char ' ')
      MP.notFollowedBy (char ' ')
      MP.notFollowedBy (char '\n')
      pure ()

plainWordsParser :: OrgParser StyledText
plainWordsParser = do
  input <- MP.getInput
  pState <- get
  let (run, rest) = T.span (\c -> isPlain c || c == ' ') input
      wholeWords --
        | T.null rest || T.isPrefixOf "\n" rest = run
        | otherwise = T.dropWhileEnd (/= ' ') run
      text = T.dropWhileEnd (== ' ') . fst $ T.breakOn "  " wholeWords --
  if T.null text || T.isPrefixOf " " text || isVerbatim pState.styleMask || isCode pState.styleMask
    then MP.empty
    else do
      _ <- MP.takeP Nothing $ T.length text
      pure StyledText {body = text, style = pState.styleMask}
  where
    isPlain :: Char -> Bool
    isPlain c = isAlphaNumChar c || c == ',' || c == '.' || c == '\''

cellBoundary :: OrgParser Text
cellBoundary = string "\n\n"

blockMetaEntryParser :: OrgParser (Text, Text)
blockMetaEntryParser = do
  _ <- string' "#+header: :"
  keyOffset <- MP.getOffset
  key <- MP.takeWhile1P (Just "(block meta) keyword letter") isKeywordLetter
  hasNoValue <-
    MP.option False . MP.try . MP.lookAhead $ do
      _ <- MP.takeWhileP Nothing isSpaceOrTab
      True <$ char '\n'
  when hasNoValue $ do
    MP.setOffset keyOffset
    fail $ case find ((== key) . fst) blockHeaderKeys of
      Nothing -> unknownHeader key
      Just _ -> "the block header " <> show (":" <> key) <> " needs a value" --
  _ <- char ' '
  _ <- MP.takeWhileP Nothing isSpaceOrTab --
  o <- MP.getOffset
  rawValue <-
    T.dropWhileEnd isSpaceOrTab --
      <$> MP.takeWhile1P (Just "value letter") (\c -> c /= '\n')
  _ <- char '\n'
  afterLine <- MP.getOffset
  MP.setOffset keyOffset
  allowedValues <- case find ((== key) . fst) blockHeaderKeys of --
    Nothing -> fail $ unknownHeader key
    Just (_, allowed) -> pure allowed
  MP.setOffset o
  when (not (null allowedValues) && notElem rawValue allowedValues) --
    . fail
    $ "the value of block header "
    <> show (":" <> key)
    <> " must be one of "
    <> (T.unpack $ T.intercalate ", " allowedValues)
    <> ", not "
    <> show rawValue
  when (any (T.isPrefixOf ":") . drop 1 $ T.words rawValue) --
    . fail
    $ "only one header may be given per \"#+header:\" line"
  when (key == "shebang" && not ("#!" `T.isPrefixOf` rawValue)) --
    . fail
    $ "the value of block header \":shebang\" must start with \"#!\", as in \"#!/bin/sh\", not "
    <> show rawValue
  when (key == "tangle") . forM_ (orgmodeTanglePathError rawValue) $ \errMsg -> do
    MP.setOffset o --
    fail errMsg
  MP.setOffset afterLine
  let value
        | key == "tangle" = T.pack . normaliseTanglePath $ T.unpack rawValue --
        | otherwise = rawValue
  when (key == "tangle" && (elem value ["", "."] || namesDirectory (T.unpack rawValue))) $ do
    MP.setOffset o --
    fail $ "tangle path " <> show rawValue <> " does not name a file"
  when (key == "tangle" && leavesDirectory (T.unpack value)) $ do
    MP.setOffset o --
    fail
      $ "tangle path "
      <> show rawValue
      <> " must stay inside the directory that it is tangled into, so it cannot be absolute or go up with \"..\""
  assertUniqueTanglePath key value o --
  pure (key, value)
  where
    unknownHeader :: Text -> String
    unknownHeader key =
      "unknown block header "
        <> show (":" <> key)
        <> "; the known headers are "
        <> (T.unpack . T.intercalate ", " $ map ((":" <>) . fst) blockHeaderKeys)
    isKeywordLetter c = or $ map ($ c) [isAsciiLower, isAsciiUpper, (== '-')] --
    isSpaceOrTab c = c == ' ' || c == '\t'
    namesDirectory path =
      hasTrailingPathSeparator path || elem (takeFileName path) [".", ".."]

blockHeaderKeys :: [(Text, [Text])]
blockHeaderKeys =
  [ ("collapsed", ["true", "false"]),
    ("hidden", ["true", "false"]),
    ("line-label", ["on", "off", "tangle"]),
    ("noweb", ["on", "off"]),
    ("shebang", []),
    ("tangle", [])
  ]

failIfBlockHeadersWithoutBlock :: OrgParser Cell
failIfBlockHeadersWithoutBlock = do
  _ <- MP.try . MP.lookAhead $ metaParser >> string' "#+header:"
  _ <- metaParser
  _ <- MP.some $ blockMetaEntryParser <* keywordLineEndParser 0 --
  failIfCellIndented --
  o <- MP.getOffset
  richBlockType <- --
    MP.optional . MP.try $ string' "#+begin_" >> MP.takeWhile1P Nothing isRichBlockTypeChar
  case richBlockType of
    Just richType -> do
      MP.setOffset $ o + T.length "#+begin_"
      fail
        . T.unpack
        $ "a rich block such as \"#+begin_"
        <> T.toLower richType
        <> "\" can't have \"#+header:\" lines; only a block such as \"#+begin_src\" takes them"
    Nothing ->
      fail "the \"#+header:\" lines must be followed by a block (\"#+begin_...\")"

failIfKeywordsWithoutCell :: OrgParser Cell
failIfKeywordsWithoutCell = do
  (key, _) <- MP.try . MP.lookAhead $ do
    keyAndValue <- lexeme metaEntryParser
    _ <- metaParser --
    MP.notFollowedBy $ string "\\[" <|> string "\\begin{equation}"
    pure keyAndValue
  _ <- metaParser --
  failIfCellIndented --
  atEnd <- MP.atEnd
  fail --
    $ (if atEnd then "the document ends" else "this comes")
    <> " after a "
    <> show ("#+" <> key <> ":")
    <> " line, but only a block, table, figure, or equation can come after one;"
    <> " the keywords of the document itself, such as \"#+title:\", go at its top"

failIfCellIndented :: OrgParser ()
failIfCellIndented = do
  o <- MP.getOffset
  spaces <- MP.lookAhead $ MP.takeWhileP Nothing (== ' ')
  when (not $ T.null spaces) $ do
    MP.setOffset $ o + T.length spaces
    fail "invalid indentation; the cell after these keywords must start where they start"

failIfBlockInsideListItem :: OrgParser Cell
failIfBlockInsideListItem = do
  pState <- get
  let indent = pState.continuationIndent
  when (indent == 0) MP.empty --
  _ <- MP.try . MP.lookAhead $ do
    _ <- MP.many . MP.try $ do
      _ <- string "#+" --
      MP.notFollowedBy $ string' "begin_"
      _ <- MP.takeWhileP Nothing (/= '\n')
      _ <- char '\n'
      string $ T.replicate indent " "
    string' "#+begin_"
  o <- MP.getOffset
  _ <- MP.anySingle --
  MP.setOffset $ o + T.length "#+" --
  fail
    $ "a block cannot go inside a list item; "
    <> "end the list first, and start the block at the beginning of the line"

assertUniqueTanglePath :: Text -> Text -> Int -> OrgParser ()
assertUniqueTanglePath "tangle" path offset = do
  pState <- get
  when (Set.member path pState.tanglePaths)
    $ do
      MP.setOffset $ offset
      fail $ "tangle path " <> show path <> " is not unique"
  put
    pState
      { tanglePaths = Set.insert path pState.tanglePaths
      }
assertUniqueTanglePath _ _ _ = pure ()

normaliseTanglePath :: FilePath -> FilePath
normaliseTanglePath =
  joinPath . reverse . foldl' collapse [] . splitDirectories . normalise
  where
    collapse (dir : dirs) ".."
      | dir /= "..", not (isAbsolute dir) = dirs --
    collapse dirs part = part : dirs

leavesDirectory :: FilePath -> Bool
leavesDirectory path = isAbsolute path || elem ".." (splitDirectories path)

orgmodeTanglePathError :: Text -> Maybe String
orgmodeTanglePathError path
  | path == "no" =
      Just --
        "\":tangle no\" would write the block to a file named \"no\", but Orgmode reads it as \"don't tangle this block\"; to not tangle a block, leave out its \":tangle\" header, and for a file named \"no\", write \":tangle ./no\""
  | path == "yes" =
      Just --
        "\":tangle yes\" would write the block to a file named \"yes\", but Orgmode reads it as \"tangle to a file named after the Org file\"; give the path of the file, as in \":tangle foo.sh\", and for a file named \"yes\", write \":tangle ./yes\""
  | T.isPrefixOf "\"" path =
      Just --
        $ "tangle path "
        <> show path
        <> " would keep its quotes as part of the name of the file; leave them out, because the path is the rest of the line, and may have spaces in it"
  | T.isPrefixOf "~" path =
      Just --
        $ "tangle path "
        <> show path
        <> " starts with \"~\", which Orgmode reads as the home directory, but Lilac would make a directory named \"~\"; a tangle path is always relative to the --out-dir of \"lilac tangle\""
  | otherwise = Nothing

blockParser :: OrgParser Cell
blockParser = do
  pState <- get
  (blockName, metaKVs, blockType, srcLang) <- blockStartParser
  let nowebOff =
        (== Just "off") --
          $ lookup "noweb" metaKVs
      lineLabelOff =
        (== Just "off")
          $ lookup "line-label" metaKVs
  modify (\s -> s {insideBlock = True})
  bTokens <- --
    MP.choice --
      [ zeroBTokensParser blockType,
        someBTokensParser blockType (not nowebOff) (not lineLabelOff)
      ]
  let newAnonBlockNumber = case blockName of
        Just _ -> pState.anonBlockNumber
        Nothing -> pState.anonBlockNumber + 1
      anonBlockMeta = case blockName of --
        Just _ -> Nothing
        Nothing -> Just ("__anon_block_number", T.show newAnonBlockNumber)
      block =
        Block
          { parentOid =
              firstParentOid pState.docOid pState.headingOidStack, --
            meta =
              foldl'
                (\acc (k, v) -> insert k v acc)
                (insert "__block_type" blockType metaKVs)
                $ concatMap maybeToList [blockName, srcLang, anonBlockMeta],
            body =
              ignoreSpecialCommas
                . compressBTokens
                $ padConsecutiveNowebLinks bTokens --
          }
  modify
    ( \s ->
        s
          { anonBlockNumber = newAnonBlockNumber,
            insideBlock = False
          }
    )
  pure $ CBlock block

firstParentOid :: OID -> [Maybe OID] -> OID
firstParentOid docOid maybeOids = case catMaybes maybeOids of
  (oid : _) -> oid
  [] -> docOid

blockStartParser ::
  OrgParser
    ( Maybe (Text, Text),
      Map Text Text,
      Text,
      Maybe (Text, Text)
    )
blockStartParser = do
  let blockTypeParser :: OrgParser Text
      blockTypeParser =
        MP.choice
          $ map
            (\t -> t <$ MP.try (string' t >> MP.notFollowedBy (MP.satisfy isAsciiLetter))) --
            [ "src",
              "example",
              "export",
              "quote",
              "verse"
            ]
      blockMetaParser =
        many $ (,) <$> MP.getOffset <*> (blockMetaEntryParser <* keywordLineEndParser 0) --
  _ <-
    MP.try
      . MP.lookAhead
      $ do
        _ <- metaParser
        _ <- blockMetaParser
        _ <- string' "#+begin_" --
        blockTypeParser
  metaKVs <- cellMetaParser "block" ["name"]
  let blockName = case lookup "name" metaKVs of
        Just name -> Just ("name", name)
        Nothing -> Nothing
  blockMetaEntries <- blockMetaParser
  failIfRepeatedKey (\key -> "the block header \":" <> key <> "\"") blockMetaEntries
  let blockMetaKVs = fromList $ map snd blockMetaEntries
  case [o | (o, ("shebang", _)) <- blockMetaEntries] of --
    (o : _) | notMember "tangle" blockMetaKVs -> do
      MP.setOffset o
      fail "the \":shebang\" header needs a \":tangle\" header too, because only a tangled file gets a shebang line"
    _ -> pure ()
  beginOffset <- MP.getOffset
  _ <- string' "#+begin_"
  blockType <- blockTypeParser
  case [(o, key) | (o, (key, _)) <- blockMetaEntries, key `elem` ["tangle", "shebang", "noweb"]] of --
    ((o, key) : _) | blockType /= "src" -> do
      MP.setOffset o
      fail
        . T.unpack
        $ "the \":"
        <> key
        <> "\" header only works on a \"#+begin_src\" block, and this is a \"#+begin_"
        <> blockType
        <> "\" block"
    _ -> pure ()
  langStart <- MP.optional . MP.try $ do
    _ <- MP.skipSome $ MP.satisfy isSpaceOrTab --
    langOffset <- MP.getOffset
    src <- MP.takeWhile1P (Just "src language") isSrcLanguageChar
    pure (langOffset, ("__src_language", src))
  let srcLang = snd <$> langStart
  case langStart of
    Just (langOffset, _)
      | blockType `notElem` ["src", "export"] -> do
          MP.setOffset langOffset --
          fail
            . T.unpack
            $ "a \"#+begin_"
            <> blockType
            <> "\" line takes nothing after its type; only \"#+begin_src\" takes a language, and \"#+begin_export\" a backend"
    _ -> pure ()
  _ <- MP.takeWhileP (Just "space") isSpaceOrTab --
  when (blockType == "src" && srcLang == Nothing)
    $ fail "block type src requires a language specifier" --
  _ <- MP.lookAhead (char '\n') <|> fail headerArgumentsOnBeginLine --
  let finalKVs =
        --
        if (blockName == Just ("name", "index"))
          && (notMember "hidden" blockMetaKVs)
          then insert "hidden" "true" blockMetaKVs
          else blockMetaKVs
  _ <- char '\n' --
  failIfNeverClosed --
    beginOffset
    ("a \"#+begin_" <> blockType <> "\" block")
    ("no line after it is \"#+end_" <> blockType <> "\"")
    ( let endLine = endLineParser $ "#+end_" <> blockType --
       in endLine
            <|> MP.try (skipLinesTill endLine)
    )
  pure (blockName, finalKVs, blockType, srcLang)
  where
    isSrcLanguageChar c = not $ isSpace c --
    isAsciiLetter c = isAsciiLower c || isAsciiUpper c
    isSpaceOrTab c = c == ' ' || c == '\t'
    headerArgumentsOnBeginLine :: String
    headerArgumentsOnBeginLine =
      "Lilac does not read header arguments (or anything else after the language) on the \"#+begin_\" line; "
        <> "put each header on its own \"#+header:\" line above the block, as in \"#+header: :tangle foo.hs\""

failIfNeverClosed :: Int -> Text -> Text -> OrgParser a -> OrgParser ()
failIfNeverClosed beginOffset what missing endParser = do
  closed <- MP.lookAhead . MP.optional $ MP.try endParser
  when (isNothing closed) $ do
    MP.setOffset beginOffset
    fail
      . T.unpack
      $ what
      <> " that starts here is never closed: "
      <> missing

skipLinesTill :: OrgParser a -> OrgParser a
skipLinesTill endLine = do
  _ <- MP.takeWhileP Nothing (/= '\n')
  MP.try (char '\n' >> endLine) <|> (char '\n' >> skipLinesTill endLine)

spacesToEndOfLine :: OrgParser ()
spacesToEndOfLine = void $ MP.takeWhileP (Just "space") (\c -> c == ' ' || c == '\t')

endLineParser :: Text -> OrgParser ()
endLineParser line = MP.try $ do
  _ <- string' line
  spacesToEndOfLine
  void $ char '\n'

bTokenParser :: Bool -> Bool -> Bool -> OrgParser BToken
bTokenParser isSrcBlock nowebOn lineLabelOn =
  MP.choice $ (BTokenString <$> plainBlockTextParser) : parsers --
  where
    baseParsers :: [OrgParser BToken]
    baseParsers =
      --
      [ BTokenString
          <$> ( MP.takeWhile1P
                  (Just "block token")
                  (`notElem` ['\n', ' ', '<', '@'])
              ),
        BTokenString
          . T.singleton
          <$> (MP.label "left angle bracket" $ MP.satisfy (== '<')), --
        BTokenString
          . T.singleton
          <$> (MP.label "at sign" $ MP.satisfy (== '@')), --
        BTokenString
          . T.singleton
          <$> (MP.label "space inside block" $ MP.satisfy isSpace)
      ]
    parsers = [p | (b, p) <- extraParsers, b] <> baseParsers
    extraParsers =
      [ ( isSrcBlock && nowebOn,
          BTokenString <$> nowebEscapeParser --
        ),
        ( isSrcBlock && nowebOn,
          BTokenLinkTarget <$> MP.try nowebLinkTargetParser --
        ),
        (lineLabelOn, BTokenLinkTarget <$> lineLabelParser)
      ]

plainBlockTextParser :: OrgParser Text
plainBlockTextParser = do
  input <- MP.getInput
  let line = T.takeWhile (`notElem` ['\n', '<', '@']) input
      (text, rest) = T.breakOn " (" line
      len = T.length text + (if T.null rest then 0 else 1) --
  if T.null line || T.isPrefixOf "(" line
    then MP.empty
    else MP.takeP Nothing len

zeroBTokensParser :: Text -> OrgParser [BToken]
zeroBTokensParser blockType = do
  _ <- MP.choice [noBlankLine, blankLine]
  pure []
  where
    noBlankLine = endLineParser $ "#+end_" <> blockType
    blankLine = MP.try $ char '\n' >> noBlankLine

someBTokensParser :: Text -> Bool -> Bool -> OrgParser [BToken]
someBTokensParser blockType nowebOn lineLabelOn =
  MP.someTill
    (bTokenParser (blockType == "src") nowebOn lineLabelOn)
    ( MP.try
        $ char '\n' --
        >> endLineParser ("#+end_" <> blockType)
    )

nowebEscapeParser :: OrgParser Text
nowebEscapeParser =
  MP.choice
    [ "@<<" <$ MP.try (string "@@<<"),
      "<<" <$ MP.try (string "@<<")
    ]

nowebLinkTargetParser :: OrgParser LinkTarget
nowebLinkTargetParser = do
  _ <- string "<<"
  _ <- MP.notFollowedBy $ string "<" --
  inside <- MP.lookAhead $ MP.manyTill (MP.anySingleBut '\n') (string ">>")
  when (T.takeEnd 1 (T.pack inside) `elem` [" ", "\t"]) $ do
    fail "a Noweb reference can't end with a space" --
  (oid, linkName) <- oidReferenceParser "" ">>" --
  _ <- string ">>"
  pure
    $ LinkTargetOid
      LinkOid --
        { oid = oid,
          name = linkName
        }

lineLabelParser :: OrgParser LinkTarget
lineLabelParser = do
  _ <- string "(ref:"
  o <- MP.getOffset
  _ <-
    MP.notFollowedBy (char ')') --
      <|> fail "a line label needs a name, as in \"(ref:name)\"; for a block with \"(ref:)\" in its text, turn off its line labels with \"#+header: :line-label off\""
  lineLabel <- do
    let disallowedChars = "()[]<>" :: [Char]
        ending = ">>" :: [Char]
    MP.label "line label" $ compressedTextParser disallowedChars ending
  _ <- string ")"
  let lineLabelFinal = "(" <> lineLabel <> ")"
  assertUniqueLineLabel lineLabelFinal o
  pState <- get
  pure
    $ LinkTargetLineLabel
      LinkOid
        { oid = pState.docOid,
          name = lineLabelFinal
        }

oidLinkParser :: OrgParser Link
oidLinkParser = do
  _ <- string "[["
  avoidParsingKnownProtocols
  (oid, name) <- oidReferenceParser "[]" "]]" --
  pState <- get
  let mask = pState.styleMask
      implicitDisplayName
        | T.null name = "id:" <> T.show oid
        | otherwise = name
      implicitDisplayNameStyledText
        | isLineLabel name = []
        | otherwise =
            [ StyledText
                { body = implicitDisplayName,
                  style = mask
                }
            ]

  _ <- string "]"
  displayName <-
    MP.choice
      [ MP.try $ string "]" >> pure implicitDisplayNameStyledText,
        MP.try linkDisplayNameParser --
      ]
  let linkOid =
        LinkOid
          { oid = oid,
            name = name
          }
      linkTargetConstructor =
        if isLineLabel name
          then LinkTargetLineLabel --
          else LinkTargetOid
      edge = PseudoEdge (pState.cellNumber, linkOid) --
  if
    | LinkTargetLineLabel _ <- linkTargetConstructor linkOid,
      Just (num, Nothing) <- lookup name pState.lineLabels -> do
        modify
          ( \s ->
              s
                { OrgParserState.lineLabels =
                    insert
                      name
                      (num, Just pState.cellNumber)
                      pState.lineLabels
                }
          )
    | otherwise -> pure ()
  modify (\s -> s {OrgParserState.pseudoEdges = edge : s.pseudoEdges})
  pure
    $ Link
      { target = linkTargetConstructor linkOid,
        name = displayName
      }
  where
    avoidParsingKnownProtocols :: OrgParser ()
    avoidParsingKnownProtocols =
      MP.notFollowedBy
        . MP.choice
        . map (MP.try . string)
        $ protocolsWeb
        <> protocolsEmacs

isLineLabel :: Text -> Bool
isLineLabel s = T.take 1 s == "(" && T.takeEnd 1 s == ")"

oidReferenceParser :: [Char] -> [Char] -> OrgParser (OID, Text)
oidReferenceParser disallowedChars ending =
  MP.choice
    [ MP.try explicitOIDandTargetName,
      MP.try explicitOID,
      MP.try implicitOIDandExplicitTargetName
    ]
  where
    implicitOIDandExplicitTargetName :: OrgParser (OID, Text)
    implicitOIDandExplicitTargetName = do
      pState <- get
      name <- targetName
      pure (pState.docOid, name) --
    explicitOID = do
      _ <- string "id:" --
      o <- MP.getOffset
      oidText <-
        MP.some $ do
          _ <- MP.notFollowedBy . string $ T.pack ending
          MP.noneOf $ ':' : disallowedChars
      pState <- get
      case Lilac.Types.fromText $ T.pack oidText of
        Just oid -> pure (oid, "")
        Nothing -> do
          MP.registerParseError --
            . MP.FancyError o
            . Set.singleton
            . MP.ErrorFail
            $ "ID "
            <> show oidText
            <> " is not a UUID"
          pure (pState.docOid, "")
    explicitOIDandTargetName = do
      (oid, _) <- explicitOID
      _ <- string "::"
      name <- targetName
      pure (oid, name)
    targetName :: OrgParser Text
    targetName = compressedTextParser disallowedChars ending --

compressedTextParser :: [Char] -> [Char] -> OrgParser Text
compressedTextParser disallowedChars ending = do
  pState <- get
  tn <-
    proseParser'
      $ proseSpaceConsumer'
        pState.insideBlock
  pure $ compressWhitespace tn
  where
    compressWhitespace = T.unwords . T.words
    proseSpaceConsumer' :: Bool -> OrgParser Text --
    proseSpaceConsumer' insideBlock
      | insideBlock = onlySpaces
      | otherwise =
          MP.choice
            [ string "\n",
              onlySpaces
            ]
    proseParser' :: OrgParser Text -> OrgParser Text
    proseParser' spaceConsumer = do
      a <- MP.choice baseParsers
      b <- MP.many $ MP.choice (spaceParser : baseParsers)
      pure . T.concat $ a : b
      where
        spaceParser = whitespaceCompressor spaceConsumer
        baseParsers =
          [ textParser'
          ]
    textParser' :: OrgParser Text
    textParser' = do
      ws <-
        MP.some
          $ MP.choice
            [ MP.label "normal characters" normalChars
            ]
      pure $ T.concat ws
      where
        normalChars :: OrgParser Text
        normalChars =
          MP.takeWhile1P Nothing (\c -> isNormalChar c && notElem c (take 1 ending)) --
            <|> (T.singleton <$> normalChar)
        normalChar :: OrgParser Char
        normalChar = do
          _ <- MP.notFollowedBy . string $ T.pack ending --
          MP.satisfy isNormalChar
        isNormalChar c =
          notElem c disallowedChars
            && (not $ isSpace c)

ignoreSpecialCommas :: [BToken] -> [BToken]
ignoreSpecialCommas = reverse . fst . foldl' f ([], True)
  where
    f (acc, atLineStart) (BTokenString text) =
      ( BTokenString (removeSpecialCommas atLineStart text) : acc,
        if T.null text then atLineStart else T.isSuffixOf "\n" text
      )
    f (acc, _) token = (token : acc, False)
    removeSpecialCommas atLineStart text =
      case T.split (== '\n') text of
        firstLine : tailLines ->
          T.intercalate "\n"
            $ (if atLineStart then removeSpecialComma firstLine else firstLine) --
            : map removeSpecialComma tailLines
        [] -> text
    removeSpecialComma line
      | (indent, afterIndent) <- T.span isSpace line,
        (commas, rest) <- T.span (== ',') afterIndent, --
        not $ T.null commas,
        T.isPrefixOf "*" rest || T.isPrefixOf "#+" rest =
          indent <> T.drop 1 commas <> rest
      | otherwise = line

compressBTokens :: [BToken] -> [BToken]
compressBTokens bTokens = case splitLeadingTexts bTokens of
  ([], []) -> []
  ([], token : rest) -> token : compressBTokens rest
  (texts, rest) -> BTokenString (T.concat texts) : compressBTokens rest
  where
    splitLeadingTexts :: [BToken] -> ([Text], [BToken])
    splitLeadingTexts = \case
      BTokenString text : rest ->
        let (texts, rest') = splitLeadingTexts rest
         in (text : texts, rest')
      rest -> ([], rest)

padConsecutiveNowebLinks :: [BToken] -> [BToken]
padConsecutiveNowebLinks blockBody =
  reverse
    . (\(acc, _, padNext) -> addPadding padNext acc)
    $ foldl' f ([], getLinkPaddingBools blockBody, False) blockBody
  where
    f (acc, bools, padNext) text@(BTokenString _) =
      (text : addPadding padNext acc, bools, False) --
    f (acc, bools, padNext) BTokenPadding = (acc, bools, padNext)
    f (acc, bools, padNext) link@(BTokenLinkTarget (LinkTargetLineLabel _)) =
      (link : acc, bools, padNext)
    f (acc, bools, padNext) linkTarget@(BTokenLinkTarget _) =
      case bools of
        (padLink : rest) -> (linkTarget : addPadding padNext acc, rest, padLink)
        [] -> (linkTarget : addPadding padNext acc, [], False)
    addPadding :: Bool -> [BToken] -> [BToken]
    addPadding padNext acc
      | padNext = BTokenPadding : acc
      | otherwise = acc

getLinkPaddingBools :: [BToken] -> [Bool]
getLinkPaddingBools blockBody =
  concatMap (concatMap padLastLinkOnThisLine)
    . map padLinesExceptLast --
    . groupBy consecutiveNowebLines
    . T.lines
    $ getBlockContents blockBody
  where
    consecutiveNowebLines :: Text -> Text -> Bool
    consecutiveNowebLines a b =
      (nowebLinkAtEndOfLine a)
        && (nowebLinkAtEndOfLine b) --
        && (countLinks a > 0)
        && (countLinks b > 0)
    padLinesExceptLast :: [Text] -> [(Bool, Text)]
    padLinesExceptLast lines =
      reverse
        . (zip $ False : repeat True)
        $ reverse lines
    padLastLinkOnThisLine :: (Bool, Text) -> [Bool]
    padLastLinkOnThisLine (padLinksInThisLine, line)
      | padLinksInThisLine = case countLinks line of
          1 -> [True]
          n -> reverse $ True : replicate (n - 1) False --
      | otherwise = replicate (countLinks line) False
    countLinks = T.count "\NUL_link"

nowebLinkAtEndOfLine :: Text -> Bool
nowebLinkAtEndOfLine line = "\NUL_link" `T.isSuffixOf` line

getBlockContents :: [BToken] -> Text
getBlockContents blockBody = T.concat $ map bTokenToText blockBody
  where
    bTokenToText :: BToken -> Text
    bTokenToText = \case
      BTokenString text -> text
      BTokenPadding -> ""
      BTokenLinkTarget (LinkTargetOid _) ->
        "\NUL_link"
      BTokenLinkTarget {} -> ""

richBlockStartParser :: OrgParser Cell
richBlockStartParser = do
  _ <- MP.try $ MP.lookAhead (metaParser >> startDelimiter)
  metaKVs <- cellMetaParser "rich block" ["name"]
  beginOffset <- MP.getOffset
  _ <- string' "#+begin_"
  pState <- get
  when (pState.activeRichBlock /= "")
    $ fail
      ( "nesting of rich blocks is not allowed; already inside a #+begin_"
          <> (T.unpack pState.activeRichBlock) --
      )
  richBlockType <- richBlockTypeParser
  failIfNeverClosed --
    beginOffset
    ("a \"#+begin_" <> richBlockType <> "\" block")
    ("no line after it starts with \"#+end_" <> richBlockType <> "\"")
    ( let endLine = "#+end_" <> richBlockType
       in MP.try (string' endLine)
            <|> MP.try (MP.skipManyTill MP.anySingle (string' $ "\n" <> endLine))
    )
  let richBlockName = lookup "name" metaKVs
      newAnonRichBlockNumber = case richBlockName of
        Just _ -> pState.anonRichBlockNumber
        Nothing -> pState.anonRichBlockNumber + 1
      anonRichBlockMeta = case richBlockName of
        Just _ -> Nothing
        Nothing -> Just ("__anon_rich_block_number", T.show newAnonRichBlockNumber)
      finalMetaKVs =
        foldl'
          (\acc (k, v) -> insert k v acc)
          (insert "__rich_block_type" richBlockType metaKVs)
          $ concatMap maybeToList [anonRichBlockMeta]
  modify
    ( \s ->
        s
          { anonRichBlockNumber = newAnonRichBlockNumber,
            activeRichBlock = richBlockType
          }
    )
  pure
    . CRichBlock
    $ RichBlock
      (firstParentOid pState.docOid pState.headingOidStack)
      finalMetaKVs
      RBStart
  where
    richBlockTypeParser :: OrgParser Text
    richBlockTypeParser = do
      richBlockType <- richBlockTypeTextParser
      spacesToEndOfLine --
      o <- MP.getOffset
      _ <-
        string "\n" <|> do
          MP.setOffset o --
          fail
            $ "Lilac does not read anything after the type of a rich block on its \"#+begin_\" line,"
            <> " and the type can only have letters, digits, \"-\", and \"_\""
      pure $ T.toLower richBlockType --
    richBlockTypeTextParser :: OrgParser Text
    richBlockTypeTextParser =
      MP.takeWhile1P (Just "rich block type") isRichBlockTypeChar
    startDelimiter :: OrgParser Text
    startDelimiter = do
      _ <-
        MP.notFollowedBy --
          . MP.choice
          $ map
            ( \blockType ->
                MP.try $ do
                  _ <- string' $ "#+begin_" <> blockType
                  MP.notFollowedBy $ MP.satisfy isRichBlockTypeChar
            )
            ["example", "export", "quote", "src", "verse"]
      string' "#+begin_" >> richBlockTypeTextParser --

isRichBlockTypeChar :: Char -> Bool
isRichBlockTypeChar c =
  isAsciiLower c || isAsciiUpper c || isDigit c || c == '-' || c == '_'

richBlockEndParser :: OrgParser Cell
richBlockEndParser = do
  pState <- get
  when (pState.activeRichBlock == "") $ do
    o <- MP.getOffset
    _ <- MP.try $ string' "#+end_" --
    MP.setOffset $ o + T.length "#+"
    fail "there is no rich block to end here (no \"#+begin_...\" above it that is still open)"
  endLineParser $ "#+end_" <> pState.activeRichBlock --
  modify (\s -> s {activeRichBlock = ""})
  pure
    . CRichBlock
    $ RichBlock
      (firstParentOid pState.docOid pState.headingOidStack)
      mempty
      RBEnd

failIfActiveRichBlock :: OrgParser ()
failIfActiveRichBlock = do
  pState <- get
  when (pState.activeRichBlock /= "") $ do
    fail
      $ "active rich block has not been closed properly: "
      <> (show $ "#+begin_" <> pState.activeRichBlock)

zeroIndent :: OrgParser (Int, Int)
zeroIndent = do
  pState <- get
  _ <- MP.eof <|> MP.notFollowedBy (char ' ')
  let listLevelsToClose = length pState.listLevels
      continuationIndent = 0 :: Int
  pure (listLevelsToClose, continuationIndent)

someIndent :: OrgParser (Int, Int)
someIndent = do
  pState <- get
  indentFound <- T.length <$> onlySpaces
  let levelsToDropPerIndentationIncrement :: [(Int, Int)]
      levelsToDropPerIndentationIncrement =
        zip [0 ..] --
          . map getContinuationIndentForLevel
          $ pState.listLevels --
      matchingIndent =
        find
          (\(_, continuationIndent) -> indentFound == continuationIndent)
          levelsToDropPerIndentationIncrement
  case matchingIndent of
    Nothing -> fail "indentation does not fit into existing levels"
    Just x@(_levelsToDrop, _continuationIndent) -> pure x

getContinuationIndentForLevel :: Level -> Int
getContinuationIndentForLevel level =
  level.indent + maybeNum + punctuation + space
  where
    punctuation :: Int
    punctuation = 1
    space :: Int
    space = 1
    maybeNum :: Int
    maybeNum = case level.number of
      Just n -> length $ (show n :: String)
      Nothing -> 0

listItemsEndParser :: OrgParser Cell
listItemsEndParser = do
  pState <- get
  when (null pState.listMarkers) MP.empty --
  when (pState.continuationIndent /= 0) MP.empty --
  (levelsToDrop, continuationIndent) <- zeroIndent <|> someIndent
  let markers = getEndingListMarkers levelsToDrop pState.listLevels
      markersToDrop = levelsToDrop * 2 --
      levelsRemaining = drop levelsToDrop pState.listLevels
      listMarkersRemaining = drop markersToDrop pState.listMarkers
  put
    pState
      { listLevels = levelsRemaining,
        listMarkers = listMarkersRemaining,
        continuationIndent = continuationIndent
      }
  markEndOfActiveGlossaryTerm continuationIndent --
  pure $ CListItem markers

markEndOfActiveGlossaryTerm :: Int -> OrgParser ()
markEndOfActiveGlossaryTerm continuationIndent = do
  pState <- get
  if
    | Just (term, glossaryLevel) <- pState.glossaryTermLevel,
      True <- continuationIndent < getContinuationIndentForLevel glossaryLevel,
      Just (startLCI, _) <- lookup term pState.glossary -> do
        let updatedGlossary =
              insert
                term
                (startLCI, LCI $ pState.cellNumber.unLCI - 1) --
                pState.glossary
        modify $ \s ->
          s
            { glossaryTermLevel = Nothing,
              glossary = updatedGlossary
            }
    | otherwise -> pure ()

getEndingListMarkers :: Int -> [Level] -> [ListMarker]
getEndingListMarkers levelsToDrop = concatMap f . take levelsToDrop
  where
    f :: Level -> [ListMarker]
    f level
      | Just True <- level.onlyGlossaryTerms =
          [LGlossaryItemEnd, LGlossaryGroupEnd]
      | otherwise = case level.number of
          Nothing -> [LItemEnd, LUnorderedEnd]
          Just _ -> [LItemEnd, LOrderedEnd]

listHeadIndentLevelParser :: OrgParser (Level, Bool)
listHeadIndentLevelParser = do
  minimalIndentation --
  spaces <- onlySpaces
  listHead <- unorderedHeadParser <|> orderedHeadParser
  let level =
        Level
          { indent = T.length spaces,
            number = listHead,
            onlyGlossaryTerms = Nothing
          }
  nextCellIsGlossaryTerm <- afterListHead level
  pure (level, nextCellIsGlossaryTerm)
  where
    minimalIndentation :: OrgParser ()
    minimalIndentation =
      void
        . MP.try
        . MP.lookAhead
        . MP.label "minimal indentation"
        $ MP.count 2 (char ' ')
    afterListHead :: Level -> OrgParser Bool --
    afterListHead level =
      MP.choice
        [ MP.eof >> pure False,
          string "\n" >> pure False,
          seeingContentAfterListHead level
        ]
    seeingContentAfterListHead :: Level -> OrgParser Bool
    seeingContentAfterListHead level = do
      _ <- char ' '
      extraSpace <- MP.option False . MP.lookAhead $ True <$ char ' '
      when extraSpace $ fail "only one space can come after the bullet of a list item" --
      modify
        (\s -> s {continuationIndent = getContinuationIndentForLevel level})
      pState <- get
      modify $ \s ->
        s
          { prevCellHasListHeadMarker = True, --
            glossaryTermLevel = Nothing,
            listLevels = level : pState.listLevels
          }
      result <- MP.optional $ MP.lookAhead paragraphParser
      nextCellIsGlossaryTerm <- case result of
        Just (CGlossaryTerm _) -> pure True
        _ -> pure False
      put pState
      pure nextCellIsGlossaryTerm

orderedHeadParser :: OrgParser (Maybe Int)
orderedHeadParser = do
  num <- MP.takeWhile1P (Just "ordered list number") isDigit
  isDot <- MP.option False . MP.try . MP.lookAhead $ True <$ (char '.' >> MP.oneOf [' ', '\n']) --
  when isDot
    . fail
    $ "Lilac only takes "
    <> show (num <> ")")
    <> " as the bullet of an ordered list, not "
    <> show (num <> ".")
  _ <- char ')'
  let n = readMaybe (T.unpack num) :: Maybe Int
  when (isNothing n) $ do
    fail $ "could not parse " <> show (T.unpack num) <> " as Int"
  pure n

unorderedHeadParser :: OrgParser (Maybe Int)
unorderedHeadParser = do
  _ <- char '-'
  pure Nothing --

listItemStartParser :: OrgParser Cell
listItemStartParser = do
  _ <- MP.try $ MP.lookAhead listHeadIndentLevelParser --
  pState <- get
  let levels = pState.listLevels
  (level, nextCellIsGlossaryTerm) <- listHeadIndentLevelParser --
  failIfTableOnSameLine --
  when (isJust level.number) failIfCounter --
  listMarkers <-
    if nestsBeyond levels level
      then listItemNester level levels nextCellIsGlossaryTerm
      else listItemFitter level levels
  pure $ CListItem listMarkers
  where
    failIfTableOnSameLine :: OrgParser ()
    failIfTableOnSameLine = do
      pState <- get
      when (pState.continuationIndent /= 0) $ do
        table <- MP.optional . MP.try . MP.lookAhead $ metaParser >> tableRowParser --
        when (isJust table) $ do
          fail "a table cannot be on the same line as a list item head"
    failIfCounter :: OrgParser ()
    failIfCounter = do
      isCounter <-
        MP.option False . MP.try . MP.lookAhead $ do
          _ <- string "[@"
          _ <- MP.takeWhile1P Nothing (\c -> isAsciiLower c || isAsciiUpper c || isDigit c)
          True <$ char ']'
      when isCounter
        $ fail "Lilac numbers the items of an ordered list from 1, so a counter such as \"[@5]\" is not supported; number the items as they are"
    nestsBeyond :: [Level] -> Level -> Bool --
    nestsBeyond [] _ = True
    nestsBeyond (deepestLevel : _) level =
      getContinuationIndentForLevel deepestLevel + 2 == level.indent

listItemNester :: Level -> [Level] -> Bool -> OrgParser [ListMarker]
listItemNester level levels nextCellIsGlossaryTerm = do
  when (null levels && level.indent /= 2) $ do
    fail "top-level list items must have exactly 2 spaces of indentation" --
  case level.number of
    Just 1 -> pure ()
    Just n -> fail $ "starting list head number must be 1; got " <> show n
    Nothing -> pure ()
  pState <- get
  let (listGroupMarker, listItemMarker)
        | nextCellIsGlossaryTerm = (LGlossaryGroupStart, LGlossaryItemStart)
        | otherwise = case level.number of
            Just _ -> (LOrderedStart, LItemStart)
            Nothing -> (LUnorderedStart, LItemStart)
      opc = pState.orgParserConf
  when (opc.maxListLevel < 0) $ do
    fail "lists prohibited because lilac_maxListLevel < 0"
  when (opc.maxListLevel > 0 && length levels == opc.maxListLevel) $ do
    fail
      $ "max nesting depth exceeded: cannot have more than "
      <> show opc.maxListLevel
      <> " levels of list items"
  put
    pState --
      { listLevels = level : levels,
        listMarkers = listItemMarker : listGroupMarker : pState.listMarkers
      }
  pure [listGroupMarker, listItemMarker]

listItemFitter :: Level -> [Level] -> OrgParser [ListMarker]
listItemFitter level levels =
  case find (\(_, l) -> l.indent == level.indent) (zip [0 ..] levels) of
    Nothing -> fail "list item: invalid indentation"
    Just (levelsToDrop, lvl)
      | isJust level.number && isJust lvl.number ->
          let expectedNum = fmap (+ 1) lvl.number
           in if level.number == expectedNum
                then fitter levelsToDrop lvl.indent
                else
                  fail
                    $ "expected incremented list head "
                    <> (show . fromJust $ expectedNum)
                    <> " but got "
                    <> (show . fromJust $ level.number)
      | isNothing level.number && isNothing lvl.number -> fitter levelsToDrop lvl.indent
      | isJust lvl.number -> fail "expected ORDERED list item at this level"
      | otherwise -> fail "expected UNORDERED list item at this level"
  where
    fitter :: Int -> Int -> OrgParser [ListMarker]
    fitter levelsToDrop continuationIndent = do
      pState <- get
      let closingMarkers = getEndingListMarkers levelsToDrop pState.listLevels
          onlyGlossaryTerms =
            (.onlyGlossaryTerms) =<< (pState.listLevels !!? levelsToDrop)
          continuedLevel = level {onlyGlossaryTerms = onlyGlossaryTerms}
          continuationMarkers = case onlyGlossaryTerms of
            Just True -> [LGlossaryItemEnd, LGlossaryItemStart]
            _ -> [LItemEnd, LItemStart]
      put
        pState
          { listLevels =
              continuedLevel : drop (levelsToDrop + 1) pState.listLevels, --
            listMarkers = drop (levelsToDrop * 2) pState.listMarkers
          }
      markEndOfActiveGlossaryTerm continuationIndent --
      pure $ closingMarkers <> continuationMarkers

mathFragmentNumberedParser :: OrgParser MathFragment
mathFragmentNumberedParser = do
  pState <- get
  let number = pState.equationNumber + 1

  metaKVs <- cellMetaParser "equation" ["name"]
  beginOffset <- MP.getOffset
  _ <- lexeme $ string "\\begin{equation}"
  failIfNeverClosed
    beginOffset
    "a \"\\begin{equation}\""
    "no \"\\end{equation}\" comes after it"
    (MP.skipManyTill MP.anySingle (string "\\end{equation}"))
  latexBody <-
    MP.someTill
      (MP.label "LaTeX standalone numbered math input" MP.anySingle)
      (string "\\end{equation}")
  spacesToEndOfLine --
  modify (\s -> s {equationNumber = number})
  pure
    MathFragment
      { parentOid =
          firstParentOid pState.docOid pState.headingOidStack,
        meta =
          insert "__equation_number" (T.pack $ show number) metaKVs,
        body = trimTrailingWhitespace $ T.pack latexBody --
      }

trimTrailingWhitespace :: Text -> Text
trimTrailingWhitespace = T.dropWhileEnd (\c -> T.elem c " \n\r\t")

mathFragmentUnnumberedParser :: OrgParser MathFragment
mathFragmentUnnumberedParser = do
  pState <- get
  metaKVs <- cellMetaParser "equation" ["name"]
  beginOffset <- MP.getOffset
  _ <- lexeme $ string "\\["
  failIfNeverClosed
    beginOffset
    "a \"\\[\""
    "no \"\\]\" comes after it"
    (MP.skipManyTill MP.anySingle (string "\\]"))
  latex <-
    MP.someTill
      (MP.label "LaTeX standalone unnumbered math input" MP.anySingle)
      (string "\\]")
  spacesToEndOfLine
  anonNumber <- case lookup "name" metaKVs of
    Just _ -> pure Nothing
    Nothing -> do
      let n = pState.anonEquationNumber + 1
      modify (\s -> s {anonEquationNumber = n})
      pure $ Just n
  pure
    MathFragment
      { parentOid =
          firstParentOid pState.docOid pState.headingOidStack,
        meta = case anonNumber of
          Just n ->
            insert "__equation_anon_number" (T.pack $ show n) metaKVs
          Nothing -> metaKVs,
        body = trimTrailingWhitespace $ T.pack latex
      }

mathFragmentStandaloneParser :: OrgParser Cell
mathFragmentStandaloneParser =
  CMathFragment
    <$> ( ( MP.try (MP.lookAhead $ metaParser >> string "\\begin{equation}") --
              >> mathFragmentNumberedParser
          )
            <|> mathFragmentUnnumberedParser
        )

figureParser :: OrgParser Cell
figureParser = do
  pState <- get
  when (pState.listLevels /= [])
    $ fail "figures are not allowed inside list items"
  _ <-
    MP.try
      $ MP.lookAhead
        ( metaParser
            >> fileLinkParser
            >> endOfCell --
        )
  metaEntries <- cellMetaEntriesParser "figure" ["name", "caption", "type", "width", "height"] --
  let metaKVs = fromList $ map (\(_, _, keyAndValue) -> keyAndValue) metaEntries
  case lookup "type" metaKVs of --
    Just "figure" -> pure ()
    Nothing ->
      fail
        $ "a figure needs a \"#+type: figure\" line above its image,"
        <> " along with its other lines such as \"#+caption:\""
    Just _ -> fail "type must be 'figure'"
  forM_ [(valueOffset, key, value) | (_, valueOffset, (key, value)) <- metaEntries, key `elem` ["width", "height"]] --
    $ \(valueOffset, key, value) ->
      when (not $ isCssSize value)
        . MP.registerParseError --
        . MP.FancyError valueOffset
        . Set.singleton
        . MP.ErrorFail
        $ "the \"#+"
        <> T.unpack key
        <> ":\" of a figure has to be a number of pixels, such as 40, or a CSS length, such as 50% or 3em"
  caption <- case [(valueOffset, value) | (_, valueOffset, ("caption", value)) <- metaEntries] of
    ((valueOffset, value) : _) -> parseCaption valueOffset value --
    [] -> pure $ Prose []
  pStateNew <- get
  linkOffset <- MP.getOffset
  hasDescription <- --
    MP.option False . MP.try . MP.lookAhead $ do
      _ <- string "[[file:"
      _ <- MP.takeWhileP Nothing (/= ']')
      True <$ string "]["
  link <- fileLinkParser --
  spacesToEndOfLine
  let newFigureNumber = pStateNew.figureNumber + 1
      figureNumberMeta = ("__figure_number", T.show newFigureNumber)
  case link.target of
    LinkTargetFilePath path -> do
      when hasDescription
        . registerAt linkOffset
        $ "the link of a figure can't have a description, because Orgmode shows such a link as its description and not as an image;"
        <> " put the text in \"#+caption:\" instead"
      when (not $ isImagePath path) --
        . registerAt (linkOffset + T.length "[[file:")
        $ "a figure needs an image that browsers can show, with one of the extensions "
        <> T.unpack (T.intercalate ", " imageExtensions)
        <> "; link to any other file from a paragraph instead"
      modify
        ( \s ->
            s
              { figureNumber = newFigureNumber,
                linkNumber = s.linkNumber + 1
              }
        )

      pure
        . CFigure
        $ Figure
          { parentOid =
              firstParentOid pStateNew.docOid pStateNew.headingOidStack,
            meta =
              foldl'
                (\acc (k, v) -> insert k v acc)
                (delete "type" metaKVs)
                [figureNumberMeta],
            caption = caption,
            link = link
          }
    _ -> fail "'file:...' required for link to figures" --
  where
    registerAt :: Int -> String -> OrgParser ()
    registerAt o =
      MP.registerParseError
        . MP.FancyError o
        . Set.singleton
        . MP.ErrorFail
    isImagePath :: FilePath -> Bool
    isImagePath path =
      case T.breakOnEnd "." . T.toLower $ T.pack path of
        ("", _) -> False
        (_, extension) -> extension `elem` imageExtensions
    imageExtensions :: [Text]
    imageExtensions = ["apng", "avif", "bmp", "gif", "ico", "jpeg", "jpg", "png", "svg", "webp"]
    isCssSize :: Text -> Bool
    isCssSize value =
      let (number, unit) = T.span (\c -> isDigit c || c == '.') value
       in T.any isDigit number
            && hasAtMostOneDot number
            && not ("." `T.isSuffixOf` number)
            && isCssUnit (T.toLower unit)
    isCssUnit :: Text -> Bool
    isCssUnit unit = unit `elem` ["", "%", "px", "em", "rem", "ex", "ch", "vw", "vh", "vmin", "vmax", "cm", "mm", "in", "pt", "pc"]
    hasAtMostOneDot :: Text -> Bool
    hasAtMostOneDot number = T.count "." number < 2
    endOfCell :: OrgParser () --
    endOfCell = do
      spacesToEndOfLine --
      MP.choice
        [ void . MP.try $ string "\n\n",
          char '\n' >> MP.eof
        ]

metaParser :: OrgParser (Map Text Text)
metaParser = fromList . map (\(_, _, keyAndValue) -> keyAndValue) <$> metaEntriesParser

metaEntriesParser :: OrgParser [(Int, Int, (Text, Text))]
metaEntriesParser = do
  metaEntries <- many $ do
    o <- MP.getOffset
    line <- MP.lookAhead $ MP.takeWhileP Nothing (/= '\n')
    keyAndValue@(key, _) <- metaEntryParser <* keywordLineEndParser 1 --
    let keyLength = T.length "#+" + T.length key + T.length ":"
        spaces = T.length . T.takeWhile (== ' ') $ T.drop keyLength line
    pure (o, o + keyLength + spaces, keyAndValue) --
  failIfRepeatedKey
    (\key -> "#+" <> key <> ":") --
    [(o, keyAndValue) | (o, _, keyAndValue) <- metaEntries]
  forM_ [(valueOffset, value) | (_, valueOffset, ("name", value)) <- metaEntries] --
    $ \(valueOffset, cellName) -> assertUniqueCellName valueOffset cellName
  pure metaEntries

keywordLineEndParser :: Int -> OrgParser ()
keywordLineEndParser newlinesLeft = do
  lineEnd <- MP.getOffset
  (skipped, _) <- MP.match skipNewlinesAndComments
  when (T.count "\n" skipped > newlinesLeft) $ do
    MP.setOffset $ lineEnd + newlinesLeft
    fail
      $ "the keywords of a cell must be right above it, without an empty line or a comment between them,"
      <> " because Orgmode doesn't take them for the cell then"

cellMetaParser :: Text -> [Text] -> OrgParser (Map Text Text)
cellMetaParser cell usedKeys =
  fromList . map (\(_, _, keyAndValue) -> keyAndValue) <$> cellMetaEntriesParser cell usedKeys

cellMetaEntriesParser :: Text -> [Text] -> OrgParser [(Int, Int, (Text, Text))]
cellMetaEntriesParser cell usedKeys = do
  metaEntries <- metaEntriesParser
  forM_ metaEntries $ \(_, _, (key, _)) ->
    case lookup key keywordUsers of
      Just users
        | key `notElem` usedKeys ->
            fail --
              . T.unpack
              $ "the "
              <> show ("#+" <> key <> ":")
              <> " line above this "
              <> cell
              <> " does nothing, because only "
              <> users
              <> " uses it"
      _ -> pure ()
  pure metaEntries
  where
    keywordUsers :: Map Text Text
    keywordUsers =
      fromList
        [ ("caption", "a table or a figure"),
          ("type", "a figure"),
          ("width", "a figure"),
          ("height", "a figure")
        ]

parseCaption :: Int -> Text -> OrgParser Prose
parseCaption valueOffset caption = do
  pState <- get
  case MP.runParser (runStateT captionParser pState) "" caption of
    Right (prose, pStateNew) -> compressProse prose <$ put pStateNew --
    Left bundle -> do
      forM_ (MP.bundleErrors bundle) $ \err ->
        MP.registerParseError --
          $ MP.setErrorOffset (valueOffset + MP.errorOffset err) err --
      pure $ Prose []

failIfRepeatedKey :: (Text -> Text) -> [(Int, (Text, Text))] -> OrgParser ()
failIfRepeatedKey showKey = go Set.empty
  where
    go _ [] = pure ()
    go seen ((offset, (key, _)) : rest)
      | Set.member key seen = do
          MP.setOffset offset
          fail . T.unpack $ showKey key <> " is given more than once"
      | otherwise = go (Set.insert key seen) rest

metaEntryParser :: OrgParser (Text, Text)
metaEntryParser = do
  input <- MP.getInput
  when (T.isPrefixOf "#+" input) --
    . mapM_ MP.notFollowedBy
    $ map
      string'
      [ "#+begin_", --
        "#+end_",
        "#+header:",
        "#+print_bibliography:",
        "#+print_glossary:"
      ]
  _ <- string "#+"
  o <- MP.getOffset
  key <- T.toLower <$> MP.takeWhile1P (Just "(meta) keyword letter") isKeywordLetter --
  failIfUnsupportedKeyword o key --
  keywordSeparatorParser "(meta) separator" --
  _ <- many $ char ' '
  valueOffset <- MP.getOffset
  value <-
    T.dropWhileEnd isSpaceOrTab --
      <$> if key == "name"
        then do
          first <- MP.satisfy (\c -> c /= '(' && isValueLetter c) --
          rest <- MP.takeWhileP (Just "(meta) value letter") isValueLetter
          pure . T.unwords . T.words $ T.cons first rest --
        else MP.takeWhile1P (Just "(meta) value letter") isValueLetter
  when (key == "property") $ failIfHeaderArgs valueOffset value
  when (T.isPrefixOf "__" key) --
    $ do
      MP.setOffset o
      fail
        $ "cannot use leading double underscores for metadata key: "
        <> show key
  pure (key, value)
  where
    isKeywordLetter c = or $ map ($ c) [isAsciiLower, isAsciiUpper, (== '_')]
    isValueLetter c = c /= '\n'
    isSpaceOrTab c = c == ' ' || c == '\t'

tableParser :: OrgParser Cell
tableParser = do
  _ <- MP.try $ MP.lookAhead (metaParser >> (void tableLineParser <|> tableRowStart)) --
  metaEntries <- cellMetaEntriesParser "table" ["name", "caption"]
  let metaKVs = fromList $ map (\(_, _, keyAndValue) -> keyAndValue) metaEntries
  caption <- case [(valueOffset, value) | (_, valueOffset, ("caption", value)) <- metaEntries] of
    ((valueOffset, value) : _) -> parseCaption valueOffset value --
    [] -> pure $ Prose []
  pStateNew <- get
  rows <- MP.some $ tableLineParser <|> tableRowParser
  _ <- MP.optional tableFormulaParser --
  let newTableNumber = pStateNew.tableNumber + 1
      grid = fromList $ rowsToTuples rows --
  modify (\s -> s {tableNumber = newTableNumber})
  pure
    . CTable
    $ Table
      { parentOid =
          firstParentOid pStateNew.docOid pStateNew.headingOidStack,
        meta = insert "__table_number" (T.show newTableNumber) metaKVs,
        caption = caption,
        textAlign = getTextAlign grid, --
        grid = grid
      }
  where
    tableRowStart :: OrgParser () --
    tableRowStart = void $ char '|'

tableFormulaParser :: OrgParser ()
tableFormulaParser = do
  _ <- string' "#+tblfm: "
  _ <- MP.takeWhile1P (Just "table formula") (/= '\n')
  _ <- char '\n'
  pure ()

captionParser :: OrgParser Prose
captionParser = do
  caption <- proseParser $ whitespaceCompressor onlySpaces
  failIfLeftoverActiveStyles
  pure caption

tableLineParser :: OrgParser [Prose]
tableLineParser = do
  _ <- string "|-"
  _ <- MP.takeWhile1P (Just "table line characters") isTableLineChar
  spacesToEndOfLine --
  _ <- char '\n'
  pState <- get
  _ <-
    MP.label "indentation for next table line"
      $ MP.count pState.continuationIndent (char ' ')
  pure [tableHorizontalLine]
  where
    isTableLineChar c = c == '-' || c == '+' || c == '|'

tableHorizontalLine :: Prose
tableHorizontalLine =
  Prose
    [ PTokenStyledText
        StyledText {body = "horizontal-line\NUL", style = styleMaskFrom []}
    ]

tableRowParser :: OrgParser [Prose]
tableRowParser = do
  rowOffset <- MP.getOffset
  _ <- char '|'
  failIfNoPipeAtEnd --
  _ <- MP.optional onlySpaces --
  tableCells <- MP.some $ emptyTableCellParser <|> tableCellParser
  failIfCookiesAmongText rowOffset tableCells --
  _ <- char '\n'
  pState <- get
  _ <-
    MP.optional --
      . MP.label "indentation for next table line"
      $ MP.count pState.continuationIndent (char ' ')
  pure tableCells
  where
    failIfNoPipeAtEnd :: OrgParser ()
    failIfNoPipeAtEnd = do
      o <- MP.getOffset
      line <- T.stripEnd <$> MP.lookAhead (MP.takeWhileP Nothing (/= '\n'))
      when (not $ "|" `T.isSuffixOf` line) $ do
        MP.setOffset $ o + T.length line
        fail "a table row needs a \"|\" at its end, after its last cell"
    emptyTableCellParser :: OrgParser Prose --
    emptyTableCellParser = do
      _ <- char '|'
      _ <- MP.optional onlySpaces
      pure $ Prose []

failIfCookiesAmongText :: Int -> [Prose] -> OrgParser ()
failIfCookiesAmongText rowOffset tableCells =
  case tableCells of
    (firstCell : cells)
      | any isTableCookie tableCells,
        not (isCookieOrEmpty firstCell || isMarkingChar firstCell)
          || not (all isCookieOrEmpty cells) -> do
          MP.setOffset rowOffset
          fail
            "a row with a cookie, such as \"<r>\" or \"<10>\", can only have other cookies and empty cells, as in Orgmode"
    _ -> pure ()
  where
    isCookieOrEmpty :: Prose -> Bool
    isCookieOrEmpty prose = null prose.unProse || isTableCookie prose
    isMarkingChar :: Prose -> Bool
    isMarkingChar prose = case prose.unProse of
      [PTokenStyledText styledText] ->
        styledText.body `elem` map T.singleton markingChars
      _ -> False

tableCellParser :: OrgParser Prose
tableCellParser = do
  modify (\s -> s {insideTableCell = True}) --
  prose <-
    onlyMarkingCharacterParser
      <|> textAlignMarkerParser
      <|> (proseParser $ whitespaceCompressor spacesInsideProse)
  failIfLeftoverActiveStyles --
  modify (\s -> s {insideTableCell = False})
  _ <- MP.optional onlySpaces
  _ <- char '|'
  _ <- MP.optional onlySpaces
  pure $ compressProse prose
  where
    spacesInsideProse :: OrgParser Text --
    spacesInsideProse = do
      _ <- MP.try $ MP.lookAhead (onlySpaces >> tableCellContent)
      onlySpaces
    tableCellContent :: OrgParser ()
    tableCellContent = void $ MP.noneOf (" \n|" :: String)
    onlyMarkingCharacterParser :: OrgParser Prose --
    onlyMarkingCharacterParser = do
      _ <- MP.try . MP.lookAhead $ do
        _ <- MP.satisfy (`elem` markingChars)
        _ <- onlySpaces
        _ <- char '|'
        pure ()
      c <- MP.satisfy (`elem` markingChars)
      pure
        $ Prose
          [ PTokenStyledText
              StyledText {body = T.singleton c, style = styleMaskFrom []}
          ]

textAlignMarkerParser :: OrgParser Prose
textAlignMarkerParser = do
  let textAlignMarker :: OrgParser Text
      textAlignMarker = do
        _ <- char '<'
        side <- MP.optional $ MP.satisfy (`elem` ['c', 'l', 'r'])
        width <- MP.takeWhileP (Just "charWidth") isDigitChar
        when (isNothing side && T.null width) $ fail "not a cookie" --
        _ <- char '>'
        pure $ maybe "" T.singleton side
      tableCellBoundary = do
        _ <- onlySpaces
        _ <- char '|'
        pure ()
  _ <- MP.try $ MP.lookAhead (textAlignMarker >> tableCellBoundary)
  side <- textAlignMarker
  pure
    $ Prose
      [ PTokenStyledText
          StyledText
            { body = "text-align-" <> side <> "\NUL", --
              style = styleMaskFrom []
            }
      ]

getTextAlign :: Map (Int, Int) Prose -> Map Int TextAlign
getTextAlign grid = M.foldlWithKey' f mempty grid
  where
    f :: Map Int TextAlign -> (Int, Int) -> Prose -> Map Int TextAlign
    f acc (_row, col) tableCell =
      maybe acc (\v -> insert col v acc)
        $ isTextAlignMarker tableCell

rowsToTuples :: [[Prose]] -> [((Int, Int), Prose)]
rowsToTuples rows = concatMap rowToTuples $ zip [1 ..] rows

rowToTuples :: (Int, [Prose]) -> [((Int, Int), Prose)]
rowToTuples (rowIndex, row)
  | null row = [((rowIndex, 1), Prose [])]
  | otherwise = fst $ foldl' f ([], 1) row
  where
    f :: ([((Int, Int), Prose)], Int) -> Prose -> ([((Int, Int), Prose)], Int)
    f (acc, colIndex) tableCell =
      ( ((rowIndex, colIndex), tableCell) : acc,
        colIndex + 1
      )

footnoteLinkParser :: OrgParser Link
footnoteLinkParser = do
  nameOffset <- (+ T.length "[fn:") <$> MP.getOffset
  name <- footnoteReferenceParser
  recordFootnoteOffset name nameOffset
  pState <- get
  displayName <- case lookup name pState.footnoteRefs of
    Nothing -> do
      let newFootnoteNumber = pState.footnoteNumber + 1
          newFootnoteRefs =
            insert
              name
              (newFootnoteNumber, pState.cellNumber)
              pState.footnoteRefs
      modify
        ( \s ->
            s
              { footnoteNumber = newFootnoteNumber,
                footnoteRefs = newFootnoteRefs
              }
        )
      pure $ T.show newFootnoteNumber
    Just (n, _) -> do
      pure $ T.show n
  pure
    $ Link
      { target = LinkTargetFootnote name,
        name = [StyledText {body = displayName, style = styleMaskFrom []}]
      }

failIfInlineFootnote :: OrgParser ()
failIfInlineFootnote = do
  name <- MP.optional . MP.try . MP.lookAhead $ footnoteReferenceParser
  case name of
    Just n | T.any (== ':') n -> do
      _ <- string "[fn:"
      fail
        $ "inline footnotes (with the definition inside the brackets) are not supported; "
        <> "write a reference such as \"[fn:name]\" here, "
        <> "and define it on its own line as \"[fn:name] ...\""
    _ -> pure ()

footnoteReferenceParser :: OrgParser Text
footnoteReferenceParser = do
  _ <- string "[fn:"
  name <- MP.takeWhile1P (Just "footnote name character") (/= ']')
  _ <- string "]"
  pure name

footnoteDefinitionParser :: OrgParser Cell
footnoteDefinitionParser = do
  failIfInlineFootnote
  nameOffset <- (+ T.length "[fn:") <$> MP.getOffset
  name <- footnoteReferenceParser
  recordFootnoteOffset name nameOffset
  pState0 <- get
  when (member name pState0.footnoteDefinitions) $ do
    MP.setOffset nameOffset --
    fail $ "footnote " <> show name <> " is defined more than once" --
  _ <- onlySpaces
  modify (\s -> s {insideFootnoteDefinition = Just name})
  definitionOffset <- MP.getOffset
  definition <- paragraphParser
  prose <-
    case definition of
      CParagraph prose -> pure prose
      _ -> do
        MP.setOffset definitionOffset --
        fail "a footnote definition cannot be a glossary term"
  pState <- get
  o <- MP.getOffset
  when
    ( (not pState.prevCellIsFootnote)
        && (pState.footnoteDefinitions /= M.empty)
    )
    $ do
      MP.setOffset o
      fail "cannot have more than one group of footnote definitions" --
  failIfCellAfterFootnoteDefinition name --
  modify
    ( \s ->
        s
          { footnoteDefinitions =
              insert name prose pState.footnoteDefinitions,
            insideFootnoteDefinition = Nothing
          }
    )
  pure $ CFootnote Footnote {name = name, body = prose}

failIfCellAfterFootnoteDefinition :: Text -> OrgParser ()
failIfCellAfterFootnoteDefinition name = do
  o <- MP.getOffset
  rest <- MP.getInput
  let lineEnd = T.length $ T.takeWhile (/= '\n') rest
      linesAfter = drop 1 . T.splitOn "\n" $ T.drop lineEnd rest
  forM_ (findCell False (o + lineEnd + 1) linesAfter) $ \cellOffset -> do
    MP.setOffset cellOffset
    fail
      $ "in Orgmode, this would be part of the footnote "
      <> show name
      <> " above it, which goes on until the next footnote definition, heading, or two empty lines;"
      <> " a footnote definition in Lilac has only one paragraph, so put two empty lines before this,"
      <> " or the footnote definitions after it"
  where
    findCell :: Bool -> Int -> [Text] -> Maybe Int
    findCell afterEmptyLine offset = \case
      [] -> Nothing
      (line : ls)
        | T.null line -> if afterEmptyLine then Nothing else findCell True next ls --
        | isComment line -> findCell False next ls --
        | T.isPrefixOf "[fn:" line || isHeading line -> Nothing
        | otherwise -> Just offset
        where
          next = offset + T.length line + 1
    isComment :: Text -> Bool
    isComment line = case T.stripStart line of
      "#" -> True
      stripped -> T.isPrefixOf "# " stripped
    isHeading :: Text -> Bool
    isHeading line =
      let stars = T.takeWhile (== '*') line
       in not (T.null stars) && T.isPrefixOf " " (T.drop (T.length stars) line)

reconcileFootnotes :: OrgParser (Map Text (Int, LCI))
reconcileFootnotes = do
  pState <- get
  let referenced = M.keysSet pState.footnoteRefs
      defined = M.keysSet pState.footnoteDefinitions
      brokenLinks = Set.difference referenced defined
      unusedDefs = Set.difference defined referenced
      hasBrokenLinks = length brokenLinks /= 0
      hasUnusedDefs = length unusedDefs /= 0
      brokenLinksMsg = T.unpack . T.intercalate ", " . map T.show $ toList brokenLinks --
      unusedDefsMsg = T.unpack . T.intercalate ", " . map T.show $ toList unusedDefs
      firstOffset names =
        mapM_ MP.setOffset . Set.lookupMin . Set.fromList . M.elems $ M.restrictKeys pState.footnoteOffsets names --
  if
    | hasBrokenLinks -> do
        firstOffset brokenLinks
        fail $ "broken footnote links: " <> brokenLinksMsg
    | hasUnusedDefs -> do
        firstOffset unusedDefs
        fail $ "unused footnote definitions: " <> unusedDefsMsg
    | otherwise -> pure pState.footnoteRefs

recordFootnoteOffset :: Text -> Int -> OrgParser ()
recordFootnoteOffset name offset =
  modify $ \s -> s {footnoteOffsets = M.insertWith (\_new old -> old) name offset s.footnoteOffsets}

convertToGlossaryTerm :: Prose -> Int -> OrgParser Cell
convertToGlossaryTerm prose offset =
  toGlossaryTerm
    $ foldl' f ([], Prose [], []) prose.unProse
  where
    f (termPTokens, term'@(Prose finalTermPTokens), def) pToken
      | finalTermPTokens == [] =
          if isGlossaryTermDelimiter pToken --
            then
              ( termPTokens,
                compressProse . Prose . reverse $ dropWhitespacePToken termPTokens,
                def
              )
            else (pToken : termPTokens, term', def)
      | otherwise = (termPTokens, term', pToken : def)
    dropWhitespacePToken :: [PToken] -> [PToken] --
    dropWhitespacePToken [] = []
    dropWhitespacePToken tokens@(pToken : rest)
      | (PTokenStyledText styledText) <- pToken,
        Just (_, ' ') <- T.unsnoc styledText.body =
          rest
      | otherwise = tokens
    toGlossaryTerm :: ([PToken], Prose, [PToken]) -> OrgParser Cell
    toGlossaryTerm (_, term', def) = do
      pState <- get
      let proseDefinition = compressProse . Prose $ reverse def
          term = (toText term')
          glossaryTermLevel =
            case pState.listLevels of
              (level : _) -> Just (term, level)
              [] -> Nothing
      when (T.null term) $ do
        MP.setOffset offset
        fail "this list item has no glossary term before its \"::\"" --
      assertUniqueGlossaryTerm term offset --
      let expectingNonGlossaryTerm =
            (((.onlyGlossaryTerms) =<< (pState.listLevels !!? 0)) == Just False)
      when (pState.prevCellHasListHeadMarker && expectingNonGlossaryTerm) $ do
        MP.setOffset offset
        fail $ "all list items at this level must be a non-glossary term, because the first list item is not a glossary term"
      let updatedListLevels =
            case pState.listLevels of
              (level : rest)
                | pState.prevCellHasListHeadMarker && level.onlyGlossaryTerms == Nothing ->
                    level {onlyGlossaryTerms = Just True} : rest
                | otherwise -> pState.listLevels
              [] -> []
      put
        pState
          { OrgParserState.glossary =
              insert
                term
                (pState.cellNumber, pState.cellNumber)
                pState.glossary,
            glossaryTermLevel = glossaryTermLevel,
            listLevels = updatedListLevels
          }
      pure
        $ CGlossaryTerm
          GlossaryTerm
            { term = term',
              definition = proseDefinition
            }

assertUniqueGlossaryTerm :: Text -> Int -> OrgParser ()
assertUniqueGlossaryTerm term offset = do
  pState <- get
  when (member term pState.glossary) $ do
    MP.setOffset offset --
    fail --
      $ "glossary term "
      <> show term
      <> " is not unique"

isGlossaryTermDelimiter :: PToken -> Bool
isGlossaryTermDelimiter = \case
  PTokenStyledText styledText ->
    styledText.body == "::" && maskToStyles styledText.style == []
  _ -> False

glossaryLocationParser :: OrgParser Cell
glossaryLocationParser = do
  _ <- string' "#+print_glossary"
  keywordSeparatorParser "separator" --
  _ <- MP.takeWhileP (Just "space") (== ' ')
  o <- MP.getOffset
  isGlobal <-
    MP.choice
      [ string "local" >> pure False,
        string "global" >> pure True,
        MP.setOffset o >> fail onlyLocalOrGlobal --
      ]
  endOfCommandLine onlyLocalOrGlobal
  pure . CCommand $ PrintGlossary isGlobal
  where
    onlyLocalOrGlobal :: String
    onlyLocalOrGlobal = "only \"local\" or \"global\" can come after \"#+print_glossary:\""

validateOidText :: (MonadFail m) => Text -> m OID
validateOidText oidText = case Lilac.Types.fromText oidText of
  Nothing -> fail $ show oidText <> " is not a valid OID"
  Just oid -> pure oid

validateCslPath :: (MonadFail m) => Text -> m (Maybe FilePath)
validateCslPath maybeCslPath
  | T.isPrefixOf cslPrefix maybeCslPath =
      pure $ T.unpack <$> T.stripPrefix cslPrefix maybeCslPath
  | otherwise =
      fail
        $ show cslPrefix
        <> " prefix required for specifying CSL file"
  where
    cslPrefix :: Text
    cslPrefix = "csl "

collectValsFor :: Text -> [(Text, Text)] -> ([Text], [(Text, Text)])
collectValsFor key kvs =
  let otherKVs = filter (\(k, _) -> k /= key) kvs
      vals = reverse $ foldl' f [] kvs
   in (vals, otherKVs)
  where
    f :: [Text] -> (Text, Text) -> [Text]
    f acc (k, v)
      | k == key = v : acc
      | otherwise = acc

bibliographyLocationParser :: OrgParser Cell
bibliographyLocationParser = do
  _ <- string' "#+print_bibliography:"
  endOfCommandLine
    "Lilac doesn't support options for \"#+print_bibliography:\"; leave them out"
  pure $ CCommand PrintBibliography

endOfCommandLine :: String -> OrgParser ()
endOfCommandLine message = do
  _ <- MP.takeWhileP (Just "space") (\c -> c == ' ' || c == '\t')
  rest <- MP.lookAhead $ MP.takeWhileP Nothing (/= '\n')
  when (not $ T.null rest) $ fail message --

instance CiteprocOutput Prose where
  toText prose = foldl' f T.empty prose.unProse
    where
      f :: Text -> PToken -> Text
      f acc = \case
        PTokenStyledText styledText
          | T.null styledText.body -> acc
          | otherwise -> acc <> unparseStyledText styledText
        PTokenLink link _ -> acc <> unparseLink link
        PTokenMathFragment mathFragment -> acc <> unparseMathFragment mathFragment
        _ -> acc

  fromText input = case MP.runParser
    ( runStateT
        customProseParser --
        defaultOrgParserState {linkNumber = -1000}
    )
    ""
    input of
    Left err -> error . T.pack $ MP.errorBundlePretty err
    Right (prose, _) -> compressProse prose
    where
      customProseParser = do
        leadingWhitespace <- MP.optional spaceConsumer
        rest <- proseParser spaceConsumer
        case leadingWhitespace of
          Nothing -> pure rest
          Just s ->
            let w =
                  PTokenStyledText
                    StyledText
                      { body = s,
                        style = styleMaskFrom []
                      }
             in pure . Prose $ w : rest.unProse
      spaceConsumer :: OrgParser Text
      spaceConsumer = T.pack <$> intraCellWhitespaceParser
  dropTextWhile = dropTextFromStyledText True
  dropTextWhileEnd = dropTextFromStyledText False
  addFontVariant fontVariant prose = case fontVariant of
    NormalVariant -> prose
    SmallCapsVariant -> prose

  addFontStyle fontStyle prose = case fontStyle of
    NormalFont -> Prose $ map noStyle prose.unProse
    ItalicFont -> Prose $ map italicize prose.unProse
    ObliqueFont -> Prose $ map italicize prose.unProse
    where
      noStyle pToken = case pToken of
        PTokenStyledText styledText ->
          PTokenStyledText
            StyledText
              { body = styledText.body,
                style = styleMaskFrom []
              }
        _ -> pToken
      italicize pToken = case pToken of
        PTokenStyledText styledText ->
          PTokenStyledText
            StyledText
              { body = styledText.body,
                style = styleMaskFrom $ Italic : maskToStyles styledText.style
              }
        _ -> pToken

  addFontWeight fontWeight prose = case fontWeight of
    NormalWeight -> Prose $ map unBold prose.unProse
    BoldWeight -> Prose $ map bold prose.unProse
    LightWeight -> Prose $ map unBold prose.unProse
    where
      bold pToken = case pToken of
        PTokenStyledText styledText ->
          PTokenStyledText
            StyledText
              { body = styledText.body,
                style = styleMaskFrom $ Bold : maskToStyles styledText.style
              }
        _ -> pToken
      unBold pToken = case pToken of
        PTokenStyledText styledText ->
          PTokenStyledText
            StyledText
              { body = styledText.body,
                style =
                  styleMaskFrom
                    . filter (/= Bold)
                    $ maskToStyles styledText.style
              }
        _ -> pToken

  addTextDecoration textDecoration prose = case textDecoration of
    NoDecoration -> Prose $ map noUnderline prose.unProse
    UnderlineDecoration -> Prose $ map underline prose.unProse
    where
      underline pToken = case pToken of
        PTokenStyledText styledText ->
          PTokenStyledText
            StyledText
              { body = styledText.body,
                style = styleMaskFrom $ Underline : maskToStyles styledText.style
              }
        _ -> pToken
      noUnderline pToken = case pToken of
        PTokenStyledText styledText ->
          PTokenStyledText
            StyledText
              { body = styledText.body,
                style =
                  styleMaskFrom
                    . filter (/= Underline)
                    $ maskToStyles styledText.style
              }
        _ -> pToken

  addVerticalAlign verticalAlign prose = case verticalAlign of
    BaselineAlign -> prose
    SupAlign -> prose
    SubAlign -> prose

  addTextCase _ textCase prose = case textCase of
    Lowercase -> prose
    Uppercase -> prose
    CapitalizeFirst -> prose
    CapitalizeAll -> prose
    SentenceCase -> prose
    TitleCase -> prose
    PreserveCase -> prose

  addDisplay displayStyle prose = case displayStyle of
    DisplayBlock -> prose
    DisplayLeftMargin -> prose
    DisplayRightInline -> prose
    DisplayIndent -> prose

  addQuotes prose = Prose $ [quote] <> prose.unProse <> [quote]
    where
      quote =
        PTokenStyledText
          StyledText
            { body = "\"",
              style = styleMaskFrom []
            }

  movePunctuationInsideQuotes prose =
    Prose $ map f prose.unProse
    where
      f pToken = case pToken of
        PTokenStyledText styledText ->
          PTokenStyledText
            StyledText
              { body = g styledText.body,
                style = styledText.style
              }
        _ -> pToken
      g s =
        let attempts = map (tryRearrange s) punctCombos
         in case find (\(mightHaveMore, _) -> mightHaveMore) attempts of
              Just (_, s') -> g s'
              Nothing -> s
      tryRearrange s punctCombo
        | (prefix, remainder) <- T.breakOn punctCombo s,
          not (T.null remainder) =
            ( True,
              prefix
                <> T.reverse punctCombo
                <> T.drop (T.length punctCombo) remainder
            )
        | otherwise = (False, s)
      punctCombos :: [Text]
      punctCombos =
        [ "\".",
          "\",",
          "'.",
          "',"
        ]

  inNote = id

  mapText f prose = Prose $ map g prose.unProse
    where
      g :: PToken -> PToken
      g pToken = case pToken of
        PTokenStyledText styledText ->
          PTokenStyledText
            StyledText
              { body = f styledText.body,
                style = styledText.style
              }
        _ -> pToken

  addHyperlink url prose = Prose $ maybeToList link <> prose.unProse
    where
      link = case N.parseURI $ T.unpack url of
        Nothing -> Nothing
        Just uri ->
          Just
            $ PTokenLink
              Link
                { name =
                    [ StyledText
                        { body = url,
                          style = styleMaskFrom []
                        }
                    ],
                  target = LinkTargetURI uri
                }
              (-1)

  localizeQuotes _ prose = prose

unparseStyledText :: StyledText -> Text
unparseStyledText styledText =
  getStyleMarkers styledText.style
    <> escapeStyleMarkers styledText.body
    <> getStyleMarkers styledText.style
  where
    getStyleMarkers styleMask =
      foldl' accumulateStyle T.empty . sort $ maskToStyles styleMask
    accumulateStyle :: Text -> Style -> Text
    accumulateStyle acc = \case
      Bold -> acc <> "*"
      Italic -> acc <> "/"
      Underline -> acc <> "_"
      Verbatim -> acc <> "="
      Code -> acc <> "~"
      Subscript -> acc
      Superscript -> acc
      Smallcaps -> acc
    escapeStyleMarkers = T.foldl' escape T.empty
    escape acc c
      | mustEscape c = acc <> T.pack ['\\', c]
      | otherwise = acc <> T.singleton c
    mustEscape c = isStyleMarker styledText.style c || c == '\\' --

unparseLink :: Link -> Text
unparseLink link = case link.target of
  LinkTargetOid linkOid -> unparseLinkOid linkOid
  LinkTargetLineLabel linkOid -> unparseLinkOid linkOid
  LinkTargetFootnote name -> "[fn:" <> name <> "]"
  LinkTargetURI uri ->
    let linkTargetText = T.pack $ N.uriToString id uri ""
     in if linkTargetText == displayName
          then linkTargetText
          else "[[" <> linkTargetText <> "][" <> displayName <> "]]"
  LinkTargetFilePath filePath ->
    let linkTargetText = T.pack filePath
     in if linkTargetText == displayName
          then "[[file:" <> linkTargetText <> "]]"
          else "[[file:" <> linkTargetText <> "][" <> displayName <> "]]"
  where
    displayName
      | hasNoStyle link.name = T.concat $ map (\s -> s.body) link.name
      | otherwise = T.concat $ map unparseStyledText link.name
    hasNoStyle :: [StyledText] -> Bool
    hasNoStyle = null . foldl' f []
    f :: [Style] -> StyledText -> [Style]
    f acc s = acc <> maskToStyles s.style
    unparseLinkOid linkOid =
      let linkTargetText = show linkOid
       in if linkTargetText == displayName
            then "[[" <> linkTargetText <> "]]"
            else "[[" <> linkTargetText <> "][" <> displayName <> "]]"

unparseMathFragment :: MathFragment -> Text
unparseMathFragment mathFragment = mathStart <> mathFragment.body <> mathEnd
  where
    (mathStart, mathEnd)
      | Just _ <- lookup "__equation_number" mathFragment.meta =
          ("\\begin{equation}", "\\end{equation}")
      | Just _ <- lookup "__equation_anon_number" mathFragment.meta =
          ("\\[", "\\]")
      | otherwise = ("\\(", "\\)")

dropTextFromStyledText :: Bool -> (Char -> Bool) -> Prose -> Prose
dropTextFromStyledText dropFromStart f prose =
  Prose
    . (if dropFromStart then reverse else id)
    . fst
    . foldl' g ([], False)
    $ if dropFromStart then prose.unProse else reverse prose.unProse
  where
    g :: ([PToken], Bool) -> PToken -> ([PToken], Bool)
    g (acc, pastFirst) pToken
      | pastFirst = (pToken : acc, pastFirst)
      | otherwise = case pToken of
          PTokenStyledText styledText
            | T.null styledText.body -> (pToken : acc, pastFirst)
            | otherwise ->
                let modifiedBody = dropper f styledText.body
                    modified =
                      PTokenStyledText
                        StyledText
                          { body = modifiedBody,
                            style = styledText.style
                          }
                 in if T.null modifiedBody
                      then (acc, True)
                      else (modified : acc, True)
          _ -> (pToken : acc, pastFirst)
    dropper = if dropFromStart then T.dropWhile else T.dropWhileEnd

citationParser :: OrgParser Int
citationParser = do
  failIfVerbatimOrCode
  pState <- get
  o <- MP.getOffset
  _ <- string "[cite"
  modify (\s -> s {insideCitation = True})
  svOffset <- MP.getOffset
  sv1 <- MP.optional $ char '/' >> MP.label "style variation 1" svParser
  sv2 <- MP.optional $ char '/' >> MP.label "style variation 2" svParser
  _ <- char ':'
  style <- case (T.pack <$> sv1, sv2) of --
    (Nothing, Nothing) -> pure Nothing
    (Just sv, Nothing)
      | sv `elem` ["t", "text"] -> pure $ Just "t"
      | sv `elem` ["na", "noauthor"] -> pure $ Just "na"
    _ -> do
      MP.setOffset svOffset
      fail
        $ "Lilac only supports the citation styles \"/t\" (or \"/text\") and \"/na\" (or \"/noauthor\"),"
        <> " and no variants of them, such as the \"/f\" of \"/t/f\""
  when pState.insideHeading $ do
    MP.setOffset o
    fail --
      $ "citations are not allowed in headings;"
      <> " cite the work in the text under the heading instead"
  _ <- MP.optional intraCellWhitespaceParser
  isEmpty <- MP.option False $ True <$ MP.lookAhead (MP.hidden $ char ']')
  when isEmpty $ do
    MP.setOffset o
    fail "a citation needs at least one key, as in \"[cite:@key]\"" --
  citationPrefix <-
    MP.optional $ do
      _ <- MP.notFollowedBy pseudoCiteParser
      p <- citeAffixParser True
      _ <- MP.optional intraCellWhitespaceParser
      _ <- char ';'
      pure p
  cites <-
    MP.sepEndBy1
      citeParser
      (char ';' >> MP.optional intraCellWhitespaceParser)
  citationSuffix <-
    MP.optional $ do
      _ <- MP.notFollowedBy pseudoCiteParser
      p <- citeAffixParser True
      _ <- MP.optional intraCellWhitespaceParser
      pure p
  _ <- MP.optional intraCellWhitespaceParser
  _ <- char ']'
  let maybeNoteNumber = do
        footnoteName <- pState.insideFootnoteDefinition
        fmap fst $ lookup footnoteName pState.footnoteRefs
      c =
        Citation
          { styleVariation = (style, Nothing),
            noteNumber = maybeNoteNumber,
            cites = cites,
            prefix = fromMaybe (Prose []) citationPrefix,
            suffix = fromMaybe (Prose []) citationSuffix
          }
  modify
    ( \s ->
        s
          { insideCitation = False,
            citations = c : s.citations --
          }
    )
  pure $ length pState.citations --
  where
    svParser :: OrgParser [Char]
    svParser =
      MP.some
        $ MP.satisfy (\c -> isAlphaNumChar c || c == '_' || c == '-')
    pseudoCiteParser = do
      prefix <-
        MP.optional $ do
          p <- citeAffixParser True
          _ <- intraCellWhitespaceParser
          pure p
      citeId <- citeIdParser
      pure (prefix, citeId)

collectCitations :: OrgParser [Citation]
collectCitations = do
  pState <- get
  pure $ reverse pState.citations

resetState :: OrgParser ()
resetState =
  modify $ \s ->
    s
      { OrgParserState.bibPaths = [],
        OrgParserState.citations = [],
        OrgParserState.cslPath = Nothing,
        OrgParserState.cellNumber = LCI 0,
        OrgParserState.pseudoEdges = [],
        OrgParserState.linkNumber = 0,
        OrgParserState.headingOids = []
      }

deleteRedundantKeys :: (Ord k) => Map k v -> [k] -> Map k v
deleteRedundantKeys = foldl' (flip M.delete)

failIfUnbalancedBrackets :: OrgParser ()
failIfUnbalancedBrackets = do
  pState <- get
  when (pState.bracketBalance /= 0) $ do
    fail "unbalanced brackets"

citeParser :: OrgParser Cite
citeParser = do
  _ <-
    MP.try
      . MP.lookAhead --
      $ MP.optional citePrefixParser
      >> citeIdParser
  citePrefix <- MP.optional citePrefixParser
  citeId <- citeIdParser
  citeLocator <-
    MP.optional . MP.try $ do
      _ <- intraCellWhitespaceParser
      citeLocatorParser --
  citeSuffix <-
    MP.optional $ do
      _ <- intraCellWhitespaceParser
      citeAffixParser False
  pure
    Cite
      { id = citeId,
        locator = citeLocator,
        prefix = fromMaybe (Prose []) citePrefix,
        suffix = fromMaybe (Prose []) citeSuffix
      }
  where
    citePrefixParser = do
      p <- citeAffixParser True
      _ <- intraCellWhitespaceParser
      pure p

citeIdParser :: OrgParser Text
citeIdParser = do
  _ <- char '@'
  citeId <-
    MP.takeWhile1P
      (Just "citeId")
      (\c -> isAlphaNumChar c || c `T.elem` "-.:?!`'/*@+|(){}<>&_^$#%~")
  pure citeId

citeLocatorParser :: OrgParser (Text, Text)
citeLocatorParser =
  MP.choice
    [ explicitLocator,
      implicitLocator
    ]
  where
    explicitLocator :: OrgParser (Text, Text)
    explicitLocator = do
      term <- citeLocatorTermParser
      _ <- intraCellWhitespaceParser
      coords <- citeLocatorCoordsParser
      pure (term, coords)
    implicitLocator :: OrgParser (Text, Text)
    implicitLocator = do
      coords <- citeLocatorCoordsParser
      pure ("page", coords)

citeLocatorTermParser :: OrgParser Text
citeLocatorTermParser =
  MP.choice $ map (MP.try . locatorTermParser) locatorTerms
  where
    locatorTermParser :: (Text, Text) -> OrgParser Text
    locatorTermParser (humanFriendlyTerm, term) = do
      _ <- string humanFriendlyTerm
      pure term
    locatorTerms :: [(Text, Text)]
    locatorTerms =
      [ ("books", "book"),
        ("book", "book"),
        ("bks.", "book"),
        ("bk.", "book"),
        ("chapters", "chapter"),
        ("chapter", "chapter"),
        ("chaps.", "chapter"),
        ("chap.", "chapter"),
        ("ch.", "chapter"),
        ("columns", "column"),
        ("column", "column"),
        ("cols.", "column"),
        ("col.", "column"),
        ("figures", "figure"),
        ("figure", "figure"),
        ("figs.", "figure"),
        ("fig.", "figure"),
        ("folios", "folio"),
        ("folio", "folio"),
        ("fols.", "folio"),
        ("fol.", "folio"),
        ("numbers", "number"),
        ("number", "number"),
        ("nos.", "number"),
        ("no.", "number"),
        ("lines", "line"),
        ("line", "line"),
        ("ll.", "line"),
        ("l.", "line"),
        ("notes", "note"),
        ("note", "note"),
        ("nn.", "note"),
        ("n.", "note"),
        ("opus", "opus"),
        ("opp.", "opus"),
        ("op.", "opus"),
        ("pages", "page"),
        ("page", "page"),
        ("pp.", "page"),
        ("p.", "page"),
        ("paragraphs", "paragraph"),
        ("paragraph", "paragraph"),
        ("paras.", "paragraph"),
        ("para.", "paragraph"),
        ("parts", "part"),
        ("part", "part"),
        ("pts.", "part"),
        ("pt.", "part"),
        ("sections", "section"),
        ("section", "section"),
        ("secs.", "section"),
        ("sec.", "section"),
        ("sub verbo", "sub verbo"),
        ("s.vv.", "sub verbo"),
        ("s.v.", "sub verbo"),
        ("verses", "verse"),
        ("verse", "verse"),
        ("vv.", "verse"),
        ("v.", "verse"),
        ("volumes", "volume"),
        ("volume", "volume"),
        ("vols.", "volume"),
        ("vol.", "volume")
      ]

citeLocatorCoordsParser :: OrgParser Text
citeLocatorCoordsParser = do
  coords <-
    MP.sepBy1
      ( MP.choice
          [ MP.try citeLocatorCoordRangeParser,
            citeLocatorCoordParser
          ]
      )
      (char ',' >> intraCellWhitespaceParser)
  pure $ T.intercalate ", " coords

citeLocatorCoordParser :: OrgParser Text
citeLocatorCoordParser = do
  numCoord <- MP.sepBy1 numParser $ char '.'
  pure $ T.intercalate "." numCoord
  where
    numParser :: OrgParser Text
    numParser = MP.takeWhile1P (Just "locatorCoordNum") isDigitChar

citeLocatorCoordRangeParser :: OrgParser Text
citeLocatorCoordRangeParser = do
  n1 <- citeLocatorCoordParser
  _ <- char '-'
  n2 <- citeLocatorCoordParser
  pure $ T.concat [n1, "-", n2]

citeAffixParser :: Bool -> OrgParser Prose
citeAffixParser isPrefix = do
  modify (\s -> s {insideCitePrefix = isPrefix})
  pState <- get
  prose <-
    proseParser
      . whitespaceCompressor
      $ proseSpaceConsumer pState.continuationIndent
  modify (\s -> s {insideCitePrefix = False})
  failIfLeftoverActiveStyles
  failIfUnbalancedBrackets --
  pure $ compressProse prose

isNumericText :: Text -> Bool
isNumericText input = case MP.runParser
  (runStateT isNumericTextParser defaultOrgParserState)
  ""
  input of
  Left _ -> False
  Right (b, _) -> b

isNumericTextParser :: OrgParser Bool
isNumericTextParser = do
  _ <- MP.optional sign
  _ <- MP.optional $ MP.satisfy isCurrencySymbol
  _ <- MP.optional sign
  s <- MP.some $ MP.satisfy isDigit <|> MP.satisfy (`elem` ['.', ',', ' '])
  MP.eof
  let numberFound = (> 0) . length $ filter isDigit s
  pure numberFound
  where
    isCurrencySymbol c = generalCategory c == CurrencySymbol
    sign :: OrgParser Char
    sign = MP.satisfy (`elem` ['-', '+'])

isPunctuation :: Char -> Bool
isPunctuation = not . isAlphaNumChar

isAlphaNumChar :: Char -> Bool
isAlphaNumChar c = isAlphaChar c || isDigitChar c

isAlphaChar :: Char -> Bool
isAlphaChar c = (c >= 'A' && c <= 'Z') || (c >= 'a' && c <= 'z')

isDigitChar :: Char -> Bool
isDigitChar c = c >= '0' && c <= '9'

intraCellWhitespaceParser :: OrgParser [Char]
intraCellWhitespaceParser =
  MP.label "intra-cell whitespace"
    $ MP.some
    $ MP.choice
      [ MP.satisfy (\c -> c == ' '),
        do
          MP.notFollowedBy cellBoundary
          char '\n'
      ]
