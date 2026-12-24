module Lilac.Types
  ( Archive (..),
    ArchiveOpts (..),
    Block (..),
    BToken (..),
    Cell (..),
    Citation (..),
    Cite (..),
    Command (..),
    CompileOpts (..),
    Figure (..),
    Footnote (..),
    GCI (..),
    GlobalOpts (..),
    GPath,
    GTOC (..),
    GlossaryTerm (..),
    Heading (..),
    HtmlHead (..),
    InitOpts (..),
    LCI (..),
    Level (..),
    Link (..),
    LinkOid (..),
    LinkTarget (..),
    LintOpts (..),
    ListMarker (..),
    MathFragment (..),
    Object (..),
    OID (..),
    OrgDoc (..),
    OrgParser,
    OrgParserConf (..),
    OrgParserState (..),
    PToken (..),
    ProjectConf (..),
    Prose (..),
    PseudoEdge (..),
    RawProjectConf (..),
    RichBlock (..),
    RichBlockDelimiter (..),
    ServeOpts (..),
    Subcommand (..),
    Style (..),
    StyleMask (..),
    StyledText (..),
    Table (..),
    TangleOpts (..),
    TextAlign (..),
    WeaveConf (..),
    WeaveOpts (..),
    decodeGPath,
    defaultOrgParserConf,
    defaultOrgParserState,
    emptyGPath,
    emptyProjectConf,
    encodeGPath,
    Lilac.Types.fromText,
    fromWords,
    gciToObjCell,
    gciToObjPath,
    getBlock,
    getCellName,
    getHeadingStyledText,
    getHeadingText,
    getNamedCells,
    getProseContents,
    getSectionNumber,
    getTangled,
    getTangledBlocks,
    isTableCookie,
    isTextAlignMarker,
    markingChars,
    markingCharsInvisible,
    nilOid,
    nilOidOrgDocPrefix,
    protocolsEmacs,
    protocolsWeb,
    ptext,
    stext,
    stripLinks,
    stripStyles,
    styleMaskFrom,
    withoutFootnoteLinks,
  )
where

import Citeproc qualified as CP
import Data.Aeson
  ( FromJSON,
    FromJSONKey,
    FromJSONKeyFunction (FromJSONKeyTextParser),
    ToJSON,
    ToJSONKey,
    defaultOptions,
    encode,
    fromJSONKey,
    genericToJSON,
    pairs,
    parseJSON,
    toEncoding,
    toJSON,
    toJSONKey,
    withObject,
    (.=),
  )
import Data.Aeson.Encoding (pair, unsafeToEncoding)
import Data.Aeson.Key qualified as Key
import Data.Aeson.Types
  ( JSONPath,
    JSONPathElement (Key),
    Parser,
    Value (String),
    explicitParseField,
    iparseEither,
    parserThrowError,
    toJSONKeyText,
    withText,
    (<?>),
  )
import Data.Bits (setBit)
import Data.Bits.Bitwise (toListLE)
import Data.ByteString.Builder (byteString)
import Data.IntMap.Strict (IntMap)
import Data.IntMap.Strict qualified as IntMap
import Data.Map.Strict qualified as M
import Data.Set qualified as Set
import Data.Text qualified as T
import Data.Tree (Tree)
import Data.UUID (UUID, fromText, fromWords64)
import GHC.Generics (Generic, Generically (Generically))
import Lilac.Types.Internal (GPath (GPath))
import Lilac.Util qualified as LU
import Network.URI qualified as N
import Relude
  ( Bool (False, True),
    Char,
    Either,
    Enum,
    Eq,
    FilePath,
    Hashable,
    Identity,
    Int,
    Map,
    Maybe (Just, Nothing),
    MonadFail,
    Monoid,
    Ord,
    Semigroup,
    Set,
    Show,
    StateT,
    String,
    Text,
    Type,
    Void,
    Word64,
    Word8,
    abs,
    catMaybes,
    concatMap,
    either,
    fail,
    filter,
    foldl',
    fromEnum,
    fromList,
    map,
    mapM,
    mapMaybe,
    maybe,
    mconcat,
    mempty,
    not,
    otherwise,
    pure,
    reverse,
    show,
    sort,
    toEnum,
    toStrict,
    uncurry,
    zip,
    zipWith,
    (!!?),
    ($),
    (&&),
    (-),
    (.),
    (/=),
    (<),
    (<$>),
    (<*>),
    (<>),
    (>),
  )
import Relude.Extra.Map (elems, keys, lookup)
import System.OsPath (OsPath)
import System.OsPath qualified as P
import Text.Megaparsec qualified as MP
import Toml.Schema
  ( FromValue,
    GenericTomlTable (GenericTomlTable),
    ToTable,
    ToValue,
  )
import Prelude qualified (show)

type BToken :: Type
data BToken
  = BTokenString Text
  | BTokenPadding
  | BTokenLinkTarget LinkTarget
  deriving stock (Eq, Ord, Generic, Show)
  deriving anyclass (FromJSON)
  deriving (ToJSON) via Generically BToken

type Block :: Type
data Block = Block
  { parentOid :: OID, --
    meta :: Map Text Text, --
    body :: [BToken] --
  }
  deriving stock (Eq, Ord, Generic, Show)
  deriving anyclass (FromJSON)
  deriving (ToJSON) via Generically Block

type RichBlock :: Type
data RichBlock = RichBlock
  { parentOid :: OID, --
    meta :: Map Text Text, --
    marker :: RichBlockDelimiter --
  }
  deriving stock (Eq, Ord, Generic, Show)
  deriving anyclass (FromJSON)
  deriving (ToJSON) via Generically RichBlock

type RichBlockDelimiter :: Type
data RichBlockDelimiter
  = RBStart
  | RBEnd
  deriving stock (Eq, Ord, Generic, Show)
  deriving anyclass (FromJSON)
  deriving (ToJSON) via Generically RichBlockDelimiter

type Cell :: Type
data Cell
  = CHeading Heading
  | CListItem [ListMarker]
  | CParagraph Prose
  | CBlock Block
  | CRichBlock RichBlock
  | CMathFragment MathFragment
  | CFigure Figure
  | CTable Table
  | CFootnote Footnote
  | CGlossaryTerm GlossaryTerm
  | CCommand Command
  deriving stock (Eq, Ord, Generic, Show)
  deriving anyclass (FromJSON)
  deriving (ToJSON) via Generically Cell

getTangledBlocks :: [Cell] -> [(Text, Block)]
getTangledBlocks cells = mapMaybe f cells
  where
    f cell = do
      block <- getBlock cell
      getTangled block

getBlock :: Cell -> Maybe Block
getBlock = \case
  CBlock block -> Just block
  _ -> Nothing

getTangled :: Block -> Maybe (Text, Block)
getTangled b
  | Just path <- lookup "tangle" b.meta =
      Just (path, b)
  | otherwise = Nothing

getNamedCells :: [Cell] -> [(Prose, Cell)]
getNamedCells cells =
  [ (prose, cell)
  | cell <- cells,
    Just prose <- [getCellName cell],
    isNotHiddenBlock cell
  ]
  where
    --
    isNotHiddenBlock :: Cell -> Bool
    isNotHiddenBlock = \case
      CBlock block -> case lookup "hidden" block.meta of
        Nothing -> True
        Just val -> val /= "true"
      _ -> True

type Command :: Type
data Command
  = PrintBibliography
  | PrintGlossary Bool
  deriving stock (Eq, Ord, Generic, Show)
  deriving anyclass (FromJSON)
  deriving (ToJSON) via Generically Command

type Figure :: Type
data Figure = Figure
  { parentOid :: OID, --
    meta :: Map Text Text, --
    caption :: Prose, --
    link :: Link --
  }
  deriving stock (Eq, Ord, Generic, Show)
  deriving anyclass (FromJSON)
  deriving (ToJSON) via Generically Figure

type Heading :: Type
data Heading = Heading
  { level :: Int,
    section :: [Int],
    body :: Prose,
    meta :: Map Text Text --
  }
  deriving stock (Eq, Ord, Generic, Show)
  deriving anyclass (FromJSON)
  deriving (ToJSON) via Generically Heading

getProseContents :: Prose -> Text
getProseContents prose = join $ foldl' f [] prose.unProse
  where
    join = T.intercalate "" . reverse
    f acc = \case
      PTokenStyledText styledText -> styledText.body : acc
      PTokenLink link _ ->
        let linkText =
              join
                $ foldl'
                  (\acc' n -> n.body : acc')
                  []
                  link.name
         in linkText : acc
      PTokenMathFragment mathFragment -> mathFragment.body : acc
      _ -> acc

getHeadingText :: Heading -> Text
getHeadingText heading = getProseContents $ withoutFootnoteLinks heading.body

getHeadingStyledText :: Heading -> [StyledText]
getHeadingStyledText heading = concatMap f (withoutFootnoteLinks heading.body).unProse
  where
    f = \case
      PTokenStyledText styledText -> [styledText]
      PTokenLink link _ -> link.name
      PTokenMathFragment mathFragment -> [StyledText {body = mathFragment.body, style = styleMaskFrom []}]
      _ -> []

withoutFootnoteLinks :: Prose -> Prose
withoutFootnoteLinks = Prose . filter (not . isFootnoteLink) . (.unProse)
  where
    isFootnoteLink = \case
      PTokenLink Link {target = LinkTargetFootnote _} _ -> True
      _ -> False

getSectionNumber :: Heading -> Text
getSectionNumber heading =
  T.intercalate "."
    . map T.show
    . reverse
    $ heading.section

type Level :: Type
data Level = Level
  { indent :: Int,
    number :: Maybe Int,
    onlyGlossaryTerms :: Maybe Bool
  }
  deriving stock (Eq, Show)

type Link :: Type
data Link = Link
  { name :: [StyledText],
    target :: LinkTarget
  }
  deriving stock (Eq, Generic, Ord, Show)
  deriving anyclass (FromJSON)
  deriving (ToJSON) via Generically Link

type LinkOid :: Type
data LinkOid = LinkOid
  { oid :: OID,
    name :: Text --
  }
  deriving stock (Eq, Generic, Ord)

instance ToJSON LinkOid where
  toJSON linkOid = Data.Aeson.Types.String (T.show linkOid)
  toEncoding linkOid = toEncoding (T.show linkOid)

instance ToJSONKey LinkOid where
  toJSONKey = toJSONKeyText show

instance FromJSON LinkOid where
  parseJSON = withText "LinkOid" parseJSONLinkOid

instance FromJSONKey LinkOid where
  fromJSONKey = FromJSONKeyTextParser parseJSONLinkOid

instance Show LinkOid where
  show (LinkOid (OID uuid) name)
    | T.null name = "id:" <> show uuid
    | otherwise = "id:" <> show uuid <> "::" <> T.unpack name

parseJSONLinkOid :: Text -> Parser LinkOid
parseJSONLinkOid t = do
  oidAndNameText <- maybe (fail "invalid LinkOid") pure (T.stripPrefix "id:" t)
  let oidText = T.take 36 oidAndNameText
      maybeNameText = T.drop 36 oidAndNameText
      name =
        if T.length maybeNameText > 2
          then T.drop 2 maybeNameText
          else ""
  case Lilac.Types.fromText oidText of
    Nothing -> fail "invalid LinkOid"
    Just oid -> pure $ LinkOid oid name

type LinkTarget :: Type
data LinkTarget
  = LinkTargetOid LinkOid
  | LinkTargetLineLabel LinkOid
  | LinkTargetFootnote Text
  | LinkTargetURI N.URI
  | LinkTargetFilePath FilePath --
  deriving stock (Eq, Generic, Ord, Show)
  deriving anyclass (FromJSON, FromJSONKey, ToJSONKey)
  deriving (ToJSON) via Generically LinkTarget

type ListMarker :: Type
data ListMarker
  = LOrderedStart
  | LOrderedEnd
  | LUnorderedStart
  | LUnorderedEnd
  | LItemStart
  | LItemEnd
  | LGlossaryGroupStart
  | LGlossaryGroupEnd
  | LGlossaryItemStart
  | LGlossaryItemEnd
  deriving stock (Eq, Ord, Generic, Show)
  deriving anyclass (FromJSON)
  deriving (ToJSON) via Generically ListMarker

type MathFragment :: Type
data MathFragment = MathFragment
  { parentOid :: OID,
    meta :: Map Text Text,
    body :: Text
  }
  deriving stock (Eq, Generic, Ord, Show)
  deriving anyclass (FromJSON)
  deriving (ToJSON) via Generically MathFragment

type OrgDoc :: Type
data OrgDoc = OrgDoc
  { oid :: OID, --
    headingOids :: [OID], --
    meta :: Map Text Text, --
    cells :: [Cell], --
    pseudoEdges :: [PseudoEdge], --
    footnoteRefs :: Map Text (Int, LCI), --
    glossary :: Map Text (LCI, LCI), --
    lineLabels :: Map Text (Int, Maybe LCI), --
    cslPath :: Maybe FilePath, --
    bibPaths :: [FilePath], --
    citations :: [Citation] --
  }
  deriving stock (Eq, Ord, Generic, Show)
  deriving anyclass (FromJSON)
  deriving (ToJSON) via Generically OrgDoc --

type LCI :: Type
newtype LCI = LCI
  { unLCI :: Int
  }
  deriving stock (Eq, Ord, Generic, Show)
  deriving anyclass (FromJSON, FromJSONKey)
  deriving (ToJSON) via Generically LCI

type OrgParserConf :: Type
data OrgParserConf = OrgParserConf
  { maxHeadingLevel :: Int,
    maxListLevel :: Int
  }
  deriving stock (Eq, Show)

defaultOrgParserConf :: OrgParserConf
defaultOrgParserConf =
  OrgParserConf
    { maxHeadingLevel = 3,
      maxListLevel = 3
    }

type OrgParserState :: Type
data OrgParserState = OrgParserState
  { docOid :: OID, --
    headingOidStack :: [Maybe OID], --
    headingOids :: [OID], --
    headingLevel :: Int, --
    headingSectionNumber :: [Int], --
    insideHeading :: Bool, --
    cellNames :: Set Text, --
    cellNumber :: LCI, --
    pseudoEdges :: [PseudoEdge], --
    linkNumber :: Int, --
    tanglePaths :: Set Text, --
    todoKeywords :: [Text], --
    insideBlock :: Bool, --
    activeRichBlock :: Text, --
    anonBlockNumber :: Int, --
    anonRichBlockNumber :: Int, --
    lineLabelNumber :: Int, --
    lineLabels :: Map Text (Int, Maybe LCI), --
    styleMask :: StyleMask, --
    styleMarkerOffsets :: [(Char, Int)], --
    insideLinkDisplayName :: Bool, --
    insideParagraph :: Bool, --
    insideTableCell :: Bool, --
    listLevels :: [Level], --
    listMarkers :: [ListMarker], --
    prevCellHasListHeadMarker :: Bool, --
    continuationIndent :: Int, --
    footnoteNumber :: Int, --
    footnoteRefs :: Map Text (Int, LCI), --
    footnoteDefinitions :: Map Text Prose, --
    footnoteOffsets :: Map Text Int, --
    insideFootnoteDefinition :: Maybe Text, --
    prevCellIsFootnote :: Bool, --
    glossary :: Map Text (LCI, LCI), --
    glossaryTermOffset :: Int, --
    glossaryTermLevel :: Maybe (Text, Level), --
    cslPath :: Maybe FilePath, --
    bibPaths :: [FilePath], --
    insideCitation :: Bool, --
    insideCitePrefix :: Bool, --
    bracketBalance :: Int, --
    citations :: [Citation], --
    equationNumber :: Int, --
    anonEquationNumber :: Int, --
    figureNumber :: Int, --
    tableNumber :: Int, --
    orgParserConf :: OrgParserConf --
  }
  deriving stock (Eq, Show)

defaultOrgParserState :: OrgParserState
defaultOrgParserState =
  OrgParserState
    { docOid = nilOid,
      headingOidStack = [],
      headingOids = [],
      headingLevel = 0,
      headingSectionNumber = [],
      insideHeading = False,
      cellNames = Set.empty,
      cellNumber = LCI 0,
      pseudoEdges = [],
      linkNumber = 0,
      tanglePaths = Set.empty,
      todoKeywords = ["TODO", "DONE"],
      insideBlock = False,
      activeRichBlock = "",
      anonBlockNumber = 0,
      anonRichBlockNumber = 0,
      lineLabelNumber = 0,
      lineLabels = M.empty,
      styleMask = styleMaskFrom [],
      styleMarkerOffsets = [],
      insideLinkDisplayName = False,
      insideParagraph = False,
      insideTableCell = False,
      listLevels = [],
      listMarkers = [],
      prevCellHasListHeadMarker = False,
      continuationIndent = 0,
      footnoteNumber = 0,
      footnoteRefs = M.empty,
      footnoteDefinitions = M.empty,
      footnoteOffsets = M.empty,
      insideFootnoteDefinition = Nothing,
      prevCellIsFootnote = False,
      glossary = M.empty,
      glossaryTermOffset = 0,
      glossaryTermLevel = Nothing,
      cslPath = Nothing,
      bibPaths = [],
      insideCitation = False,
      insideCitePrefix = False,
      bracketBalance = 0,
      citations = [],
      equationNumber = 0,
      anonEquationNumber = 0,
      figureNumber = 0,
      tableNumber = 0,
      orgParserConf = defaultOrgParserConf
    }

type Prose :: Type
newtype Prose = Prose
  { unProse :: [PToken]
  }
  deriving stock (Eq, Generic, Ord, Show)
  deriving anyclass (FromJSON)
  deriving (ToJSON) via Generically Prose

instance Semigroup Prose where
  x <> y = Prose $ x.unProse <> y.unProse

instance Monoid Prose where
  mempty = Prose []

type PToken :: Type
data PToken
  = PTokenStyledText StyledText
  | PTokenLink Link Int
  | PTokenCitation Int
  | PTokenMathFragment MathFragment
  | PTokenDivStart Text
  | PTokenDivEnd
  deriving stock (Eq, Generic, Ord, Show)
  deriving anyclass (FromJSON)
  deriving (ToJSON) via Generically PToken

type Style :: Type
data Style
  = Bold
  | Italic
  | Underline
  | Verbatim
  | Code
  | Smallcaps
  | Subscript
  | Superscript
  deriving stock (Enum, Eq, Generic, Ord, Show)
  deriving anyclass (FromJSON)
  deriving (ToJSON) via Generically Style

type StyledText :: Type
data StyledText = StyledText
  { body :: Text,
    style :: StyleMask
  }
  deriving stock (Eq, Generic, Ord, Show)
  deriving anyclass (FromJSON)
  deriving (ToJSON) via Generically StyledText

stext :: Text -> [Style] -> StyledText
stext body styles = StyledText {body = body, style = styleMaskFrom styles}

ptext :: Text -> [Style] -> PToken
ptext body styles = PTokenStyledText $ stext body styles

type Table :: Type
data Table = Table
  { parentOid :: OID, --
    meta :: Map Text Text,
    caption :: Prose, --
    textAlign :: Map Int TextAlign,
    grid :: Map (Int, Int) Prose --
  }
  deriving stock (Eq, Ord, Generic, Show)
  deriving anyclass (FromJSON)
  deriving (ToJSON) via Generically Table

type TextAlign :: Type
data TextAlign
  = TextAlignLeft
  | TextAlignCenter
  | TextAlignRight
  deriving stock (Eq, Ord, Generic, Show)
  deriving anyclass (FromJSON)
  deriving (ToJSON) via Generically TextAlign

isTextAlignMarker :: Prose -> Maybe TextAlign
isTextAlignMarker tableCell = f tableCell.unProse
  where
    f :: [PToken] -> Maybe TextAlign
    f pTokens
      | [PTokenStyledText styledText] <- pTokens =
          case styledText.body of
            "text-align-l\NUL" -> Just TextAlignLeft
            "text-align-c\NUL" -> Just TextAlignCenter
            "text-align-r\NUL" -> Just TextAlignRight
            _ -> Nothing
      | otherwise = Nothing

isTableCookie :: Prose -> Bool
isTableCookie tableCell
  | [PTokenStyledText styledText] <- tableCell.unProse =
      T.isPrefixOf "text-align-" styledText.body
        && T.isSuffixOf "\NUL" styledText.body
  | otherwise = False

instance Show StyleMask where
  show (StyleMask a) = "styleMaskFrom " <> x
    where
      x =
        Prelude.show
          . catMaybes
          . map
            ( \(i, b) ->
                if b
                  then (Just $ (toEnum i :: Style))
                  else Nothing
            )
          . zip [0 ..]
          $ toListLE a

type StyleMask :: Type
newtype StyleMask = StyleMask Word8
  deriving stock (Eq, Generic, Ord)
  deriving anyclass (FromJSON)
  deriving (ToJSON) via Generically StyleMask

styleMaskFrom :: [Style] -> StyleMask
styleMaskFrom ss = StyleMask $ foldl' f (0 :: Word8) ss
  where
    f :: Word8 -> Style -> Word8
    f acc s = setBit acc (fromEnum s)

type Footnote :: Type
data Footnote = Footnote
  { name :: Text,
    body :: Prose
  }
  deriving stock (Eq, Ord, Generic, Show)
  deriving anyclass (FromJSON)
  deriving (ToJSON) via Generically Footnote

type GlossaryTerm :: Type
data GlossaryTerm = GlossaryTerm
  { term :: Prose,
    definition :: Prose
  }
  deriving stock (Eq, Ord, Generic, Show)
  deriving anyclass (FromJSON)
  deriving (ToJSON) via Generically GlossaryTerm

type Citation :: Type
data Citation = Citation
  { styleVariation :: (Maybe Text, Maybe Text),
    cites :: [Cite],
    noteNumber :: Maybe Int,
    prefix :: Prose,
    suffix :: Prose
  }
  deriving stock (Eq, Ord, Generic, Show)
  deriving anyclass (FromJSON)
  deriving (ToJSON) via Generically Citation

type Cite :: Type
data Cite = Cite
  { id :: Text, --
    locator :: Maybe (Text, Text),
    prefix :: Prose,
    suffix :: Prose
  }
  deriving stock (Eq, Ord, Generic, Show)
  deriving anyclass (FromJSON)
  deriving (ToJSON) via Generically Cite

type OID :: Type
newtype OID = OID UUID
  deriving stock (Eq, Ord, Generic)
  deriving anyclass (FromJSON, FromJSONKey, ToJSONKey)
  deriving (ToJSON) via Generically OID

instance Show OID where
  show (OID uuid) = Prelude.show uuid

nilOid :: OID
nilOid = fromWords 0 0

nilOidOrgDocPrefix :: Text
nilOidOrgDocPrefix =
  T.unlines
    [ ":PROPERTIES:",
      ":ID:       00000000-0000-0000-0000-000000000000",
      ":END:",
      ""
    ]

fromWords :: Word64 -> Word64 -> OID
fromWords w1 w2 = OID $ fromWords64 w1 w2

fromText :: Text -> Maybe OID
fromText t = case Data.UUID.fromText t of
  Just uuid -> Just $ OID uuid
  Nothing -> Nothing

type PseudoEdge :: Type
newtype PseudoEdge = PseudoEdge (LCI, LinkOid)
  deriving stock (Eq, Ord, Generic, Show)
  deriving anyclass (FromJSON)
  deriving (ToJSON) via Generically PseudoEdge

type OrgParser :: Type -> Type
type OrgParser = StateT OrgParserState (MP.ParsecT Void Text Identity)

encodeGPath :: (MonadFail m) => FilePath -> m GPath
encodeGPath fp
  | Just osp <- P.encodeUtf fp,
    P.isValid osp =
      pure $ GPath fp
  | otherwise = fail $ "invalid file path: " <> show fp

decodeGPath :: GPath -> FilePath
decodeGPath (GPath fp) = fp

emptyGPath :: GPath
emptyGPath = GPath ""

protocolsEmacs :: [Text]
protocolsEmacs =
  map
    (<> ":")
    [ "file"
    ]

protocolsWeb :: [Text]
protocolsWeb =
  [ "http://",
    "https://",
    "file://",
    "ftp://",
    "mailto:",
    "tel:"
  ]

type WeaveConf :: Type
data WeaveConf = WeaveConf
  { projectConf :: ProjectConf,
    archive :: Archive,
    originObjectPath :: GPath, --
    rootRelativePrefix :: GPath,
    citeprocResult :: CP.Result Prose, --
    citeprocResults :: Map GPath (CP.Result Prose), --
    hasFavicon :: Bool --
  }

type Object :: Type
data Object = Object
  { orgDoc :: OrgDoc,
    symbols :: Map LinkOid LCI, --
    externalOids :: [LinkOid] --
  }
  deriving stock (Eq, Ord, Generic, Show)
  deriving anyclass (FromJSON)
  deriving (ToJSON) via Generically Object

type Archive :: Type
data Archive = Archive
  { objects :: Map GPath Object, --
    symbols :: Map LinkOid GCI, --
    ancestry :: Map GCI [GCI], --
    glossary :: Map (Text, GPath) (LCI, LCI), --
    backlinks :: Map GPath (Map GPath [(GCI, GCI)]), --
    preciseBacklinks :: Map LinkTarget [(Maybe GCI, GCI, Int)], --
    oidAliases :: Map OID OID, --
    offsets :: IntMap GPath, --
    gtoc :: GTOC --
  }
  deriving stock (Eq, Generic, Show)

instance ToJSON Archive where
  toJSON = genericToJSON defaultOptions
  toEncoding archive =
    pairs
      $ mconcat
        [ pair "objects" . pairs . mconcat $ zipWith pair paths objects,
          "symbols" .= archive.symbols,
          "ancestry" .= archive.ancestry,
          "glossary" .= archive.glossary,
          "backlinks" .= archive.backlinks,
          "preciseBacklinks" .= archive.preciseBacklinks,
          "oidAliases" .= archive.oidAliases,
          "offsets" .= archive.offsets,
          "gtoc" .= archive.gtoc
        ]
    where
      paths = map (Key.fromString . decodeGPath) $ keys archive.objects
      objects =
        map (unsafeToEncoding . byteString) --
          . LU.evaluateInParallel
          . map (toStrict . encode)
          $ elems archive.objects

instance FromJSON Archive where
  parseJSON = withObject "Archive" $ \o ->
    Archive
      <$> explicitParseField parseObjects o "objects"
      <*> explicitParseField parseJSON o "symbols"
      <*> explicitParseField parseJSON o "ancestry"
      <*> explicitParseField parseJSON o "glossary"
      <*> explicitParseField parseJSON o "backlinks"
      <*> explicitParseField parseJSON o "preciseBacklinks"
      <*> explicitParseField parseJSON o "oidAliases"
      <*> explicitParseField parseJSON o "offsets"
      <*> explicitParseField parseJSON o "gtoc"
    where
      parseObjects :: Value -> Parser (Map GPath Object)
      parseObjects value = do
        values <- parseJSON value
        fromList
          <$> mapM
            (either (uncurry parserThrowError) pure) --
            (LU.evaluateInParallel . map parseObject $ M.toList values)
      parseObject :: (GPath, Value) -> Either (JSONPath, String) (GPath, Object)
      parseObject (path, value) =
        iparseEither
          (\v -> (path,) <$> parseJSON v <?> Key (Key.fromString $ decodeGPath path))
          value

type GCI :: Type
newtype GCI = GCI
  { unGCI :: Int
  }
  deriving stock (Eq, Ord, Generic, Show)
  deriving anyclass (FromJSON, FromJSONKey, Hashable, ToJSONKey)
  deriving (ToJSON) via Generically GCI

gciToObjCell :: Archive -> GCI -> Maybe (Object, Cell)
gciToObjCell archive gci
  | Just (offset, path) <- IntMap.lookupLE gci.unGCI archive.offsets,
    Just obj <- lookup path archive.objects,
    Just cell <- obj.orgDoc.cells !!? (gci.unGCI - offset) =
      Just (obj, cell)
  | otherwise = Nothing

gciToObjPath :: Archive -> GCI -> Maybe GPath
gciToObjPath archive gci
  | gci.unGCI < 0 =
      (sort $ keys archive.objects) !!? (abs gci.unGCI - 1)
  | Just (_, path) <- IntMap.lookupLE gci.unGCI archive.offsets =
      Just path
  | otherwise = Nothing

stripLinks :: Prose -> Prose
stripLinks (Prose pTokens) = Prose (concatMap stripLink pTokens)
  where
    stripLink :: PToken -> [PToken]
    stripLink = \case
      PTokenLink link _ -> map (PTokenStyledText $) link.name
      pToken -> [pToken]

stripStyles :: Prose -> Prose
stripStyles (Prose pTokens) = Prose (concatMap stripStyle pTokens)
  where
    stripStyle :: PToken -> [PToken]
    stripStyle = \case
      PTokenStyledText styledText -> [ptext styledText.body []]
      pToken -> [pToken]

getCellName :: Cell -> Maybe Prose
getCellName = \case
  CFigure figure
    | Just name <- lookup "name" figure.meta -> verbatim name
    | otherwise -> Nothing
  CTable table
    | Just name <- lookup "name" table.meta -> verbatim name
    | otherwise -> Nothing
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
    | otherwise -> Nothing
  CMathFragment mathFragment
    | Just name <- lookup "name" mathFragment.meta ->
        verbatim name
    | otherwise -> Nothing
  CRichBlock richBlock
    | RBStart <- richBlock.marker,
      Just name <- lookup "name" richBlock.meta ->
        verbatim name
    | otherwise -> Nothing
  _ -> Nothing
  where
    verbatim body = Just $ Prose [ptext body [Verbatim]]

type GTOC :: Type
newtype GTOC = GTOC
  { unGTOC :: Tree GPath
  }
  deriving stock (Eq, Ord, Generic, Show)
  deriving anyclass (FromJSON, FromJSONKey, Hashable, ToJSONKey)
  deriving (ToJSON) via Generically GTOC

type ProjectConf :: Type
data ProjectConf = ProjectConf
  { name :: Text, --
    homepage :: Maybe N.URI, --
    repo :: Maybe N.URI, --
    repoFilePrefix :: Maybe Text, --
    version :: Maybe Text, --
    nonTangledPathspecs :: [Text], --
    bibliography :: [FilePath], --
    citationStyle :: Maybe FilePath, --
    htmlHead :: Maybe HtmlHead --
  }
  deriving stock (Eq, Generic, Show)

type HtmlHead :: Type
data HtmlHead = HtmlHead
  { onlyLocalImports :: Bool, --
    injection :: Maybe Text --
  }
  deriving stock (Eq, Generic, Show)
  deriving (FromValue, ToValue, ToTable) via GenericTomlTable HtmlHead

type RawProjectConf :: Type
data RawProjectConf = RawProjectConf
  { name :: Text,
    homepage :: Text,
    repo :: Maybe Text,
    repoFilePrefix :: Maybe Text,
    version :: Text,
    nonTangledPathspecs :: [Text],
    bibliography :: Maybe [Text],
    citationStyle :: Maybe Text, --
    htmlHead :: Maybe HtmlHead
  }
  deriving stock (Eq, Generic, Show)
  deriving (FromValue, ToValue, ToTable) via GenericTomlTable RawProjectConf

emptyProjectConf :: ProjectConf
emptyProjectConf =
  ProjectConf
    { name = "Test Project",
      homepage = Nothing,
      repo = Nothing,
      repoFilePrefix = Nothing,
      version = Nothing,
      nonTangledPathspecs = [],
      bibliography = [],
      citationStyle = Nothing,
      htmlHead = Nothing
    }

type GlobalOpts :: Type
data GlobalOpts = GlobalOpts
  { subcommand :: Subcommand,
    projectConf :: OsPath,
    color :: Bool,
    verbose :: Bool
  }

type Subcommand :: Type
data Subcommand
  = ComCompile CompileOpts
  | ComArchive ArchiveOpts
  | ComTangle TangleOpts
  | ComWeave WeaveOpts
  | ComLint LintOpts
  | ComServe ServeOpts
  | ComInit InitOpts

type ArchiveOpts :: Type
data ArchiveOpts = ArchiveOpts
  { inputs :: [GPath],
    outFile :: OsPath
  }

type CompileOpts :: Type
data CompileOpts = CompileOpts
  { inputs :: [OsPath]
  }

type LintOpts :: Type
data LintOpts = LintOpts
  { input :: OsPath, --
    outDir :: OsPath --
  }

type ServeOpts :: Type
data ServeOpts = ServeOpts
  { dir :: OsPath,
    host :: Text,
    port :: Int
  }

type TangleOpts :: Type
data TangleOpts = TangleOpts
  { input :: GPath,
    outDir :: OsPath
  }

type WeaveOpts :: Type
data WeaveOpts = WeaveOpts
  { input :: Maybe OsPath,
    outDir :: OsPath,
    rootRelativePrefix :: OsPath,
    writeCss :: Bool,
    writeJs :: Bool
  }

type InitOpts :: Type
data InitOpts = InitOpts
  { onlyLocalImports :: Bool --
  }

markingChars :: [Char]
markingChars = "#*" <> markingCharsInvisible

markingCharsInvisible :: [Char]
markingCharsInvisible = "!^_$/"
