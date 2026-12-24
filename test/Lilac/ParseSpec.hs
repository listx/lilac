module Lilac.ParseSpec (spec) where

import Citeproc qualified as CP
import Data.Map.Strict qualified as M
import Data.Set qualified as Set
import Data.Text qualified as T
import Data.Void (Void)
import Lilac.Parse qualified as L
import Lilac.Types
  ( BToken (BTokenLinkTarget, BTokenString),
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
    LCI (LCI),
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
    OrgParserConf (maxHeadingLevel),
    OrgParserState
      ( anonBlockNumber,
        anonEquationNumber,
        anonRichBlockNumber,
        cellNames,
        docOid,
        equationNumber,
        figureNumber,
        footnoteDefinitions,
        footnoteNumber,
        footnoteOffsets,
        footnoteRefs,
        glossary,
        glossaryTermOffset,
        headingLevel,
        headingOidStack,
        headingSectionNumber,
        lineLabelNumber,
        lineLabels,
        orgParserConf,
        prevCellIsFootnote,
        tableNumber,
        tanglePaths
      ),
    PToken (PTokenCitation, PTokenLink, PTokenMathFragment, PTokenStyledText),
    Prose (Prose),
    PseudoEdge (PseudoEdge),
    RichBlock (RichBlock, marker, meta, parentOid),
    RichBlockDelimiter (RBEnd, RBStart),
    Style (Bold, Code, Italic, Underline, Verbatim),
    StyledText (StyledText, body, style),
    Table (Table, caption, grid, meta, parentOid, textAlign),
    TextAlign (TextAlignCenter, TextAlignLeft, TextAlignRight),
    defaultOrgParserState,
    fromWords,
    nilOid,
    nilOidOrgDocPrefix,
    ptext,
    stext,
    styleMaskFrom,
  )
import Lilac.Util qualified as LU
import Network.URI qualified as N
import Relude
  ( Bool (False, True),
    Either (Left, Right),
    FilePath,
    IO,
    Identity,
    Int,
    Maybe (Just, Nothing),
    String,
    Text,
    Type,
    const,
    either,
    fmap,
    forM_,
    fromList,
    isRight,
    mempty,
    repeat,
    runStateT,
    show,
    take,
    ($),
    (+),
    (.),
    (<>),
    (==),
  )
import Test.Hspec (Spec, before, describe, it, shouldBe, shouldSatisfy)
import Test.Hspec.Megaparsec
  ( ET,
    elabel,
    err,
    errFancy,
    etoks,
    fancy,
    shouldFailOn,
    shouldFailWith,
    shouldParse,
    shouldSucceedOn,
    utoks,
  )
import Text.Megaparsec qualified as MP
import Text.Megaparsec.Char (char)

spec :: Spec --
spec = do
  it "empty input" $ do
    MP.runParser
      (runStateT L.orgDocParser defaultOrgParserState)
      "empty input"
      nilOidOrgDocPrefix
      `shouldParse` (L.defaultOrgDoc nilOid [], defaultOrgParserState)

  before (LU.readFrom "" "index.org") $ do
    it "self-parse" $ \input -> do
      MP.runParser
        (runStateT L.orgDocParser defaultOrgParserState)
        "index.org"
        `shouldSucceedOn` input

  shouldParseWith
    "0001-blankline"
    (L.defaultOrgDoc nilOid [])

  it "0001-line-of-spaces" $ do
    let parse = L.parseOrgDoc . (nilOidOrgDocPrefix <>) . T.unlines
        message :: Text
        message = "this line has only spaces or tabs in it"
    forM_
      [ ["| a |", "  ", "Para."],
        ["Para.", "", "  ", "Para."],
        ["Para.", "  ", "more"],
        ["  - a", "  ", "  - b"],
        ["#+begin_src txt", "x", "#+end_src", "\t", "Para."]
      ]
      $ \ls -> parse ls `shouldSatisfy` either (T.isInfixOf message) (const False)
    parse ["#+begin_src txt", "a", "  ", "b", "#+end_src"] `shouldSatisfy` isRight

  shouldParseWith
    "0001-comments-only"
    (L.defaultOrgDoc nilOid [])

  it "0001-comments-in-list-item" $ do
    let parse :: [Text] -> Either Text OrgDoc
        parse ls = L.parseOrgDoc . (nilOidOrgDocPrefix <>) $ T.unlines ls
    forM_
      [ ["    # a comment"],
        ["    #+begin_comment", "    secret", "    #+end_comment"]
      ]
      $ \comment ->
        parse (["  - item", ""] <> comment <> ["", "  - item2"])
          `shouldBe` parse ["  - item", "", "  - item2"]
    parse ["  - item", "", "      - child", "", "        # a comment", "", "  - item2"]
      `shouldBe` parse ["  - item", "", "      - child", "", "  - item2"]
    parse ["  - item", "", "      - child", "", "    # a comment", "", "  - item2"]
      `shouldSatisfy` isRight

  shouldParseWithState
    "0001-blankline"
    (L.defaultOrgDoc nilOid [])
    defaultOrgParserState

  shouldFailWithMessage
    "0002-doc-metadata-missing-value"
    "a keyword needs a value after its \":\""
    7

  shouldParseWith
    "0002-doc-metadata-whitespace-before-value"
    $ L.defaultOrgDoc
      nilOid
      [ ("title", "Parse me without leading whitespace")
      ]

  it "0002-doc-metadata-trailing-spaces" $ do
    let parse nameLine =
          L.parseOrgDoc
            . (nilOidOrgDocPrefix <>)
            $ T.unlines [nameLine, "#+begin_src sh", "a", "#+end_src", "", "See [[b]]."]
    parse "#+name: b \t" `shouldBe` parse "#+name: b"
    L.parseOrgDoc (nilOidOrgDocPrefix <> "#+language: de \n\nhello\n")
      `shouldBe` L.parseOrgDoc (nilOidOrgDocPrefix <> "#+language: de\n\nhello\n")

  shouldParseWithState
    "0002-doc-metadata-then-figure"
    (L.defaultOrgDoc nilOid [("title", "A title")])
      { cells =
          [ CFigure
              Figure
                { parentOid = nilOid,
                  meta =
                    fromList
                      [ ("__figure_number", "1"),
                        ("width", "50%"),
                        ("caption", "Caption.")
                      ],
                  caption = Prose [ptext "Caption." []],
                  link =
                    Link
                      { target = LinkTargetFilePath "a.png",
                        name = [stext "a.png" []]
                      }
                }
          ]
      }
    defaultOrgParserState {figureNumber = 1}

  shouldParseWith
    "0002-doc-metadata"
    $ L.defaultOrgDoc
      nilOid
      [ ("author", "A. U. Thor"),
        ("auto_tangle", "t"),
        ("property", "Effort_ALL 0 0:10 0:30"),
        ("title", "An Org Document")
      ]

  shouldParseWith
    "0003-doc-metadata-with-comments"
    $ L.defaultOrgDoc
      nilOid
      [ ("author", "A. U. Thor"),
        ("auto_tangle", "t"),
        ("property", "Effort_ALL 0 0:10 0:30"),
        ("title", "An Org Document")
      ]

  shouldParseWithState
    "0002-doc-metadata-properties-drawer"
    ( L.defaultOrgDoc
        (fromWords 0x7af1aa3e41ca4810 0xa0012fdf10768f2f)
        [ ("ID", "7af1aa3e-41ca-4810-a001-2fdf10768f2f")
        ]
    )
    defaultOrgParserState
      { docOid = fromWords 0x7af1aa3e41ca4810 0xa0012fdf10768f2f
      }

  shouldParseWithState
    "0002-doc-metadata-properties-drawer-combine"
    ( L.defaultOrgDoc
        (fromWords 0x7af1aa3e41ca4810 0xa0012fdf10768f2f)
        [ ("ID", "7af1aa3e-41ca-4810-a001-2fdf10768f2f"),
          ("author", "A. U. Thor"),
          ("property", "Effort_ALL 0 0:10 0:30"),
          ("title", "An Org Document")
        ]
    )
    defaultOrgParserState
      { docOid = fromWords 0x7af1aa3e41ca4810 0xa0012fdf10768f2f
      }

  before
    ( LU.readFrom
        "test/Lilac/ParseSpec/"
        "0002-doc-metadata-properties-drawer-clash"
    )
    $ do
      it "0002-doc-metadata-properties-drawer-clash" $ \input -> do
        MP.runParser
          (runStateT L.orgDocParser defaultOrgParserState)
          "0002-doc-metadata-properties-drawer-clash"
          input
          `shouldFailWith` ( errFancy 174
                               . fancy
                               $ MP.ErrorFail
                                 ( "conflicting keys in the top-level PROPERTIES"
                                     <> " drawer and document metadata"
                                     <> " key/values: [\"foo\"]"
                                 )
                           )

  shouldFailWithMessage
    "0002-doc-metadata-include"
    "#+include is not supported, because Lilac only reads the content of the document itself"
    17

  shouldFailWithMessage
    "0002-doc-metadata-header-args"
    "header arguments can't be given as a property, because Lilac only reads them from the \"#+header:\" lines above each block"
    27

  shouldFailWithMessage
    "0002-doc-metadata-repeated-title"
    "#+title: is given more than once"
    37

  it "0002-doc-metadata-repeated-author" $ do
    forM_ ["subtitle", "author", "date"] $ \key ->
      L.parseOrgDoc (nilOidOrgDocPrefix <> T.unlines ["#+" <> key <> ": A", "#+" <> key <> ": B", "", "hello"])
        `shouldSatisfy` either (T.isInfixOf $ "#+" <> key <> ": is given more than once") (const False)

  it "0002-doc-metadata-tab" $ do
    let doc line =
          L.parseOrgDoc
            $ T.unlines [":PROPERTIES:", ":ID:       00000000-0000-0000-0000-000000000000", ":END:", line, "", "text"]
    forM_ ["#+title:\tHello", "#+name:\tfoo"] $ \line ->
      doc line `shouldSatisfy` either (T.isInfixOf "cannot have a tab after its \":\"") (const False)

  it "0002-doc-metadata-no-space" $ do
    forM_ ["#+title:Hello", "#+print_glossary:local"] $ \line ->
      L.parseOrgDoc (nilOidOrgDocPrefix <> T.unlines [line, "", "text"])
        `shouldSatisfy` either (T.isInfixOf "a keyword line needs a space after its \":\"") (const False)

  it "0002-doc-metadata-no-value" $ do
    let doc ls =
          L.parseOrgDoc
            . T.unlines
            $ [":PROPERTIES:", ":ID:       00000000-0000-0000-0000-000000000000", ":END:"]
            <> ls
    forM_
      [ ["#+title:", "", "text"],
        ["#+language:  ", "", "text"],
        ["text", "", "#+name:", "#+begin_src sh", "x", "#+end_src"]
      ]
      $ \ls ->
        doc ls `shouldSatisfy` either (T.isInfixOf "a keyword needs a value after its \":\"") (const False)

  it "0002-doc-metadata-title-markup" $ do
    input <- LU.readFrom "test/Lilac/ParseSpec/" "0002-doc-metadata-title-markup"
    fmap (M.lookup "title" . (.meta)) (L.parseOrgDoc $ nilOidOrgDocPrefix <> input)
      `shouldBe` Right (Just "The ~lilac~ tool, /really/")
    L.parseTitle "The ~lilac~ tool, /really/"
      `shouldBe` Right
        ( Prose
            [ ptext "The " [],
              ptext "lilac" [Code],
              ptext " tool, " [],
              ptext "really" [Italic]
            ]
        )

  shouldFailWithMessage
    "0002-doc-metadata-title-link"
    "a title, a subtitle, an author, or a date can only have text and style markers, not links, citations, or math"
    9

  shouldFailWithMessage
    "0002-doc-metadata-title-open-style"
    "this \"/\" turns on a style that is not turned off again; write \"\\/\" for a plain \"/\""
    11

  it "0002-doc-metadata-author-markup" $ do
    let parse :: Text -> Either Text OrgDoc
        parse line = L.parseOrgDoc . (nilOidOrgDocPrefix <>) $ T.unlines [line, "", "Hello."]
    parse "#+author: *A.* U. Thor" `shouldSatisfy` isRight
    parse "#+date: <2026-11-24 Tue>" `shouldSatisfy` isRight
    parse "#+author: A /b c"
      `shouldSatisfy` either (T.isInfixOf "this \"/\" turns on a style that is not turned off again") (const False)
    parse "#+subtitle: A ~b~ c" `shouldSatisfy` isRight
    parse "#+date: [[https://x.y][today]]"
      `shouldSatisfy` either (T.isInfixOf "a title, a subtitle, an author, or a date can only have text and style markers") (const False)

  it "0002-doc-metadata-language" $ do
    let parse :: Text -> Either Text OrgDoc
        parse value = L.parseOrgDoc . (nilOidOrgDocPrefix <>) $ T.unlines ["#+language: " <> value, "", "Hello."]
    forM_ ["en", "de", "pt-BR", "zh-Hant-TW"] $ \value -> parse value `shouldSatisfy` isRight
    forM_ ["de x", "en_US", "-en", "en-", "fr--CA", "日本"] $ \value ->
      parse value
        `shouldSatisfy` either (T.isInfixOf "\"#+language:\" takes a language tag, such as en, de, or pt-BR") (const False)

  shouldFailWithMessage
    "0002-meta-include"
    "#+setupfile is not supported, because Lilac only reads the content of the document itself"
    24

  it "0002-doc-metadata-exclude-tags" $ do
    let doc ls =
          L.parseOrgDoc
            . T.unlines
            $ [":PROPERTIES:", ":ID:       00000000-0000-0000-0000-000000000000", ":END:"]
            <> ls
    doc ["#+title: t", "#+exclude_tags: private", "", "text"]
      `shouldSatisfy` either (T.isInfixOf "#+exclude_tags is not supported, because Lilac weaves every heading, whatever its tags") (const False)
    doc ["#+title: t", "", "text", "", "#+SELECT_TAGS: public", "#+begin_src sh", "x", "#+end_src"]
      `shouldSatisfy` either (T.isInfixOf "#+select_tags is not supported, because Lilac weaves every heading, whatever its tags") (const False)

  it "0002-meta-babel-and-spellings" $ do
    let doc ls =
          L.parseOrgDoc
            . T.unlines
            $ [":PROPERTIES:", ":ID:       00000000-0000-0000-0000-000000000000", ":END:"]
            <> ls
    doc ["#+title: t", "#+call: foo()", "", "text"]
      `shouldSatisfy` either (T.isInfixOf "#+call is not supported, because Lilac doesn't run blocks") (const False)
    doc ["#+title: t", "", "text", "", "#+TOC: headlines 2", "", "more"]
      `shouldSatisfy` either (T.isInfixOf "#+toc is not supported, because Lilac puts the table of contents") (const False)
    doc ["#+title: t", "", "#+RESULTS:", "| a |"]
      `shouldSatisfy` either (T.isInfixOf "#+results is not supported, because Lilac doesn't run blocks") (const False)
    doc ["#+title: t", "", "#+headers: :tangle x.txt", "#+begin_src txt", "x", "#+end_src"]
      `shouldSatisfy` either (T.isInfixOf "#+headers is not supported, because it is an old spelling of \"#+header:\"; write that instead") (const False)
    doc ["#+title: t", "", "#+tblname: foo", "| a |"]
      `shouldSatisfy` either (T.isInfixOf "#+tblname is not supported, because it is an old spelling of \"#+name:\"; write that instead") (const False)

  it "0002-doc-metadata-link" $ do
    L.parseOrgDoc (nilOidOrgDocPrefix <> T.unlines ["#+LINK: gh https://github.com/%s", "", "text"])
      `shouldSatisfy` either (T.isInfixOf "#+link is not supported, because Lilac doesn't expand link abbreviations; write the whole link instead") (const False)
    forM_ ["#+HTML_HEAD: <style>p { color: red; }</style>", "#+html_head_extra: <meta name=\"x\">"] $ \line ->
      L.parseOrgDoc (nilOidOrgDocPrefix <> T.unlines [line, "", "text"])
        `shouldSatisfy` either (T.isInfixOf "is not supported, because Lilac doesn't put it into the <head> of the page") (const False)

  it "0002-meta-export-formats" $ do
    let failsFor :: Text -> Either Text a -> Bool
        failsFor key =
          either
            (T.isInfixOf $ "#+" <> key <> " is not supported, because Lilac has no use for text that is written for one export format")
            (const False)
        doc ls = L.parseOrgDoc $ nilOidOrgDocPrefix <> T.unlines ls
    forM_ ["html", "ascii", "beamer", "latex", "man", "markdown", "md", "odt", "texinfo"] $ \key -> do
      let line = "#+" <> T.toUpper key <> ": <b>x</b>"
      doc [line, "", "text"] `shouldSatisfy` failsFor key
      doc ["text", "", line, "| a |"] `shouldSatisfy` failsFor key
      doc ["text", "", line, "", "more"] `shouldSatisfy` failsFor key

  it "0002-meta-attr-html" $ do
    let doc ls = L.parseOrgDoc $ nilOidOrgDocPrefix <> T.unlines ls
    forM_ ["#+attr_html: :alt A map of the city", "#+ATTR_HTML: :width 300"] $ \line ->
      forM_ [[line, "", "text"], ["text", "", line, "| a |"], ["text", "", "#+type: figure", line, "[[file:x.svg]]"]] $ \ls ->
        doc ls
          `shouldSatisfy` either (T.isInfixOf "#+attr_html is not supported, because Lilac doesn't put HTML attributes onto the page") (const False)
    doc ["text", "", "#+attr_latex: :align c", "| a |"] `shouldSatisfy` isRight

  shouldFailWithMessage
    "0004-headings"
    "found 4 asterisks for this heading, but lilac_maxHeadingLevel = 3"
    19

  shouldParseWithState
    "0004-headings-20"
    ( nilOrgDoc
        [ plainHeading 1 [1],
          plainHeading 2 [1, 1],
          plainHeading 3 [1, 1, 1],
          plainHeading 4 [1, 1, 1, 1],
          plainHeading 5 [1, 1, 1, 1, 1],
          plainHeading 6 [1, 1, 1, 1, 1, 1],
          plainHeading 7 [1, 1, 1, 1, 1, 1, 1],
          plainHeading 8 [1, 1, 1, 1, 1, 1, 1, 1],
          plainHeading 9 [1, 1, 1, 1, 1, 1, 1, 1, 1],
          plainHeading 10 [1, 1, 1, 1, 1, 1, 1, 1, 1, 1],
          plainHeading 11 [1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1],
          plainHeading 12 [1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1]
        ]
        []
    )
    defaultOrgParserState
      { headingOidStack = take 12 $ repeat Nothing,
        headingLevel = 12,
        headingSectionNumber = [1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1],
        orgParserConf = L.defaultOrgParserConf {maxHeadingLevel = 20}
      }

  shouldParseWithState
    "0004-headings-extension-before-title"
    ( (L.defaultOrgDoc nilOid [("title", "T")])
        { cells =
            [ plainHeading 1 [1],
              plainHeading 2 [1, 1],
              plainHeading 3 [1, 1, 1],
              plainHeading 4 [1, 1, 1, 1]
            ]
        }
    )
    defaultOrgParserState
      { headingOidStack = take 4 $ repeat Nothing,
        headingLevel = 4,
        headingSectionNumber = [1, 1, 1, 1],
        orgParserConf = L.defaultOrgParserConf {maxHeadingLevel = 4}
      }

  it "0004-headings-extension-spelling" $ do
    let parse :: [Text] -> Either Text OrgDoc
        parse ls =
          L.parseOrgDoc
            . (nilOidOrgDocPrefix <>)
            $ T.unlines (["#+title: t"] <> ls <> ["", "* a", "", "** b", "", "*** c", "", "**** d"])
        failsWith :: Text -> Either Text b -> Bool
        failsWith msg = either (T.isInfixOf msg) (const False)
        wholeNumber :: Text
        wholeNumber = "only a whole number of at most 9 digits, such as 5, 0, or -1, can come after \"#+lilac_maxHeadingLevel:\""
    forM_
      [ "#+lilac_maxHeadingLevel: 4",
        "#+LILAC_MAXHEADINGLEVEL: 4",
        "#+lilac_maxheadinglevel: 4",
        "#+lilac_maxHeadingLevel: +4 \t",
        "#+lilac_maxHeadingLevel: 000000004"
      ]
      $ \line -> parse [line] `shouldSatisfy` isRight
    parse ["#+LILAC_MAXHEADINGLEVEL: 3"]
      `shouldSatisfy` failsWith "found 4 asterisks for this heading, but lilac_maxHeadingLevel = 3"
    forM_
      [ "#+lilac_maxHeadingLevel: 4.0",
        "#+lilac_maxHeadingLevel: 4 # four",
        "#+lilac_maxHeadingLevel: four",
        "#+lilac_maxHeadingLevel: -",
        "#+lilac_maxHeadingLevel: 18446744073709551615"
      ]
      $ \line -> parse [line] `shouldSatisfy` failsWith wholeNumber
    parse ["#+lilac_maxDepth: 4"]
      `shouldBe` Left
        ( T.unlines
            [ "6:9:",
              "  |",
              "6 | #+lilac_maxDepth: 4",
              "  |         ^",
              "Lilac has no extension named \"lilac_maxDepth\"; the extensions are \"lilac_maxHeadingLevel\" and \"lilac_maxListLevel\""
            ]
        )
    parse ["#+lilac_maxHeadingLevel:4"]
      `shouldSatisfy` failsWith "a keyword line needs a space after its \":\""

  shouldParseWithState
    "0004-headings-unlimited"
    ( nilOrgDoc
        [ plainHeading 1 [1],
          plainHeading 2 [1, 1],
          plainHeading 3 [1, 1, 1],
          plainHeading 4 [1, 1, 1, 1],
          plainHeading 5 [1, 1, 1, 1, 1],
          plainHeading 6 [1, 1, 1, 1, 1, 1],
          plainHeading 7 [1, 1, 1, 1, 1, 1, 1],
          plainHeading 8 [1, 1, 1, 1, 1, 1, 1, 1],
          plainHeading 9 [1, 1, 1, 1, 1, 1, 1, 1, 1],
          plainHeading 10 [1, 1, 1, 1, 1, 1, 1, 1, 1, 1],
          plainHeading 11 [1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1],
          plainHeading 12 [1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1]
        ]
        []
    )
    defaultOrgParserState
      { headingOidStack = take 12 $ repeat Nothing,
        headingLevel = 12,
        headingSectionNumber = [1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1],
        orgParserConf = L.defaultOrgParserConf {maxHeadingLevel = 0}
      }

  shouldFailWithMessage
    "0004-headings-limited"
    "found 3 asterisks for this heading, but lilac_maxHeadingLevel = 2"
    39

  shouldFailWithMessage
    "0004-headings-prohibited"
    "headings prohibited because lilac_maxHeadingLevel < 0"
    29

  shouldFailWithMessage
    "0004-headings-cannot-skip-level"
    "headings may not skip levels (expected level 1 to 2, not 4)"
    35

  shouldFailWithMessage
    "0004-headings-id-not-uuid"
    "ID \"not-a-uuid\" is not a UUID"
    28

  it "reports a document ID that isn't a UUID at the ID" $ do
    L.parseOrgDoc ":PROPERTIES:\n:ID:       not-a-uuid\n:END:\n#+title: t\n\nhello\n"
      `shouldBe` Left
        ( T.unlines
            [ "2:12:",
              "  |",
              "2 | :ID:       not-a-uuid",
              "  |            ^",
              "ID \"not-a-uuid\" is not a UUID"
            ]
        )

  describe "genSectionNumber" $ do
    it "gets the base case" $ do
      L.genSectionNumber 2 [] `shouldBe` [1, 0]
      L.genSectionNumber 1 [] `shouldBe` [1]
      L.genSectionNumber 0 [] `shouldBe` [1]
      L.genSectionNumber (-1) [] `shouldBe` [1]
    it "bumps the last level if the nesting level matches" $ do
      L.genSectionNumber 1 [1] `shouldBe` [2]
      L.genSectionNumber 2 [1, 1] `shouldBe` [2, 1]
      L.genSectionNumber 3 [1, 1, 1] `shouldBe` [2, 1, 1]
    it "truncates, then increments the (newest) deepest level if we unnest" $ do
      L.genSectionNumber 1 [3, 5] `shouldBe` [6]
      L.genSectionNumber 3 [3, 5, 6, 7] `shouldBe` [6, 6, 7]
    it "grows the section if we nest deeper" $ do
      L.genSectionNumber 3 [2, 2] `shouldBe` [1, 2, 2]
      L.genSectionNumber 5 [2, 2] `shouldBe` [1, 0, 0, 2, 2]

  describe "normalizeInput" $ do
    it "leaves LF input alone" $ do
      L.normalizeInput "a\nb\n" `shouldBe` "a\nb\n"
      L.normalizeInput "" `shouldBe` ""
    it "turns CRLF into LF" $ do
      L.normalizeInput "a\r\nb\r\n" `shouldBe` "a\nb\n"
    it "drops a byte order mark" $ do
      L.normalizeInput "\xFEFF\&a\n" `shouldBe` "a\n"
    it "adds a missing final newline" $ do
      L.normalizeInput "a\nb" `shouldBe` "a\nb\n"

  it "fails for a NUL character" $ do
    L.parseOrgDoc (nilOidOrgDocPrefix <> "a\nb\NULc\n")
      `shouldSatisfy` either
        (T.isInfixOf "a document cannot have a NUL character in it")
        (const False)

  describe "keywords" $ do
    it "parse the same in uppercase as in lowercase" $ do
      upper <- LU.readFrom "test/Lilac/ParseSpec/" "0007-blocks-uppercase-keywords"
      lower <- LU.readFrom "test/Lilac/ParseSpec/" "0007-blocks-lowercase-keywords"
      let parse input = L.parseOrgDoc $ nilOidOrgDocPrefix <> input
      MP.runParser (runStateT L.orgDocParser defaultOrgParserState) ""
        `shouldSucceedOn` (nilOidOrgDocPrefix <> lower)
      parse upper `shouldBe` parse lower

  describe "genHeadingOidStack" $ do
    it "replaces the head if the nesting level matches (no heading yet)" $ do
      L.genHeadingOidStack
        (Just "aaaaaaaa-aaaa-aaaa-aaaa-aaaaaaaaaaaa")
        1
        [Nothing]
        `shouldBe` [Just $ fromWords 0xaaaaaaaaaaaaaaaa 0xaaaaaaaaaaaaaaaa]
    it "replaces the head if the nesting level matches (one heading exists)" $ do
      L.genHeadingOidStack
        (Just "aaaaaaaa-aaaa-aaaa-aaaa-aaaaaaaaaaaa")
        1
        [Just $ fromWords 0x7777777777777777 0x7777777777777777]
        `shouldBe` [Just $ fromWords 0xaaaaaaaaaaaaaaaa 0xaaaaaaaaaaaaaaaa]
    it "adds a new head if heading nests (new heading has an ID)" $ do
      L.genHeadingOidStack
        (Just "aaaaaaaa-aaaa-aaaa-aaaa-aaaaaaaaaaaa")
        2
        [Nothing]
        `shouldBe` [ Just $ fromWords 0xaaaaaaaaaaaaaaaa 0xaaaaaaaaaaaaaaaa,
                     Nothing
                   ]
    it "adds a new head if heading nests (new heading does not have an ID)" $ do
      L.genHeadingOidStack
        Nothing
        2
        [Nothing]
        `shouldBe` [ Nothing,
                     Nothing
                   ]
    it "truncates if we unnest (difference of 1 level)" $ do
      L.genHeadingOidStack
        (Just "aaaaaaaa-aaaa-aaaa-aaaa-aaaaaaaaaaaa")
        1
        [Just $ fromWords 0x7777777777777777 0x7777777777777777, Nothing]
        `shouldBe` [Just $ fromWords 0xaaaaaaaaaaaaaaaa 0xaaaaaaaaaaaaaaaa]
    it "truncates if we unnest (multiple levels)" $ do
      L.genHeadingOidStack
        Nothing
        1
        [Nothing, Nothing, Just $ fromWords 0xaaaaaaaaaaaaaaaa 0xaaaaaaaaaaaaaaaa]
        `shouldBe` [Nothing]
    it "truncates if we unnest (multiple levels, new heading has ID)" $ do
      L.genHeadingOidStack
        (Just "aaaaaaaa-aaaa-aaaa-aaaa-aaaaaaaaaaaa")
        1
        [Nothing, Nothing, Just $ fromWords 0x7777777777777777 0x7777777777777777]
        `shouldBe` [Just $ fromWords 0xaaaaaaaaaaaaaaaa 0xaaaaaaaaaaaaaaaa]

  shouldParseWithState
    "0004-properties-drawer-empty"
    ( nilOrgDoc
        [ CHeading
            Heading
              { level = 1,
                section = [1],
                body = Prose [ptext "foo" []],
                meta = fromList []
              }
        ]
        []
    )
    defaultOrgParserState
      { headingOidStack = [Nothing],
        headingLevel = 1,
        headingSectionNumber = [1]
      }

  shouldParseWithState
    "0004-properties-drawer-not-empty"
    OrgDoc
      { oid = nilOid,
        headingOids = [fromWords 0xb949ea2ee6d1453d 0x93525e85a82cd4e6],
        cells =
          [ CHeading
              Heading
                { level = 1,
                  section = [1],
                  body = Prose [ptext "foo" []],
                  meta =
                    fromList
                      [ ("ID", "b949ea2e-e6d1-453d-9352-5e85a82cd4e6"),
                        ("FOO", "BAR")
                      ]
                }
          ],
        pseudoEdges = [],
        footnoteRefs = M.empty,
        glossary = M.empty,
        lineLabels = M.empty,
        cslPath = Nothing,
        bibPaths = [],
        citations = [],
        meta = fromList [("ID", "00000000-0000-0000-0000-000000000000")]
      }
    defaultOrgParserState
      { headingOidStack =
          [Just $ fromWords 0xb949ea2ee6d1453d 0x93525e85a82cd4e6],
        headingLevel = 1,
        headingSectionNumber = [1]
      }

  shouldParseWithState
    "0004-properties-drawer-not-empty-with-comments"
    OrgDoc
      { oid = nilOid,
        headingOids = [fromWords 0xb949ea2ee6d1453d 0x93525e85a82cd4e6],
        cells =
          [ CHeading
              Heading
                { level = 1,
                  section = [1],
                  body = Prose [ptext "foo" []],
                  meta =
                    fromList
                      [ ("ID", "b949ea2e-e6d1-453d-9352-5e85a82cd4e6")
                      ]
                }
          ],
        pseudoEdges = [],
        footnoteRefs = M.empty,
        glossary = M.empty,
        lineLabels = M.empty,
        cslPath = Nothing,
        bibPaths = [],
        citations = [],
        meta = fromList [("ID", "00000000-0000-0000-0000-000000000000")]
      }
    defaultOrgParserState
      { headingOidStack =
          [Just $ fromWords 0xb949ea2ee6d1453d 0x93525e85a82cd4e6],
        headingLevel = 1,
        headingSectionNumber = [1]
      }

  shouldFailWithMessage
    "0004-properties-drawer-header-args"
    "header arguments can't be given as a property, because Lilac only reads them from the \"#+header:\" lines above each block"
    20

  it "0004-properties-trailing-spaces" $ do
    let doc idLine = L.parseOrgDoc . T.unlines $ [":PROPERTIES:", idLine, ":END:", "", "hello"]
    doc ":ID:       00000000-0000-0000-0000-000000000000 \t"
      `shouldBe` doc ":ID:       00000000-0000-0000-0000-000000000000"

  it "0004-properties-drawer-spaces-at-end-of-line" $ do
    let doc spaces =
          L.parseOrgDoc
            . T.unlines
            $ [":PROPERTIES:" <> spaces, ":ID:       00000000-0000-0000-0000-000000000000", ":END:" <> spaces, ""]
            <> ["* Foo", ":PROPERTIES:" <> spaces, ":ID:       00000000-0000-0000-0000-000000000001", ":END:" <> spaces]
    doc " \t" `shouldBe` doc ""
    fmap (.headingOids) (doc " \t")
      `shouldBe` Right [fromWords 0 1]

  it "0004-properties-drawer-any-case" $ do
    let doc start idKey end =
          L.parseOrgDoc
            . T.unlines
            $ [start, idKey <> ":       00000000-0000-0000-0000-000000000000", end, ""]
            <> ["* Foo", start, idKey <> ":       00000000-0000-0000-0000-000000000001", end]
    doc ":properties:" ":id" ":end:" `shouldBe` doc ":PROPERTIES:" ":ID" ":END:"
    fmap (.headingOids) (doc ":Properties:" ":Id" ":End:")
      `shouldBe` Right [fromWords 0 1]

  it "0004-properties-drawer-repeated-id" $ do
    let drawer :: Text -> [Text]
        drawer oid = [":PROPERTIES:", ":ID:       00000000-0000-0000-0000-00000000000" <> oid, ":END:"]
        doc a b = L.parseOrgDoc . T.unlines $ drawer "0" <> ["", "* A"] <> drawer a <> ["", "* B"] <> drawer b
        failsWith :: Text -> Either Text b -> Bool
        failsWith message = either (T.isInfixOf message) (const False)
    doc "0" "1" `shouldSatisfy` failsWith "7:12:\n  |\n7 | :ID:       00000000-0000-0000-0000-000000000000\n  |            ^\nID \"00000000-0000-0000-0000-000000000000\" is already the ID of the document"
    doc "1" "1" `shouldSatisfy` failsWith "ID \"00000000-0000-0000-0000-000000000001\" is already the ID of another heading"
    doc "1" "2" `shouldSatisfy` isRight

  shouldFailWithMessage
    "0004-properties-drawer-repeated-key"
    "the property \":ID:\" is given more than once"
    67

  it "0004-properties-drawer-misplaced" $ do
    let doc ls =
          L.parseOrgDoc
            . T.unlines
            $ [":PROPERTIES:", ":ID:       00000000-0000-0000-0000-000000000000", ":END:", ""]
            <> ls
        drawer :: [Text]
        drawer = [":properties:  ", ":ID:       00000000-0000-0000-0000-000000000001", ":END:"]
        failsWith :: Text -> Either Text b -> Bool
        failsWith msg = either (T.isInfixOf msg) (const False)
        message :: Text
        message = "a properties drawer has to come right after its heading line"
    doc (["* Foo", ""] <> drawer) `shouldSatisfy` failsWith message
    doc (["* Foo", "SCHEDULED: <2026-01-01 Thu>"] <> drawer)
      `shouldSatisfy` failsWith "Orgmode leaves a \"SCHEDULED:\" line out of what it exports"
    doc (["#+title: t", ""] <> drawer) `shouldSatisfy` failsWith message
    doc (["* Foo", "", "  - item"] <> fmap ("    " <>) drawer) `shouldSatisfy` failsWith message
    doc (["* Foo", "", "text"] <> drawer)
      `shouldBe` Left
        ( T.unlines
            [ "8:1:",
              "  |",
              "8 | :properties:  ",
              "  | ^",
              "a properties drawer has to come right after its heading line, with nothing between them, or else it is woven as text and the heading doesn't get its properties"
            ]
        )
    doc (["* Foo"] <> drawer) `shouldSatisfy` isRight
    doc ["* Foo", "", "text :PROPERTIES:"] `shouldSatisfy` isRight

  it "0004-lines-read-as-paragraphs" $ do
    let parse :: [Text] -> Either Text OrgDoc
        parse ls = L.parseOrgDoc $ T.unlines (nilOidOrgDocPrefix : ls)
        failsWith :: Text -> Either Text b -> Bool
        failsWith msg = either (T.isInfixOf msg) (const False)
        fixedWidth :: Text
        fixedWidth = "fixed-width lines, such as \": text\", are not supported"
    forM_ [[": 3"], [":"], ["text", ": 3"], ["  - item", "", "    : 3"]] $ \ls ->
      parse ls `shouldSatisfy` failsWith fixedWidth
    forM_ [[":PROPERTIES: text"], [":) smile"], ["a :: b"]] $ \ls -> parse ls `shouldSatisfy` isRight
    parse ["+---+---+", "| a | b |", "+---+---+"]
      `shouldSatisfy` failsWith "tables of the table.el package"
    parse ["+1 for that"] `shouldSatisfy` isRight
    forM_ ["SCHEDULED: <2026-01-01 Thu>", "CLOCK: [2026-01-01 Thu 10:00]--[2026-01-01 Thu 11:00] =>  1:00"] $ \line ->
      parse ["* Heading", line, "", "text"] `shouldSatisfy` failsWith "line out of what it exports, but Lilac would weave it as text"
    parse ["* Heading", "", "SCHEDULED is a word."] `shouldSatisfy` isRight
    parse ["text", "", "#+BEGIN: clocktable :scope file", "| a |", "#+END:"]
      `shouldSatisfy` failsWith "#+begin is not supported, because Lilac doesn't support dynamic blocks"

  shouldFailWithMessage
    "0005-paragraph-indentation-mismatch-initial-indent-invalid-between-levels"
    "indentation does not fit into existing levels"
    38

  shouldFailWithMessage
    "0005-paragraph-indentation-mismatch-initial-indent-invalid"
    "indentation does not fit into existing levels"
    21

  shouldFailWithMessage
    "0005-paragraph-indentation-mismatch-over-list-body"
    "this line goes on the paragraph above it, so it must start after 5 spaces, as the lines of that paragraph do; put an empty line before it if it starts something else"
    16

  shouldFailWithMessage
    "0005-paragraph-indentation-mismatch-over"
    "this line goes on the paragraph above it, so it must start at the start of the line, as the lines of that paragraph do; put an empty line before it if it starts something else"
    6

  shouldFailWithMessage
    "0005-paragraph-indentation-mismatch-under-list-body"
    "this line goes on the paragraph above it, so it must start after 5 spaces, as the lines of that paragraph do; put an empty line before it if it starts something else"
    12

  shouldParseWith
    "0005-prose-paragraphs"
    $ nilOrgDoc
      [ CParagraph
          $ Prose
            [ ptext "a b c d e " [],
              ptext "f g h i j" [Bold]
            ],
        CParagraph $ Prose [ptext "x y z foo bar" []],
        CParagraph $ Prose [ptext "multiple lines with underscore" [Underline]]
      ]
      []

  shouldParseWith
    "0005-prose-paragraphs-comment"
    $ nilOrgDoc
      [ CParagraph $ Prose [ptext "x y" []],
        CParagraph $ Prose [ptext "z" []],
        CParagraph $ Prose [ptext "w # #not a comment" []]
      ]
      []

  shouldFailWithMessage
    "0005-prose-list-item-without-empty-line"
    "a list item needs an empty line before it"
    10

  it "0005-prose-cell-without-empty-line" $ do
    let doc ls =
          L.parseOrgDoc
            . T.unlines
            $ [":PROPERTIES:", ":ID:       00000000-0000-0000-0000-000000000000", ":END:", ""]
            <> ls
        failsWith :: Text -> Either Text b -> Bool
        failsWith msg = either (T.isInfixOf msg) (const False)
    forM_
      [ (["text", "#+begin_src sh", "x", "#+end_src"], "a block"),
        (["text", "#+BEGIN_EXAMPLE", "x", "#+END_EXAMPLE"], "a block"),
        (["text", "#+begin_comment", "x", "#+end_comment"], "a block"),
        (["text", "#+begin_note", "x", "#+end_note"], "a block"),
        (["text", "#+name: foo", "#+begin_src sh", "x", "#+end_src"], "a keyword line"),
        (["text", "| a |"], "a table"),
        (["  - item", "    | a |"], "a table"),
        (["text", "** Heading"], "a heading")
      ]
      $ \(ls, kind) ->
        doc ls `shouldSatisfy` failsWith (kind <> " needs an empty line before it")
    forM_
      [ ["text", "#+end_note"],
        ["text", "#+END_SRC  "]
      ]
      $ \ls -> doc ls `shouldSatisfy` failsWith "there is no rich block to end here"
    doc ["#+begin_note", "text", "#+end_warning"]
      `shouldSatisfy` failsWith "a \"#+begin_note\" block that starts here is never closed"
    doc ["  - item", "    #+name: x"]
      `shouldBe` Left
        ( T.unlines
            [ "6:5:",
              "  |",
              "6 |     #+name: x",
              "  |     ^",
              "a keyword line needs an empty line before it"
            ]
        )
    forM_
      [ ["text", "#+ not a keyword"],
        ["text", "*bold* text"],
        ["text =a", "#+end_src= more"],
        ["text =a", "#+begin_src= more"],
        ["text", "a | b"],
        ["text", "", "| a |"]
      ]
      $ \ls -> doc ls `shouldSatisfy` isRight

  it "accepts empty input for \"notFollowedBy (char ' ')\"" $ do
    MP.parse
      (MP.notFollowedBy (char ' ') :: Parser ())
      "empty input"
      `shouldSucceedOn` ""

  shouldParseWith
    "0005-styled-strings-bold"
    $ nilOrgDoc
      [ CParagraph
          $ Prose
            [ ptext "foo " [],
              ptext "bar" [Bold],
              ptext " baz" []
            ]
      ]
      []

  shouldParseWith
    "0005-styled-strings-complex-punctuation"
    $ nilOrgDoc
      [ CParagraph
          $ Prose
            [ ptext "(foo " [],
              ptext "bar" [Verbatim],
              ptext "). What's up? and " [],
              ptext "that!" [Bold],
              ptext " " [],
              ptext "(italic)" [Italic],
              ptext ". It's #1!" []
            ]
      ]
      []

  shouldParseWith
    "0005-styled-strings-slash-separated-words"
    $ nilOrgDoc
      [ CParagraph
          $ Prose
            [ ptext "italic fraction 1/2" [Italic],
              ptext " foo and/or bar " [],
              ptext "A+/B-" [Italic],
              ptext " +1/+2. key/value a/b/c" []
            ]
      ]
      []

  shouldParseWith
    "0005-styled-strings-complex"
    $ nilOrgDoc
      [ CParagraph
          $ Prose
            [ ptext "foo " [Bold],
              ptext "bar " [Bold, Italic],
              ptext "underlined bold italic" [Bold, Italic, Underline],
              ptext " baz" [Bold],
              ptext " " [],
              ptext "verbatim  text" [Verbatim],
              ptext " " [],
              ptext "x  y  z" [Code],
              ptext " " [],
              ptext "bold" [Bold]
            ]
      ]
      []

  shouldParseWith
    "0005-styled-strings-compression"
    $ nilOrgDoc
      [ CParagraph
          $ Prose
            [ ptext "a b c d e " [],
              ptext "f g h i j" [Bold]
            ]
      ]
      []

  shouldParseWith
    "0005-styled-strings-escape-marker"
    $ nilOrgDoc
      [ CParagraph
          $ Prose
            [ ptext "foo and/or 1/2 bar \\ a\\b" [Italic]
            ]
      ]
      []

  shouldFailWithMessage
    "0005-styled-strings-unknown-escape"
    "a backslash can only come before one of *, /, _, =, ~, or \\ (to write that character), \"n\" (to write a newline), or \"vert{}\" (to write a \"|\")"
    7

  it "0005-styled-strings-inline-source-block" $ do
    let parse :: Text -> Either Text OrgDoc
        parse line = L.parseOrgDoc $ T.unlines [nilOidOrgDocPrefix, line]
        message :: Text
        message = "inline source blocks, such as \"src_sh{echo hi}\", and inline calls, such as \"call_square(4)\", are not supported"
    forM_
      [ "Run src_sh{echo hi} now.",
        "Run src_python[:results output]{print(1)} now.",
        "Call call_square(4) now.",
        "Run src_sh{a} and src_sh{b} now."
      ]
      $ \line -> parse line `shouldSatisfy` either (T.isInfixOf message) (const False)
    parse "Run src_sh{a} and src_sh{b} now."
      `shouldSatisfy` either (T.isPrefixOf "6:5:") (const False)
    forM_ ["The src\\_dir{x} and call\\_me(x).", "The ~src_sh{x}~ code."] $ \line ->
      parse line `shouldSatisfy` isRight

  it "0005-styled-strings-macro" $ do
    let parse :: [Text] -> Either Text OrgDoc
        parse ls = L.parseOrgDoc $ T.unlines (nilOidOrgDocPrefix : ls)
    forM_ ["Say {{{title}}}.", "Say {{{greet(World, again)}}} now.", "* About {{{n}}}"] $ \line ->
      parse [line]
        `shouldSatisfy` either (T.isInfixOf "macros, such as \"{{{title}}}\", are not supported") (const False)
    parse ["#+macro: greet Hello, $1!", "", "Hello."]
      `shouldSatisfy` either (T.isInfixOf "#+macro is not supported, because Lilac doesn't expand macros") (const False)
    forM_ ["Braces {{{ alone }}} and {x}.", "The ~{{{title}}}~ macro."] $ \line ->
      parse [line] `shouldSatisfy` isRight

  it "0005-styled-strings-targets-and-snippets" $ do
    let parse :: Text -> Either Text OrgDoc
        parse line = L.parseOrgDoc $ T.unlines [nilOidOrgDocPrefix, line]
        failsWith :: Text -> Either Text b -> Bool
        failsWith msg = either (T.isInfixOf msg) (const False)
    forM_ ["A <<here>> target.", "A <<<radio>>> target."] $ \line ->
      parse line `shouldSatisfy` failsWith "targets, such as \"<<here>>\" and \"<<<here>>>\", are not supported"
    forM_ ["A @@html:<b>bold</b>@@ snippet.", "A @@latex:\\\\@@ snippet."] $ \line ->
      parse line `shouldSatisfy` failsWith "export snippets, such as \"@@html:<b>@@\", are not supported"
    forM_ ["a << b >> c", "a <<b c and d", "mail @@ x", "The ~<<here>>~ syntax."] $ \line ->
      parse line `shouldSatisfy` isRight

  shouldParseWith
    "0005-styled-strings-empty-pair"
    $ nilOrgDoc
      [ CParagraph
          $ Prose
            [ ptext "a // b == c, " [],
              ptext "d __ e" [Bold]
            ]
      ]
      []

  shouldParseWith
    "0005-styled-strings-unicode-spaces"
    $ nilOrgDoc
      [ CParagraph
          $ Prose
            [ ptext "10\x00a0km and 1\x2009\&000 and 日本\x3000語" []
            ]
      ]
      []

  shouldFailWithMessage
    "0005-styled-strings-tab"
    "prose cannot have a tab in it; use spaces instead"
    3

  shouldFailWithMessage
    "0005-styled-strings-leftover-active-styles"
    "this \"*\" turns on a style that is not turned off again; write \"\\*\" for a plain \"*\""
    6

  shouldFailWithMessage
    "0005-styled-strings-leftover-active-styles-start"
    "this \"_\" turns on a style that is not turned off again; write \"\\_\" for a plain \"_\""
    0

  shouldParseWithState
    "0005-styled-strings-messy-boundaries"
    ( nilOrgDoc
        [ CHeading
            Heading
              { level = 1,
                section = [1],
                body =
                  Prose
                    [ ptext "foo " [Bold],
                      ptext "bar baz a" [],
                      ptext "b" [Bold],
                      ptext "c (" [],
                      ptext "ok" [Bold],
                      ptext ") **yes" []
                    ],
                meta = fromList []
              }
        ]
        []
    )
    defaultOrgParserState
      { headingOidStack = [Nothing],
        headingLevel = 1,
        headingSectionNumber = [1]
      }

  shouldParseWith
    "0005-styled-strings-no-style"
    $ nilOrgDoc
      [ plainParagraph "foo"
      ]
      []

  shouldParseWith
    "0005-styled-strings-verbatim-code-ignore-immediate-bold"
    $ nilOrgDoc
      [ CParagraph
          $ Prose
            [ ptext "*a" [Verbatim],
              ptext " " [],
              ptext "b*" [Verbatim],
              ptext " " [],
              ptext "*c" [Code],
              ptext " " [],
              ptext "d*" [Code]
            ]
      ]
      []

  shouldParseWith
    "0005-styled-strings-verbatim-precedence"
    $ nilOrgDoc
      [ CParagraph
          $ Prose
            [ ptext "[[foo" [Verbatim]
            ],
        CParagraph
          $ Prose
            [ PTokenLink
                Link
                  { target =
                      LinkTargetOid
                        LinkOid
                          { oid = nilOid,
                            name = "hello"
                          },
                    name =
                      [ stext "hello" []
                      ]
                  }
                1,
              ptext " there" []
            ],
        CParagraph
          $ Prose
            [ ptext "\\(1 + 1 " [Verbatim],
              ptext " " [],
              ptext "\\(2 * 2\\)" [Code]
            ],
        CParagraph
          $ Prose
            [ ptext "[[bar]]" [Code]
            ]
      ]
      [PseudoEdge (LCI 1, LinkOid {oid = fromWords 0 0, name = "hello"})]

  shouldParseWith
    "0005-styled-strings-verbatim"
    $ nilOrgDoc
      [ CParagraph
          $ Prose
            [ ptext "(" [],
              ptext "import ./." [Verbatim],
              ptext ") hello" []
            ]
      ]
      []

  shouldParseWith
    "0005-styled-strings-escaping"
    $ nilOrgDoc
      [ CParagraph
          $ Prose
            [ ptext "\\" [Verbatim],
              ptext " " [],
              ptext "=" [Verbatim],
              ptext " " [],
              ptext "\\(" [Verbatim],
              ptext " " [],
              ptext "\\" [Code],
              ptext " " [],
              ptext "~" [Code],
              ptext " " [],
              ptext "\\(" [Code]
            ]
      ]
      []

  shouldParseWith
    "0005-styled-strings-escaping-backslash-space"
    $ nilOrgDoc
      [ CParagraph
          $ Prose
            [ ptext "a \\ b" [Code],
              ptext " " [],
              ptext "c:\\ d" [Verbatim]
            ]
      ]
      []

  shouldFailWithMessage
    "0005-styled-strings-verbatim-paragraphs"
    "this \"=\" turns on a style that is not turned off again; write \"\\=\" for a plain \"=\""
    5

  shouldFailWithMessage
    "0005-styled-strings-code-heading"
    "this \"~\" turns on a style that is not turned off again; write \"\\~\" for a plain \"~\""
    10

  shouldParseWith
    "0005-styled-strings-code-lines"
    $ nilOrgDoc
      [ CParagraph
          $ Prose
            [ ptext "One " [],
              ptext "two three" [Code],
              ptext " " [],
              ptext "four five" [Verbatim],
              ptext "." []
            ]
      ]
      []

  shouldParseWith
    "0006-links-inside-parentheses"
    $ nilOrgDoc
      [ CParagraph
          $ Prose
            [ ptext "(" [],
              PTokenLink
                Link
                  { target = LinkTargetFilePath "foo/bar",
                    name = [stext "foo/bar" []]
                  }
                1,
              ptext ")" []
            ]
      ]
      []

  it "0006-line-label-empty" $ do
    L.parseOrgDoc (nilOidOrgDocPrefix <> T.unlines ["#+begin_src txt", "a (ref:)", "#+end_src"])
      `shouldSatisfy` either (T.isInfixOf "a line label needs a name") (const False)

  it "0006-links-file-absolute" $ do
    forM_ ["[[file:/etc/hostname]]", "[[file:~/notes.txt][notes]]"] $ \link ->
      L.parseOrgDoc (nilOidOrgDocPrefix <> "See " <> link <> ".\n")
        `shouldSatisfy` either (T.isInfixOf "a \"file:\" link needs a path relative to its document") (const False)

  it "0006-links-file-search-option" $ do
    L.parseOrgDoc (nilOidOrgDocPrefix <> "See [[file:notes.org::*Heading][notes]].\n")
      `shouldSatisfy` either (T.isPrefixOf "5:21:\n") (const False)
    L.parseOrgDoc (nilOidOrgDocPrefix <> "See [[file:notes.org::*Heading][notes]].\n")
      `shouldSatisfy` either (T.isInfixOf "Lilac doesn't support search options in \"file:\" links") (const False)

  shouldParseWith
    "0006-links-nonlink"
    $ nilOrgDoc
      [ CParagraph $ Prose [ptext "[hi]" []]
      ]
      []

  shouldParseWithState
    "0006-links-slashSeparatedWords"
    OrgDoc
      { oid = nilOid,
        headingOids = [],
        cells =
          [ CParagraph
              $ Prose
                [ PTokenLink
                    Link
                      { target =
                          LinkTargetOid
                            LinkOid
                              { oid = nilOid,
                                name = "f:a"
                              },
                        name = [stext "a/b/c" []]
                      }
                    1
                ]
          ],
        pseudoEdges =
          [ PseudoEdge (LCI 0, LinkOid {oid = fromWords 0 0, name = "f:a"})
          ],
        footnoteRefs = M.empty,
        glossary = M.empty,
        lineLabels = M.empty,
        cslPath = Nothing,
        bibPaths = [],
        citations = [],
        meta =
          fromList
            [ ("ID", "00000000-0000-0000-0000-000000000000")
            ]
      }
    defaultOrgParserState

  shouldParseWith
    "0006-links-raw"
    $ nilOrgDoc
      [ CParagraph
          $ Prose
            [ ptext "See " [],
              PTokenLink
                Link
                  { target =
                      LinkTargetURI
                        N.URI
                          { N.uriScheme = "https:",
                            N.uriAuthority =
                              Just
                                N.URIAuth
                                  { N.uriUserInfo = "",
                                    N.uriRegName = "foo.org",
                                    N.uriPort = ""
                                  },
                            N.uriPath = "",
                            N.uriQuery = "",
                            N.uriFragment = ""
                          },
                    name = [stext "https://foo.org" []]
                  }
                1,
              ptext ", or " [],
              PTokenLink
                Link
                  { target =
                      LinkTargetURI
                        N.URI
                          { N.uriScheme = "https:",
                            N.uriAuthority =
                              Just
                                N.URIAuth
                                  { N.uriUserInfo = "",
                                    N.uriRegName = "bar.net",
                                    N.uriPort = ""
                                  },
                            N.uriPath = "",
                            N.uriQuery = "",
                            N.uriFragment = ""
                          },
                    name = [stext "https://bar.net" []]
                  }
                2,
              ptext ". Try " [],
              PTokenLink
                Link
                  { target =
                      LinkTargetURI
                        N.URI
                          { N.uriScheme = "http:",
                            N.uriAuthority =
                              Just
                                N.URIAuth
                                  { N.uriUserInfo = "",
                                    N.uriRegName = "localhost",
                                    N.uriPort = ":3000"
                                  },
                            N.uriPath = "",
                            N.uriQuery = "",
                            N.uriFragment = ""
                          },
                    name = [stext "http://localhost:3000" []]
                  }
                3,
              ptext "? Go to " [],
              PTokenLink
                Link
                  { target =
                      LinkTargetURI
                        N.URI
                          { N.uriScheme = "ftp:",
                            N.uriAuthority =
                              Just
                                N.URIAuth
                                  { N.uriUserInfo = "",
                                    N.uriRegName = "10.0.0.1",
                                    N.uriPort = ""
                                  },
                            N.uriPath = "",
                            N.uriQuery = "",
                            N.uriFragment = ""
                          },
                    name = [stext "ftp://10.0.0.1" []]
                  }
                4,
              ptext "! " [],
              PTokenLink
                Link
                  { target =
                      LinkTargetURI
                        N.URI
                          { N.uriScheme = "https:",
                            N.uriAuthority =
                              Just
                                N.URIAuth
                                  { N.uriUserInfo = "",
                                    N.uriRegName = "a.com",
                                    N.uriPort = ""
                                  },
                            N.uriPath = "/path/to/something/",
                            N.uriQuery = "",
                            N.uriFragment = ""
                          },
                    name = [stext "https://a.com/path/to/something/" []]
                  }
                5
            ]
      ]
      []

  it "0006-links-raw-parentheses" $ do
    input <- LU.readFrom "test/Lilac/ParseSpec/" "0006-links-raw-parentheses"
    let names = case L.parseOrgDoc (nilOidOrgDocPrefix <> input) of
          Right doc ->
            [ T.concat [styledText.body | styledText <- link.name]
            | CParagraph (Prose pTokens) <- doc.cells,
              PTokenLink link _ <- pTokens
            ]
          Left message -> [message]
    names `shouldBe` ["https://a.org/b_(c)", "https://a.org/d", "https://a.org/e", "1"]

  shouldParseWith
    "0006-links-raw-after-punctuation"
    $ nilOrgDoc
      [ CParagraph
          $ Prose
            [ ptext "See (" [],
              PTokenLink
                Link
                  { target =
                      LinkTargetURI
                        N.URI
                          { N.uriScheme = "https:",
                            N.uriAuthority =
                              Just
                                N.URIAuth
                                  { N.uriUserInfo = "",
                                    N.uriRegName = "a.com",
                                    N.uriPort = ""
                                  },
                            N.uriPath = "",
                            N.uriQuery = "",
                            N.uriFragment = ""
                          },
                    name = [stext "https://a.com" []]
                  }
                1,
              ptext ") and \"" [],
              PTokenLink
                Link
                  { target =
                      LinkTargetURI
                        N.URI
                          { N.uriScheme = "http:",
                            N.uriAuthority =
                              Just
                                N.URIAuth
                                  { N.uriUserInfo = "",
                                    N.uriRegName = "b.net",
                                    N.uriPort = ""
                                  },
                            N.uriPath = "",
                            N.uriQuery = "",
                            N.uriFragment = ""
                          },
                    name = [stext "http://b.net" []]
                  }
                2,
              ptext "\"." []
            ]
      ]
      []

  it "0006-links-raw-mailto" $ do
    let links :: Text -> Either Text [(Text, [Text])]
        links line =
          fmap
            ( \doc ->
                [ (T.pack (show uri), [styledText.body | styledText <- link.name])
                | CParagraph (Prose tokens) <- doc.cells,
                  PTokenLink link _ <- tokens,
                  LinkTargetURI uri <- [link.target]
                ]
            )
            . L.parseOrgDoc
            $ T.unlines [nilOidOrgDocPrefix, line]
    links "Mail mailto:a@b.c, or (mailto:d@e.f)."
      `shouldBe` Right [("mailto:a@b.c", ["mailto:a@b.c"]), ("mailto:d@e.f", ["mailto:d@e.f"])]
    links "The mailto: scheme, and xmailto:a@b.c." `shouldBe` Right []

  shouldParseWithState
    "0006-links"
    ( nilOrgDoc
        [ CParagraph
            $ Prose
              [ ptext "foo " [],
                PTokenLink
                  Link
                    { target =
                        LinkTargetOid
                          LinkOid
                            { oid = nilOid,
                              name = "link-target-only"
                            },
                      name = [stext "link-target-only" []]
                    }
                  1
              ],
          CHeading
            Heading
              { level = 1,
                section = [1],
                body =
                  Prose
                    [ PTokenLink
                        Link
                          { target =
                              LinkTargetOid
                                LinkOid
                                  { oid = nilOid,
                                    name = "link-target"
                                  },
                            name = [stext "link-name" []]
                          }
                        2
                    ],
                meta = fromList []
              },
          CParagraph
            $ Prose
              [ PTokenLink
                  Link
                    { target =
                        LinkTargetOid
                          LinkOid
                            { oid = nilOid,
                              name = "a"
                            },
                      name = [stext "a" []]
                    }
                  3,
                ptext " b" []
              ]
        ]
        [ PseudoEdge (LCI 2, LinkOid {oid = fromWords 0x0000000000000000 0x0000000000000000, name = "a"}),
          PseudoEdge (LCI 1, LinkOid {oid = fromWords 0 0, name = "link-target"}),
          PseudoEdge (LCI 0, LinkOid {oid = fromWords 0 0, name = "link-target-only"})
        ]
    )
    defaultOrgParserState
      { headingOidStack = [Nothing],
        headingLevel = 1,
        headingSectionNumber = [1]
      }

  shouldParseWith
    "0006-links-web-protocols"
    ( nilOrgDoc
        [ CParagraph
            $ Prose
              [ PTokenLink
                  Link
                    { target =
                        LinkTargetURI
                          N.URI
                            { N.uriScheme = "http:",
                              N.uriAuthority =
                                Just
                                  N.URIAuth
                                    { N.uriUserInfo = "",
                                      N.uriRegName = "foo.org",
                                      N.uriPort = ""
                                    },
                              N.uriPath = "",
                              N.uriQuery = "",
                              N.uriFragment = ""
                            },
                      name = [stext "http://foo.org" []]
                    }
                  1,
                ptext " " [],
                PTokenLink
                  Link
                    { target =
                        LinkTargetURI
                          N.URI
                            { N.uriScheme = "https:",
                              N.uriAuthority =
                                Just
                                  N.URIAuth
                                    { N.uriUserInfo = "",
                                      N.uriRegName = "foo.org",
                                      N.uriPort = ""
                                    },
                              N.uriPath = "",
                              N.uriQuery = "",
                              N.uriFragment = ""
                            },
                      name = [stext "https://foo.org" []]
                    }
                  2,
                ptext " " [],
                PTokenLink
                  Link
                    { target =
                        LinkTargetURI
                          N.URI
                            { N.uriScheme = "https:",
                              N.uriAuthority =
                                Just
                                  N.URIAuth
                                    { N.uriUserInfo = "",
                                      N.uriRegName = "foo.org",
                                      N.uriPort = ""
                                    },
                              N.uriPath = "",
                              N.uriQuery = "",
                              N.uriFragment = ""
                            },
                      name = [stext "hello" []]
                    }
                  3,
                ptext " " [],
                PTokenLink
                  Link
                    { target =
                        LinkTargetURI
                          N.URI
                            { N.uriScheme = "mailto:",
                              N.uriAuthority = Nothing,
                              N.uriPath = "x@foo.org",
                              N.uriQuery = "",
                              N.uriFragment = ""
                            },
                      name = [stext "email" []]
                    }
                  4
              ]
        ]
        []
    )

  shouldParseWith
    "0006-links-web-space"
    ( nilOrgDoc
        [ CParagraph
            $ Prose
              [ PTokenLink
                  Link
                    { target =
                        LinkTargetURI
                          N.URI
                            { N.uriScheme = "https:",
                              N.uriAuthority =
                                Just
                                  N.URIAuth
                                    { N.uriUserInfo = "",
                                      N.uriRegName = "x.y",
                                      N.uriPort = ""
                                    },
                              N.uriPath = "/a%20b%20%20c%20d",
                              N.uriQuery = "",
                              N.uriFragment = ""
                            },
                      name = [stext "spaced" []]
                    }
                  1
              ]
        ]
        []
    )

  shouldParseWith
    "0006-links-web-encode"
    ( nilOrgDoc
        [ CParagraph
            $ Prose
              [ PTokenLink
                  Link
                    { target =
                        LinkTargetURI
                          N.URI
                            { N.uriScheme = "https:",
                              N.uriAuthority =
                                Just
                                  N.URIAuth
                                    { N.uriUserInfo = "",
                                      N.uriRegName = "x.y",
                                      N.uriPort = ""
                                    },
                              N.uriPath = "/B%C3%BCcher",
                              N.uriQuery = "?q=%7Ba%7Cb%7D&p=100%25&r=%41",
                              N.uriFragment = ""
                            },
                      name = [stext "x" []]
                    }
                  1
              ]
        ]
        []
    )

  it "0006-links-angle" $ do
    let links :: Text -> Either Text [(Text, [Text])]
        links line =
          fmap
            ( \doc ->
                [ (T.pack (show uri), [styledText.body | styledText <- link.name])
                | CParagraph (Prose tokens) <- doc.cells,
                  PTokenLink link _ <- tokens,
                  LinkTargetURI uri <- [link.target]
                ]
            )
            . L.parseOrgDoc
            $ T.unlines [nilOidOrgDocPrefix, line]
    links "See <https://example.com/a b> now."
      `shouldBe` Right [("https://example.com/a%20b", ["https://example.com/a b"])]
    links "Mail<mailto:a@b.c>."
      `shouldBe` Right [("mailto:a@b.c", ["mailto:a@b.c"])]
    links "a < b and a <b> and <foo:bar>" `shouldBe` Right []

  it "0006-links-raw-style" $ do
    let names :: Text -> Either Text [[StyledText]]
        names line =
          fmap
            (\doc -> [link.name | CParagraph (Prose tokens) <- doc.cells, PTokenLink link _ <- tokens])
            . L.parseOrgDoc
            $ T.unlines [nilOidOrgDocPrefix, line]
    names "A *https://x.y* b." `shouldBe` Right [[stext "https://x.y" [Bold]]]
    names "A *[[https://x.y]]* b." `shouldBe` Right [[stext "https://x.y" [Bold]]]

  it "0012-tables-link-pipe" $ do
    let parse :: Text -> Either Text OrgDoc
        parse row = L.parseOrgDoc $ T.unlines [nilOidOrgDocPrefix, row]
        message :: Text
        message = "a \"|\" ends a table cell, even inside a link, as in Orgmode"
    forM_ ["| [[https://x.y/a|b]] | c |", "| [[https://x.y][a|b]] | c |", "| <https://x.y/a|b> | c |"] $ \row ->
      parse row `shouldSatisfy` either (T.isInfixOf message) (const False)
    parse "| [[https://x.y/a%7Cb][a\\vert{}b]] | <https://x.y/a%7Cb> | c |" `shouldSatisfy` isRight
    parse "See [[https://x.y/a|b]]." `shouldSatisfy` isRight

  it "0006-links-web-escaped-bracket" $ do
    let targets :: Text -> Either Text [Text]
        targets line =
          fmap
            ( \doc ->
                [ T.pack (show uri)
                | CParagraph (Prose tokens) <- doc.cells,
                  PTokenLink link _ <- tokens,
                  LinkTargetURI uri <- [link.target]
                ]
            )
            . L.parseOrgDoc
            $ T.unlines [nilOidOrgDocPrefix, line]
    targets "[[https://x.y/a\\]b]]" `shouldBe` Right ["https://x.y/a%5Db"]
    targets "[[https://x.y/a\\[1\\]][x]]" `shouldBe` Right ["https://x.y/a%5B1%5D"]
    targets "[[https://x.y/a\\b]]" `shouldBe` Right ["https://x.y/a%5Cb"]
    targets "[[https://x.y/a\\\\]]" `shouldBe` Right ["https://x.y/a%5C"]

  shouldFailWithMessage
    "0006-links-web-invalid"
    "the target of this link is not a valid URL: https://x.y/a#b#c"
    6

  shouldParseWith
    "0006-links-oids"
    ( nilOrgDoc
        [ CParagraph
            $ Prose
              [ PTokenLink
                  Link
                    { target =
                        LinkTargetOid
                          LinkOid
                            { oid = fromWords 0x442c807fc9d945a7 0x88bfffffffffffff,
                              name = ""
                            },
                      name =
                        [ stext "id:442c807f-c9d9-45a7-88bf-ffffffffffff" []
                        ]
                    }
                  1,
                ptext " " [],
                PTokenLink
                  Link
                    { target =
                        LinkTargetOid
                          LinkOid
                            { oid = fromWords 0x442c807fc9d945a7 0x88bfffffffffffff,
                              name = ""
                            },
                      name =
                        [ stext "bar" []
                        ]
                    }
                  2,
                ptext " " [],
                PTokenLink
                  Link
                    { target =
                        LinkTargetOid
                          LinkOid
                            { oid = fromWords 0x442c807fc9d945a7 0x88bfffffffffffff,
                              name = ""
                            },
                      name =
                        [ stext "bar" [],
                          stext " " [],
                          stext "[]" [Verbatim]
                        ]
                    }
                  3,
                ptext " " [],
                PTokenLink
                  Link
                    { target =
                        LinkTargetOid
                          LinkOid
                            { oid = fromWords 0x442c807fc9d945a7 0x88bfffffffffffff,
                              name = ""
                            },
                      name =
                        [ stext "bar" [],
                          stext " " [],
                          stext "ok" []
                        ]
                    }
                  4,
                ptext " " [],
                PTokenLink
                  Link
                    { target =
                        LinkTargetOid
                          LinkOid
                            { oid = fromWords 0x442c807fc9d945a7 0x88bfffffffffffff,
                              name = "foo"
                            },
                      name = [stext "abc" []]
                    }
                  5,
                ptext " " [],
                PTokenLink
                  Link
                    { target =
                        LinkTargetOid
                          LinkOid
                            { oid = nilOid,
                              name = "foo"
                            },
                      name = [stext "abc" []]
                    }
                  6
              ],
          CListItem
            [ LUnorderedStart,
              LItemStart
            ],
          CParagraph
            $ Prose
              [ ptext "link name across list indentation " [],
                PTokenLink
                  Link
                    { name =
                        [ stext "italic" [Italic],
                          stext " " [],
                          stext "def" [],
                          stext " " [],
                          stext "ghi]" [],
                          stext " " [],
                          stext "!" []
                        ],
                      target =
                        LinkTargetOid
                          LinkOid
                            { oid = nilOid,
                              name = "foo"
                            }
                    }
                  7
              ],
          CListItem
            [ LItemEnd,
              LItemStart
            ],
          CParagraph
            $ Prose
              [ ptext "link target with spaces " [],
                PTokenLink
                  Link
                    { name = [stext "foo bar baz" []],
                      target =
                        LinkTargetOid
                          LinkOid
                            { oid = nilOid,
                              name = "foo bar baz"
                            }
                    }
                  8
              ],
          CListItem
            [ LItemEnd,
              LItemStart
            ],
          CParagraph
            $ Prose
              [ ptext "oid with spaces " [],
                PTokenLink
                  Link
                    { name = [stext "a b c" []],
                      target =
                        LinkTargetOid
                          LinkOid
                            { oid = fromWords 0x442c807fc9d945a7 0x88bfffffffffffff,
                              name = "a b c"
                            }
                    }
                  9
              ],
          CListItem
            [ LItemEnd,
              LUnorderedEnd
            ]
        ]
        [ PseudoEdge (LCI 6, LinkOid {oid = fromWords 0x442c807fc9d945a7 0x88bfffffffffffff, name = "a b c"}),
          PseudoEdge (LCI 4, LinkOid {oid = fromWords 0x0000000000000000 0x0000000000000000, name = "foo bar baz"}),
          PseudoEdge (LCI 2, LinkOid {oid = fromWords 0x0000000000000000 0x0000000000000000, name = "foo"}),
          PseudoEdge (LCI 0, LinkOid {oid = fromWords 0x0000000000000000 0x0000000000000000, name = "foo"}),
          PseudoEdge (LCI 0, LinkOid {oid = fromWords 0x442c807fc9d945a7 0x88bfffffffffffff, name = "foo"}),
          PseudoEdge (LCI 0, LinkOid {oid = fromWords 0x442c807fc9d945a7 0x88bfffffffffffff, name = ""}),
          PseudoEdge (LCI 0, LinkOid {oid = fromWords 0x442c807fc9d945a7 0x88bfffffffffffff, name = ""}),
          PseudoEdge (LCI 0, LinkOid {oid = fromWords 0x442c807fc9d945a7 0x88bfffffffffffff, name = ""}),
          PseudoEdge (LCI 0, LinkOid {oid = fromWords 0x442c807fc9d945a7 0x88bfffffffffffff, name = ""})
        ]
    )

  shouldParseWith
    "0006-links-oids-lenient-whitespace"
    ( nilOrgDoc
        [ CParagraph
            $ Prose
              [ ptext "Hello " [],
                PTokenLink
                  Link
                    { target =
                        LinkTargetOid
                          LinkOid
                            { oid = fromWords 0x442c807fc9d945a7 0x88bfffffffffffff,
                              name = "target name with newline and space is still treated as space"
                            },
                      name = [stext "foo" []]
                    }
                  1
              ]
        ]
        [PseudoEdge (LCI 0, LinkOid {oid = fromWords 0x442c807fc9d945a7 0x88bfffffffffffff, name = "target name with newline and space is still treated as space"})]
    )

  shouldParseWithState
    "0006-links-oids-line-labels"
    ( OrgDoc
        { oid = nilOid,
          headingOids = [],
          cells =
            [ CBlock
                Block
                  { parentOid = nilOid,
                    meta =
                      fromList
                        [ ("__anon_block_number", "1"),
                          ("__block_type", "src"),
                          ("__src_language", "txt")
                        ],
                    body =
                      [ BTokenLinkTarget
                          $ LinkTargetLineLabel
                            LinkOid {oid = nilOid, name = "(foo)"}
                      ]
                  },
              CParagraph
                $ Prose
                  [ PTokenLink
                      Link
                        { name = [], --
                          target =
                            LinkTargetLineLabel
                              LinkOid {oid = nilOid, name = "(foo)"}
                        }
                      1,
                    ptext " " [],
                    PTokenLink
                      Link
                        { name =
                            [ stext "explicit" [], --
                              stext " " [],
                              stext "name" []
                            ],
                          target =
                            LinkTargetLineLabel
                              LinkOid {oid = nilOid, name = "(foo)"}
                        }
                      2
                  ]
            ],
          pseudoEdges =
            [ PseudoEdge
                ( LCI 1,
                  LinkOid
                    { oid = nilOid,
                      name = "(foo)"
                    }
                ),
              PseudoEdge
                ( LCI 1,
                  LinkOid
                    { oid = nilOid,
                      name = "(foo)"
                    }
                )
            ],
          footnoteRefs = M.empty,
          glossary = M.empty,
          lineLabels = fromList [("(foo)", (1, Just $ LCI 1))],
          cslPath = Nothing,
          bibPaths = [],
          citations = [],
          meta = fromList [("ID", "00000000-0000-0000-0000-000000000000")]
        }
    )
    defaultOrgParserState
      { anonBlockNumber = 1,
        lineLabelNumber = 1,
        lineLabels = fromList [("(foo)", (1, Just $ LCI 1))]
      }

  shouldFailWithMessage
    "0006-links-id-not-uuid"
    "ID \"0000000-0000-0000-0000-000000000001\" is not a UUID"
    9

  shouldFailWithMessage
    "0006-unique-line-labels"
    "line label \"x\" is not unique"
    58

  shouldFailWithMessage
    "0007-block-src-without-lang"
    "block type src requires a language specifier"
    11

  shouldFailWithMessage
    "0007-block-src-header-arguments"
    "Lilac does not read header arguments (or anything else after the language) on the \"#+begin_\" line; put each header on its own \"#+header:\" line above the block, as in \"#+header: :tangle foo.hs\""
    20

  shouldFailWithMessage
    "0007-block-example-with-lang"
    "a \"#+begin_example\" line takes nothing after its type; only \"#+begin_src\" takes a language, and \"#+begin_export\" a backend"
    16

  it "0007-block-src-tabs" $ do
    let doc beginLine =
          L.parseOrgDoc
            $ T.unlines [":PROPERTIES:", ":ID:       00000000-0000-0000-0000-000000000000", ":END:", "", beginLine, "x", "#+end_src"]
    doc "#+begin_src\tsh\t" `shouldBe` doc "#+begin_src sh"
    doc "#+begin_src sh" `shouldSatisfy` isRight

  it "0007-blocks-spaces-at-end-of-line" $ do
    let doc spaces =
          L.parseOrgDoc
            . T.unlines
            $ [":PROPERTIES:", ":ID:       00000000-0000-0000-0000-000000000000", ":END:", ""]
            <> [ line <> spaces
               | line <- ["#+begin_src sh", "#+end_src", "#+begin_example", "#+end_example"]
               ]
            <> ["", "#+begin_note" <> spaces, "Some prose.", "#+end_note" <> spaces]
            <> ["", "#+begin_comment" <> spaces, "Not woven.", "#+end_comment" <> spaces]
            <> ["", "\\begin{equation}", "x", "\\end{equation}" <> spaces]
            <> ["", "\\[", "y", "\\]" <> spaces]
            <> ["", "| a |", "|---|" <> spaces, "| b |"]
            <> ["", "#+name: fig:a", "#+type: figure", "[[file:a.png]]" <> spaces]
    doc " \t" `shouldBe` doc ""
    doc "" `shouldSatisfy` isRight

  it "0004-headings-spaces-at-end" $ do
    let doc heading =
          L.parseOrgDoc
            $ T.unlines [":PROPERTIES:", ":ID:       00000000-0000-0000-0000-000000000000", ":END:", "", heading]
    doc "* Foo  bar \t " `shouldBe` doc "* Foo bar"
    doc "* Foo bar" `shouldSatisfy` isRight

  it "0004-headings-no-text" $ do
    let doc heading =
          L.parseOrgDoc
            $ T.unlines [":PROPERTIES:", ":ID:       00000000-0000-0000-0000-000000000000", ":END:", "", "* A heading", "", heading]
    forM_ ["* ", "** \t"] $ \heading ->
      doc heading `shouldSatisfy` either (T.isInfixOf "a heading needs text after its \"*\"") (const False)

  it "0004-headings-left-out" $ do
    let doc heading =
          L.parseOrgDoc
            $ T.unlines [":PROPERTIES:", ":ID:       00000000-0000-0000-0000-000000000000", ":END:", "", "* A heading", "", heading, "", "text"]
        failsWith :: Text -> Either Text b -> Bool
        failsWith msg = either (T.isInfixOf msg) (const False)
    doc "* COMMENT Notes" `shouldSatisfy` failsWith "\"COMMENT\" at the start of a heading"
    doc "** COMMENT" `shouldSatisfy` failsWith "\"COMMENT\" at the start of a heading"
    forM_ ["** TODO COMMENT Notes", "** DONE COMMENT", "** [#A] COMMENT Notes", "** TODO [#10] COMMENT Notes"] $ \heading ->
      doc heading `shouldSatisfy` failsWith "\"COMMENT\" at the start of a heading"
    doc "** TODO [#B] COMMENT Notes"
      `shouldSatisfy` either (T.isPrefixOf "7:14:") (const False)
    let withTodo :: Text -> Either Text OrgDoc
        withTodo heading =
          L.parseOrgDoc
            $ T.unlines [":PROPERTIES:", ":ID:       00000000-0000-0000-0000-000000000000", ":END:", "#+todo: NEXT(n) | DONE", "#+todo: WAIT", "", heading, "", "text"]
    forM_ ["* NEXT COMMENT Notes", "* WAIT COMMENT Notes", "* DONE [#A] COMMENT Notes"] $ \heading ->
      withTodo heading `shouldSatisfy` failsWith "\"COMMENT\" at the start of a heading"
    withTodo "* TODO COMMENT Notes" `shouldSatisfy` isRight
    doc "** Old :ARCHIVE:" `shouldSatisfy` failsWith "the tag \":ARCHIVE:\""
    doc "** Notes :draft:noexport:" `shouldSatisfy` failsWith "the tag \":noexport:\""
    doc "** Notes  :noexport: \t" `shouldSatisfy` failsWith "the tag \":noexport:\""
    doc "** Notes :my_tag:noexport:"
      `shouldBe` Left
        ( T.unlines
            [ "7:10:",
              "  |",
              "7 | ** Notes :my_tag:noexport:",
              "  |          ^",
              "the tag \":noexport:\" would be woven as text, along with everything under the heading, but Orgmode leaves all of it out of what it exports; take out the tag, and leave out of the document what isn't meant to be woven"
            ]
        )
    forM_
      [ "** COMMENTS",
        "** Comment on it",
        "** A COMMENT",
        "** TODOCOMMENT",
        "** TODO A COMMENT",
        "** [#A]COMMENT",
        "** The ~:noexport:~ tag",
        "** The :noexport: tag",
        "** Notes :noexport",
        "** Notes :tag:"
      ]
      $ \heading -> doc heading `shouldSatisfy` isRight

  shouldFailWithMessage
    "0007-blocks-inside-list-item"
    "a block cannot go inside a list item; end the list first, and start the block at the beginning of the line"
    16

  shouldFailWithMessage
    "0007-blocks-inside-list-item-named"
    "a block cannot go inside a list item; end the list first, and start the block at the beginning of the line"
    16

  shouldParseWithState
    "0007-block-src-lang-names"
    ( nilOrgDoc
        [ CBlock
            Block
              { parentOid = nilOid,
                meta =
                  fromList
                    [ ("__block_type", "src"),
                      ("__src_language", "C"),
                      ("name", "c")
                    ],
                body = [BTokenString "int x;"]
              },
          CBlock
            Block
              { parentOid = nilOid,
                meta =
                  fromList
                    [ ("__block_type", "src"),
                      ("__src_language", "c++"),
                      ("name", "cpp")
                    ],
                body = [BTokenString "int y;"]
              }
        ]
        []
    )
    defaultOrgParserState
      { cellNames = Set.fromList ["c", "cpp"]
      }

  shouldParseWithState
    "0007-blocks-empty"
    ( nilOrgDoc
        [ CBlock
            Block
              { parentOid = nilOid,
                meta =
                  fromList
                    [ ("__anon_block_number", "1"),
                      ("__block_type", "src"),
                      ("__src_language", "haskell")
                    ],
                body = []
              },
          CBlock
            Block
              { parentOid = nilOid,
                meta =
                  fromList
                    [ ("__block_type", "example"),
                      ("name", "foo")
                    ],
                body = []
              },
          CBlock
            Block
              { parentOid = nilOid,
                meta =
                  fromList
                    [ ("__anon_block_number", "2"),
                      ("__block_type", "quote")
                    ],
                body = []
              },
          CBlock
            Block
              { parentOid = nilOid,
                meta =
                  fromList
                    [ ("__anon_block_number", "3"),
                      ("__block_type", "src"),
                      ("__src_language", "haskell"),
                      ("tangle", "foo.hs")
                    ],
                body = []
              }
        ]
        []
    )
    defaultOrgParserState
      { cellNames = Set.fromList ["foo"],
        anonBlockNumber = 3,
        tanglePaths = fromList ["foo.hs"]
      }

  shouldParseWithState
    "0007-blocks-ending"
    ( nilOrgDoc
        [ CBlock
            Block
              { parentOid = nilOid,
                meta =
                  fromList
                    [ ("__block_type", "src"),
                      ("__src_language", "sh"),
                      ("name", "empty")
                    ],
                body = []
              },
          CBlock
            Block
              { parentOid = nilOid,
                meta =
                  fromList
                    [ ("__block_type", "src"),
                      ("__src_language", "sh"),
                      ("name", "end not in beginning of line")
                    ],
                body = [BTokenString " #+end_src"]
              },
          CBlock
            Block
              { parentOid = nilOid,
                meta =
                  fromList
                    [ ("__block_type", "src"),
                      ("__src_language", "sh"),
                      ("name", "end has no preceding blank line")
                    ],
                body = [BTokenString "foo"]
              },
          CBlock
            Block
              { parentOid = nilOid,
                meta =
                  fromList
                    [ ("__block_type", "src"),
                      ("__src_language", "sh"),
                      ("name", "end has preceding blank line")
                    ],
                body = [BTokenString "foo\n"]
              },
          CBlock
            Block
              { parentOid = nilOid,
                meta =
                  fromList
                    [ ("__block_type", "src"),
                      ("__src_language", "sh"),
                      ("name", "end has preceding newline (multiple)")
                    ],
                body = [BTokenString "foo\n\n"]
              },
          CBlock
            Block
              { parentOid = nilOid,
                meta =
                  fromList
                    [ ("__block_type", "src"),
                      ("__src_language", "sh"),
                      ("name", "ignore #+end_example because this is a src block")
                    ],
                body = [BTokenString "#+end_example"]
              }
        ]
        []
    )
    defaultOrgParserState
      { cellNames =
          Set.fromList
            [ "empty",
              "end has no preceding blank line",
              "end has preceding blank line",
              "end has preceding newline (multiple)",
              "end not in beginning of line",
              "ignore #+end_example because this is a src block"
            ]
      }

  shouldParseWithState
    "0007-blocks-noweb-off"
    ( nilOrgDoc
        [ CBlock
            Block
              { parentOid = nilOid,
                meta =
                  fromList
                    [ ("__anon_block_number", "1"),
                      ("__block_type", "src"),
                      ("__src_language", "sh"),
                      ("noweb", "off")
                    ],
                body =
                  [ BTokenString "<<foo>>\n\n<<quux\n>>\necho <<bar>> x y z"
                  ]
              }
        ]
        []
    )
    defaultOrgParserState
      { anonBlockNumber = 1
      }

  shouldParseWithState
    "0007-blocks-noweb"
    ( nilOrgDoc
        [ CBlock
            Block
              { parentOid = nilOid,
                meta =
                  fromList
                    [ ("__anon_block_number", "1"),
                      ("__block_type", "src"),
                      ("__src_language", "sh")
                    ],
                body =
                  [ BTokenLinkTarget
                      $ LinkTargetOid
                        LinkOid
                          { oid = nilOid,
                            name = "foo"
                          },
                    BTokenString "\n\n<<quux\n>>\necho ", --
                    BTokenLinkTarget
                      $ LinkTargetOid
                        LinkOid
                          { oid = nilOid,
                            name = "bar"
                          },
                    BTokenString " x y z"
                  ]
              }
        ]
        []
    )
    defaultOrgParserState
      { anonBlockNumber = 1
      }

  shouldParseWithState
    "0007-blocks-noweb-intraline"
    ( nilOrgDoc
        [ CBlock
            Block
              { parentOid = nilOid,
                meta =
                  fromList
                    [ ("__anon_block_number", "1"),
                      ("__block_type", "src"),
                      ("__src_language", "sh")
                    ],
                body =
                  [ BTokenString "(",
                    BTokenLinkTarget
                      $ LinkTargetOid
                        LinkOid
                          { oid = nilOid,
                            name = "foo"
                          },
                    BTokenString ") and \"",
                    BTokenLinkTarget
                      $ LinkTargetOid
                        LinkOid
                          { oid = nilOid,
                            name = "bar"
                          },
                    BTokenString "\" and <",
                    BTokenLinkTarget
                      $ LinkTargetOid
                        LinkOid
                          { oid = nilOid,
                            name = "ok"
                          },
                    BTokenString "> ",
                    BTokenLinkTarget
                      $ LinkTargetOid
                        LinkOid
                          { oid = nilOid,
                            name = "a->b"
                          }
                  ]
              }
        ]
        []
    )
    defaultOrgParserState
      { anonBlockNumber = 1
      }

  shouldParseWithState
    "0007-blocks-noweb-escape"
    ( nilOrgDoc
        [ CBlock
            Block
              { parentOid = nilOid,
                meta =
                  fromList
                    [ ("__anon_block_number", "1"),
                      ("__block_type", "src"),
                      ("__src_language", "c")
                    ],
                body =
                  [ BTokenString "return (a<<b)>>c;\nx @<<y>> ",
                    BTokenLinkTarget
                      $ LinkTargetOid
                        LinkOid
                          { oid = nilOid,
                            name = "foo"
                          }
                  ]
              }
        ]
        []
    )
    defaultOrgParserState
      { anonBlockNumber = 1
      }

  it "0007-blocks-noweb-space-before-end" $ do
    let bodies line =
          fmap
            (\doc -> [block.body | CBlock block <- doc.cells])
            . L.parseOrgDoc
            $ T.unlines [":PROPERTIES:", ":ID:       00000000-0000-0000-0000-000000000000", ":END:", "", "#+begin_src sh", line, "#+end_src"]
    forM_ ["cat <<EOF >>log", "<<x\t>>", "<< x >>"] $ \line ->
      bodies line `shouldBe` Right [[BTokenString line]]
    bodies "a <<x y>> b"
      `shouldBe` Right
        [ [ BTokenString "a ",
            BTokenLinkTarget $ LinkTargetOid LinkOid {oid = nilOid, name = "x y"},
            BTokenString " b"
          ]
        ]

  shouldFailWithMessage
    "0007-blocks-noweb-id-not-uuid"
    "ID \"0000000-0000-0000-0000-000000000001\" is not a UUID"
    20

  shouldFailWithMessage
    "0007-blocks-duplicate-names"
    "cell name \"foo\" is not unique"
    48

  shouldFailWithMessage
    "0007-blocks-repeated-name"
    "#+name: is given more than once"
    12

  it "0007-blocks-name-spaces" $ do
    let parse :: [Text] -> Either Text OrgDoc
        parse ls =
          L.parseOrgDoc
            . (nilOidOrgDocPrefix <>)
            $ T.unlines ls
        block :: Text -> [Text]
        block name = ["#+name: " <> name, "#+begin_src sh", "a", "#+end_src", ""]
        names :: Either Text [Maybe Text]
        names = fmap (\doc -> [M.lookup "name" b.meta | CBlock b <- doc.cells]) $ parse (block "x  \t y")
    names `shouldBe` Right [Just "x y"]
    parse (block "x y" <> block "x  y")
      `shouldSatisfy` either (T.isInfixOf "cell name \"x y\" is not unique") (const False)

  shouldFailWithMessage
    "0007-blocks-repeated-header"
    "the block header \":tangle\" is given more than once"
    36

  shouldFailWithMessage
    "0007-blocks-caption"
    "the \"#+caption:\" line above this block does nothing, because only a table or a figure uses it"
    32

  it "0007-keywords-unused-by-cell" $ do
    let parse lines = L.parseOrgDoc . (nilOidOrgDocPrefix <>) $ T.unlines lines
        failsWith :: Text -> Either Text b -> Bool
        failsWith message = either (T.isInfixOf message) (const False)
    parse ["#+caption: A note.", "#+begin_note", "a", "#+end_note"]
      `shouldSatisfy` failsWith "above this rich block does nothing, because only a table or a figure uses it"
    parse ["#+caption: An equation.", "\\begin{equation}", "x", "\\end{equation}"]
      `shouldSatisfy` failsWith "above this equation does nothing, because only a table or a figure uses it"
    parse ["#+width: 50%", "\\[", "x", "\\]"]
      `shouldSatisfy` failsWith "the \"#+width:\" line above this equation does nothing, because only a figure uses it"
    parse ["#+type: figure", "| a |"]
      `shouldSatisfy` failsWith "the \"#+type:\" line above this table does nothing, because only a figure uses it"
    parse ["#+caption: A table.", "#+attr_latex: :align c", "| a |"]
      `shouldSatisfy` isRight

  shouldFailWithMessage
    "0007-blocks-duplicate-tangle-paths"
    "tangle path \"some/path.sh\" is not unique"
    101

  shouldFailWithMessage
    "0007-blocks-duplicate-tangle-paths-anonymous"
    "tangle path \"some/path.sh\" is not unique"
    77

  shouldFailWithMessage
    "0007-blocks-headers-without-block"
    "the \"#+header:\" lines must be followed by a block (\"#+begin_...\")"
    31

  shouldFailWithMessage
    "0007-keywords-before-paragraph"
    "this comes after a \"#+name:\" line, but only a block, table, figure, or equation can come after one; the keywords of the document itself, such as \"#+title:\", go at its top"
    57

  it "0007-keywords-before-indented-cell" $ do
    forM_ ["#+name: foo", "#+header: :tangle x.txt", "#+caption: A table."] $ \keyword -> do
      L.parseOrgDoc (nilOidOrgDocPrefix <> T.unlines [keyword, "  #+begin_src txt", "  x", "  #+end_src"])
        `shouldSatisfy` either (T.isInfixOf "invalid indentation; the cell after these keywords must start where they start") (const False)
    L.parseOrgDoc (nilOidOrgDocPrefix <> T.unlines ["#+caption: A table.", "  | a |"])
      `shouldSatisfy` either (T.isInfixOf "invalid indentation; the cell after these keywords must start where they start") (const False)

  it "0007-keywords-before-empty-line" $ do
    forM_ [[""], ["# A comment."]] $ \gap ->
      forM_ [["#+name: foo"], ["#+header: :tangle x.txt"], ["#+name: foo", "#+header: :tangle x.txt"]] $ \keywords ->
        L.parseOrgDoc (nilOidOrgDocPrefix <> T.unlines (keywords <> gap <> ["#+begin_src txt", "x", "#+end_src"]))
          `shouldSatisfy` either (T.isInfixOf "the keywords of a cell must be right above it") (const False)
    L.parseOrgDoc (nilOidOrgDocPrefix <> T.unlines ["#+caption: A table.", "", "| a |"])
      `shouldSatisfy` either (T.isInfixOf "the keywords of a cell must be right above it") (const False)

  shouldFailWithMessage
    "0007-keywords-at-end"
    "the document ends after a \"#+title:\" line, but only a block, table, figure, or equation can come after one; the keywords of the document itself, such as \"#+title:\", go at its top"
    30

  shouldFailWithMessage
    "0007-blocks-never-closed"
    "a \"#+begin_src\" block that starts here is never closed: no line after it is \"#+end_src\""
    0

  shouldFailWithMessage
    "0010-standalone-math-never-closed"
    "a \"\\begin{equation}\" that starts here is never closed: no \"\\end{equation}\" comes after it"
    7

  shouldFailWithMessage
    "0010-latex-environment-in-prose"
    "Lilac does not support \"\\begin{align}\"; the only LaTeX environment it reads is \"\\begin{equation}\", so put others inside it or inside \"\\[ ... \\]\" (for example, \"\\begin{aligned}\" instead of \"\\begin{align}\")"
    1

  shouldFailWithMessage
    "0010-equation-after-paragraph"
    "a \"\\begin{equation}\" must start a line of its own, after an empty line"
    13

  shouldFailWithMessage
    "0007-blocks-header-unknown-key"
    "unknown block header \":tangel\"; the known headers are :collapsed, :hidden, :line-label, :noweb, :shebang, :tangle"
    11

  shouldFailWithMessage
    "0007-blocks-header-bad-value"
    "the value of block header \":noweb\" must be one of on, off, not \"no\""
    17

  shouldFailWithMessage
    "0007-blocks-header-several-per-line"
    "only one header may be given per \"#+header:\" line"
    18

  shouldFailWithMessage
    "0007-blocks-header-shebang-without-hash-bang"
    "the value of block header \":shebang\" must start with \"#!\", as in \"#!/bin/sh\", not \"/bin/sh\""
    44

  shouldFailWithMessage
    "0007-blocks-header-no-value"
    "the block header \":tangle\" needs a value"
    11

  it "0007-blocks-header-spaces" $ do
    let block :: [Text]
        block = ["#+begin_src sh", "a", "#+end_src"]
        parse headers = L.parseOrgDoc . (nilOidOrgDocPrefix <>) . T.unlines $ headers <> block
    parse ["#+header: :tangle  foo.txt ", "#+header: :collapsed true\t"]
      `shouldBe` parse ["#+header: :tangle foo.txt", "#+header: :collapsed true"]

  shouldFailWithMessage
    "0007-blocks-header-shebang-without-tangle"
    "the \":shebang\" header needs a \":tangle\" header too, because only a tangled file gets a shebang line"
    12

  shouldFailWithMessage
    "0007-blocks-header-tangle-example"
    "the \":tangle\" header only works on a \"#+begin_src\" block, and this is a \"#+begin_example\" block"
    12

  it "0007-blocks-headers-before-rich-block" $ do
    L.parseOrgDoc (nilOidOrgDocPrefix <> T.unlines ["#+header: :collapsed true", "#+begin_Note", "x", "#+end_note"])
      `shouldSatisfy` either (T.isInfixOf "a rich block such as \"#+begin_note\" can't have \"#+header:\" lines") (const False)

  shouldFailWithMessage
    "0007-blocks-duplicate-tangle-paths-normalized"
    "tangle path \"some/path.sh\" is not unique"
    101

  shouldFailWithMessage
    "0007-blocks-duplicate-tangle-paths-dot-dot"
    "tangle path \"some/path.sh\" is not unique"
    101

  shouldFailWithMessage
    "0007-blocks-tangle-path-no-file"
    "tangle path \"some/..\" does not name a file"
    18

  shouldFailWithMessage
    "0007-blocks-tangle-path-trailing-slash"
    "tangle path \"sub/\" does not name a file"
    18

  shouldFailWithMessage
    "0007-blocks-tangle-path-no"
    "\":tangle no\" would write the block to a file named \"no\", but Orgmode reads it as \"don't tangle this block\"; to not tangle a block, leave out its \":tangle\" header, and for a file named \"no\", write \":tangle ./no\""
    18

  shouldFailWithMessage
    "0007-blocks-tangle-path-yes"
    "\":tangle yes\" would write the block to a file named \"yes\", but Orgmode reads it as \"tangle to a file named after the Org file\"; give the path of the file, as in \":tangle foo.sh\", and for a file named \"yes\", write \":tangle ./yes\""
    18

  shouldFailWithMessage
    "0007-blocks-tangle-path-quotes"
    "tangle path \"\\\"my file.txt\\\"\" would keep its quotes as part of the name of the file; leave them out, because the path is the rest of the line, and may have spaces in it"
    18

  shouldFailWithMessage
    "0007-blocks-tangle-path-tilde"
    "tangle path \"~/.bashrc\" starts with \"~\", which Orgmode reads as the home directory, but Lilac would make a directory named \"~\"; a tangle path is always relative to the --out-dir of \"lilac tangle\""
    18

  it "0007-blocks-tangle-path-dot-no" $ do
    input <- LU.readFrom "test/Lilac/ParseSpec/" "0007-blocks-tangle-path-dot-no"
    let tanglePaths :: OrgDoc -> [Text]
        tanglePaths doc = [path | CBlock b <- doc.cells, Just path <- [M.lookup "tangle" b.meta]]
    fmap tanglePaths (L.parseOrgDoc $ nilOidOrgDocPrefix <> input) `shouldBe` Right ["no"]

  shouldFailWithMessage
    "0007-blocks-tangle-path-parent"
    "tangle path \"a/../../x.txt\" must stay inside the directory that it is tangled into, so it cannot be absolute or go up with \"..\""
    18

  shouldFailWithMessage
    "0007-blocks-tangle-path-absolute"
    "tangle path \"/tmp/x.txt\" must stay inside the directory that it is tangled into, so it cannot be absolute or go up with \"..\""
    18

  shouldParseWithState
    "0007-blocks-special-commas"
    ( nilOrgDoc
        [ CBlock
            Block
              { parentOid = nilOid,
                meta =
                  fromList
                    [ ("__anon_block_number", "1"),
                      ("__block_type", "src"),
                      ("__src_language", "sh")
                    ],
                body =
                  [ BTokenString
                      . T.stripEnd
                      $ T.unlines
                        [ "Special commas get removed:",
                          "*",
                          "#+",
                          ",*",
                          ",#+",
                          "Special commas may have leading whitespace:",
                          " *",
                          "The rest of the line may have commas of its own:",
                          "* a, b",
                          "#+foo: a, b",
                          "Non-special commas stay put:",
                          ",",
                          ",.",
                          ", x",
                          "a, * b"
                        ]
                  ]
              }
        ]
        []
    )
    defaultOrgParserState
      { anonBlockNumber = 1
      }

  shouldFailWithError
    "0007-blocks-no-name-with-opening-parenthesis"
    (utoks "(" <> etoks " ")
    8

  shouldParseWithState
    "0007-blocks-non-rich"
    ( nilOrgDoc
        [ CBlock
            Block
              { parentOid = nilOid,
                meta =
                  fromList
                    [ ("__block_type", "src"),
                      ("__src_language", "sh"),
                      ("name", "src block")
                    ],
                body = [BTokenString "foo"]
              },
          CBlock
            Block
              { parentOid = nilOid,
                meta =
                  fromList
                    [ ("__block_type", "example"),
                      ("name", "example block")
                    ],
                body = [BTokenString "bar"]
              },
          CBlock
            Block
              { parentOid = nilOid,
                meta =
                  fromList
                    [ ("__block_type", "export"),
                      ("__src_language", "html"),
                      ("name", "export block")
                    ],
                body = [BTokenString "baz"]
              },
          CBlock
            Block
              { parentOid = nilOid,
                meta =
                  fromList
                    [ ("__block_type", "verse"),
                      ("name", "verse")
                    ],
                body = [BTokenString "quux"]
              }
        ]
        []
    )
    defaultOrgParserState
      { cellNames =
          Set.fromList
            [ "src block",
              "example block",
              "export block",
              "verse"
            ]
      }

  shouldFailWithMessage
    "0008-indentation-comment"
    "invalid indentation"
    1

  shouldFailWithMessage
    "0008-indentation-headings"
    "a heading cannot have spaces before its \"*\", and Lilac only takes \"-\" as the bullet of an unordered list"
    1

  shouldFailWithMessage
    "0008-indentation-paragraph"
    "invalid indentation"
    1

  shouldParseWith
    "0009-list-content-simple"
    $ nilOrgDoc
      [ CListItem
          [ LOrderedStart,
            LItemStart
          ],
        plainParagraph "First paragraph.",
        plainParagraph "Second paragraph.",
        CListItem
          [ LItemEnd,
            LItemStart
          ],
        plainParagraph "Another paragraph.",
        CListItem
          [ LItemEnd,
            LOrderedEnd
          ]
      ]
      []

  it "0009-list-two-empty-lines" $ do
    let parse = L.parseOrgDoc . (nilOidOrgDocPrefix <>) . T.unlines
        message :: Text
        message = "two empty lines in a row end a list in Orgmode"
    forM_
      [ ["  1) a", "", "", "  2) b"],
        ["  - a", "", "    more", "", "", "    more"],
        ["  - a", "", "    # A comment.", "", "", "  - b"],
        ["  - a", "", "", "# A comment.", "  - b"],
        ["  - a", "", "", "# A comment.", "", "  - b"]
      ]
      $ \ls -> parse ls `shouldSatisfy` either (T.isInfixOf message) (const False)
    forM_
      [ ["  - a", "", "  - b"],
        ["  - a", "", "", "Not in the list."]
      ]
      $ \ls -> parse ls `shouldSatisfy` isRight

  shouldParseWith
    "0009-list-indentation-nested-with-text"
    $ nilOrgDoc
      [ plainParagraph "Foo.",
        CListItem
          [ LOrderedStart, ---- Start outer ordered list.
            LItemStart -------- Start outer "1)".
          ],
        plainParagraph "one",
        CListItem
          [ LUnorderedStart, -- Start inner bullets under "1)".
            LItemStart -------- Inner bullet start.
          ],
        plainParagraph "a",
        CListItem
          [ LItemEnd, --------- Inner bullet end.
            LItemStart -------- Inner bullet start.
          ],
        plainParagraph "b",
        CListItem
          [ LItemEnd, --------- Inner bullet end.
            LUnorderedEnd, ---- End of inner bullets under "1)".
            LItemEnd, --------- End of outer "1)".
            LItemStart -------- Start of outer "2)".
          ],
        plainParagraph "two",
        CListItem
          [ LOrderedStart, ---- Start of nested ordered list.
            LItemStart -------- Start of nested "1)".
          ],
        plainParagraph "two-point-one",
        plainParagraph "hello",
        CListItem
          [ LUnorderedStart, -- Start deeply nested bullets.
            LItemStart -------- Deeply nested bullet start.
          ],
        plainParagraph "X",
        CListItem
          [ LItemEnd, --------- Deeply nested bullet end.
            LUnorderedEnd, ---- End of deeply nested bullets.
            LItemEnd, --------- End of nested "1)".
            LOrderedEnd, ------ End of nested ordered list.
            LItemEnd, --------- End of outer "2)".
            LItemStart -------- Start of outer "3)".
          ],
        plainParagraph "three",
        CListItem
          [ LItemEnd, --------- End of outer "3)".
            LOrderedEnd ------- End outer ordered list.
          ],
        plainParagraph "Bar."
      ]
      []

  shouldParseWith
    "0009-list-indentation-nested"
    $ nilOrgDoc
      [ CListItem
          [ LOrderedStart, ---- Start outer ordered list.
            LItemStart -------- Start outer "1)".
          ],
        CListItem
          [ LUnorderedStart, -- Start inner bullets under "1)".
            LItemStart -------- Inner bullet start.
          ],
        CListItem
          [ LItemEnd, --------- Inner bullet end.
            LItemStart -------- Inner bullet start.
          ],
        CListItem
          [ LItemEnd, --------- Inner bullet end.
            LUnorderedEnd, ---- End of inner bullets under "1)".
            LItemEnd, --------- End of outer "1)".
            LItemStart -------- Start of outer "2)".
          ],
        CListItem
          [ LOrderedStart, ---- Start of nested ordered list.
            LItemStart -------- Start of nested "1)".
          ],
        CListItem
          [ LUnorderedStart, -- Start deeply nested bullets.
            LItemStart -------- Deeply nested bullet start.
          ],
        CListItem
          [ LItemEnd, --------- Deeply nested bullet end.
            LUnorderedEnd, ---- End of deeply nested bullets.
            LItemEnd, --------- End of nested "1)".
            LOrderedEnd, ------ End of nested ordered list.
            LItemEnd, --------- End of outer "2)".
            LItemStart -------- Start of outer "3)".
          ],
        CListItem
          [ LItemEnd, --------- End of outer "3)".
            LOrderedEnd ------- End outer ordered list.
          ]
      ]
      []

  shouldFailWithMessage
    "0009-list-nesting-max"
    "max nesting depth exceeded: cannot have more than 3 levels of list items"
    49

  shouldFailWithMessage
    "0009-list-nesting-max-8"
    "max nesting depth exceeded: cannot have more than 8 levels of list items"
    228

  shouldParseWith
    "0009-list-indentation-no-indent"
    $ nilOrgDoc
      [ plainParagraph "1)",
        plainParagraph "2)"
      ]
      []

  shouldParseWith
    "0009-list-indentation-proper-indent"
    $ nilOrgDoc
      [ CListItem
          [ LOrderedStart,
            LItemStart
          ],
        CListItem
          [ LItemEnd,
            LItemStart
          ],
        CListItem
          [ LItemEnd,
            LOrderedEnd
          ]
      ]
      []

  shouldFailWithMessage
    "0009-list-indentation-top-level-too-deep"
    "top-level list items must have exactly 2 spaces of indentation"
    5

  shouldFailWithMessage
    "0009-list-items-need-blank-line-separator"
    "a list item needs an empty line before it"
    12

  it "0009-list-items-counter" $ do
    let parse :: [Text] -> Either Text OrgDoc
        parse ls = L.parseOrgDoc $ T.unlines (nilOidOrgDocPrefix : ls)
        message :: Text
        message = "Lilac numbers the items of an ordered list from 1, so a counter such as \"[@5]\" is not supported"
    parse ["  1) [@5] five"] `shouldSatisfy` either (T.isInfixOf message) (const False)
    parse ["  1) one", "", "  2) [@c] see"] `shouldSatisfy` either (T.isInfixOf message) (const False)
    parse ["  - [@5] five"] `shouldSatisfy` isRight
    parse ["  1) [@ five]"] `shouldSatisfy` isRight

  shouldFailWithMessage
    "0009-lists-cannot-be-mixed-on-their-own-ordered"
    "expected ORDERED list item at this level"
    25

  shouldFailWithMessage
    "0009-lists-cannot-be-mixed-on-their-own"
    "expected UNORDERED list item at this level"
    23

  shouldFailWithMessage
    "0009-lists-prohibited"
    "lists prohibited because lilac_maxListLevel < 0"
    29

  shouldFailWithMessage
    "0009-lists-require-precise-indentation"
    "list item: invalid indentation"
    15

  shouldFailWithMessage
    "0009-lists-plus-bullet"
    "Lilac only takes \"-\" as the bullet of an unordered list, not \"+\""
    2

  shouldFailWithMessage
    "0009-ordered-lists-require-increment"
    "expected incremented list head 2 but got 1"
    13

  shouldFailWithMessage
    "0009-ordered-lists-start-from-1"
    "starting list head number must be 1; got 20"
    19

  shouldFailWithMessage
    "0009-ordered-list-head-needs-parenthesis"
    "Lilac only takes \"1)\" as the bullet of an ordered list, not \"1.\""
    3

  shouldFailWithMessage
    "0009-list-head-two-spaces"
    "only one space can come after the bullet of a list item"
    4

  shouldFailWithMessage
    "0009-ordered-list-head-cannot-use-letters"
    "invalid indentation"
    2

  shouldParseWith
    "0009-paragraph-can-close-deeper-levels"
    $ nilOrgDoc
      [ CListItem
          [ LOrderedStart,
            LItemStart
          ],
        plainParagraph "One",
        plainParagraph "Two x",
        CListItem
          [ LUnorderedStart,
            LItemStart
          ],
        plainParagraph "Bar",
        CListItem
          [ LUnorderedStart,
            LItemStart
          ],
        plainParagraph "Baz",
        CListItem
          [ LItemEnd,
            LUnorderedEnd,
            LItemEnd,
            LUnorderedEnd
          ],
        plainParagraph "Three a b c",
        CListItem
          [ LItemEnd,
            LOrderedEnd
          ],
        plainParagraph "Four"
      ]
      []

  shouldParseWith
    "0009-paragraph-can-separate-mixed-lists"
    $ nilOrgDoc
      [ CListItem
          [ LOrderedStart,
            LItemStart
          ],
        plainParagraph "One",
        CListItem
          [ LUnorderedStart,
            LItemStart
          ],
        plainParagraph "Bar",
        CListItem
          [ LUnorderedStart,
            LItemStart
          ],
        plainParagraph "Baz",
        CListItem
          [ LItemEnd,
            LUnorderedEnd,
            LItemEnd,
            LUnorderedEnd
          ],
        plainParagraph "Two",
        CListItem
          [ LOrderedStart,
            LItemStart
          ],
        plainParagraph "a",
        CListItem
          [ LItemEnd,
            LItemStart
          ],
        plainParagraph "b",
        CListItem
          [ LItemEnd,
            LOrderedEnd
          ],
        plainParagraph "Three",
        CListItem
          [ LItemEnd,
            LOrderedEnd
          ],
        plainParagraph "Four"
      ]
      []

  shouldParseWithState
    "0010-standalone-math-fragments"
    ( nilOrgDoc
        [ CMathFragment
            MathFragment
              { parentOid = nilOid,
                meta =
                  fromList
                    [ ("__equation_number", "1")
                    ],
                body = "1 + 1 = 2"
              },
          CMathFragment
            MathFragment
              { parentOid = nilOid,
                meta =
                  fromList
                    [ ("__equation_number", "2")
                    ],
                body = "1 + 1 = 2"
              },
          CMathFragment
            MathFragment
              { parentOid = nilOid,
                meta =
                  fromList
                    [ ("__equation_anon_number", "1")
                    ],
                body = "2 + 2 = 4"
              },
          CMathFragment
            MathFragment
              { parentOid = nilOid,
                meta =
                  fromList
                    [ ("name", "eq:x")
                    ],
                body = "2 + 2 = 4"
              },
          CMathFragment
            MathFragment
              { parentOid = nilOid,
                meta =
                  fromList
                    [ ("__equation_number", "3"),
                      ("name", "eq:y")
                    ],
                body = "1 + 1 = 2"
              }
        ]
        []
    )
    defaultOrgParserState
      { equationNumber = 3,
        anonEquationNumber = 1,
        cellNames =
          Set.fromList
            [ "eq:x",
              "eq:y"
            ]
      }

  shouldParseWithState
    "0010-standalone-math-inside-lists"
    ( nilOrgDoc
        [ CListItem
            [ LOrderedStart,
              LItemStart
            ],
          CParagraph $ Prose [ptext "foo" []],
          CMathFragment
            MathFragment
              { parentOid = nilOid,
                meta =
                  fromList
                    [ ("name", "eq:x")
                    ],
                body = "2 + 2 = 4"
              },
          CMathFragment
            MathFragment
              { parentOid = nilOid,
                meta =
                  fromList
                    [ ("__equation_number", "1"),
                      ("name", "eq:y")
                    ],
                body = "1 + 1 = 2"
              },
          CListItem
            [ LItemEnd,
              LOrderedEnd
            ]
        ]
        []
    )
    defaultOrgParserState
      { equationNumber = 1,
        cellNames =
          Set.fromList
            [ "eq:x",
              "eq:y"
            ]
      }

  shouldParseWithState
    "0010-inline-math"
    ( nilOrgDoc
        [ CParagraph
            $ Prose
              [ PTokenMathFragment
                  MathFragment
                    { parentOid = nilOid,
                      meta = fromList [],
                      body = "1 + 1"
                    },
                ptext " is the same as " [],
                PTokenMathFragment
                  MathFragment
                    { parentOid = nilOid,
                      meta = fromList [],
                      body = "2"
                    },
                ptext ", better known as " [],
                PTokenMathFragment
                  MathFragment
                    { parentOid = nilOid,
                      meta = fromList [],
                      body = "1 + 1 = 2"
                    },
                ptext "." []
              ]
        ]
        []
    )
    defaultOrgParserState

  shouldFailWithMessage
    "0010-inline-math-never-closed"
    "this \"\\(\" starts inline math that is not closed by a \"\\)\" in the same paragraph, heading, or table cell"
    6

  shouldFailWithMessage
    "0010-inline-math-heading"
    "this \"\\(\" starts inline math that is not closed by a \"\\)\" in the same paragraph, heading, or table cell"
    10

  shouldParseWith
    "0010-inline-math-lines"
    $ nilOrgDoc
      [ CParagraph
          $ Prose
            [ ptext "One " [],
              PTokenMathFragment
                MathFragment
                  { parentOid = nilOid,
                    meta = fromList [],
                    body = "1 + 1"
                  },
              ptext " two." []
            ]
      ]
      []

  shouldParseWithState
    "0011-figures-and-blocks"
    ( nilOrgDoc
        [ CBlock
            Block
              { parentOid = nilOid,
                meta =
                  fromList
                    [ ("__block_type", "src"),
                      ("__src_language", "haskell"),
                      ("name", "f:f"),
                      ("collapsed", "true")
                    ],
                body = [BTokenString "f = 1 + 1"]
              },
          CFigure
            Figure
              { parentOid = nilOid,
                meta =
                  fromList
                    [ ("__figure_number", "1"),
                      ("width", "100%"),
                      ("name", "fig:hello"),
                      ("caption", "=hello=")
                    ],
                caption =
                  Prose
                    [ ptext "hello" [Verbatim]
                    ],
                link =
                  Link
                    { target = LinkTargetFilePath "image/hello.png",
                      name = [stext "image/hello.png" []]
                    }
              },
          CBlock
            Block
              { parentOid = nilOid,
                meta =
                  fromList
                    [ ("__block_type", "src"),
                      ("__src_language", "haskell"),
                      ("name", "f:g"),
                      ("noweb", "off")
                    ],
                body = [BTokenString "g x = x + 1"]
              },
          CFigure
            Figure
              { parentOid = nilOid,
                meta =
                  fromList
                    [ ("__figure_number", "2")
                    ],
                caption = Prose [],
                link =
                  Link
                    { target = LinkTargetFilePath "image/world.png",
                      name = [stext "image/world.png" []]
                    }
              },
          CListItem
            [ LUnorderedStart,
              LItemStart
            ],
          CParagraph
            $ Prose
              [ PTokenLink
                  Link
                    { target = LinkTargetFilePath "not-figure",
                      name = [stext "not-figure" []]
                    }
                  3
              ],
          CListItem
            [ LItemEnd,
              LUnorderedEnd
            ],
          CParagraph
            $ Prose
              [ PTokenLink
                  Link
                    { target = LinkTargetFilePath "not-a-figure-2",
                      name = [stext "not-a-figure-2" []]
                    }
                  4
              ],
          CParagraph
            $ Prose
              [ PTokenLink
                  Link
                    { target =
                        LinkTargetOid
                          LinkOid
                            { oid = nilOid,
                              name = "not a figure"
                            },
                      name = [stext "not a figure" []]
                    }
                  5
              ],
          CFigure
            Figure
              { parentOid = nilOid,
                meta =
                  fromList
                    [ ("__figure_number", "3")
                    ],
                caption = Prose [],
                link =
                  Link
                    { target = LinkTargetFilePath "foo.png",
                      name = [stext "foo.png" []]
                    }
              }
        ]
        [PseudoEdge (LCI 8, LinkOid {oid = fromWords 0 0, name = "not a figure"})]
    )
    defaultOrgParserState
      { cellNames =
          Set.fromList
            [ "f:f",
              "f:g",
              "fig:hello"
            ],
        figureNumber = 3
      }

  shouldFailWithMessage
    "0011-figures-no-type"
    "a figure needs a \"#+type: figure\" line above its image, along with its other lines such as \"#+caption:\""
    22

  it "0011-figures-size" $ do
    let parse :: Text -> Text -> Either Text OrgDoc
        parse key value =
          L.parseOrgDoc
            . (nilOidOrgDocPrefix <>)
            $ T.unlines ["#+type: figure", "#+" <> key <> ": " <> value, "[[file:a.png]]"]
    forM_ ["40", "50%", "3em", "2.5REM", ".5in", "0"] $ \value -> do
      parse "width" value `shouldSatisfy` isRight
      parse "height" value `shouldSatisfy` isRight
    forM_ ["abc", "50% x", "-5px", "5.", "1.2.3", "%", "40 px"] $ \value ->
      parse "width" value
        `shouldSatisfy` either (T.isInfixOf "the \"#+width:\" of a figure has to be a number of pixels, such as 40, or a CSS length, such as 50% or 3em") (const False)
    parse "height" "abc"
      `shouldBe` Left
        ( T.unlines
            [ "6:11:",
              "  |",
              "6 | #+height: abc",
              "  |           ^",
              "the \"#+height:\" of a figure has to be a number of pixels, such as 40, or a CSS length, such as 50% or 3em"
            ]
        )

  it "0011-figures-image" $ do
    let parse :: Text -> Either Text OrgDoc
        parse line =
          L.parseOrgDoc
            . (nilOidOrgDocPrefix <>)
            $ T.unlines ["#+type: figure", line]
    forM_ ["[[file:a.png]]", "[[file:a.b/c.SVG]]", "[[file:a.jpeg]]", "[[file:a.webp]]"] $ \line ->
      parse line `shouldSatisfy` isRight
    forM_ ["[[file:a.pdf]]", "[[file:png]]", "[[file:a.png/b]]", "[[file:image.png.txt]]"] $ \line ->
      parse line
        `shouldSatisfy` either (T.isInfixOf "a figure needs an image that browsers can show") (const False)
    parse "[[file:a.png][An image]]"
      `shouldBe` Left
        ( T.unlines
            [ "6:1:",
              "  |",
              "6 | [[file:a.png][An image]]",
              "  | ^",
              "the link of a figure can't have a description, because Orgmode shows such a link as its description and not as an image; put the text in \"#+caption:\" instead"
            ]
        )

  shouldParseWithState
    "0012-tables-and-prose"
    ( nilOrgDoc
        [ CTable
            Table
              { parentOid = nilOid,
                meta =
                  fromList
                    [ ("name", "tbl:famous-eqs"),
                      ( "caption",
                        "*Bold*. [[tbl:famous-eqs][A self-link]]. \\(E = mc^2\\)"
                      ),
                      ("__table_number", "1")
                    ],
                caption =
                  Prose
                    [ ptext "Bold" [Bold],
                      ptext ". " [],
                      PTokenLink
                        Link
                          { name =
                              [ stext "A" [],
                                stext " " [],
                                stext "self-link" []
                              ],
                            target =
                              LinkTargetOid
                                LinkOid {oid = nilOid, name = "tbl:famous-eqs"}
                          }
                        1,
                      ptext ". " [],
                      PTokenMathFragment
                        MathFragment
                          { parentOid = nilOid,
                            meta = fromList [],
                            body = "E = mc^2"
                          }
                    ],
                textAlign = mempty,
                grid =
                  fromList
                    [ ( (1, 1),
                        Prose [ptext "Name" []]
                      ),
                      ( (1, 2),
                        Prose [ptext "Equation" []]
                      ),
                      ( (1, 3),
                        Prose [ptext "Link" []]
                      ),
                      ( (2, 1),
                        L.tableHorizontalLine
                      ),
                      ( (3, 1),
                        Prose [ptext "Pythagoras | Foo" []]
                      ),
                      ( (3, 2),
                        Prose
                          [ PTokenMathFragment
                              MathFragment
                                { parentOid = nilOid,
                                  meta = fromList [],
                                  body = "a^2 + b^2 = c^2"
                                }
                          ]
                      ),
                      ( (3, 3),
                        Prose
                          [ PTokenLink
                              Link
                                { target =
                                    LinkTargetURI
                                      N.URI
                                        { N.uriScheme = "https:",
                                          N.uriAuthority =
                                            Just
                                              N.URIAuth
                                                { N.uriUserInfo = "",
                                                  N.uriRegName = "wiki",
                                                  N.uriPort = ""
                                                },
                                          N.uriPath = "/x",
                                          N.uriQuery = "",
                                          N.uriFragment = ""
                                        },
                                  name = [stext "Wiki" []]
                                }
                              2
                          ]
                      ),
                      ( (4, 1),
                        Prose
                          [ ptext "Albert " [],
                            ptext "Einstein" [Bold]
                          ]
                      ),
                      ( (4, 2),
                        Prose
                          [ PTokenMathFragment
                              MathFragment
                                { parentOid = nilOid,
                                  meta = fromList [],
                                  body = "E = mc^2"
                                }
                          ]
                      ),
                      ( (4, 3),
                        Prose
                          [ PTokenLink
                              Link
                                { target =
                                    LinkTargetURI
                                      N.URI
                                        { N.uriScheme = "https:",
                                          N.uriAuthority =
                                            Just
                                              N.URIAuth
                                                { N.uriUserInfo = "",
                                                  N.uriRegName = "wiki",
                                                  N.uriPort = ""
                                                },
                                          N.uriPath = "/y",
                                          N.uriQuery = "",
                                          N.uriFragment = ""
                                        },
                                  name = [stext "Wiki" []]
                                }
                              3
                          ]
                      ),
                      ((5, 1), Prose [ptext "Unknown" []]),
                      ((5, 2), Prose []),
                      ((5, 3), Prose []),
                      ((6, 1), Prose [ptext "_" []]),
                      ((6, 2), Prose [ptext "*" []]),
                      ((6, 3), Prose [ptext "/" []])
                    ]
              }
        ]
        [ PseudoEdge (LCI 0, LinkOid {oid = fromWords 0 0, name = "tbl:famous-eqs"})
        ]
    )
    defaultOrgParserState
      { cellNames =
          Set.fromList
            [ "tbl:famous-eqs"
            ],
        tableNumber = 1
      }

  shouldFailWithMessage
    "0012-table-on-list-head-line"
    "a table cannot be on the same line as a list item head"
    4

  it "0012-tables-caption-error" $ do
    forM_ [["| a |"], ["#+type: figure", "[[file:a.png]]"]] $ \cell -> do
      let result =
            L.parseOrgDoc
              . T.unlines
              $ [":PROPERTIES:", ":ID:       00000000-0000-0000-0000-000000000000", ":END:", ""]
              <> ["#+caption:  A *bold"]
              <> cell
      result `shouldSatisfy` either (T.isPrefixOf "5:15:") (const False)
      result `shouldSatisfy` either (T.isInfixOf "this \"*\" turns on a style") (const False)

  shouldFailWithMessage
    "0012-tables-cookie-among-text"
    "a row with a cookie, such as \"<r>\" or \"<10>\", can only have other cookies and empty cells, as in Orgmode"
    16

  shouldParseWithState
    "0012-tables-inside-lists"
    ( nilOrgDoc
        [ CListItem
            [ LOrderedStart,
              LItemStart
            ],
          CParagraph $ Prose [ptext "foo" []],
          CTable
            Table
              { parentOid = nilOid,
                meta =
                  fromList
                    [ ("name", "tbl:famous-equations"),
                      ("bar", "baz"),
                      ("__table_number", "1")
                    ],
                caption = Prose [],
                textAlign = mempty,
                grid =
                  fromList
                    [ ( (1, 1),
                        Prose [ptext "Name" []]
                      ),
                      ( (1, 2),
                        Prose [ptext "Equation" []]
                      ),
                      ( (1, 3),
                        Prose [ptext "Link" []]
                      ),
                      ( (2, 1),
                        L.tableHorizontalLine
                      ),
                      ( (3, 1),
                        Prose [ptext "Pythagoras | Foo" []]
                      ),
                      ( (3, 2),
                        Prose
                          [ PTokenMathFragment
                              MathFragment
                                { parentOid = nilOid,
                                  meta = fromList [],
                                  body = "a^2 + b^2 = c^2"
                                }
                          ]
                      ),
                      ( (3, 3),
                        Prose
                          [ PTokenLink
                              Link
                                { target =
                                    LinkTargetURI
                                      N.URI
                                        { N.uriScheme = "https:",
                                          N.uriAuthority =
                                            Just
                                              N.URIAuth
                                                { N.uriUserInfo = "",
                                                  N.uriRegName = "wiki",
                                                  N.uriPort = ""
                                                },
                                          N.uriPath = "/x",
                                          N.uriQuery = "",
                                          N.uriFragment = ""
                                        },
                                  name = [stext "Wiki" []]
                                }
                              1
                          ]
                      ),
                      ( (4, 1),
                        Prose
                          [ ptext "Albert " [],
                            ptext "Einstein" [Bold]
                          ]
                      ),
                      ( (4, 2),
                        Prose
                          [ PTokenMathFragment
                              MathFragment
                                { parentOid = nilOid,
                                  meta = fromList [],
                                  body = "E = mc^2"
                                }
                          ]
                      ),
                      ( (4, 3),
                        Prose
                          [ PTokenLink
                              Link
                                { target =
                                    LinkTargetURI
                                      N.URI
                                        { N.uriScheme = "https:",
                                          N.uriAuthority =
                                            Just
                                              N.URIAuth
                                                { N.uriUserInfo = "",
                                                  N.uriRegName = "wiki",
                                                  N.uriPort = ""
                                                },
                                          N.uriPath = "/y",
                                          N.uriQuery = "",
                                          N.uriFragment = ""
                                        },
                                  name = [stext "Wiki" []]
                                }
                              2
                          ]
                      )
                    ]
              },
          CListItem
            [ LItemEnd,
              LOrderedEnd
            ]
        ]
        []
    )
    defaultOrgParserState
      { cellNames =
          Set.fromList
            [ "tbl:famous-equations"
            ],
        tableNumber = 1
      }

  shouldParseWithState
    "0012-non-marking-char"
    ( nilOrgDoc
        [ CParagraph
            $ Prose
              [ ptext "#not a comment" []
              ],
          CTable
            Table
              { parentOid = nilOid,
                meta =
                  fromList
                    [ ("__table_number", "1")
                    ],
                caption = Prose [],
                textAlign = mempty,
                grid =
                  fromList
                    [ ( (1, 1),
                        Prose [ptext "foo" []]
                      ),
                      ( (1, 2),
                        Prose [ptext "bar" []]
                      ),
                      ( (2, 1),
                        L.tableHorizontalLine
                      ),
                      ( (3, 1),
                        Prose [ptext "#not a comment" []]
                      ),
                      ( (3, 2),
                        Prose [ptext "#not-a-comment" []]
                      )
                    ]
              }
        ]
        []
    )
    defaultOrgParserState
      { tableNumber = 1
      }

  shouldParseWithState
    "0012-text-alignment-marker"
    ( nilOrgDoc
        [ CTable
            Table
              { parentOid = nilOid,
                meta =
                  fromList
                    [ ("__table_number", "1")
                    ],
                caption = Prose [],
                textAlign =
                  fromList
                    [ ( 1,
                        TextAlignLeft
                      ),
                      ( 2,
                        TextAlignCenter
                      ),
                      ( 3,
                        TextAlignRight
                      )
                    ],
                grid =
                  fromList
                    [ ( (1, 1),
                        Prose [ptext "foo" []]
                      ),
                      ( (1, 2),
                        Prose [ptext "bar" []]
                      ),
                      ( (1, 3),
                        Prose [ptext "baz" []]
                      ),
                      ( (2, 1),
                        L.tableHorizontalLine
                      ),
                      ( (3, 1),
                        Prose [ptext "text-align-l\NUL" []]
                      ),
                      ( (3, 2),
                        Prose [ptext "text-align-c\NUL" []]
                      ),
                      ( (3, 3),
                        Prose [ptext "text-align-r\NUL" []]
                      ),
                      ( (4, 1),
                        Prose [ptext "left-aligned" []]
                      ),
                      ( (4, 2),
                        Prose [ptext "centered" []]
                      ),
                      ( (4, 3),
                        Prose [ptext "right-aligned" []]
                      ),
                      ( (5, 1),
                        Prose [ptext "..." []]
                      ),
                      ( (5, 2),
                        Prose [ptext "..." []]
                      ),
                      ( (5, 3),
                        Prose [ptext "..." []]
                      )
                    ]
              }
        ]
        []
    )
    defaultOrgParserState
      { tableNumber = 1
      }

  shouldFailWithMessage
    "0012-tables-style-across-cells"
    "this \"*\" turns on a style that is not turned off again; write \"\\*\" for a plain \"*\""
    4

  shouldFailWithMessage
    "0012-tables-code-across-cells"
    "this \"~\" turns on a style that is not turned off again; write \"\\~\" for a plain \"~\""
    4

  shouldParseWithState
    "0012-tables-code-vert"
    ( nilOrgDoc
        [ CTable
            Table
              { parentOid = nilOid,
                meta = fromList [("__table_number", "1")],
                caption = Prose [],
                textAlign = mempty,
                grid =
                  fromList
                    [ ((1, 1), Prose [ptext "a|b" [Code]]),
                      ((1, 2), Prose [ptext "c|d" [Verbatim]])
                    ]
              },
          CParagraph $ Prose [ptext "e\\vert{}f" [Code]]
        ]
        []
    )
    defaultOrgParserState
      { tableNumber = 1
      }

  shouldParseWithState
    "0012-tables-pipe-after-word"
    ( nilOrgDoc
        [ CTable
            Table
              { parentOid = nilOid,
                meta = fromList [("__table_number", "1")],
                caption = Prose [],
                textAlign = mempty,
                grid =
                  fromList
                    [ ((1, 1), Prose [ptext "a" []]),
                      ((1, 2), Prose [ptext "b/c" []]),
                      ((1, 3), Prose [ptext "d" []]),
                      ((2, 1), Prose [ptext "e" []]),
                      ((2, 2), Prose [ptext "f" []]),
                      ((2, 3), Prose [])
                    ]
              }
        ]
        []
    )
    defaultOrgParserState
      { tableNumber = 1
      }

  shouldFailWithMessage
    "0012-tables-no-pipe-at-end"
    "a table row needs a \"|\" at its end, after its last cell"
    7

  shouldFailWithMessage
    "0013-footnotes-broken-link"
    "broken footnote links: \"hello\""
    10

  it "0013-footnotes-cell-after-definition" $ do
    let parse = L.parseOrgDoc . (nilOidOrgDocPrefix <>) . T.unlines
        message :: Text
        message = "in Orgmode, this would be part of the footnote \"1\" above it"
    forM_
      [ ["Text[fn:1].", "", "[fn:1] A note.", "", "More text."],
        ["Text[fn:1].", "", "[fn:1] A note.", "", "| a |"],
        ["Text[fn:1].", "", "[fn:1] A note.", "", "# A comment.", "More text."],
        ["Text[fn:1].", "", "[fn:1] A note.", "", "# A comment.", "", "More text."]
      ]
      $ \ls -> parse ls `shouldSatisfy` either (T.isInfixOf message) (const False)
    forM_
      [ ["Text[fn:1][fn:2].", "", "[fn:1] A note.", "", "[fn:2] Another.", "", "* Heading"],
        ["Text[fn:1].", "", "[fn:1] A note.", "", "", "More text."],
        ["Text[fn:1].", "", "[fn:1] A note.", "", "# A comment."],
        ["Text[fn:1].", "", "[fn:1] A note."]
      ]
      $ \ls -> parse ls `shouldSatisfy` isRight

  shouldFailWithMessage
    "0013-footnotes-inline"
    "inline footnotes (with the definition inside the brackets) are not supported; write a reference such as \"[fn:name]\" here, and define it on its own line as \"[fn:name] ...\""
    9

  shouldFailWithMessage
    "0013-footnotes-inline-named-definition"
    "inline footnotes (with the definition inside the brackets) are not supported; write a reference such as \"[fn:name]\" here, and define it on its own line as \"[fn:name] ...\""
    4

  shouldParseWithState
    "0013-footnotes-definitions-without-empty-line"
    OrgDoc
      { oid = nilOid,
        headingOids = [],
        cells =
          [ CParagraph
              $ Prose
                [ ptext "Hello" [],
                  PTokenLink
                    Link
                      { target = LinkTargetFootnote "a",
                        name = [stext "1" []]
                      }
                    1,
                  ptext " world" [],
                  PTokenLink
                    Link
                      { target = LinkTargetFootnote "b",
                        name = [stext "2" []]
                      }
                    2,
                  ptext "." []
                ],
            CFootnote
              Footnote
                { name = "a",
                  body = Prose [ptext "Note a, over two lines." []]
                },
            CFootnote
              Footnote
                { name = "b",
                  body = Prose [ptext "Note b." []]
                }
          ],
        pseudoEdges = [],
        footnoteRefs =
          fromList
            [ ("a", (1, LCI 0)),
              ("b", (2, LCI 0))
            ],
        glossary = M.empty,
        lineLabels = M.empty,
        cslPath = Nothing,
        bibPaths = [],
        citations = [],
        meta = fromList [("ID", "00000000-0000-0000-0000-000000000000")]
      }
    defaultOrgParserState
      { footnoteNumber = 2,
        footnoteRefs =
          fromList
            [ ("a", (1, LCI 0)),
              ("b", (2, LCI 0))
            ],
        footnoteDefinitions =
          fromList
            [ ("a", Prose [ptext "Note a, over two lines." []]),
              ("b", Prose [ptext "Note b." []])
            ],
        footnoteOffsets = M.map (+ T.length nilOidOrgDocPrefix) $ fromList [("a", 9), ("b", 21)],
        prevCellIsFootnote = True
      }

  shouldFailWithMessage
    "0013-footnotes-unused-def"
    "unused footnote definitions: \"hello\""
    18

  let helloOffset = 10 :: Int
   in shouldParseWithState
        "0013-footnotes-simple"
        OrgDoc
          { oid = nilOid,
            headingOids = [],
            cells =
              [ CParagraph
                  $ Prose
                    [ ptext "Hello" [],
                      PTokenLink
                        Link
                          { target = LinkTargetFootnote "hello",
                            name = [stext "1" []]
                          }
                        1,
                      ptext " world." []
                    ],
                CFootnote
                  Footnote
                    { name = "hello",
                      body = Prose [ptext "Foo." []]
                    }
              ],
            pseudoEdges = [],
            footnoteRefs =
              fromList
                [ ("hello", (1, LCI 0))
                ],
            glossary = M.empty,
            lineLabels = M.empty,
            cslPath = Nothing,
            bibPaths = [],
            citations = [],
            meta = fromList [("ID", "00000000-0000-0000-0000-000000000000")]
          }
        defaultOrgParserState
          { footnoteNumber = 1,
            footnoteRefs =
              fromList
                [ ("hello", (1, LCI 0))
                ],
            footnoteDefinitions =
              fromList
                [ ( "hello",
                    Prose [ptext "Foo." []]
                  )
                ],
            footnoteOffsets = fromList [("hello", T.length nilOidOrgDocPrefix + helloOffset)],
            prevCellIsFootnote = True,
            glossary = M.empty,
            lineLabels = M.empty
          }

  let helloOffset = 9 :: Int
   in shouldParseWithState
        "0013-footnotes-after-word"
        OrgDoc
          { oid = nilOid,
            headingOids = [],
            cells =
              [ CParagraph
                  $ Prose
                    [ ptext "Hello" [],
                      PTokenLink
                        Link
                          { target = LinkTargetFootnote "hello",
                            name = [stext "1" []]
                          }
                        1,
                      ptext " world." []
                    ],
                CFootnote
                  Footnote
                    { name = "hello",
                      body = Prose [ptext "Foo." []]
                    }
              ],
            pseudoEdges = [],
            footnoteRefs =
              fromList
                [ ("hello", (1, LCI 0))
                ],
            glossary = M.empty,
            lineLabels = M.empty,
            cslPath = Nothing,
            bibPaths = [],
            citations = [],
            meta = fromList [("ID", "00000000-0000-0000-0000-000000000000")]
          }
        defaultOrgParserState
          { footnoteNumber = 1,
            footnoteRefs =
              fromList
                [ ("hello", (1, LCI 0))
                ],
            footnoteDefinitions =
              fromList
                [ ( "hello",
                    Prose [ptext "Foo." []]
                  )
                ],
            footnoteOffsets = fromList [("hello", T.length nilOidOrgDocPrefix + helloOffset)],
            prevCellIsFootnote = True,
            glossary = M.empty,
            lineLabels = M.empty
          }

  shouldParseWithState
    "0013-footnotes-complex"
    OrgDoc
      { oid = nilOid,
        headingOids = [],
        cells =
          [ CParagraph
              $ Prose
                [ ptext "Hello" [],
                  PTokenLink
                    Link
                      { target = LinkTargetFootnote "a",
                        name = [stext "1" []]
                      }
                    1,
                  ptext " world." [],
                  PTokenLink
                    Link
                      { target = LinkTargetFootnote "b",
                        name = [stext "2" []]
                      }
                    2
                ],
            CFootnote
              Footnote
                { name = "b",
                  body = Prose [ptext "Definition of b." []]
                },
            CFootnote
              Footnote
                { name = "a",
                  body = Prose [ptext "Definition of a." []]
                }
          ],
        pseudoEdges = [],
        footnoteRefs =
          fromList
            [ ("a", (1, LCI 0)),
              ("b", (2, LCI 0))
            ],
        glossary = M.empty,
        lineLabels = M.empty,
        cslPath = Nothing,
        bibPaths = [],
        citations = [],
        meta = fromList [("ID", "00000000-0000-0000-0000-000000000000")]
      }
    defaultOrgParserState
      { footnoteNumber = 2,
        footnoteRefs =
          fromList
            [ ("a", (1, LCI 0)),
              ("b", (2, LCI 0))
            ],
        footnoteDefinitions =
          fromList
            [ ("a", Prose [ptext "Definition of a." []]),
              ("b", Prose [ptext "Definition of b." []])
            ],
        footnoteOffsets = M.map (+ T.length nilOidOrgDocPrefix) $ fromList [("a", 10), ("b", 24)],
        prevCellIsFootnote = True,
        glossary = M.empty,
        lineLabels = M.empty
      }

  shouldFailWithMessage
    "0013-footnotes-multiple-groups"
    "cannot have more than one group of footnote definitions"
    96

  shouldFailWithMessage
    "0013-footnotes-defined-twice"
    "footnote \"a\" is defined more than once"
    38

  shouldFailWithMessage
    "0013-footnotes-glossary-term"
    "a footnote definition cannot be a glossary term"
    25

  shouldParseWithState
    "0014-citations-csl-path"
    OrgDoc
      { oid = nilOid,
        headingOids = [],
        cells = [],
        pseudoEdges = [],
        footnoteRefs = M.empty,
        glossary = M.empty,
        lineLabels = M.empty,
        cslPath = Just "foo.csl",
        bibPaths = [],
        citations = [],
        meta =
          fromList
            [ ("ID", "00000000-0000-0000-0000-000000000000")
            ]
      }
    defaultOrgParserState

  shouldParseWithState
    "0014-citations-csl-json-paths"
    OrgDoc
      { oid = nilOid,
        headingOids = [],
        cells = [],
        pseudoEdges = [],
        footnoteRefs = M.empty,
        glossary = M.empty,
        lineLabels = M.empty,
        cslPath = Nothing,
        bibPaths =
          [ "a.json",
            "b.json"
          ],
        citations = [],
        meta =
          fromList
            [ ("ID", "00000000-0000-0000-0000-000000000000")
            ]
      }
    defaultOrgParserState

  shouldParseWithState
    "0014-citations-bibliography-location"
    OrgDoc
      { oid = nilOid,
        headingOids = [],
        cells = [CCommand PrintBibliography],
        pseudoEdges = [],
        footnoteRefs = M.empty,
        glossary = M.empty,
        lineLabels = M.empty,
        cslPath = Just "foo.csl",
        bibPaths = ["a.json"],
        citations = [],
        meta =
          fromList
            [ ("ID", "00000000-0000-0000-0000-000000000000")
            ]
      }
    defaultOrgParserState

  shouldFailWithMessage
    "0014-citations-bibliography-location-options"
    "Lilac doesn't support options for \"#+print_bibliography:\"; leave them out"
    22

  it "0014-citations-bibliography-location-trailing-spaces" $ do
    let parse line = L.parseOrgDoc . (nilOidOrgDocPrefix <>) $ T.unlines [line]
    parse "#+print_bibliography: \t" `shouldBe` parse "#+print_bibliography:"

  shouldParseWithState
    "0014-citations-single-cite"
    OrgDoc
      { oid = nilOid,
        headingOids = [],
        cells =
          [ CParagraph
              $ Prose
                [ PTokenCitation 0
                ]
          ],
        pseudoEdges = [],
        footnoteRefs = M.empty,
        glossary = M.empty,
        lineLabels = M.empty,
        cslPath = Just "foo.csl",
        bibPaths = ["a.json"],
        citations =
          [ Citation
              { styleVariation = (Just "t", Nothing),
                noteNumber = Nothing,
                cites =
                  [ Cite
                      { id = "foo123-.:?!`'/*@+|(){}<>&_^$#%~",
                        locator = Nothing,
                        prefix = Prose [],
                        suffix = Prose []
                      }
                  ],
                prefix = Prose [],
                suffix = Prose []
              }
          ],
        meta =
          fromList
            [ ("ID", "00000000-0000-0000-0000-000000000000")
            ]
      }
    defaultOrgParserState

  shouldParseWithState
    "0014-citations-locators"
    OrgDoc
      { oid = nilOid,
        headingOids = [],
        cells =
          [ CParagraph
              $ Prose
                [ PTokenCitation 0,
                  ptext " " [],
                  PTokenCitation 1,
                  ptext " " [],
                  PTokenCitation 2,
                  ptext " " [],
                  PTokenCitation 3,
                  ptext " " [],
                  PTokenCitation 4,
                  ptext " " [],
                  PTokenCitation 5
                ]
          ],
        pseudoEdges = [],
        footnoteRefs = M.empty,
        glossary = M.empty,
        lineLabels = M.empty,
        cslPath = Just "foo.csl",
        bibPaths = ["a.json"],
        citations =
          [ Citation
              { styleVariation = (Nothing, Nothing),
                noteNumber = Nothing,
                cites =
                  [ Cite
                      { id = "a",
                        locator = Just ("page", "15"),
                        prefix = Prose [],
                        suffix = Prose []
                      }
                  ],
                prefix = Prose [],
                suffix = Prose []
              },
            Citation
              { styleVariation = (Nothing, Nothing),
                noteNumber = Nothing,
                cites =
                  [ Cite
                      { id = "b",
                        locator = Just ("page", "15-30"),
                        prefix = Prose [],
                        suffix = Prose []
                      }
                  ],
                prefix = Prose [],
                suffix = Prose []
              },
            Citation
              { styleVariation = (Nothing, Nothing),
                noteNumber = Nothing,
                cites =
                  [ Cite
                      { id = "c",
                        locator = Just ("chapter", "15-30, 35"),
                        prefix = Prose [],
                        suffix = Prose []
                      }
                  ],
                prefix = Prose [],
                suffix = Prose []
              },
            Citation
              { styleVariation = (Nothing, Nothing),
                noteNumber = Nothing,
                cites =
                  [ Cite
                      { id = "d",
                        locator = Just ("section", "1.5-10"),
                        prefix = Prose [],
                        suffix = Prose []
                      }
                  ],
                prefix = Prose [],
                suffix = Prose []
              },
            Citation
              { styleVariation = (Nothing, Nothing),
                noteNumber = Nothing,
                cites =
                  [ Cite
                      { id = "e",
                        locator = Just ("section", "1.22.3"),
                        prefix = Prose [],
                        suffix = Prose []
                      }
                  ],
                prefix = Prose [],
                suffix = Prose []
              },
            Citation
              { styleVariation = (Nothing, Nothing),
                noteNumber = Nothing,
                cites =
                  [ Cite
                      { id = "f",
                        locator = Nothing,
                        prefix = Prose [],
                        suffix = Prose []
                      }
                  ],
                prefix = Prose [],
                suffix = Prose []
              }
          ],
        meta =
          fromList
            [ ("ID", "00000000-0000-0000-0000-000000000000")
            ]
      }
    defaultOrgParserState

  shouldParseWithState
    "0014-citations-locators-affixes"
    OrgDoc
      { oid = nilOid,
        headingOids = [],
        cells =
          [ CParagraph
              $ Prose
                [ PTokenCitation 0,
                  ptext " " [],
                  PTokenCitation 1,
                  ptext " " [],
                  PTokenCitation 2,
                  ptext " " [],
                  PTokenCitation 3,
                  ptext " " [],
                  PTokenCitation 4,
                  ptext " " [],
                  PTokenCitation 5
                ]
          ],
        pseudoEdges = [],
        footnoteRefs = M.empty,
        glossary = M.empty,
        lineLabels = M.empty,
        cslPath = Just "foo.csl",
        bibPaths = ["a.json"],
        citations =
          [ Citation
              { styleVariation = (Nothing, Nothing),
                noteNumber = Nothing,
                cites =
                  [ Cite
                      { id = "a1",
                        locator = Just ("page", "15"),
                        prefix = Prose [ptext "prefix" []],
                        suffix = Prose [ptext "suffix" []]
                      }
                  ],
                prefix = Prose [],
                suffix = Prose []
              },
            Citation
              { styleVariation = (Nothing, Nothing),
                noteNumber = Nothing,
                cites =
                  [ Cite
                      { id = "b1",
                        locator = Just ("page", "15-30"),
                        prefix = Prose [],
                        suffix = Prose []
                      },
                    Cite
                      { id = "b2",
                        locator = Just ("chapter", "4"),
                        prefix = Prose [ptext "a really long prefix, maybe?" []],
                        suffix = Prose [ptext "more suffix" []]
                      }
                  ],
                prefix = Prose [],
                suffix = Prose []
              },
            Citation
              { styleVariation = (Nothing, Nothing),
                noteNumber = Nothing,
                cites =
                  [ Cite
                      { id = "c1",
                        locator = Just ("chapter", "15-30, 35"),
                        prefix = Prose [],
                        suffix =
                          Prose
                            [ ptext "suffix with balanced [[brackets] and @sign]" []
                            ]
                      }
                  ],
                prefix = Prose [],
                suffix = Prose []
              },
            Citation
              { styleVariation = (Nothing, Nothing),
                noteNumber = Nothing,
                cites =
                  [ Cite
                      { id = "d1",
                        locator = Just ("section", "1.5-10"),
                        prefix = Prose [],
                        suffix = Prose []
                      },
                    Cite
                      { id = "d2",
                        locator = Nothing,
                        prefix = Prose [ptext "prefix" []],
                        suffix = Prose []
                      },
                    Cite
                      { id = "d3",
                        locator = Nothing,
                        prefix = Prose [],
                        suffix = Prose []
                      }
                  ],
                prefix = Prose [],
                suffix = Prose []
              },
            Citation
              { styleVariation = (Nothing, Nothing),
                noteNumber = Nothing,
                cites =
                  [ Cite
                      { id = "e1",
                        locator = Just ("section", "1.22.3"),
                        prefix =
                          Prose
                            [ ptext "@ " [],
                              ptext "see also" [Italic]
                            ],
                        suffix = Prose []
                      }
                  ],
                prefix = Prose [],
                suffix = Prose []
              },
            Citation
              { styleVariation = (Nothing, Nothing),
                noteNumber = Nothing,
                cites =
                  [ Cite
                      { id = "f1",
                        locator = Nothing,
                        prefix = Prose [],
                        suffix = Prose []
                      },
                    Cite
                      { id = "f2",
                        locator = Just ("volume", "3-4"),
                        prefix =
                          Prose
                            [ ptext "foo" [Bold],
                              ptext " " [],
                              ptext "@fake1" [Verbatim],
                              ptext " " [],
                              ptext "@fake2" [Code]
                            ],
                        suffix = Prose []
                      }
                  ],
                prefix = Prose [],
                suffix = Prose []
              }
          ],
        meta =
          fromList
            [ ("ID", "00000000-0000-0000-0000-000000000000")
            ]
      }
    defaultOrgParserState

  shouldParseWithState
    "0014-citations-worg"
    OrgDoc
      { oid = nilOid,
        headingOids = [],
        cells =
          [ CParagraph
              $ Prose
                [ PTokenCitation 0,
                  ptext " " [],
                  PTokenCitation 1,
                  ptext " " [],
                  PTokenCitation 2,
                  ptext " " [],
                  PTokenCitation 3
                ]
          ],
        pseudoEdges = [],
        footnoteRefs = M.empty,
        glossary = M.empty,
        lineLabels = M.empty,
        cslPath = Just "foo.csl",
        bibPaths = ["a.json"],
        citations =
          [ Citation
              { styleVariation = (Nothing, Nothing),
                noteNumber = Nothing,
                cites =
                  [ Cite
                      { id = "a1",
                        locator = Nothing,
                        prefix = Prose [],
                        suffix = Prose []
                      }
                  ],
                prefix =
                  Prose
                    [ ptext "global" [Bold],
                      ptext " prefix" []
                    ],
                suffix =
                  Prose
                    [ ptext "global " [],
                      ptext "suffix" [Verbatim]
                    ]
              },
            Citation
              { styleVariation = (Just "t", Nothing),
                noteNumber = Nothing,
                cites =
                  [ Cite
                      { id = "source1",
                        locator = Nothing,
                        prefix = Prose [],
                        suffix = Prose []
                      },
                    Cite
                      { id = "source2",
                        locator = Nothing,
                        prefix = Prose [],
                        suffix = Prose []
                      }
                  ],
                prefix = Prose [ptext "see" []],
                suffix =
                  Prose
                    [ ptext "by Smith " [],
                      ptext "et al." [Italic]
                    ]
              },
            Citation
              { styleVariation = (Just "t", Nothing),
                noteNumber = Nothing,
                cites =
                  [ Cite
                      { id = "foo",
                        locator = Just ("page", "7"),
                        prefix = Prose [],
                        suffix = Prose []
                      },
                    Cite
                      { id = "bar",
                        locator = Just ("page", "4"),
                        prefix = Prose [],
                        suffix = Prose []
                      }
                  ],
                prefix = Prose [ptext "see" []],
                suffix = Prose [ptext "by foo" []]
              },
            Citation
              { styleVariation = (Just "na", Nothing),
                noteNumber = Nothing,
                cites =
                  [ Cite
                      { id = "@atkey",
                        locator = Nothing,
                        prefix = Prose [ptext "the very important" []],
                        suffix = Prose [ptext "@ once" []]
                      },
                    Cite
                      { id = "baz",
                        locator = Just ("volume", "3"),
                        prefix = Prose [ptext "the crucial" []],
                        suffix = Prose []
                      }
                  ],
                prefix = Prose [ptext "c.f." []],
                suffix = Prose []
              }
          ],
        meta =
          fromList
            [ ("ID", "00000000-0000-0000-0000-000000000000")
            ]
      }
    defaultOrgParserState

  it "0014-citations-styles" $ do
    let parse :: Text -> Either Text OrgDoc
        parse citation =
          L.parseOrgDoc
            . (nilOidOrgDocPrefix <>)
            $ T.unlines ["#+cite_export: csl foo.csl", "#+bibliography: a.json", "", "See " <> citation <> "."]
        styles :: Text -> Either Text [Maybe Text]
        styles citation = fmap (\doc -> [sv | Citation {styleVariation = (sv, _)} <- doc.citations]) (parse citation)
    styles "[cite:@a]" `shouldBe` Right [Nothing]
    styles "[cite/t:@a]" `shouldBe` Right [Just "t"]
    styles "[cite/text:@a]" `shouldBe` Right [Just "t"]
    styles "[cite/na:@a]" `shouldBe` Right [Just "na"]
    styles "[cite/noauthor:@a]" `shouldBe` Right [Just "na"]
    forM_ ["[cite:]", "[cite/t: ]"] $ \citation ->
      parse citation
        `shouldSatisfy` either (T.isInfixOf "a citation needs at least one key, as in \"[cite:@key]\"") (const False)
    forM_ ["[cite/a:@a]", "[cite/nocite:@a]", "[cite/t/f:@a]", "[cite/bogus:@a]"] $ \citation ->
      parse citation
        `shouldSatisfy` either (T.isInfixOf "Lilac only supports the citation styles \"/t\" (or \"/text\") and \"/na\" (or \"/noauthor\")") (const False)

  shouldFailWithMessage
    "0014-citations-unbalanced-brackets-prefix-opening"
    "unbalanced brackets"
    58

  shouldFailWithMessage
    "0014-citations-unbalanced-brackets-prefix-closing"
    "a citation needs at least one key, as in \"[cite:@key]\""
    50

  shouldFail "0014-citations-unbalanced-brackets-suffix-opening"

  shouldFailWithError
    "0014-citations-unbalanced-brackets-suffix-closing"
    ( utoks "]]\n"
        <> etoks "[["
        <> etoks "[fn:"
        <> etoks "\\("
        <> etoks "\\"
        <> elabel "(raw link) protocol"
        <> etoks "\n"
        <> elabel "normal characters"
    )
    62

  shouldFailWithError
    "0014-citations-extra-semicolons-basic"
    ( utoks ";"
        <> etoks "@"
        <> elabel "intra-cell whitespace"
    )
    56

  shouldFailWithError
    "0014-citations-extra-semicolons-consecutive"
    ( utoks ";"
        <> etoks "@"
        <> etoks "]"
        <> elabel "intra-cell whitespace"
    )
    61

  shouldFailWithMessage
    "0014-citations-nested"
    "unbalanced brackets"
    67

  shouldParseWithState
    "0014-citations-forbidden-in-verbatim-code"
    OrgDoc
      { oid = nilOid,
        headingOids = [],
        cells =
          [ CParagraph
              $ Prose
                [ ptext "[cite:@foo]" [Code],
                  ptext " " [],
                  ptext "[cite:@bar]" [Verbatim]
                ]
          ],
        pseudoEdges = [],
        footnoteRefs = M.empty,
        glossary = M.empty,
        lineLabels = M.empty,
        cslPath = Nothing,
        bibPaths = [],
        citations = [],
        meta =
          fromList
            [ ("ID", "00000000-0000-0000-0000-000000000000")
            ]
      }
    defaultOrgParserState

  shouldFailWithMessage
    "0014-citations-forbidden-in-headings"
    "citations are not allowed in headings; cite the work in the text under the heading instead"
    10

  shouldParseWithState
    "0014-citations-in-headings-as-code"
    OrgDoc
      { oid = nilOid,
        headingOids = [],
        cells =
          [ CHeading
              Heading
                { level = 1,
                  section = [1],
                  body =
                    Prose
                      [ ptext "heading " [],
                        ptext "[cite:@foo]" [Code],
                        ptext " [citation needed]" []
                      ],
                  meta = fromList []
                }
          ],
        pseudoEdges = [],
        footnoteRefs = M.empty,
        glossary = M.empty,
        lineLabels = M.empty,
        cslPath = Nothing,
        bibPaths = [],
        citations = [],
        meta =
          fromList
            [ ("ID", "00000000-0000-0000-0000-000000000000")
            ]
      }
    defaultOrgParserState
      { headingOidStack = [Nothing],
        headingLevel = 1,
        headingSectionNumber = [1]
      }

  describe "Text to Prose round trip" $ do
    checkTextToProseRoundTrip
      "can handle StyledText"
      [ ( "no style",
          Prose [ptext "no style" []]
        ),
        ( "*bold*",
          Prose [ptext "bold" [Bold]]
        ),
        ( "*bo\\*ld (escaped)*",
          Prose [ptext "bo*ld (escaped)" [Bold]]
        ),
        ( "/italic/",
          Prose [ptext "italic" [Italic]]
        ),
        ( "/it\\/alic (escaped)/",
          Prose [ptext "it/alic (escaped)" [Italic]]
        ),
        ( "_underline_",
          Prose [ptext "underline" [Underline]]
        ),
        ( "_under\\_line (escaped)_",
          Prose [ptext "under_line (escaped)" [Underline]]
        ),
        ( "=*/_~verbatim=",
          Prose [ptext "*/_~verbatim" [Verbatim]]
        ),
        ( "~*/_=code~",
          Prose [ptext "*/_=code" [Code]]
        ),
        ( "back\\\\slash",
          Prose [ptext "back\\slash" []]
        ),
        ( "=a\\=b\\\\c=",
          Prose [ptext "a=b\\c" [Verbatim]]
        ),
        ( "~a\\~b\\\\c~",
          Prose [ptext "a~b\\c" [Code]]
        )
      ]
    checkTextToProseRoundTrip
      "can handle OID links"
      [ ( "[[id:aaaaaaaa-aaaa-aaaa-aaaa-aaaaaaaaaaa1]]",
          Prose
            [ PTokenLink
                Link
                  { name = [stext "id:aaaaaaaa-aaaa-aaaa-aaaa-aaaaaaaaaaa1" []],
                    target =
                      LinkTargetOid
                        LinkOid
                          { oid = fromWords 0xaaaaaaaaaaaaaaaa 0xaaaaaaaaaaaaaaa1,
                            name = ""
                          }
                  }
                (-999)
            ]
        ),
        ( "[[id:aaaaaaaa-aaaa-aaaa-aaaa-aaaaaaaaaaa2][*foo*]]",
          Prose
            [ PTokenLink
                Link
                  { name = [stext "foo" [Bold]],
                    target =
                      LinkTargetOid
                        LinkOid
                          { oid = fromWords 0xaaaaaaaaaaaaaaaa 0xaaaaaaaaaaaaaaa2,
                            name = ""
                          }
                  }
                (-999)
            ]
        ),
        ( "[[id:aaaaaaaa-aaaa-aaaa-aaaa-aaaaaaaaaaa3::abc][/bar/]]",
          Prose
            [ PTokenLink
                Link
                  { name = [stext "bar" [Italic]],
                    target =
                      LinkTargetOid
                        LinkOid
                          { oid = fromWords 0xaaaaaaaaaaaaaaaa 0xaaaaaaaaaaaaaaa3,
                            name = "abc"
                          }
                  }
                (-999)
            ]
        )
      ]
    checkTextToProseRoundTrip
      "can handle footnote links"
      [ ( "[fn:abc]",
          Prose
            [ PTokenLink
                Link
                  { name = [stext "1" []],
                    target = LinkTargetFootnote "abc"
                  }
                (-999)
            ]
        ),
        ( "[fn:abc][fn:xyz][fn:abc]",
          Prose
            [ PTokenLink
                Link
                  { name = [stext "1" []],
                    target = LinkTargetFootnote "abc"
                  }
                (-999),
              PTokenLink
                Link
                  { name = [stext "2" []],
                    target = LinkTargetFootnote "xyz"
                  }
                (-998),
              PTokenLink
                Link
                  { name = [stext "1" []],
                    target = LinkTargetFootnote "abc"
                  }
                (-997)
            ]
        )
      ]
    checkTextToProseRoundTrip
      "can handle web links"
      [ ( "[[https://foo.org][bar]]",
          Prose
            [ PTokenLink
                Link
                  { name = [stext "bar" []],
                    target =
                      LinkTargetURI
                        N.URI
                          { N.uriScheme = "https:",
                            N.uriAuthority =
                              Just
                                N.URIAuth
                                  { N.uriUserInfo = "",
                                    N.uriRegName = "foo.org",
                                    N.uriPort = ""
                                  },
                            N.uriPath = "",
                            N.uriQuery = "",
                            N.uriFragment = ""
                          }
                  }
                (-999)
            ]
        ),
        ( "https://foo2.org",
          Prose
            [ PTokenLink
                Link
                  { name = [stext "https://foo2.org" []],
                    target =
                      LinkTargetURI
                        N.URI
                          { N.uriScheme = "https:",
                            N.uriAuthority =
                              Just
                                N.URIAuth
                                  { N.uriUserInfo = "",
                                    N.uriRegName = "foo2.org",
                                    N.uriPort = ""
                                  },
                            N.uriPath = "",
                            N.uriQuery = "",
                            N.uriFragment = ""
                          }
                  }
                (-999)
            ]
        )
      ]
    checkTextToProseRoundTrip
      "can handle file links"
      [ ( "[[file:foo/bar]]",
          Prose
            [ PTokenLink
                Link
                  { name = [stext "foo/bar" []],
                    target = LinkTargetFilePath "foo/bar"
                  }
                (-999)
            ]
        ),
        ( "[[file:foo/bar][baz]]",
          Prose
            [ PTokenLink
                Link
                  { name = [stext "baz" []],
                    target = LinkTargetFilePath "foo/bar"
                  }
                (-999)
            ]
        )
      ]
    checkTextToProseRoundTrip
      "can handle inline math fragments"
      [ ( "\\(4 = 2 * 2\\)",
          Prose
            [ PTokenMathFragment
                MathFragment
                  { parentOid = nilOid,
                    body = "4 = 2 * 2",
                    meta = fromList []
                  }
            ]
        )
      ]

  describe "Drop text chars from Prose" $ do
    it "can handle plain text from the front" $ do
      CP.dropTextWhile (== 'a') (CP.fromText "aa b *cc*" :: Prose)
        `shouldBe` (CP.fromText " b *cc*")
    it "can handle plain text from the back" $ do
      CP.dropTextWhileEnd (== 'c') (CP.fromText "aa b *cc*" :: Prose)
        `shouldBe` (CP.fromText "aa b ")
    it "can handle styled (italic) text from the front" $ do
      CP.dropTextWhile (== 'a') (CP.fromText "/aa/ b *cc*" :: Prose)
        `shouldBe` (CP.fromText " b *cc*")
    it "can handle styled (italic) text from the back" $ do
      CP.dropTextWhileEnd (== 'c') (CP.fromText "/aa/ b *cc*" :: Prose)
        `shouldBe` (CP.fromText "/aa/ b ")
    it "skips over non-text elements from the front" $ do
      CP.dropTextWhile (== 'a') (CP.fromText "[[foo]]/aa/ b *cc*" :: Prose)
        `shouldBe` (CP.fromText "[[foo]] b *cc*")
    it "skips over non-text elements from the back" $ do
      CP.dropTextWhileEnd (== 'c') (CP.fromText "/aa/ b *cc*[[foo]]" :: Prose)
        `shouldBe` (CP.fromText "/aa/ b [[foo]]")

  shouldFailWithMessage
    "0015-glossary-duplicate-term"
    "glossary term \"foo\" is not unique"
    22

  shouldFailWithMessage
    "0015-glossary-empty-term"
    "this list item has no glossary term before its \"::\""
    4

  shouldParseWith
    "0015-glossary-not-first-paragraph-in-item"
    OrgDoc
      { oid = nilOid,
        headingOids = [],
        cells =
          [ CListItem [LUnorderedStart, LItemStart],
            CParagraph $ Prose [ptext "x" []],
            CParagraph $ Prose [ptext "foo :: 1" []], --
            CListItem [LItemEnd, LUnorderedEnd],
            CParagraph $ Prose [ptext "foo :: 1" []], --
            CListItem [LOrderedStart, LItemStart],
            CParagraph $ Prose [ptext "foo :: 1" []], --
            CListItem [LItemEnd, LOrderedEnd]
          ],
        pseudoEdges = [],
        footnoteRefs = M.empty,
        glossary = M.empty,
        lineLabels = M.empty,
        cslPath = Nothing,
        bibPaths = [],
        citations = [],
        meta =
          fromList
            [ ("ID", "00000000-0000-0000-0000-000000000000")
            ]
      }

  shouldParseWithState
    "0015-glossary-bounds-individual"
    OrgDoc
      { oid = nilOid,
        headingOids = [],
        cells =
          [ CListItem [LGlossaryGroupStart, LGlossaryItemStart], -- 0
            CGlossaryTerm -- 1
              GlossaryTerm
                { term = Prose [ptext "item 1" []],
                  definition = Prose [ptext " b" []]
                },
            CParagraph $ Prose [ptext "hello" []], -- 2
            CListItem [LGlossaryItemEnd, LGlossaryItemStart], -- 3
            CGlossaryTerm -- 4
              GlossaryTerm
                { term = Prose [ptext "item 2" []],
                  definition = Prose [ptext " c" []]
                },
            CParagraph $ Prose [ptext "world" []], -- 5
            CListItem [LUnorderedStart, LItemStart], -- 6
            CParagraph $ Prose [ptext "foo" []], -- 7
            CListItem [LItemEnd, LUnorderedEnd], -- 8
            CParagraph $ Prose [ptext "apple" []], -- 9
            CListItem [LGlossaryItemEnd, LGlossaryItemStart], -- 10
            CGlossaryTerm -- 11
              GlossaryTerm
                { term = Prose [ptext "item 3" []],
                  definition = Prose [ptext " d" []]
                },
            CMathFragment -- 12
              MathFragment
                { parentOid = nilOid,
                  meta =
                    fromList
                      [ ("__equation_anon_number", "1")
                      ],
                  body = "1 + 1 = 2"
                },
            CListItem [LGlossaryItemEnd, LGlossaryGroupEnd] -- 13
          ],
        pseudoEdges = [],
        footnoteRefs = M.empty,
        glossary =
          fromList
            [ ("item 1", (LCI 1, LCI 2)),
              ("item 2", (LCI 4, LCI 9)),
              ("item 3", (LCI 11, LCI 12))
            ],
        lineLabels = M.empty,
        cslPath = Nothing,
        bibPaths = [],
        citations = [],
        meta =
          fromList
            [ ("ID", "00000000-0000-0000-0000-000000000000")
            ]
      }
    defaultOrgParserState
      { glossary =
          fromList
            [ ("item 1", (LCI 1, LCI 2)),
              ("item 2", (LCI 4, LCI 9)),
              ("item 3", (LCI 11, LCI 12))
            ],
        glossaryTermOffset = 159,
        anonEquationNumber = 1
      }

  shouldFailWithMessage
    "0015-glossary-no-nesting"
    "cannot nest glossary terms; finish your definition of \"foo\" first"
    28

  shouldFailWithMessage
    "0015-glossary-uniform-glossary-basic"
    "all list items at this level must be a glossary term, because the first list item is a glossary term"
    22

  shouldFailWithMessage
    "0015-glossary-uniform-glossary-multicell"
    "all list items at this level must be a glossary term, because the first list item is a glossary term"
    31

  shouldFailWithMessage
    "0015-glossary-uniform-glossary-multicell-math"
    "all list items at this level must be a glossary term, because the first list item is a glossary term"
    55

  shouldFailWithMessage
    "0015-glossary-uniform-nonglossary-basic"
    "all list items at this level must be a non-glossary term, because the first list item is not a glossary term"
    17

  shouldFailWithMessage
    "0015-glossary-uniform-nonglossary-multicell"
    "all list items at this level must be a non-glossary term, because the first list item is not a glossary term"
    26

  shouldFailWithMessage
    "0015-glossary-uniform-nonglossary-multicell-math"
    "all list items at this level must be a non-glossary term, because the first list item is not a glossary term"
    50

  shouldParseWithState
    "0015-glossary-location"
    OrgDoc
      { oid = nilOid,
        headingOids = [],
        cells = [CCommand $ PrintGlossary False],
        pseudoEdges = [],
        footnoteRefs = M.empty,
        glossary = M.empty,
        lineLabels = M.empty,
        cslPath = Nothing,
        bibPaths = [],
        citations = [],
        meta =
          fromList
            [ ("ID", "00000000-0000-0000-0000-000000000000")
            ]
      }
    defaultOrgParserState

  shouldParseWithState
    "0015-glossary-location-global"
    OrgDoc
      { oid = nilOid,
        headingOids = [],
        cells = [CCommand $ PrintGlossary True],
        pseudoEdges = [],
        footnoteRefs = M.empty,
        glossary = M.empty,
        lineLabels = M.empty,
        cslPath = Nothing,
        bibPaths = [],
        citations = [],
        meta =
          fromList
            [ ("ID", "00000000-0000-0000-0000-000000000000")
            ]
      }
    defaultOrgParserState

  shouldFailWithMessage
    "0015-glossary-location-trailing-text"
    "only \"local\" or \"global\" can come after \"#+print_glossary:\""
    23

  it "0015-glossary-location-trailing-spaces" $ do
    let parse line = L.parseOrgDoc . (nilOidOrgDocPrefix <>) $ T.unlines [line]
    parse "#+print_glossary: global  " `shouldBe` parse "#+print_glossary: global"

  it "0015-glossary-location-missing" $ do
    let parse line = L.parseOrgDoc . (nilOidOrgDocPrefix <>) $ T.unlines [line]
        failsWith :: Text -> Either Text b -> Bool
        failsWith message = either (T.isInfixOf message) (const False)
    parse "#+print_glossary:" `shouldSatisfy` failsWith "a keyword needs a value after its \":\""
    parse "#+print_glossary:\tlocal" `shouldSatisfy` failsWith "a keyword line cannot have a tab after its \":\""
    parse "#+print_glossary: all" `shouldSatisfy` failsWith "only \"local\" or \"global\" can come after \"#+print_glossary:\""

  shouldFailWithMessage
    "0016-metadata-reserved-underscores"
    "cannot use leading double underscores for metadata key: \"__block_type\""
    2

  shouldParseWithState
    "0017-rich-blocks-basic"
    ( nilOrgDoc
        [ CRichBlock
            RichBlock
              { parentOid = nilOid,
                meta =
                  fromList
                    [ ("__rich_block_type", "note"),
                      ("name", "empty note")
                    ],
                marker = RBStart
              },
          CRichBlock $ RichBlock nilOid mempty RBEnd,
          CRichBlock
            RichBlock
              { parentOid = nilOid,
                meta =
                  fromList
                    [ ("__rich_block_type", "note"),
                      ("name", "blank note")
                    ],
                marker = RBStart
              },
          CRichBlock $ RichBlock nilOid mempty RBEnd,
          CRichBlock
            RichBlock
              { parentOid = nilOid,
                meta =
                  fromList
                    [ ("__rich_block_type", "warning"),
                      ("name", "blank warning")
                    ],
                marker = RBStart
              },
          CRichBlock $ RichBlock nilOid mempty RBEnd,
          CRichBlock
            RichBlock
              { parentOid = nilOid,
                meta =
                  fromList
                    [ ("__rich_block_type", "warning"),
                      ("name", "warning with paragraph")
                    ],
                marker = RBStart
              },
          CParagraph
            $ Prose
              [ ptext "Be careful!" []
              ],
          CRichBlock $ RichBlock nilOid mempty RBEnd
        ]
        []
    )
    defaultOrgParserState
      { cellNames =
          Set.fromList
            [ "empty note",
              "blank note",
              "blank warning",
              "warning with paragraph"
            ]
      }

  shouldParseWithState
    "0017-rich-blocks-complex"
    ( nilOrgDoc
        [ CRichBlock
            RichBlock
              { parentOid = nilOid,
                meta =
                  fromList
                    [ ("__rich_block_type", "note"),
                      ("name", "list and table")
                    ],
                marker = RBStart
              },
          CParagraph
            $ Prose
              [ ptext "Some items:" []
              ],
          CListItem
            [ LUnorderedStart,
              LItemStart
            ],
          CParagraph
            $ Prose
              [ ptext "foo" []
              ],
          CListItem
            [ LItemEnd,
              LItemStart
            ],
          CParagraph
            $ Prose
              [ ptext "bar" []
              ],
          CListItem
            [ LItemEnd,
              LUnorderedEnd
            ],
          CParagraph
            $ Prose
              [ ptext "Here's a table:" []
              ],
          CTable
            Table
              { parentOid = nilOid,
                meta =
                  fromList
                    [ ("__table_number", "1")
                    ],
                caption = Prose [],
                textAlign = mempty,
                grid =
                  fromList
                    [ ( (1, 1),
                        Prose [ptext "baz" []]
                      ),
                      ( (1, 2),
                        Prose [ptext "quux" []]
                      ),
                      ( (2, 1),
                        Prose [ptext "horizontal-line\NUL" []]
                      ),
                      ( (3, 1),
                        Prose [ptext "1" []]
                      ),
                      ( (3, 2),
                        Prose [ptext "2" []]
                      )
                    ]
              },
          CRichBlock $ RichBlock nilOid mempty RBEnd,
          CRichBlock
            RichBlock
              { parentOid = nilOid,
                meta =
                  fromList
                    [ ("__rich_block_type", "warning"),
                      ("name", "math")
                    ],
                marker = RBStart
              },
          CParagraph
            $ Prose
              [ ptext "Everyone knows " [],
                PTokenMathFragment
                  MathFragment
                    { parentOid = nilOid,
                      meta =
                        fromList
                          [],
                      body = "2 + 2 = 4"
                    },
                ptext ". But do they know" []
              ],
          CMathFragment
            MathFragment
              { parentOid = nilOid,
                meta =
                  fromList
                    [ ("__equation_anon_number", "1")
                    ],
                body = "4 + 4 = 8"
              },
          CParagraph
            $ Prose
              [ ptext "?" []
              ],
          CRichBlock $ RichBlock nilOid mempty RBEnd,
          CRichBlock
            RichBlock
              { parentOid = nilOid,
                meta =
                  fromList
                    [ ("__rich_block_type", "note"),
                      ("__anon_rich_block_number", "1")
                    ],
                marker = RBStart
              },
          CBlock
            Block
              { parentOid = nilOid,
                meta =
                  fromList
                    [ ("__anon_block_number", "1"),
                      ("__block_type", "src"),
                      ("__src_language", "sh")
                    ],
                body = [BTokenString "echo hello world"]
              },
          CRichBlock $ RichBlock nilOid mempty RBEnd
        ]
        []
    )
    defaultOrgParserState
      { cellNames =
          Set.fromList
            [ "list and table",
              "math"
            ],
        tableNumber = 1,
        anonEquationNumber = 1,
        anonBlockNumber = 1,
        anonRichBlockNumber = 1
      }

  shouldFailWithMessage
    "0017-rich-blocks-never-closed"
    "a \"#+begin_note\" block that starts here is never closed: no line after it starts with \"#+end_note\""
    0

  it "0017-rich-blocks-type-like-block-type" $ do
    forM_ ["quotes", "examples", "verses", "exports", "srcs"] $ \richBlockType -> do
      let cells =
            fmap (.cells)
              . L.parseOrgDoc
              . (nilOidOrgDocPrefix <>)
              $ T.unlines ["#+begin_" <> richBlockType, "Some prose.", "#+end_" <> richBlockType]
      cells `shouldSatisfy` \case
        Right (CRichBlock RichBlock {marker = RBStart} : _) -> True
        _ -> False

  it "0017-rich-blocks-type-chars" $ do
    let parse begin end =
          L.parseOrgDoc
            . (nilOidOrgDocPrefix <>)
            $ T.unlines [begin, "Some prose.", end]
    forM_ ["my-box", "my_box", "box2"] $ \richBlockType ->
      fmap (.cells) (parse ("#+begin_" <> richBlockType) ("#+end_" <> richBlockType))
        `shouldSatisfy` \case
          Right (CRichBlock RichBlock {marker = RBStart, meta} : _) ->
            M.lookup "__rich_block_type" meta == Just richBlockType
          _ -> False
    parse "#+begin_note Title" "#+end_note"
      `shouldSatisfy` either (T.isInfixOf "Lilac does not read anything after the type of a rich block") (const False)

  shouldFailWithMessage
    "0017-rich-blocks-clean-ending"
    "active rich block has not been closed properly: \"#+begin_warning\""
    20

  shouldFailWithMessage
    "0017-rich-blocks-clean-ending-malformed-middle"
    "active rich block has not been closed properly: \"#+begin_warning\""
    20

  shouldFailWithMessage
    "0017-rich-blocks-clean-ending-multiple-endings"
    "there is no rich block to end here (no \"#+begin_...\" above it that is still open)"
    36

  shouldFailWithMessage
    "0017-rich-blocks-nesting"
    "nesting of rich blocks is not allowed; already inside a #+begin_warning"
    29

  shouldFailWithMessage
    "0017-rich-blocks-no-headings"
    "headings are not allowed inside rich blocks"
    22

type Parser :: Type -> Type
type Parser = MP.ParsecT Void Text Identity --

shouldParseWith :: FilePath -> OrgDoc -> Spec
shouldParseWith path expectedOrgDoc = do
  before (LU.readFrom "test/Lilac/ParseSpec/" path) $ do
    it path $ \input -> parseAs input path expected --
  where
    expected = (expectedOrgDoc, defaultOrgParserState)

shouldParseWithState :: FilePath -> OrgDoc -> OrgParserState -> Spec
shouldParseWithState path expectedOrgDoc expectedState = do
  before (LU.readFrom "test/Lilac/ParseSpec/" path) $ do
    it path $ \input -> parseAs input path expected
  where
    expected = (expectedOrgDoc, expectedState)

parseAs ::
  Text ->
  FilePath ->
  (OrgDoc, OrgParserState) ->
  IO ()
parseAs input path expected@(doc, _) =
  MP.runParser
    (runStateT L.orgDocParser defaultOrgParserState)
    path
    input'
    `shouldParse` expected
  where
    input' =
      if doc.oid == nilOid
        then nilOidOrgDocPrefix <> input
        else input

shouldFailWithMessage :: FilePath -> String -> Int -> Spec
shouldFailWithMessage path errMsg pos = do
  before (LU.readFrom "test/Lilac/ParseSpec/" path) $ do
    it path $ \input -> do
      MP.runParser
        (runStateT L.orgDocParser defaultOrgParserState)
        path
        (inputPrefix <> input)
        `shouldFailWith` (errFancy newPos . fancy $ MP.ErrorFail errMsg) --
  where
    inputPrefix = nilOidOrgDocPrefix
    newPos = pos + T.length inputPrefix

shouldFailWithError :: FilePath -> ET Text -> Int -> Spec
shouldFailWithError path errorTrivial pos = do
  before (LU.readFrom "test/Lilac/ParseSpec/" path) $ do
    it path $ \input -> do
      MP.runParser
        (runStateT L.orgDocParser defaultOrgParserState)
        path
        (inputPrefix <> input)
        `shouldFailWith` (err newPos errorTrivial)
  where
    inputPrefix = nilOidOrgDocPrefix
    newPos = pos + T.length inputPrefix

shouldFail :: FilePath -> Spec
shouldFail path = do
  before (LU.readFrom "test/Lilac/ParseSpec/" path) $ do
    it path $ \input -> do
      MP.runParser
        (runStateT L.orgDocParser defaultOrgParserState)
        path
        `shouldFailOn` (inputPrefix <> input)
  where
    inputPrefix = nilOidOrgDocPrefix

plainParagraph :: Text -> Cell
plainParagraph body =
  CParagraph
    $ Prose
      [ PTokenStyledText
          StyledText
            { body = body,
              style = styleMaskFrom []
            }
      ]

plainHeading :: Int -> [Int] -> Cell
plainHeading level section =
  CHeading
    Heading
      { level = level,
        section = section,
        body =
          Prose
            [ PTokenStyledText
                StyledText
                  { body = T.pack $ show level,
                    style = styleMaskFrom []
                  }
            ],
        meta = fromList []
      }

nilOrgDoc :: [Cell] -> [PseudoEdge] -> OrgDoc
nilOrgDoc cells pseudoEdges =
  OrgDoc
    { oid = nilOid,
      headingOids = [],
      cells = cells,
      pseudoEdges = pseudoEdges,
      footnoteRefs = M.empty,
      glossary = M.empty,
      lineLabels = M.empty,
      cslPath = Nothing,
      bibPaths = [],
      citations = [],
      meta = fromList [("ID", "00000000-0000-0000-0000-000000000000")]
    }

checkTextToProseRoundTrip :: String -> [(Text, Prose)] -> Spec
checkTextToProseRoundTrip msg testCases = do
  it msg $ do
    forM_ testCases $ \(text, prose) -> do
      CP.fromText text `shouldBe` prose
      CP.toText prose `shouldBe` text
