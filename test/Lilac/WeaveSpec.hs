module Lilac.WeaveSpec (spec) where

import Citeproc
  ( Result (resultBibliography, resultCitations, resultWarnings),
  )
import Citeproc qualified as CP
import Data.FileEmbed (embedFile)
import Data.Text qualified as T
import Lilac.Compile qualified as LC
import Lilac.Parse (styleMaskFrom)
import Lilac.Parse qualified as LP
import Lilac.Types
  ( Archive,
    Link (Link, name, target),
    LinkOid (LinkOid, name, oid),
    LinkTarget
      ( LinkTargetFootnote,
        LinkTargetOid,
        LinkTargetURI
      ),
    MathFragment (MathFragment, body, meta, parentOid),
    Object,
    PToken
      ( PTokenDivEnd,
        PTokenDivStart,
        PTokenLink,
        PTokenMathFragment
      ),
    Prose (Prose, unProse),
    Style (Bold, Code, Italic, Smallcaps, Superscript, Verbatim),
    StyledText (StyledText, body, style),
    WeaveConf
      ( WeaveConf,
        archive,
        citeprocResult,
        citeprocResults,
        hasFavicon,
        originObjectPath,
        projectConf,
        rootRelativePrefix
      ),
    decodeGPath,
    defaultOrgParserState,
    emptyProjectConf,
    encodeGPath,
    nilOid,
    nilOidOrgDocPrefix,
    ptext,
    stext,
  )
import Lilac.Types.Internal (GPath (GPath))
import Lilac.Util qualified as LU
import Lilac.Weave qualified as LW
import Network.URI qualified as N
import Relude
  ( Bool (False, True),
    ByteString,
    Either (Left, Right),
    FilePath,
    IO,
    Maybe (Just, Nothing),
    String,
    Text,
    decodeUtf8,
    filter,
    fmap,
    foldl',
    fromList,
    fst,
    map,
    mapM_,
    mempty,
    otherwise,
    pure,
    reverse,
    runStateT,
    sequence_,
    show,
    ($),
    (.),
    (<$>),
    (<>),
    (==),
  )
import Test.Hspec
  ( Expectation,
    Spec,
    describe,
    expectationFailure,
    it,
    runIO,
    shouldBe,
    shouldContain,
    shouldNotContain,
    shouldStartWith,
  )
import Text.Megaparsec qualified as MP

spec :: Spec
spec = do
  weaveExpect
    "0300-weave-styled-text"
    [ "<p><span id=\"c-0\" class=\"cell-idx\">regular ",
      "<span class=\"bold\">bold</span> ",
      "<span class=\"italic\">italic</span> ",
      "<span class=\"underline\">underline</span> ",
      "<span class=\"verbatim\">verbatim</span> ",
      "<span class=\"code\">code</span> ",
      "<span class=\"verbatim\">&lt;&gt;</span> ",
      "<span class=\"code\">&lt;&gt;</span>",
      "</span></p>"
    ]

  weaveExpect
    "0300-weave-lists"
    $ map
      (T.intercalate "" . map T.strip . T.lines)
      [ decodeUtf8
          @Text
          @ByteString
          $(embedFile "src/Lilac/WeaveSpec/0300-weave-lists/raw.html")
      ]

  weaveExpect
    "0300-weave-block-unknown-language"
    [ "<code>a&lt;b&gt;c &amp; d\n",
      "<a href=\"#b-y\" class=\"internal-link\" id=\"lb-b-x~b-y\">y</a></code>"
    ]

  weaveExpect
    "0300-weave-block-orgmode-language-names"
    [ "<code class=\"sourceCode\"><span class=\"cf\">for</span>",
      "<code class=\"sourceCode\"><span class=\"cf\">for</span>",
      "<code class=\"sourceCode\"><span class=\"kw\">SELECT</span>",
      "<code class=\"sourceCode\"><span class=\"kw\">\\section</span>",
      "<code class=\"sourceCode\"><span class=\"kw\">[Desktop Entry]</span>"
    ]

  weaveExpect
    "0300-weave-block-example-line-label"
    [ "<code>a&lt;b&gt; <a href=\"#ll--x-\" class=\"internal-link\" id=\"ll--x-\">",
      "<a href=\"#ll--x-\" class=\"internal-link\" id=\"linkNumber-1\">"
    ]

  weaveExpect
    "0300-weave-block-repeated-child"
    [ "Used by <a href=\"#lb-b-x~b-y\" class=\"internal-link\"><span class=\"verbatim\">x</span></a> ("
        <> "<a href=\"#lb-b-x~b-y\" class=\"internal-link\">1</a>, "
        <> "<a href=\"#lb-b-x~b-y~2\" class=\"internal-link\">2</a>).",
      "id=\"lb-b-x~b-y\"",
      "id=\"lb-b-x~b-y~2\""
    ]

  describe "0300-weave-block-children-elsewhere" $ do
    pathObjs <-
      runIO
        $ LC.readObjectsFrom
          "test/Lilac/WeaveSpec/"
          [ "0300-weave-block-children-elsewhere-a",
            "0300-weave-block-children-elsewhere-b"
          ]
    let maybeArchive = LC.mkArchive pathObjs
    case maybeArchive of
      Right archive -> do
        let weave suffix =
              [ LW.renderAsText weaveConf $ LW.weaveObject obj
              | (path, obj) <- pathObjs,
                suffix `T.isSuffixOf` T.pack (decodeGPath path),
                let weaveConf =
                      WeaveConf
                        { projectConf = emptyProjectConf,
                          archive = archive,
                          originObjectPath = path,
                          rootRelativePrefix = GPath "",
                          citeprocResult = CP.Result [] [] [],
                          citeprocResults = mempty,
                          hasFavicon = False
                        }
              ]
            bAnchor = "test_2FLilac_2FWeaveSpec_2F0300-weave-block-children-elsewhere-b~b-shared" :: String
        mapM_ hasUniqueHtmlIds $ weave "-a" <> weave "-b"
        it "gives each link in the block an ID of its own" $ do
          let wovenA = T.unpack . T.concat $ weave "-a"
          wovenA `shouldContain` "id=\"lb-b-x~b-shared\""
          wovenA `shouldContain` ("id=\"lb-b-x~" <> bAnchor <> "\"")
          wovenA `shouldContain` ("id=\"lb-b-x~" <> bAnchor <> "~2\"")
        it "links to each of them from the other document" $ do
          let wovenB = T.unpack . T.concat $ weave "-b"
          wovenB `shouldContain` ("#lb-b-x~" <> bAnchor <> "\" class=\"internal-link\">1</a>, ")
          wovenB `shouldContain` ("#lb-b-x~" <> bAnchor <> "~2\" class=\"internal-link\">2</a>).")
      Left errMsg -> it "programmer error" $ expectationFailure errMsg

  weaveExpect
    "0300-weave-used-by-root-block"
    [ "Used by <a href=\"#lb-ba-2~b-x\" class=\"internal-link\">🎯 <span class=\"verbatim\">out/y.txt</span></a>, "
        <> "<a href=\"#lb-ba-1~b-x\" class=\"internal-link\">🎯 <span class=\"verbatim\">z.txt</span></a>."
    ]

  weaveExpect
    "0300-weave-paragraph-names"
    [ "class=\"footnote-backlink\">↑ ¶ at the top of the page</a>",
      "class=\"footnote-backlink\">↑ ¶ in § 1 Usage</a>",
      "class=\"footnote-backlink\">↑ ¶ in § 2 The <span class=\"code\">use</span> case</a>"
    ]

  weaveExpect
    "0300-weave-named-unnumbered-equations"
    [ "<p id=\"eqn-first\">",
      "<a href=\"#eqn-first\""
    ]

  describe "encodeHtmlIdPart" $ do
    it "keeps ASCII letters, digits, and -.:" $ do
      LW.encodeHtmlIdPart "f:getLinkAnchor-v2.0" `shouldBe` "f:getLinkAnchor-v2.0"
    it "escapes every other character" $ do
      map LW.encodeHtmlIdPart ["a b", "a-b", "a_b", "a_20b", "a+b", "a~b"]
        `shouldBe` ["a_20b", "a-b", "a_5Fb", "a_5F20b", "a_2Bb", "a_7Eb"]
    it "escapes each UTF-8 byte" $ do
      LW.encodeHtmlIdPart "é" `shouldBe` "_C3_A9"

  weaveExpect
    "0300-weave-colliding-anchors"
    [ "id=\"b-a_20b\"",
      "id=\"b-a-b\"",
      "id=\"ba-1\"",
      "id=\"ba-2\"",
      "id=\"ba-3\"",
      "id=\"b-3\"",
      "id=\"eq-1\"",
      "id=\"eq-2\"",
      "id=\"eq-3-x\"",
      "id=\"eqn-2\"",
      "id=\"eqn-3-x\"",
      "id=\"eqn-anon-1\"",
      "id=\"eqa-1\""
    ]

  weaveExpect
    "0300-weave-table-text-align-marking-column"
    [ "<thead><tr><th class=\"table-cell-text-align-left\">A</th><th class=\"table-cell-text-align-right\">B</th></tr></thead>",
      "<td class=\"table-cell-text-align-left\">x</td>",
      "<td class=\"table-cell-text-align-right\">y</td>"
    ]

  weaveExpect
    "0300-weave-table-marking-chars-as-text"
    [ "<thead><tr><th>Marker</th><th>Style</th></tr></thead>",
      "<td>*</td><td>bold</td>",
      "<td>_</td><td>underline</td>",
      "<td>$</td><td>none</td>"
    ]

  weaveExpect
    "0300-weave-table-colgroups"
    [ "<colgroup><col><col class=\"table-vertical-thin-line-col\"></colgroup><colgroup><col class=\"table-vertical-thick-line-colgroup\"></colgroup><tbody>",
      "<colgroup><col><col class=\"table-vertical-thin-line-col\"></colgroup><tbody><tr class=\"table-body-row\"><td>/etc</td>"
    ]

  weaveExpect
    "0300-weave-table-colgroup-count"
    [ "<colgroup><col><col class=\"table-vertical-thin-line-col\"></colgroup><tbody>",
      "<colgroup><col></colgroup><colgroup><col class=\"table-vertical-thick-line-colgroup\"><col class=\"table-vertical-thin-line-col\"></colgroup><tbody>"
    ]

  weaveExpect
    "0300-weave-table-width-cookies"
    [ "<tbody><tr class=\"table-body-row\"><td>a</td><td class=\"table-cell-text-align-right\">b</td></tr><tr class=\"table-body-row\"><td>x</td>"
    ]

  weaveExpect
    "0300-weave-table-empty-row"
    [ "<tbody><tr class=\"table-body-row\"><td>a</td></tr><tr class=\"table-body-row\"><td></td></tr><tr class=\"table-body-row\"><td>b</td></tr></tbody>"
    ]

  weaveExpect
    "0300-weave-table-leading-line"
    [ "<thead><tr><th>A</th><th>B</th></tr></thead>",
      "<tr class=\"table-body-row\"><td>x</td><td>y</td></tr>"
    ]

  weaveExpect
    "0300-weave-table-no-head"
    [ "</colgroup><tbody><tr class=\"table-body-row\"><td>Name</td>",
      "</colgroup><tbody><tr class=\"table-body-row\"><td>a</td><td>b</td></tr><tr class=\"table-horizontal-line\"><td></td><td></td></tr></tbody>"
    ]

  weaveExpect
    "0300-weave-table-two-head-rows"
    [ "<thead><tr><th>A</th><th>B</th></tr><tr><th>A2</th><th>B2</th></tr></thead>",
      "<tr class=\"table-body-row\"><td>x</td><td>y</td></tr>"
    ]

  weaveExpect
    "0300-weave-figure-alt"
    ["alt=\"A bold link.\""]

  weaveExpect
    "0300-weave-figure-size"
    ["height=\"40\" style=\"width: 50%\""]

  weaveExpect
    "0300-weave-id-link-without-description"
    [ "<a href=\"#top\" class=\"internal-link\" id=\"linkNumber-1\">The document</a>",
      "<span class=\"bold\">The heading</span></a>",
      "id=\"linkNumber-3\">The <span class=\"code\">x</span> tool, at x.y</a>"
    ]

  weaveExpect
    "0300-weave-title-markup"
    [ "<title>The lilac tool</title>",
      "<h1 id=\"top\">The <span class=\"code\">lilac</span> tool</h1>",
      "id=\"linkNumber-1\">The <span class=\"code\">lilac</span> tool</a>"
    ]

  weaveExpect
    "0300-weave-untitled"
    [ "<title>test/Lilac/WeaveSpec/0300-weave-untitled.org</title>",
      "<h1 id=\"top\">test/Lilac/WeaveSpec/0300-weave-untitled.org</h1>",
      "id=\"linkNumber-1\">test/Lilac/WeaveSpec/0300-weave-untitled.org</a>"
    ]

  weaveExpect
    "0300-weave-language"
    ["<!DOCTYPE HTML><html lang=\"de\"><head>"]

  weaveExpect
    "0300-weave-footnote-anchor"
    [ "href=\"#footnote-a_20b\"",
      "id=\"footnote-a_20b\""
    ]

  weaveExpect
    "0300-weave-citation-links"
    [ "<a href=\"#ref-a\">",
      "<a href=\"#ref-b\">",
      "id=\"ref-a\"",
      "id=\"ref-b\""
    ]

  weaveExpect
    "0300-weave-glossary-ids"
    [ "<a href=\"#b-x\" class=\"internal-link\" id=\"linkNumber-",
      "id=\"b-x\"",
      "<a href=\"#b-x\" class=\"internal-link\">x</a>"
    ]

  weaveExpect
    "0300-weave-named-cells-order"
    [ "Named cells (2)",
      "<span class=\"verbatim\">alpha</span>",
      "<span class=\"verbatim\">Zeta</span>"
    ]

  weaveExpect
    "0300-weave-glossary-equations"
    [ "<a href=\"#eq-1\" class=\"self-link\">\\begin{equation}a + b\\end{equation}</a>",
      "<a href=\"#eq-1\" class=\"self-link\">\\[a + b\\]</a>"
    ]

  weaveExpect
    "0300-weave-glossary-term-markup"
    [ "<dl><div id=\"glossary-c-1-Widget\" class=\"glossary-term cell-idx\"><dt id=\"c-1\">Widget</dt><dd>",
      "A thing.</dd></div></dl>"
    ]

  weaveExpect
    "0300-weave-glossary-nested-lists"
    [ "<dl class=\"global-glossary\">",
      "<dt>one</dt>",
      "y</span></p></li></ol></li></ul></dd></div><div class=\"glossary-term\"><dt>two</dt>"
    ]

  weaveExpect
    "0300-weave-footnotes-in-names"
    [ "<div id=\"glossary-c-1-term\"",
      "alt=\"A caption\"",
      "class=\"footnote-backlink\">↑ ✿ term</a>"
    ]

  weaveExpect
    "0300-weave-toc-ids"
    [ "<div class=\"toc-entry\"><span class=\"toc-counter\">1</span><a href=\"#h-1-See-x\">See x</a></div>",
      "<a href=\"#b-x\" class=\"internal-link\" id=\"linkNumber-"
    ]

  weaveExpect
    "0300-weave-heading-links"
    [ "<a href=\"#h-1-See-site-now\">See site now</a>",
      "<h2 id=\"h-1-See-site-now\"><span id=\"c-0\" class=\"cell-idx\"><a href=\"#h-1-See-site-now\">1&ensp;See </a><a href=\"https://x.y\" class=\"external-link\" id=\"linkNumber-1\">site</a><a href=\"#h-1-See-site-now\"> now</a><sup class=\"footnote-link\"><a href=\"#footnote-a\" class=\"internal-link\" id=\"linkNumber-2\">1</a></sup></span></h2>"
    ]

  weaveExpect
    "0300-weave-subtitle"
    [ "<h1 id=\"top\">Title</h1><p class=\"doc-meta-subtitle\">The <span class=\"code\">x</span> tool</p><hr class=\"title-underline\">"
    ]

  weaveExpect
    "0300-weave-tangled-hidden-index"
    [ "<li><span class=\"verbatim\">files.txt</span></li><li><a href=\"#b-x\" class=\"verbatim\">x.txt</a></li>"
    ]

  it "0305-gtoc-ancestor" $ do
    mapM_
      ( \(path, originObjectPath, expectation) ->
          (LW.isGtocAncestor (GPath path) (GPath originObjectPath))
            `shouldBe` expectation
      )
      [ ("a/index.lobj", "a/foo.lobj", True),
        ("a/b/index.lobj", "a/b/foo.lobj", True),
        ("a/index.lobj", "a/b/foo.lobj", True),
        ("a/index.lobj", "a/b/c/foo.lobj", True),
        ("a/b/c/index.lobj", "a/b/foo.lobj", False),
        ("a/m/index.lobj", "a/b/c/foo.lobj", False) --
      ]

  describe "0305-gtoc-no-root-index" $ do
    result <- runIO $ getWovenFromPath "0300-weave-styled-text"
    case result of
      Right woven -> do
        it "weaves no site contents" $ T.isInfixOf "Site contents" woven `shouldBe` False
        hasUniqueHtmlIds woven
      Left errMsg -> it "programmer error" $ expectationFailure errMsg

  describe "0306-root-relative-prefix" $ do
    pathObjs <-
      runIO
        $ LC.readObjectsFrom
          "test/Lilac/WeaveSpec/"
          [ "0306-root-relative-prefix-a",
            "0306-root-relative-prefix-b"
          ]
    let maybeArchive = LC.mkArchive pathObjs
    let objA =
          filter
            (\(path, _) -> "-a" `T.isSuffixOf` T.pack (decodeGPath path))
            pathObjs
    case (maybeArchive, objA) of
      (Right archive, [(path, obj)]) -> do
        let weaveConf =
              WeaveConf
                { projectConf = emptyProjectConf,
                  archive = archive,
                  originObjectPath = path,
                  rootRelativePrefix = GPath "/docs",
                  citeprocResult = CP.Result [] [] [],
                  citeprocResults = mempty,
                  hasFavicon = False
                }
            woven = LW.renderAsText weaveConf $ LW.weaveObject obj
            bPath :: String
            bPath = "/docs/test/Lilac/WeaveSpec/0306-root-relative-prefix-b.html"
        hasUniqueHtmlIds woven
        it "prefixes all links to the other document" $ do
          T.unpack woven `shouldContain` ("href=\"" <> bPath <> "\"")
          T.unpack woven `shouldContain` ("href=\"" <> bPath <> "#ll--lbl-\"")
          T.unpack woven `shouldContain` ("href=\"" <> bPath <> "#b-blk\"")
      (Left errMsg, _) -> it "programmer error" $ expectationFailure errMsg
      _ -> it "programmer error" $ expectationFailure "object a not found"

  describe "0307-path-encoding" $ do
    pathObjs <-
      runIO
        $ LC.readObjectsFrom
          "test/Lilac/WeaveSpec/"
          [ "0307-path-encoding-a",
            "0307-path-encoding b#"
          ]
    let maybeArchive = LC.mkArchive pathObjs
    let objA =
          filter
            (\(path, _) -> "-a" `T.isSuffixOf` T.pack (decodeGPath path))
            pathObjs
    case (maybeArchive, objA) of
      (Right archive, [(path, obj)]) -> do
        let weaveConf =
              WeaveConf
                { projectConf = emptyProjectConf,
                  archive = archive,
                  originObjectPath = path,
                  rootRelativePrefix = GPath "/",
                  citeprocResult = CP.Result [] [] [],
                  citeprocResults = mempty,
                  hasFavicon = False
                }
            woven = LW.renderAsText weaveConf $ LW.weaveObject obj
        hasUniqueHtmlIds woven
        it "percent-encodes the paths of documents and files" $ do
          T.unpack woven
            `shouldContain` "href=\"/test/Lilac/WeaveSpec/0307-path-encoding%20b%23.html\""
          T.unpack woven `shouldContain` "href=\"0307-path-encoding%20b%23\""
      (Left errMsg, _) -> it "programmer error" $ expectationFailure errMsg
      _ -> it "programmer error" $ expectationFailure "object a not found"

  describe "0308-global-glossary" $ do
    pathObjs <-
      runIO
        $ LC.readObjectsFrom
          "test/Lilac/WeaveSpec/"
          [ "0308-global-glossary-a",
            "0308-global-glossary-b"
          ]
    let maybeArchive = LC.mkArchive pathObjs
    let objA =
          filter
            (\(path, _) -> "-a" `T.isSuffixOf` T.pack (decodeGPath path))
            pathObjs
    case (maybeArchive, objA) of
      (Right archive, [(path, obj)]) -> do
        let weaveConf =
              WeaveConf
                { projectConf = emptyProjectConf,
                  archive = archive,
                  originObjectPath = path,
                  rootRelativePrefix = GPath "/",
                  citeprocResult = CP.Result [] [] [],
                  citeprocResults = mempty,
                  hasFavicon = False
                }
            woven = LW.renderAsText weaveConf $ LW.weaveObject obj
            bPath :: String
            bPath = "/test/Lilac/WeaveSpec/0308-global-glossary-b.html"
        hasUniqueHtmlIds woven
        it "links the footnotes of a term from another document to that document" $ do
          T.unpack woven `shouldContain` ("href=\"" <> bPath <> "#footnote-x\"")
          T.unpack woven `shouldContain` ("href=\"" <> bPath <> "#footnote-y\"")
          T.unpack woven `shouldNotContain` "href=\"#footnote-"
      (Left errMsg, _) -> it "programmer error" $ expectationFailure errMsg
      _ -> it "programmer error" $ expectationFailure "object a not found"

  expectCiteprocResult
    "0400-citeproc-basic"
    $ Right
      CP.Result
        { resultCitations =
            [ Prose
                { unProse =
                    [ PTokenLink
                        Link
                          { name = [stext "[1]" []],
                            target =
                              LinkTargetURI
                                N.URI
                                  { N.uriScheme = "",
                                    N.uriAuthority = Nothing,
                                    N.uriPath = "#ref-a",
                                    N.uriQuery = "",
                                    N.uriFragment = ""
                                  }
                          }
                        (-1),
                      ptext ", " [],
                      PTokenLink
                        Link
                          { name = [stext "[2]" []],
                            target =
                              LinkTargetURI
                                N.URI
                                  { N.uriScheme = "",
                                    N.uriAuthority = Nothing,
                                    N.uriPath = "#ref-b",
                                    N.uriQuery = "",
                                    N.uriFragment = ""
                                  }
                          }
                        (-1),
                      ptext ", " [],
                      PTokenLink
                        Link
                          { name = [stext "[3]" []],
                            target =
                              LinkTargetURI
                                N.URI
                                  { N.uriScheme = "",
                                    N.uriAuthority = Nothing,
                                    N.uriPath = "#ref-c",
                                    N.uriQuery = "",
                                    N.uriFragment = ""
                                  }
                          }
                        (-1),
                      ptext ", " [],
                      PTokenLink
                        Link
                          { name = [stext "[4]" []],
                            target =
                              LinkTargetURI
                                N.URI
                                  { N.uriScheme = "",
                                    N.uriAuthority = Nothing,
                                    N.uriPath = "#ref-d",
                                    N.uriQuery = "",
                                    N.uriFragment = ""
                                  }
                          }
                        (-1)
                    ]
                }
            ],
          resultBibliography =
            [ ( "a",
                Prose
                  { unProse =
                      [ PTokenDivStart "left-margin",
                        ptext "[1]" [],
                        PTokenDivEnd,
                        PTokenDivStart "right-inline",
                        ptext "D. E. Knuth, " [],
                        ptext "Literate programming" [Italic],
                        ptext ". in CSLI lecture notes, no. no. 27. Stanford, Calif.: Center for the Study of Language; Information, 1992." [],
                        PTokenDivEnd
                      ]
                  }
              ),
              ( "b",
                Prose
                  { unProse =
                      [ PTokenDivStart "left-margin",
                        ptext "[2]" [],
                        PTokenDivEnd,
                        PTokenDivStart "right-inline",
                        ptext "E. W. Dijkstra, \8220Letters to the editor: Go to statement considered harmful,\8221 " [],
                        ptext "Communications of the ACM" [Italic],
                        ptext ", vol. 11, no. 3, pp. 147\8211\&148, Mar. 1968, doi: " [],
                        PTokenLink
                          Link
                            { name = [stext "10.1145/362929.362947" []],
                              target =
                                LinkTargetURI
                                  N.URI
                                    { N.uriScheme = "https:",
                                      N.uriAuthority =
                                        Just
                                          N.URIAuth
                                            { N.uriUserInfo = "",
                                              N.uriRegName = "doi.org",
                                              N.uriPort = ""
                                            },
                                      N.uriPath = "/10.1145/362929.362947",
                                      N.uriQuery = "",
                                      N.uriFragment = ""
                                    }
                            }
                          (-1),
                        ptext "." [],
                        PTokenDivEnd
                      ]
                  }
              ),
              ( "c",
                Prose
                  { unProse =
                      [ PTokenDivStart "left-margin",
                        ptext "[3]" [],
                        PTokenDivEnd,
                        PTokenDivStart "right-inline",
                        ptext "A. M. Turing, \8220On Computable Numbers, with an Application to the Entscheidungsproblem,\8221 " [],
                        ptext "Proceedings of the London Mathematical Society" [Italic],
                        ptext ", vol. s2\8211\&42, no. 1, pp. 230\8211\&265, 1937, doi: " [],
                        PTokenLink
                          Link
                            { name = [stext "10.1112/plms/s2-42.1.230" []],
                              target =
                                LinkTargetURI
                                  N.URI
                                    { N.uriScheme = "https:",
                                      N.uriAuthority =
                                        Just
                                          N.URIAuth
                                            { N.uriUserInfo = "",
                                              N.uriRegName = "doi.org",
                                              N.uriPort = ""
                                            },
                                      N.uriPath = "/10.1112/plms/s2-42.1.230",
                                      N.uriQuery = "",
                                      N.uriFragment = ""
                                    }
                            }
                          (-1),
                        ptext "." [],
                        PTokenDivEnd
                      ]
                  }
              ),
              ( "d",
                Prose
                  { unProse =
                      [ PTokenDivStart "left-margin",
                        ptext "[4]" [],
                        PTokenDivEnd,
                        PTokenDivStart "right-inline",
                        ptext "C. E. Shannon, \8220A Mathematical Theory of Communication,\8221 " [],
                        ptext "Bell System Technical Journal" [Italic],
                        ptext ", vol. 27, no. 3, pp. 379\8211\&423, Jul. 1948, doi: " [],
                        PTokenLink
                          Link
                            { name =
                                [ StyledText {body = "10.1002/j.1538-7305.1948.tb01338.x", style = styleMaskFrom []}
                                ],
                              target =
                                LinkTargetURI
                                  N.URI
                                    { N.uriScheme = "https:",
                                      N.uriAuthority =
                                        Just
                                          N.URIAuth
                                            { N.uriUserInfo = "",
                                              N.uriRegName = "doi.org",
                                              N.uriPort = ""
                                            },
                                      N.uriPath = "/10.1002/j.1538-7305.1948.tb01338.x",
                                      N.uriQuery = "",
                                      N.uriFragment = ""
                                    }
                            }
                          (-1),
                        ptext "." [],
                        PTokenDivEnd
                      ]
                  }
              )
            ],
          resultWarnings = []
        }

  expectCiteprocResult
    "0400-citeproc-no-style"
    $ Left "Found citations without a CSL style"

  expectCiteprocResult
    "0400-citeproc-unknown-key"
    $ Left "Found citation keys that are in no bibliography:\n  @nope ("

  expectCiteprocResult
    "0400-citeproc-no-bibliography"
    $ Left "0400-citeproc-no-bibliography: has citations, but no such line"

  expectCiteprocResult
    "0400-citeproc-two-bibliographies"
    $ Left "0400-citeproc-two-bibliographies: has 2 such lines"

  expectCiteprocResult
    "0400-citeproc-superscript"
    $ Right
      CP.Result
        { resultCitations =
            [ Prose
                { unProse =
                    [ PTokenLink
                        Link
                          { name = [stext "1" [Superscript]],
                            target =
                              LinkTargetURI
                                N.URI
                                  { N.uriScheme = "",
                                    N.uriAuthority = Nothing,
                                    N.uriPath = "#ref-a",
                                    N.uriQuery = "",
                                    N.uriFragment = ""
                                  }
                          }
                        (-1)
                    ]
                }
            ],
          resultBibliography =
            [ ( "a",
                Prose
                  { unProse =
                      [ PTokenDivStart "left-margin",
                        ptext "1." [],
                        PTokenDivEnd,
                        PTokenDivStart "right-inline",
                        ptext "Knuth DE. Literate programming. Stanford, Calif.: Center for the Study of Language; Information; 1992. (CSLI lecture notes; no. 27)." [],
                        PTokenDivEnd
                      ]
                  }
              )
            ],
          resultWarnings = []
        }

  expectCiteprocResult
    "0400-citeproc-smallcaps"
    $ Right
      CP.Result
        { resultCitations =
            [ Prose
                { unProse =
                    [ ptext "[" [],
                      PTokenLink
                        Link
                          { name = [stext "Knuth 1992" []],
                            target =
                              LinkTargetURI
                                N.URI
                                  { N.uriScheme = "",
                                    N.uriAuthority = Nothing,
                                    N.uriPath = "#ref-a",
                                    N.uriQuery = "",
                                    N.uriFragment = ""
                                  }
                          }
                        (-1),
                      ptext "]" []
                    ]
                }
            ],
          resultBibliography =
            [ ( "a",
                Prose
                  { unProse =
                      [ ptext "Knuth, D.E." [Smallcaps],
                        ptext " 1992. " [],
                        ptext "Literate programming" [Italic],
                        ptext ". Center for the Study of Language; Information, Stanford, Calif." []
                      ]
                  }
              )
            ],
          resultWarnings = []
        }

  expectCiteprocResult
    "0400-citeproc-multiline"
    $ Right
      CP.Result
        { resultCitations =
            [ Prose
                { unProse =
                    [ ptext "[" [],
                      PTokenLink
                        Link
                          { name = [stext "Knuth 1992" []],
                            target =
                              LinkTargetURI
                                N.URI
                                  { N.uriScheme = "",
                                    N.uriAuthority = Nothing,
                                    N.uriPath = "#ref-a",
                                    N.uriQuery = "",
                                    N.uriFragment = ""
                                  }
                          }
                        (-1),
                      ptext "]" []
                    ]
                }
            ],
          resultBibliography =
            [ ( "a",
                Prose
                  { unProse =
                      [ ptext "Knuth, D.E." [Smallcaps],
                        ptext " 1992. " [],
                        ptext "Literate programming" [Italic],
                        ptext ". Center for the Study of Language; Information, Stanford, Calif." []
                      ]
                  }
              )
            ],
          resultWarnings = []
        }

  expectCiteprocResult
    "0400-citeproc-multiline-complex"
    $ Right
      CP.Result
        { resultCitations =
            [ Prose
                { unProse =
                    [ ptext "[" [],
                      ptext "bold" [Bold],
                      ptext " " [],
                      ptext "italic" [Italic],
                      ptext " " [],
                      PTokenLink
                        Link
                          { name = [stext "Knuth 1992" []],
                            target =
                              LinkTargetURI
                                N.URI
                                  { N.uriScheme = "",
                                    N.uriAuthority = Nothing,
                                    N.uriPath = "#ref-a",
                                    N.uriQuery = "",
                                    N.uriFragment = ""
                                  }
                          }
                        (-1),
                      ptext " and really " [],
                      ptext "amazing" [Code],
                      ptext " global suffix]" []
                    ]
                }
            ],
          resultBibliography =
            [ ( "a",
                Prose
                  { unProse =
                      [ ptext "Knuth, D.E." [Smallcaps],
                        ptext " 1992. " [],
                        ptext "Literate programming" [Italic],
                        ptext ". Center for the Study of Language; Information, Stanford, Calif." []
                      ]
                  }
              )
            ],
          resultWarnings = []
        }

  expectCiteprocResult
    "0400-citeproc-multiline-complex-list-item"
    $ Right
      CP.Result
        { resultCitations =
            [ Prose
                { unProse =
                    [ ptext "[global " [],
                      PTokenMathFragment
                        MathFragment
                          { parentOid = nilOid,
                            meta = fromList [],
                            body = "1 + 1 = 2"
                          },
                      ptext " " [],
                      ptext "bold" [Bold],
                      ptext " " [],
                      ptext "italic" [Italic],
                      PTokenLink
                        Link
                          { name = [stext "1" []],
                            target = LinkTargetFootnote "@a"
                          }
                        (-999),
                      ptext " " [],
                      PTokenLink
                        Link
                          { name = [stext "Knuth 1992" []],
                            target =
                              LinkTargetURI
                                N.URI
                                  { N.uriScheme = "",
                                    N.uriAuthority = Nothing,
                                    N.uriPath = "#ref-a",
                                    N.uriQuery = "",
                                    N.uriFragment = ""
                                  }
                          }
                        (-1),
                      ptext " and really " [],
                      ptext "amazing" [Code],
                      ptext "; some bit of " [],
                      ptext "@b verbatim" [Verbatim],
                      ptext " for a " [],
                      PTokenLink
                        Link
                          { name = [stext "Turing 1937" []],
                            target =
                              LinkTargetURI
                                N.URI
                                  { N.uriScheme = "",
                                    N.uriAuthority = Nothing,
                                    N.uriPath = "#ref-c",
                                    N.uriQuery = "",
                                    N.uriFragment = ""
                                  }
                          }
                        (-1),
                      ptext " thing global suffix with OID link " [],
                      PTokenLink
                        Link
                          { name = [stext "foo" []],
                            target =
                              LinkTargetOid
                                LinkOid
                                  { oid = nilOid,
                                    name = "foo"
                                  }
                          }
                        (-999),
                      ptext "]" []
                    ]
                }
            ],
          resultBibliography =
            [ ( "a",
                Prose
                  { unProse =
                      [ ptext "Knuth, D.E." [Smallcaps],
                        ptext " 1992. " [],
                        ptext "Literate programming" [Italic],
                        ptext ". Center for the Study of Language; Information, Stanford, Calif." []
                      ]
                  }
              ),
              ( "c",
                Prose
                  { unProse =
                      [ ptext "Turing, A.M." [Smallcaps],
                        ptext " 1937. " [],
                        PTokenLink
                          Link
                            { name = [stext "On Computable Numbers, with an Application to the Entscheidungsproblem" []],
                              target =
                                LinkTargetURI
                                  N.URI
                                    { N.uriScheme = "https:",
                                      N.uriAuthority =
                                        Just
                                          N.URIAuth
                                            { N.uriUserInfo = "",
                                              N.uriRegName = "doi.org",
                                              N.uriPort = ""
                                            },
                                      N.uriPath = "/10.1112/plms/s2-42.1.230",
                                      N.uriQuery = "",
                                      N.uriFragment = ""
                                    }
                            }
                          (-1),
                        ptext ". " [],
                        ptext "Proceedings of the London Mathematical Society" [Italic],
                        ptext " " [],
                        ptext "s2-42" [Italic],
                        ptext ", 1, 230\8211\&265." []
                      ]
                  }
              )
            ],
          resultWarnings = []
        }

  expectCiteprocResult
    "0400-citeproc-multiline-cell-boundary"
    $ Left "unexpected newline"

  expectCiteprocResult
    "0400-citeproc-multiline-cell-boundary-list-item"
    $ Left "unexpected newline"

  expectCiteprocResult
    "0400-citeproc-style-variations"
    $ Right
      CP.Result
        { resultCitations =
            [ Prose
                { unProse =
                    [ ptext "Knuth [" [],
                      PTokenLink
                        Link
                          { name = [stext "1992" []],
                            target =
                              LinkTargetURI
                                N.URI
                                  { N.uriScheme = "",
                                    N.uriAuthority = Nothing,
                                    N.uriPath = "#ref-a",
                                    N.uriQuery = "",
                                    N.uriFragment = ""
                                  }
                          }
                        (-1),
                      ptext "]" []
                    ]
                },
              Prose
                { unProse =
                    [ ptext "[" [],
                      PTokenLink
                        Link
                          { name = [stext "1937" []],
                            target =
                              LinkTargetURI
                                N.URI
                                  { N.uriScheme = "",
                                    N.uriAuthority = Nothing,
                                    N.uriPath = "#ref-c",
                                    N.uriQuery = "",
                                    N.uriFragment = ""
                                  }
                          }
                        (-1),
                      ptext "]" []
                    ]
                }
            ],
          resultBibliography =
            [ ( "a",
                Prose
                  { unProse =
                      [ ptext "Knuth, D.E." [Smallcaps],
                        ptext " 1992. " [],
                        ptext "Literate programming" [Italic],
                        ptext ". Center for the Study of Language; Information, Stanford, Calif." []
                      ]
                  }
              ),
              ( "c",
                Prose
                  { unProse =
                      [ ptext "Turing, A.M." [Smallcaps],
                        ptext " 1937. " [],
                        PTokenLink
                          Link
                            { name = [stext "On Computable Numbers, with an Application to the Entscheidungsproblem" []],
                              target =
                                LinkTargetURI
                                  N.URI
                                    { N.uriScheme = "https:",
                                      N.uriAuthority =
                                        Just
                                          N.URIAuth
                                            { N.uriUserInfo = "",
                                              N.uriRegName = "doi.org",
                                              N.uriPort = ""
                                            },
                                      N.uriPath = "/10.1112/plms/s2-42.1.230",
                                      N.uriQuery = "",
                                      N.uriFragment = ""
                                    }
                            }
                          (-1),
                        ptext ". " [],
                        ptext "Proceedings of the London Mathematical Society" [Italic],
                        ptext " " [],
                        ptext "s2-42" [Italic],
                        ptext ", 1, 230\8211\&265." []
                      ]
                  }
              )
            ],
          resultWarnings = []
        }

mkTestArchive :: GPath -> Object -> IO (Either String (Archive, LC.ExternalFiles))
mkTestArchive gPath object =
  case LC.mkArchive [(gPath, object)] of
    Left errMsg -> pure $ Left errMsg
    Right archive ->
      fmap (archive,) <$> LC.readExternalFiles emptyProjectConf archive

getWovenFromPath :: FilePath -> IO (Either String Text)
getWovenFromPath path = do
  inputOrgFileGPath <- encodeGPath $ "test/Lilac/WeaveSpec/" <> path
  inputOrgFile <- LU.readFrom "test/Lilac/WeaveSpec/" path
  let parseResult =
        MP.runParser
          (runStateT LP.orgDocParser defaultOrgParserState)
          path
          (nilOidOrgDocPrefix <> inputOrgFile)
  case parseResult of
    Left errBundle -> pure . Left $ MP.errorBundlePretty errBundle
    Right (orgDoc, _) -> do
      let object = LC.mkObject orgDoc
      maybeArchive <- mkTestArchive inputOrgFileGPath object
      case maybeArchive of
        Left errMsg -> pure $ Left errMsg
        Right (archive, externalFiles) -> do
          result <-
            LW.prepareCitations
              emptyProjectConf
              inputOrgFileGPath
              object
              externalFiles
          let weaveConf =
                WeaveConf
                  { projectConf = emptyProjectConf,
                    archive = archive,
                    originObjectPath = inputOrgFileGPath,
                    rootRelativePrefix = GPath "/",
                    citeprocResult = result,
                    citeprocResults = mempty,
                    hasFavicon = False
                  }
          pure
            . Right
            . LW.renderAsText weaveConf
            $ LW.weaveObject object

searchOrderedNeedles :: Text -> [Text] -> (String, [Expectation])
searchOrderedNeedles haystackRaw needles =
  (\expectations -> ("sees needles", expectations))
    . reverse
    . fst
    $ foldl' f ([], haystackRaw) needles
  where
    f ::
      ([Expectation], Text) ->
      Text ->
      ([Expectation], Text)
    f (testCases, haystack) needle =
      let (discardMe, foundAndRest) = T.breakOn needle haystack
          discardLen = T.length discardMe
          needleStr = T.unpack needle
          foundAndRestStr = T.unpack foundAndRest
          expectation = foundAndRestStr `shouldStartWith` needleStr
          expectationF =
            expectationFailure
              $ "could not find "
              <> (show $ needleStr)
              <> " in haystack:\n"
              <> (T.unpack haystack)
          remainingHaystack = T.drop discardLen haystack
       in if foundAndRest == T.empty
            then (expectationF : testCases, remainingHaystack)
            else (expectation : testCases, remainingHaystack)

weaveExpect :: FilePath -> [Text] -> Spec
weaveExpect path needles = do
  result <- runIO $ getWovenFromPath path
  describe path $ do
    case result of
      Right haystack -> do
        let (name, expectations) = searchOrderedNeedles haystack needles
        it name $ sequence_ expectations
        hasUniqueHtmlIds haystack --
      Left errMsg -> it "programmer error" $ expectationFailure errMsg

hasUniqueHtmlIds :: Text -> Spec
hasUniqueHtmlIds woven =
  it "has unique HTML ids" $ LW.findDuplicateHtmlIds woven `shouldBe` []

getCiteprocResultFromPath :: FilePath -> IO (Either String (CP.Result Prose))
getCiteprocResultFromPath path = do
  inputOrgFileGPath <- encodeGPath $ "test/Lilac/WeaveSpec/" <> path
  inputOrgFile <- LU.readFrom "test/Lilac/WeaveSpec/" path
  let parseResult =
        MP.runParser
          (runStateT LP.orgDocParser defaultOrgParserState)
          path
          (nilOidOrgDocPrefix <> inputOrgFile)
  case parseResult of
    Left errBundle -> pure . Left $ MP.errorBundlePretty errBundle
    Right (orgDoc, _) -> do
      let object = LC.mkObject orgDoc
      maybeArchive <- mkTestArchive inputOrgFileGPath object
      case maybeArchive of
        Left errMsg -> pure $ Left errMsg
        Right (_, externalFiles) ->
          Right
            <$> LW.prepareCitations
              emptyProjectConf
              inputOrgFileGPath
              object
              externalFiles

expectCiteprocResult :: FilePath -> Either String (CP.Result Prose) -> Spec
expectCiteprocResult path expected = do
  result <- runIO $ getCiteprocResultFromPath path
  describe path $ do
    if
      | Right got <- result,
        Right expectedResult <- expected ->
          it "matches expected result" $ do
            got `shouldBe` expectedResult
      | Left errMsg <- result,
        Left expectedErrorSubstring <- expected ->
          it "has error substring" $ do
            errMsg `shouldContain` expectedErrorSubstring
      | otherwise ->
          it "unexpected type mismatch" $ do
            result `shouldBe` expected
