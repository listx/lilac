module Lilac.CompileSpec (spec) where

import Data.Graph qualified as G
import Data.Text qualified as T
import Data.Tree
  ( Tree (Node, rootLabel, subForest),
  )
import Lilac.Compile qualified as LC
import Lilac.Parse qualified as LP
import Lilac.Types
  ( Archive (backlinks, symbols),
    GTOC (GTOC),
    LinkOid (LinkOid, name, oid),
    Object (orgDoc),
    OrgDoc (oid),
    decodeGPath,
    emptyGPath,
    encodeGPath,
    fromWords,
    gciToObjPath,
  )
import Lilac.Types.Internal (GPath (GPath))
import Lilac.Util qualified as LU
import Relude
  ( Either (Left, Right),
    FilePath,
    Int,
    Maybe (Just, Nothing),
    MonadFail,
    String,
    fail,
    fst,
    isRight,
    map,
    pure,
    show,
    snd,
    toString,
    traverse,
    ($),
    (.),
    (<>),
  )
import Relude.Extra.Map (keys, lookup, toPairs)
import System.FilePath (takeFileName)
import Test.Hspec
  ( Spec,
    describe,
    expectationFailure,
    it,
    runIO,
    shouldBe,
    shouldSatisfy,
  )

spec :: Spec
spec = do
  checkExternalLinkOids
    "0400-no-external-symbols-code-blocks"
    []

  checkExternalLinkOids
    "0400-no-external-symbols-complex"
    []

  checkExternalLinkOids
    "0400-external-symbols"
    [ LinkOid
        { oid = fromWords 0xffffffff00000000 0x000000000000d001,
          name = "a"
        }
    ]

  checkExternalLinkOids
    "0400-external-symbols-newlines"
    [ LinkOid
        { oid = fromWords 0xffffffff00000000 0x000000000000d001,
          name = "Hello World"
        },
      LinkOid
        { oid = fromWords 0xffffffff00000000 0x000000000000d001,
          name = "a b c d e"
        }
    ]

  expectArchiveError
    ["0401-broken-links-noweb"]
    ( toString
        $ T.intercalate
          "\n"
          [ "Found Noweb references to blocks that don't exist:",
            "  id:00000000-0000-0000-0000-00000000d003::x in block \"a\" (test/Lilac/CompileSpec/0401-broken-links-noweb)",
            "  id:00000000-0000-0000-0000-00000000d000::c in block \"b\" (test/Lilac/CompileSpec/0401-broken-links-noweb)",
            "    a block of that name is in test/Lilac/CompileSpec/0401-broken-links-noweb; refer to it as <<"
              <> "id:00000000-0000-0000-0000-00000000d003::c>>",
            "If one of them is code that only looks like a Noweb reference, write \"@<<\" for its \"<<\", or turn off the Noweb references of its block with \"#+header: :noweb off\"."
          ]
    )

  expectArchiveError
    ["0401-broken-links-prose-cells"]
    ( toString
        $ T.intercalate
          "\n"
          [ "Found broken links:",
            "  id:00000000-0000-0000-0000-00000000d010::definition (test/Lilac/CompileSpec/0401-broken-links-prose-cells)",
            "  id:00000000-0000-0000-0000-00000000d010::figure-caption (test/Lilac/CompileSpec/0401-broken-links-prose-cells)",
            "  id:00000000-0000-0000-0000-00000000d010::footnote (test/Lilac/CompileSpec/0401-broken-links-prose-cells)",
            "  id:00000000-0000-0000-0000-00000000d010::table-caption (test/Lilac/CompileSpec/0401-broken-links-prose-cells)",
            "  id:00000000-0000-0000-0000-00000000d010::table-cell (test/Lilac/CompileSpec/0401-broken-links-prose-cells)",
            "  id:00000000-0000-0000-0000-00000000d010::term (test/Lilac/CompileSpec/0401-broken-links-prose-cells)"
          ]
    )

  expectArchiveError
    ["0401-broken-links-citations"]
    ( toString
        $ T.intercalate
          "\n"
          [ "Found broken links:",
            "  id:00000000-0000-0000-0000-00000000d017::citation-prefix (test/Lilac/CompileSpec/0401-broken-links-citations)",
            "  id:00000000-0000-0000-0000-00000000d017::citation-suffix (test/Lilac/CompileSpec/0401-broken-links-citations)",
            "  id:00000000-0000-0000-0000-00000000d017::cite-prefix (test/Lilac/CompileSpec/0401-broken-links-citations)",
            "  id:00000000-0000-0000-0000-00000000d017::cite-suffix (test/Lilac/CompileSpec/0401-broken-links-citations)"
          ]
    )

  expectArchiveError
    ["0401-broken-links-paragraph"]
    ( toString
        $ T.intercalate
          "\n"
          [ "Found broken links:",
            "  id:00000000-0000-0000-0000-00000000d004::foo (test/Lilac/CompileSpec/0401-broken-links-paragraph)"
          ]
    )

  expectArchiveError
    ["0401-broken-links-unknown-id"]
    ( toString
        $ T.intercalate
          "\n"
          [ "Found broken links:",
            "  id:00000000-0000-0000-0000-00000000d021 (test/Lilac/CompileSpec/0401-broken-links-unknown-id): no document or heading has this ID",
            "No document or heading in the archive has the ID of a link marked above. If it is the ID of another document, compile that document, and give its object to \"lilac archive\" too (the Makefile of \"lilac init\" compiles every Org file of the project, but not those in site, vendor, or hidden directories)."
          ]
    )

  expectArchiveError
    ["0401-broken-links-orgmode-link-type"]
    ( toString
        $ T.intercalate
          "\n"
          [ "Found broken links:",
            "  id:00000000-0000-0000-0000-00000000d022::doi:10.1093/comjnl/27.2.97 (test/Lilac/CompileSpec/0401-broken-links-orgmode-link-type): \"doi:\" is a type of link in Orgmode, which Lilac doesn't support, so this is taken as the name of a cell"
          ]
    )

  expectArchiveError
    ["0401-broken-links-heading-text"]
    ( toString
        $ T.intercalate
          "\n"
          [ "Found broken links:",
            "  id:00000000-0000-0000-0000-00000000d023::#heading (test/Lilac/CompileSpec/0401-broken-links-heading-text): a link to a heading by its CUSTOM_ID in Orgmode, which Lilac doesn't support; link to the :ID: of the heading instead",
            "  id:00000000-0000-0000-0000-00000000d023::*Heading (test/Lilac/CompileSpec/0401-broken-links-heading-text): a link to a heading by its text in Orgmode, which Lilac doesn't support; link to the :ID: of the heading instead"
          ]
    )

  expectArchiveOk
    ["0401-broken-links-paragraph-ok"]

  expectArchiveOk
    ["0401-broken-links-rich-block-ok"]

  expectArchiveError
    ["0401-broken-links-line-label"]
    ( toString
        $ T.intercalate
          "\n"
          [ "Found broken links:",
            "  id:00000000-0000-0000-0000-00000000d004::(foo) (test/Lilac/CompileSpec/0401-broken-links-line-label)"
          ]
    )

  expectArchiveOk
    [ "0401-broken-links-multi-ok",
      "0401-broken-links-multi-ok-dependency"
    ]

  expectArchiveOk
    [ "0401-broken-links-multi-ok-alternates-parent",
      "0401-broken-links-multi-ok-alternates-child"
    ]

  expectArchiveError
    ["0405-noweb-links-to-non-blocks"]
    ( toString
        $ T.intercalate
          "\n"
          [ "Found Noweb references to something other than a source block:",
            "  id:00000000-0000-0000-0000-00000000d050 in block \"a\" (test/Lilac/CompileSpec/0405-noweb-links-to-non-blocks)",
            "  id:00000000-0000-0000-0000-00000000d050::eq in block \"a\" (test/Lilac/CompileSpec/0405-noweb-links-to-non-blocks)",
            "  id:00000000-0000-0000-0000-00000000d050::ex in block \"a\" (test/Lilac/CompileSpec/0405-noweb-links-to-non-blocks)",
            "  id:00000000-0000-0000-0000-00000000d050::tbl in block \"a\" (test/Lilac/CompileSpec/0405-noweb-links-to-non-blocks)"
          ]
    )

  expectArchiveError
    ["0405-noweb-links-to-line-labels"]
    ( toString
        $ T.intercalate
          "\n"
          [ "Found Noweb references to something other than a source block:",
            "  id:00000000-0000-0000-0000-00000000d051::(x) in block \"a\" (test/Lilac/CompileSpec/0405-noweb-links-to-line-labels)"
          ]
    )

  expectArchiveError
    [ "0408-links-to-hidden-index-blocks-a",
      "0408-links-to-hidden-index-blocks-b"
    ]
    ( toString
        $ T.intercalate
          "\n"
          [ "Found links to index blocks, which are not woven unless they have \"#+header: :hidden false\":",
            "  id:00000000-0000-0000-0000-00000000d080::index (test/Lilac/CompileSpec/0408-links-to-hidden-index-blocks-a)"
          ]
    )

  expectArchiveError
    ["0409-file-links-to-documents-a", "0409-file-links-to-documents-b.org"]
    ( toString
        $ T.intercalate
          "\n"
          [ "Found \"[[file:...]]\" links to Lilac documents, which can only be linked to by their ID:",
            "  0409-file-links-to-documents-b.org (test/Lilac/CompileSpec/0409-file-links-to-documents-a): link to it as [[id:00000000-0000-0000-0000-00000000d091]]"
          ]
    )

  expectArchiveError
    ["0409-file-links-to-documents-citation", "0409-file-links-to-documents-b.org"]
    ( toString
        $ T.intercalate
          "\n"
          [ "Found \"[[file:...]]\" links to Lilac documents, which can only be linked to by their ID:",
            "  0409-file-links-to-documents-b.org (test/Lilac/CompileSpec/0409-file-links-to-documents-citation): link to it as [[id:00000000-0000-0000-0000-00000000d091]]"
          ]
    )

  expectArchiveError
    ["0406-broken-noweb-links"]
    ( toString
        $ T.intercalate
          "\n"
          [ "Found Noweb references to blocks that don't exist:",
            "  id:00000000-0000-0000-0000-00000000d060::b) in block \"shift\" (test/Lilac/CompileSpec/0406-broken-noweb-links)",
            "If one of them is code that only looks like a Noweb reference, write \"@<<\" for its \"<<\", or turn off the Noweb references of its block with \"#+header: :noweb off\"."
          ]
    )

  expectArchiveError
    ["0407-broken-noweb-links-elsewhere-a", "0407-broken-noweb-links-elsewhere-b"]
    ( toString
        $ T.intercalate
          "\n"
          [ "Found Noweb references to blocks that don't exist:",
            "  id:00000000-0000-0000-0000-00000000d070::b in the block tangled to \"a.txt\" (test/Lilac/CompileSpec/0407-broken-noweb-links-elsewhere-a)",
            "    a block of that name is in test/Lilac/CompileSpec/0407-broken-noweb-links-elsewhere-b; refer to it as <<"
              <> "id:00000000-0000-0000-0000-00000000d071::b>>",
            "If one of them is code that only looks like a Noweb reference, write \"@<<\" for its \"<<\", or turn off the Noweb references of its block with \"#+header: :noweb off\"."
          ]
    )

  expectArchiveError
    ["0407-broken-links-elsewhere-a", "0407-broken-links-elsewhere-b"]
    ( toString
        $ T.intercalate
          "\n"
          [ "Found broken links:",
            "  id:00000000-0000-0000-0000-00000000d072::(x) (test/Lilac/CompileSpec/0407-broken-links-elsewhere-a)",
            "    a line label of that name is in test/Lilac/CompileSpec/0407-broken-links-elsewhere-b; link to it as [[id:00000000-0000-0000-0000-00000000d073::(x)]]",
            "  id:00000000-0000-0000-0000-00000000d072::b (test/Lilac/CompileSpec/0407-broken-links-elsewhere-a)",
            "    a cell of that name is in test/Lilac/CompileSpec/0407-broken-links-elsewhere-b; link to it as [[id:00000000-0000-0000-0000-00000000d073::b]]",
            "  id:00000000-0000-0000-0000-00000000d072::nope (test/Lilac/CompileSpec/0407-broken-links-elsewhere-a)",
            "  id:00000000-0000-0000-0000-00000000d072::tbl:t (test/Lilac/CompileSpec/0407-broken-links-elsewhere-a)",
            "    a cell of that name is in test/Lilac/CompileSpec/0407-broken-links-elsewhere-b; link to it as [[id:00000000-0000-0000-0000-00000000d073::tbl:t]]"
          ]
    )

  checkDocSymbols
    [ "0402-doc-symbols-empty-object-a",
      "0402-doc-symbols-empty-object-b"
    ]

  checkBacklinkPaths
    [ "0403-backlinks-empty-object-a",
      "0403-backlinks-empty-object-b",
      "0403-backlinks-empty-object-c"
    ]
    [ ("0403-backlinks-empty-object-a", ["0403-backlinks-empty-object-b"]),
      ("0403-backlinks-empty-object-c", ["0403-backlinks-empty-object-b"])
    ]

  expectArchiveError
    [ "0007-blocks-duplicate-tangle-paths-across-objs-a",
      "0007-blocks-duplicate-tangle-paths-across-objs-b"
    ]
    ( toString
        $ T.intercalate
          "\n"
          [ "Found duplicate tangle paths:",
            "  foo/bar (test/Lilac/CompileSpec/0007-blocks-duplicate-tangle-paths-across-objs-a, test/Lilac/CompileSpec/0007-blocks-duplicate-tangle-paths-across-objs-b)"
          ]
    )

  expectArchiveError
    ["0007-blocks-tangle-path-as-directory"]
    ( toString
        $ T.intercalate
          "\n"
          [ "Found tangle paths that other tangle paths need as a directory:",
            "  foo (test/Lilac/CompileSpec/0007-blocks-tangle-path-as-directory) is the directory of foo/bar (test/Lilac/CompileSpec/0007-blocks-tangle-path-as-directory)"
          ]
    )

  expectArchiveError
    [ "0404-duplicate-doc-oids-a",
      "0404-duplicate-doc-oids-b"
    ]
    ( toString
        $ T.intercalate
          "\n"
          [ "Found duplicate OIDs:",
            "  00000000-0000-0000-0000-00000000d040 (test/Lilac/CompileSpec/0404-duplicate-doc-oids-a, test/Lilac/CompileSpec/0404-duplicate-doc-oids-b)"
          ]
    )

  expectArchiveError
    ["0404-duplicate-heading-oids-a", "0404-duplicate-heading-oids-b"]
    ( toString
        $ T.intercalate
          "\n"
          [ "Found duplicate OIDs:",
            "  00000000-0000-0000-0000-00000000d042 (test/Lilac/CompileSpec/0404-duplicate-heading-oids-a, test/Lilac/CompileSpec/0404-duplicate-heading-oids-b)"
          ]
    )

  checkCycles
    ["0100-dag-no-loops"]
    []

  checkCycles
    ["0100-dag-self-loop"]
    [ Node
        { rootLabel =
            LinkOid
              { oid = fromWords 0x0000000000000000 0x000000000000e001,
                name = "f:a"
              },
          subForest = []
        }
    ]

  checkCycles
    ["0100-dag-self-loop-heading"]
    [ Node
        { rootLabel =
            LinkOid
              { oid = fromWords 0x0000000000000000 0x000000000000e001,
                name = "f:a"
              },
          subForest = []
        }
    ]

  checkCycles
    ["0100-dag-self-loop-line-labels"]
    [ Node
        { rootLabel =
            LinkOid
              { oid = fromWords 0x0000000000000000 0x000000000000e020,
                name = "f:a"
              },
          subForest = []
        }
    ]

  checkCycles
    ["0100-dag-self-loops"]
    [ Node
        { rootLabel =
            LinkOid
              { oid = fromWords 0x0000000000000000 0x000000000000e003,
                name = "f:a"
              },
          subForest = []
        },
      Node
        { rootLabel =
            LinkOid
              { oid = fromWords 0x0000000000000000 0x000000000000e003,
                name = "f:b"
              },
          subForest = []
        }
    ]

  checkCycles
    ["0100-dag-2-node-loop"]
    [ Node
        { rootLabel =
            LinkOid
              { oid = fromWords 0x0000000000000000 0x000000000000e004,
                name = "f:a"
              },
          subForest =
            [ Node
                { rootLabel =
                    LinkOid
                      { oid = fromWords 0x0000000000000000 0x000000000000e004,
                        name = "f:b"
                      },
                  subForest = []
                }
            ]
        }
    ]

  checkCycles
    ["0100-dag-2-node-loop-heading"]
    [ Node
        { rootLabel =
            LinkOid
              { oid = fromWords 0x0000000000000000 0x000000000000e004,
                name = "f:a"
              },
          subForest =
            [ Node
                { rootLabel =
                    LinkOid
                      { oid = fromWords 0x0000000000000000 0x000000000000e004,
                        name = "f:b"
                      },
                  subForest = []
                }
            ]
        }
    ]

  checkCycles
    ["0100-dag-3-node-loop"]
    [ Node
        { rootLabel =
            LinkOid
              { oid = fromWords 0x0000000000000000 0x000000000000e005,
                name = "f:a"
              },
          subForest =
            [ Node
                { rootLabel =
                    LinkOid
                      { oid = fromWords 0x0000000000000000 0x000000000000e005,
                        name = "f:b"
                      },
                  subForest =
                    [ Node
                        { rootLabel =
                            LinkOid
                              { oid =
                                  fromWords
                                    0x0000000000000000
                                    0x000000000000e005,
                                name = "f:c"
                              },
                          subForest = []
                        }
                    ]
                }
            ]
        }
    ]

  checkCycles
    ["0100-dag-complex-loops"]
    [ Node
        { rootLabel =
            LinkOid
              { oid = fromWords 0x0000000000000000 0x000000000000e006,
                name = "f:a"
              },
          subForest =
            [ Node
                { rootLabel =
                    LinkOid
                      { oid = fromWords 0x0000000000000000 0x000000000000e006,
                        name = "f:b"
                      },
                  subForest =
                    [ Node
                        { rootLabel =
                            LinkOid
                              { oid =
                                  fromWords
                                    0x0000000000000000
                                    0x000000000000e006,
                                name = "f:c"
                              },
                          subForest = []
                        },
                      Node
                        { rootLabel =
                            LinkOid
                              { oid =
                                  fromWords
                                    0x0000000000000000
                                    0x000000000000e006,
                                name = "f:d"
                              },
                          subForest = []
                        }
                    ]
                }
            ]
        },
      Node
        { rootLabel =
            LinkOid
              { oid = fromWords 0x0000000000000000 0x000000000000e006,
                name = "f:e"
              },
          subForest = []
        }
    ]

  checkCycles
    [ "0100-dag-2-node-loop-2-files-parent",
      "0100-dag-2-node-loop-2-files-child"
    ]
    [ Node
        { rootLabel =
            LinkOid
              { oid = fromWords 0x0000000000000000 0x000000000000f004,
                name = "a"
              },
          subForest =
            [ Node
                { rootLabel =
                    LinkOid
                      { oid = fromWords 0x0000000000000000 0x000000000000f005,
                        name = "b"
                      },
                  subForest = []
                }
            ]
        }
    ]

  checkCycles
    [ "0100-dag-2-node-loop-2-files-parent-heading",
      "0100-dag-2-node-loop-2-files-child"
    ]
    [ Node
        { rootLabel =
            LinkOid
              { oid = fromWords 0x0000000000000000 0x000000000000f004,
                name = "a"
              },
          subForest =
            [ Node
                { rootLabel =
                    LinkOid
                      { oid = fromWords 0x0000000000000000 0x000000000000f005,
                        name = "b"
                      },
                  subForest = []
                }
            ]
        }
    ]

  checkCycles
    [ "0100-dag-3-node-loop-3-files-parent",
      "0100-dag-3-node-loop-3-files-middleman",
      "0100-dag-3-node-loop-3-files-child"
    ]
    [ Node
        { rootLabel =
            LinkOid
              { oid = fromWords 0x0000000000000000 0x000000000000f006,
                name = "a"
              },
          subForest =
            [ Node
                { rootLabel =
                    LinkOid
                      { oid = fromWords 0x0000000000000000 0x000000000000f007,
                        name = "b"
                      },
                  subForest =
                    [ Node
                        { rootLabel =
                            LinkOid
                              { oid =
                                  fromWords
                                    0x0000000000000000
                                    0x000000000000f008,
                                name = "c"
                              },
                          subForest = []
                        }
                    ]
                }
            ]
        }
    ]

  expectGTOC
    ["0105/foo.org"]
    (Right . GTOC $ Node emptyGPath [])

  expectGTOC
    [ "0105/foo.org",
      "0105/index.org"
    ]
    (Right . GTOC $ Node (GPath "test/Lilac/CompileSpec/0105/index.lobj") [])

  expectGTOC
    [ "0105/basic/foo.org",
      "0105/basic/bar.org",
      "0105/basic/index.org"
    ]
    ( Right
        . GTOC
        $ Node
          (GPath "test/Lilac/CompileSpec/0105/basic/index.lobj")
          [ Node (GPath "test/Lilac/CompileSpec/0105/basic/foo.lobj") [],
            Node (GPath "test/Lilac/CompileSpec/0105/basic/bar.lobj") []
          ]
    )

  expectGTOC
    [ "0105/invalid-paths/index.org"
    ]
    ( Left
        ( toString
            $ T.intercalate
              "\n"
              [ "Found bad entries in index blocks:",
                "  \"dir1\" in test/Lilac/CompileSpec/0105/invalid-paths/index.lobj: the archive has no object test/Lilac/CompileSpec/0105/invalid-paths/dir1/index.lobj",
                "  \"README.org\" in test/Lilac/CompileSpec/0105/invalid-paths/index.lobj: the archive has no object test/Lilac/CompileSpec/0105/invalid-paths/README.lobj",
                "  \"../up.org\" in test/Lilac/CompileSpec/0105/invalid-paths/index.lobj: it has to be a path inside the directory of its index, without \"..\"",
                "  \"/abs.org\" in test/Lilac/CompileSpec/0105/invalid-paths/index.lobj: it has to be a path inside the directory of its index, without \"..\""
              ]
        )
    )

  expectGTOC
    [ "0105/invalid-paths-self/index.org"
    ]
    ( Left
        ( toString
            $ T.intercalate
              "\n"
              [ "Found bad entries in index blocks:",
                "  \"index.org\" in test/Lilac/CompileSpec/0105/invalid-paths-self/index.lobj: an index cannot list itself",
                "  \"dir1\" in test/Lilac/CompileSpec/0105/invalid-paths-self/index.lobj: the archive has no object test/Lilac/CompileSpec/0105/invalid-paths-self/dir1/index.lobj",
                "  \"README.org\" in test/Lilac/CompileSpec/0105/invalid-paths-self/index.lobj: the archive has no object test/Lilac/CompileSpec/0105/invalid-paths-self/README.lobj"
              ]
        )
    )

  expectGTOC
    [ "0105/normalized/index.org",
      "0105/normalized/foo.org",
      "0105/normalized/sub/index.org"
    ]
    ( Right
        . GTOC
        $ Node
          (GPath "test/Lilac/CompileSpec/0105/normalized/index.lobj")
          [ Node (GPath "test/Lilac/CompileSpec/0105/normalized/foo.lobj") [],
            Node (GPath "test/Lilac/CompileSpec/0105/normalized/sub/index.lobj") []
          ]
    )

  expectGTOC
    [ "0105/duplicate/index.org",
      "0105/duplicate/foo.org"
    ]
    ( Left
        ( toString
            $ T.intercalate
              "\n"
              [ "Found bad entries in index blocks:",
                "  \"./foo.org\" in test/Lilac/CompileSpec/0105/duplicate/index.lobj: it is listed more than once"
              ]
        )
    )

  expectGTOC
    [ "0105/index-suffix/index.org",
      "0105/index-suffix/appendix-index.org",
      "0105/index-suffix/foo.org"
    ]
    ( Right
        . GTOC
        $ Node
          (GPath "test/Lilac/CompileSpec/0105/index-suffix/index.lobj")
          [ Node (GPath "test/Lilac/CompileSpec/0105/index-suffix/appendix-index.lobj") [],
            Node (GPath "test/Lilac/CompileSpec/0105/index-suffix/foo.lobj") []
          ]
    )

  describe "cumulativeOffsets sanity check" $ do
    it "works for empty case" $ do
      let input = [] :: [(Int, String)]
          output = [] :: [(Int, String)]
      LC.cumulativeOffsets input `shouldBe` output
    it "works for simple case" $ do
      let input = [(3, "a"), (9, "b"), (1, "c"), (2, "d")] :: [(Int, String)]
          output = [(0, "a"), (3, "b"), (12, "c"), (13, "d")] :: [(Int, String)]
      LC.cumulativeOffsets input `shouldBe` output

checkExternalLinkOids :: FilePath -> [LinkOid] -> Spec
checkExternalLinkOids path expectedExternalOids = do
  it path $ do
    (Right od) <- read
    LC.findExternalOids od `shouldBe` expectedExternalOids
  where
    read = do
      input <- LU.readFrom "test/Lilac/CompileSpec/" path
      pure $ LP.parseOrgDoc input

expectArchiveError :: [FilePath] -> String -> Spec
expectArchiveError paths expected = do
  it (show paths) $ do
    pathObjs <- LC.readObjectsFrom "test/Lilac/CompileSpec/" paths
    let maybeArchive = LC.mkArchive pathObjs
    maybeArchive `shouldBe` (Left expected)

expectArchiveOk :: [FilePath] -> Spec
expectArchiveOk paths = do
  it (show paths) $ do
    pathObjs <- LC.readObjectsFrom "test/Lilac/CompileSpec/" paths
    let maybeArchive = LC.mkArchive pathObjs
    maybeArchive `shouldSatisfy` isRight

checkCycles :: [FilePath] -> [G.Tree LinkOid] -> Spec
checkCycles paths expectedCycles = do
  pathObjs <- runIO $ LC.readObjectsFrom "test/Lilac/CompileSpec/" paths
  let maybeArchive = LC.mkArchive pathObjs
  case maybeArchive of
    Left errMsg -> it "programmer error" $ expectationFailure errMsg
    Right archive -> it (show paths) $ do
      (LC.findCycles archive) `shouldBe` expectedCycles

checkDocSymbols :: [FilePath] -> Spec
checkDocSymbols paths = do
  pathObjs <- runIO $ LC.readObjectsFrom "test/Lilac/CompileSpec/" paths
  let maybeArchive = LC.mkArchive pathObjs
  case maybeArchive of
    Left errMsg -> it "programmer error" $ expectationFailure errMsg
    Right archive -> it (show paths) $ do
      map (getDocPath archive . snd) pathObjs
        `shouldBe` map (Just . fst) pathObjs
  where
    getDocPath :: Archive -> Object -> Maybe GPath
    getDocPath archive obj = do
      gci <- lookup (LinkOid {oid = obj.orgDoc.oid, name = ""}) archive.symbols
      gciToObjPath archive gci

checkBacklinkPaths :: [FilePath] -> [(FilePath, [FilePath])] -> Spec
checkBacklinkPaths paths expected = do
  pathObjs <- runIO $ LC.readObjectsFrom "test/Lilac/CompileSpec/" paths
  let maybeArchive = LC.mkArchive pathObjs
  case maybeArchive of
    Left errMsg -> it "programmer error" $ expectationFailure errMsg
    Right archive -> it (show paths) $ do
      map
        (\(to, froms) -> (fileName to, map fileName (keys froms)))
        (toPairs archive.backlinks)
        `shouldBe` expected
  where
    fileName :: GPath -> FilePath
    fileName = takeFileName . decodeGPath

expectGTOC :: [FilePath] -> Either String GTOC -> Spec
expectGTOC paths expected = do
  it (show paths) $ do
    pathObjs <- LC.readObjectsFrom "test/Lilac/CompileSpec/" paths
    pathObjs' <- orgToLobj pathObjs
    LC.mkGTOC pathObjs' `shouldBe` expected
  where
    orgToLobj ::
      (MonadFail m) =>
      [(GPath, Object)] ->
      m [(GPath, Object)]
    orgToLobj pairs = do
      traverse reencode transformed
      where
        transformed :: [(T.Text, Object)]
        transformed = map transformPath pairs

        transformPath :: (GPath, Object) -> (T.Text, Object)
        transformPath (gp, obj) =
          let path = T.pack $ decodeGPath gp
              newPath =
                if ".org" `T.isSuffixOf` path
                  then (T.dropEnd 4 path) <> ".lobj"
                  else path
           in (newPath, obj)

        reencode :: (MonadFail m) => (T.Text, Object) -> m (GPath, Object)
        reencode (t, obj) =
          case encodeGPath (T.unpack t) of
            Just newGp -> pure (newGp, obj)
            Nothing ->
              fail
                $ "Failed to re-encode path: "
                <> T.unpack t
