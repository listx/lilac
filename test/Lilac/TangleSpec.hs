module Lilac.TangleSpec (spec) where

import Data.Text qualified as T
import Lilac.Compile qualified as LC
import Lilac.Parse qualified as LP
import Lilac.Tangle qualified as LT
import Lilac.Types (encodeGPath)
import Relude
  ( Either (Left, Right),
    FilePath,
    String,
    Text,
    first,
    fmap,
    fst,
    map,
    mempty,
    show,
    toString,
    ($),
    (.),
  )
import System.OsPath qualified as P
import Test.Hspec (Spec, expectationFailure, it, runIO, shouldBe)

spec :: Spec
spec = do
  checkExpansion
    ["0101-block-expansion"]
    [ ( "equations.txt",
        T.unlines
          [ "a1",
            "b",
            "a2"
          ]
      )
    ]

  checkExpansion
    ["0101-block-expansion-deeply-nested"]
    [ ( "equations.txt",
        T.unlines
          [ "a1",
            "e",
            "a2"
          ]
      )
    ]

  checkExpansion
    ["0101-block-expansion-prefix"]
    [ ( "equations.txt",
        T.unlines
          [ "  b1",
            "  b2",
            "  b3",
            "a1",
            "  b1",
            "  b2",
            "  b3"
          ]
      )
    ]

  checkExpansion
    ["0101-block-expansion-prefix-nested"]
    [ ( "equations.txt",
        T.unlines
          [ "a1",
            "  b1",
            "  b2",
            "  b3",
            "    c1",
            "    c2"
          ]
      )
    ]

  checkExpansion
    ["0101-block-expansion-prefix-nonspace"]
    [ ( "equations.txt",
        T.unlines
          [ "a1",
            "  -> b1",
            "  -> b2",
            "  -> b3"
          ]
      )
    ]

  checkExpansion
    ["0101-block-expansion-prefix-nonspace-nested"]
    [ ( "equations.txt",
        T.unlines
          [ "a1",
            "  -> b1",
            "  -> b2",
            "  -> b3",
            "  -> -- c1",
            "  -> -- c2"
          ]
      )
    ]

  checkExpansionOfText
    ( T.unlines
        [ ":PROPERTIES:",
          ":ID:       00000000-0000-0000-0000-00000000e014",
          ":END:",
          "",
          "#+header: :tangle a.txt",
          "#+begin_src text",
          "hard break  ",
          " ",
          "x = 1 -- (ref:x)",
          "\t<<b>>",
          "mid",
          "  -- <<b>>",
          "mid",
          "  <<c>>",
          "#+end_src",
          "",
          "#+name: b",
          "#+begin_src text",
          "b1",
          "",
          "b2",
          "#+end_src",
          "",
          "#+name: c",
          "#+begin_src text",
          "",
          "c1  ",
          "#+end_src"
        ]
    )
    [ ( "a.txt",
        T.unlines
          [ "hard break  ",
            " ",
            "x = 1 --",
            "\tb1",
            "",
            "\tb2",
            "mid",
            "  -- b1",
            "  --",
            "  -- b2",
            "mid",
            "",
            "  c1  "
          ]
      )
    ]

  checkExpansionOfText
    ( T.unlines
        [ ":PROPERTIES:",
          ":ID:       00000000-0000-0000-0000-00000000e015",
          ":END:",
          "",
          "#+header: :tangle one.txt",
          "#+begin_src text",
          "a",
          "",
          "#+end_src",
          "",
          "#+header: :tangle two.txt",
          "#+begin_src text",
          "a",
          "",
          "",
          "#+end_src",
          "",
          "#+header: :tangle empty.txt",
          "#+begin_src text",
          "#+end_src"
        ]
    )
    [("one.txt", "a\n\n"), ("two.txt", "a\n\n\n"), ("empty.txt", "")]

  checkExpansionOfText
    ( T.unlines
        [ ":PROPERTIES:",
          ":ID:       00000000-0000-0000-0000-00000000e016",
          ":END:",
          "",
          "#+header: :tangle a.txt",
          "#+begin_src text",
          "    <<c>><<d>>",
          "    <<c>>",
          "    <<nested>>e",
          "    <<c>>",
          "#+end_src",
          "",
          "#+name: c",
          "#+begin_src text",
          "c",
          "",
          "#+end_src",
          "",
          "#+name: nested",
          "#+begin_src text",
          "<<c>>",
          "#+end_src",
          "",
          "#+name: d",
          "#+begin_src text",
          "d",
          "#+end_src"
        ]
    )
    [ ( "a.txt",
        T.unlines
          [ "    c",
            "    d",
            "", --
            "    c",
            "",
            "    c",
            "    e",
            "    c",
            ""
          ]
      )
    ]

  checkExpansionOfText
    ( T.unlines
        [ ":PROPERTIES:",
          ":ID:       00000000-0000-0000-0000-00000000e015",
          ":END:",
          "",
          "#+header: :tangle a.txt",
          "#+begin_src text",
          "a <<b>>,* c",
          "c (ref:x),#+d <<b>>",
          ",* e",
          "#+end_src",
          "",
          "#+name: b",
          "#+begin_src text",
          "B",
          "#+end_src"
        ]
    )
    [ ( "a.txt",
        T.unlines
          [ "a B,* c",
            "c ,#+d B",
            "* e"
          ]
      )
    ]

  checkExpansionOfText
    ( T.unlines
        [ ":PROPERTIES:",
          ":ID:       00000000-0000-0000-0000-00000000e016",
          ":END:",
          "",
          "#+header: :tangle a.txt",
          "#+begin_src text",
          "-- (ref:x) <<b>>",
          "#+end_src",
          "",
          "#+header: :tangle b.txt",
          "#+header: :line-label tangle",
          "#+begin_src text",
          "-- (ref:y) <<b>>",
          "#+end_src",
          "",
          "#+name: b",
          "#+begin_src text",
          "b1",
          "b2",
          "#+end_src"
        ]
    )
    [ ( "a.txt",
        T.unlines
          [ "--  b1",
            "--  b2"
          ]
      ),
      ( "b.txt",
        T.unlines
          [ "-- (ref:y) b1",
            "-- (ref:y) b2"
          ]
      )
    ]

  checkExpansionOfText
    ( T.unlines
        [ ":PROPERTIES:",
          ":ID:       00000000-0000-0000-0000-00000000e017",
          ":END:",
          "",
          "#+header: :tangle a.txt",
          "#+begin_src text",
          "-- <<padded>>",
          "mid",
          "-- <<written>>",
          "mid",
          "  <<padded>>",
          "#+end_src",
          "",
          "#+name: padded",
          "#+begin_src text",
          "<<b>>",
          "<<b>>",
          "#+end_src",
          "",
          "#+name: written",
          "#+begin_src text",
          "<<b>>",
          "",
          "<<b>>",
          "#+end_src",
          "",
          "#+name: b",
          "#+begin_src text",
          "b",
          "#+end_src"
        ]
    )
    [ ( "a.txt",
        T.unlines
          [ "-- b",
            "--",
            "-- b",
            "mid",
            "-- b",
            "--",
            "-- b",
            "mid",
            "  b",
            "",
            "  b"
          ]
      )
    ]

  checkExpansionOfText
    ( T.unlines
        [ ":PROPERTIES:",
          ":ID:       00000000-0000-0000-0000-00000000e018",
          ":END:",
          "",
          "#+header: :tangle a.txt",
          "#+header: :line-label tangle",
          "#+begin_src text",
          "<<b>>(ref:x)",
          "<<b>>",
          "#+end_src",
          "",
          "#+name: b",
          "#+begin_src text",
          "b",
          "#+end_src"
        ]
    )
    [ ( "a.txt",
        T.unlines
          [ "b(ref:x)",
            "",
            "b"
          ]
      )
    ]

  checkExpansionFails
    ["0101-block-expansion-multi-line-not-first"]
    "equations.txt: the Noweb reference \"c\" in block \"a\" (test/Lilac/TangleSpec/0101-block-expansion-multi-line-not-first) expands to more than one line, but only the first Noweb reference on a line may do that"

  checkExpansion
    ["0101-block-expansion-complex"]
    [ ( "equations.txt",
        T.unlines
          [ "a1",
            "b",
            "a2",
            "  c",
            "  c",
            "    d",
            "",
            "    d",
            "    e hello!",
            "  c",
            "a3",
            "g",
            "",
            "h"
          ]
      )
    ]

  checkExpansion
    [ "0101-block-expansion-external-parent",
      "0101-block-expansion-external-child"
    ]
    [ ( "equations.txt",
        T.unlines
          [ "a1",
            "hello from child",
            "a2"
          ]
      )
    ]

  checkExpansion
    [ "0101-block-expansion-external-headingchild-parent",
      "0101-block-expansion-external-headingchild"
    ]
    [ ( "equations.txt",
        T.unlines
          [ "a1",
            "hello from child",
            "a2"
          ]
      )
    ]

  checkExpansion
    [ "0101-block-expansion-external-2-hops-parent",
      "0101-block-expansion-external-2-hops-middleman",
      "0101-block-expansion-external-child"
    ]
    [ ( "equations.txt",
        T.unlines
          [ "a1",
            "hello from middleman",
            "hello from child",
            "a2"
          ]
      )
    ]

  checkExpansion
    [ "0101-block-expansion-external-mutual-a",
      "0101-block-expansion-external-mutual-b"
    ]
    [ ( "equations.txt",
        T.unlines
          [ "hello from a",
            "hello from b",
            "hello from c"
          ]
      )
    ]

  it "loses information" $ do
    let withoutNewline = T.lines "a\nb"
        withNewline = T.lines "a\nb\n"
    T.unlines withoutNewline `shouldBe` T.unlines withNewline

  checkExpansion
    ["0102-pad-between-consecutive-links"]
    [ ( "equations.txt",
        T.unlines
          [ "a1",
            "b1",
            "",
            "b2",
            "a2",
            "  b1",
            "",
            "  b2",
            "",
            "  b3",
            "Even if indentation is different, still pad between them.",
            "  b1",
            "",
            "    b2",
            "",
            "      b3",
            "Even pad for the same block repeated multiple times.",
            "  b1",
            "",
            "  b1",
            "",
            "  b1",
            "Lines with multiple links still count as being consecutive.",
            "  b3",
            "",
            "  b3",
            "",
            "  b1 b2",
            "",
            "  b3",
            "",
            "  b3",
            "No padding if only one link...",
            "  b1",
            "...is by itself."
          ]
      )
    ]

  checkExpansion
    ["0102-pad-between-consecutive-links-except-embedded"]
    [ ( "equations.txt",
        T.unlines
          [ "a1 b1,",
            "a2 b2,",
            "a3 b3"
          ]
      )
    ]

  checkExpansion
    ["0103-shebang"]
    [ ( "a.sh",
        T.unlines
          [ "#!/usr/bin/env bash",
            "a1"
          ]
      )
    ]

checkExpansion :: [FilePath] -> [(FilePath, Text)] -> Spec
checkExpansion paths expectedExpansions = do
  pathObjs <- runIO $ LC.readObjectsFrom "test/Lilac/TangleSpec/" paths
  let maybeArchive = LC.mkArchive pathObjs
  case maybeArchive of
    Left errMsg -> it "programmer error" $ expectationFailure errMsg
    Right archive -> it (show paths) $ do
      (LT.expandRootBlocks archive mempty)
        `shouldBe` (Right $ fmap (first P.unsafeEncodeUtf) expectedExpansions)

checkExpansionFails :: [FilePath] -> String -> Spec
checkExpansionFails paths expectedErrMsg = do
  pathObjs <- runIO $ LC.readObjectsFrom "test/Lilac/TangleSpec/" paths
  let maybeArchive = LC.mkArchive pathObjs
  case maybeArchive of
    Left errMsg -> it "programmer error" $ expectationFailure errMsg
    Right archive -> it (show paths) $ do
      (LT.expandRootBlocks archive mempty)
        `shouldBe` Left expectedErrMsg

checkExpansionOfText :: Text -> [(FilePath, Text)] -> Spec
checkExpansionOfText input expectedExpansions = do
  case LP.parseOrgDoc input of
    Left errTxt -> it "programmer error" . expectationFailure $ toString errTxt
    Right orgDoc -> do
      gpath <- runIO $ encodeGPath "test/Lilac/TangleSpec/text.org"
      let maybeArchive = LC.mkArchive [(gpath, LC.mkObject orgDoc)]
      case maybeArchive of
        Left errMsg -> it "programmer error" $ expectationFailure errMsg
        Right archive -> it (show $ map fst expectedExpansions) $ do
          (LT.expandRootBlocks archive mempty)
            `shouldBe` (Right $ fmap (first P.unsafeEncodeUtf) expectedExpansions)
