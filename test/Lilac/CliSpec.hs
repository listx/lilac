module Lilac.CliSpec (spec) where

import Control.Concurrent (threadDelay)
import Control.Exception (IOException, bracket, try)
import Data.Text qualified as T
import Network.Socket qualified as N
import Network.Socket.ByteString qualified as N
import Relude
  ( Bool (False, True),
    ByteString,
    FilePath,
    IO,
    Int,
    Maybe (Nothing),
    String,
    Text,
    Word8,
    appendFileText,
    decodeUtf8,
    filterM,
    fmap,
    for_,
    fromMaybe,
    isNothing,
    not,
    pure,
    readFileBS,
    rightToMaybe,
    show,
    sort,
    toString,
    unless,
    when,
    writeFileBS,
    writeFileText,
    ($),
    (-),
    (.),
    (<$>),
    (<>),
    (=<<),
    (==),
  )
import System.Directory
  ( createDirectory,
    createDirectoryIfMissing,
    createDirectoryLink,
    createFileLink,
    doesDirectoryExist,
    doesFileExist,
    doesPathExist,
    executable,
    findExecutable,
    getModificationTime,
    getPermissions,
    listDirectory,
    makeAbsolute,
    pathIsSymbolicLink,
    removeDirectoryRecursive,
    removeFile,
    setOwnerExecutable,
    setOwnerWritable,
    setPermissions,
  )
import System.Exit (ExitCode (ExitFailure, ExitSuccess))
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import System.Process.Typed
  ( nullStream,
    proc,
    readProcess,
    setStderr,
    setStdout,
    setWorkingDir,
    withProcessTerm,
  )
import Test.Hspec
  ( Spec,
    around,
    describe,
    expectationFailure,
    it,
    shouldBe,
    shouldContain,
    shouldNotContain,
    shouldReturn,
  )

spec :: Spec
spec = around withProject $ do
  describe "lilac init" $ do
    it "says to run git init outside of a Git working tree" $ \_ -> do
      withSystemTempDirectory "lilac-cli-no-git" $ \dir -> do
        (exitCode, output) <- runIn dir "lilac" ["init"]
        exitCode `shouldBe` ExitSuccess
        toString output `shouldContain` "Done. Run `git init`, then `git add`"
    it "writes the starter files, and tangles and weaves them" $ \dir -> do
      missing <-
        filterM
          (fmap not . doesFileExist . (dir </>))
          [ "index.org",
            "Lilac.toml",
            "Makefile",
            ".gitignore",
            ".gitattributes",
            ".git-orderfile",
            "hello-world.larc",
            "site/index.html"
          ]
      missing `shouldBe` []
    it "refuses to overwrite an existing project" $ \dir -> do
      indexOrg <- readFileBS (dir </> "index.org")
      (exitCode, output) <- runIn dir "lilac" ["init"]
      exitCode `shouldBe` ExitFailure 1
      toString output `shouldContain` "would overwrite these existing files"
      readFileBS (dir </> "index.org") `shouldReturn` indexOrg
    it "refuses to overwrite a site that is already there" $ \dir -> do
      let fresh = dir </> "fresh" --
      createDirectoryIfMissing True $ fresh </> "site" </> "vendor"
      writeFileText (fresh </> "site" </> "index.html") "mine"
      (exitCode, output) <- runIn fresh "lilac" ["init"]
      exitCode `shouldBe` ExitFailure 1
      toString output `shouldContain` "\n  site"
      readFileBS (fresh </> "site" </> "index.html") `shouldReturn` "mine"
      doesDirectoryExist (fresh </> "site" </> "vendor") `shouldReturn` True
      doesFileExist (fresh </> "index.org") `shouldReturn` False
    it "refuses to overwrite a .objects file that is already there" $ \dir -> do
      let fresh = dir </> "fresh"
      createDirectory fresh
      writeFileText (fresh </> ".objects") "mine"
      (exitCode, output) <- runIn fresh "lilac" ["init"]
      exitCode `shouldBe` ExitFailure 1
      toString output `shouldContain` "\n  .objects"
      listDirectory fresh `shouldReturn` [".objects"]
      readFileBS (fresh </> ".objects") `shouldReturn` "mine"
    it "refuses to overwrite a vendor directory if it would download into it" $ \dir -> do
      let fresh = dir </> "fresh" --
          mine = fresh </> "vendor" </> "source-fonts" </> "mine.txt"
      createDirectoryIfMissing True $ fresh </> "vendor" </> "source-fonts"
      writeFileText mine "mine"
      (exitCode, output) <- runIn fresh "lilac" ["init", "--only-local-imports"]
      exitCode `shouldBe` ExitFailure 1
      toString output `shouldContain` "\n  vendor"
      listDirectory fresh `shouldReturn` ["vendor"]
      readFileBS mine `shouldReturn` "mine"
      runInOk fresh "lilac" ["init"]
      readFileBS mine `shouldReturn` "mine"
    it "says that make failed, without a backtrace" $ \dir -> do
      let fresh = dir </> "fresh"
      createDirectory fresh
      writeFileText (fresh </> "notes.org") "Some notes.\n" --
      (exitCode, output) <- runIn fresh "lilac" ["init"]
      exitCode `shouldBe` ExitFailure 1
      toString output `shouldContain` "required document ID property not found"
      toString output
        `shouldContain` "lilac init: \"make tangle weave\" failed, after the new files were written"
      toString output `shouldNotContain` "HasCallStack"
    it "says that make is missing, without a backtrace" $ \dir -> do
      let fresh = dir </> "fresh"
      createDirectory fresh
      (exitCode, output) <- runWithoutPath fresh ["init"] --
      exitCode `shouldBe` ExitFailure 1
      toString output
        `shouldContain` "lilac init: could not start make, after the new files were written; once it is installed, run \"make tangle weave\": "
      toString output `shouldNotContain` "HasCallStack"
      doesFileExist (fresh </> "Makefile") `shouldReturn` True
    it "builds a change to Lilac.toml, with what needs it, in one make" $ \dir -> do
      writeFileBS (dir </> "ieee.csl") =<< readFileBS "csl-styles/ieee.csl" --
      writeFileText (dir </> "bib.json") "[{\"id\": \"a\", \"type\": \"book\", \"title\": \"A Book\"}]"
      indexOrg <- decodeUtf8 <$> readFileBS (dir </> "index.org")
      writeFileText (dir </> "index.org")
        $ T.replace
          "#+begin_src toml\n"
          "#+begin_src toml\nbibliography = [\"bib.json\"]\ncitationStyle = \"ieee.csl\"\n"
          indexOrg
      writeFooOrg dir
        $ "See [cite:@a] and [[file:hello.txt]].\n\n#+print_bibliography:\n\n"
        <> helloBlock
      runInOk dir "make" ["tangle", "weave"]
      foo <- readFileBS (dir </> "site" </> "foo.html")
      (decodeUtf8 foo :: String) `shouldContain` "A Book"
    it "has nothing left to build after an Org file is saved without a change" $ \dir -> do
      indexOrg <- readFileBS (dir </> "index.org")
      writeFileBS (dir </> "index.org") indexOrg
      runInOk dir "make" ["tangle", "weave"]
      runInOk dir "make" ["--question", "tangle", "weave"] --
    it "leaves a deleted document out of the archive" $ \dir -> do
      let mentionsFoo = T.isInfixOf "foo.lobj" . decodeUtf8 <$> readFileBS (dir </> "hello-world.larc")
      writeFooOrg dir helloBlock
      runInOk dir "make" ["tangle", "weave"]
      mentionsFoo `shouldReturn` True
      removeFile (dir </> "foo.org")
      runInOk dir "make" ["tangle", "weave"] --
      mentionsFoo `shouldReturn` False
      runInOk dir "make" ["--question", "tangle", "weave"]
    it "names the files whose names make can't handle" $ \dir -> do
      for_ ["a b.org", "-x.org", "it's.png"] $ \name -> writeFileText (dir </> name) "x" --
      (exitCode, output) <- runIn dir "make" ["tangle"]
      exitCode `shouldBe` ExitFailure 2
      for_ ["\"./a b.org\"", "\"./-x.org\"", "\"./it's.png\""]
        $ \name -> toString output `shouldContain` name

  describe "lilac compile" $ do
    it "writes an object next to the document" $ \dir -> do
      writeFooOrg dir helloBlock
      runInOk dir "lilac" ["compile", "foo.org"]
      doesFileExist (dir </> "foo.lobj") `shouldReturn` True
    it "names a file that it cannot read" $ \dir -> do
      (exitCode, output) <- runIn dir "lilac" ["compile", "nope.org"]
      exitCode `shouldBe` ExitFailure 1
      toString output `shouldContain` "could not read \"nope.org\""
    it "says that an object is not an Org file" $ \dir -> do
      (exitCode, output) <- runIn dir "lilac" ["compile", "index.lobj"]
      exitCode `shouldBe` ExitFailure 1
      toString output
        `shouldContain` "\"index.lobj\" is an object (from \"lilac compile\"), not an Org file"
    it "reports the errors of every file, in order" $ \dir -> do
      writeFileText (dir </> "a.org") ":PROPERTIES:\n:ID:       00000000-0000-0000-0000-00000000c0a0\n:END:\n\n* \n"
      writeFileText (dir </> "b.org") ":PROPERTIES:\n:ID:       00000000-0000-0000-0000-00000000c0b0\n:END:\n\n* \n"
      (exitCode, output) <- runIn dir "lilac" ["compile", "b.org", "a.org"]
      exitCode `shouldBe` ExitFailure 1
      let (beforeA, fromA) = T.breakOn "a.org:5:" output
      toString fromA `shouldContain` "a.org:5:"
      toString beforeA `shouldContain` "b.org:5:"
    it "writes no object when a document fails to parse" $ \dir -> do
      writeFooOrg dir helloBlock
      writeFileText (dir </> "bad.org") ":PROPERTIES:\n:ID:       00000000-0000-0000-0000-00000000c0b0\n:END:\n\n* \n"
      (exitCode, _) <- runIn dir "lilac" ["compile", "foo.org", "bad.org"]
      exitCode `shouldBe` ExitFailure 1
      doesFileExist (dir </> "foo.lobj") `shouldReturn` False
      doesFileExist (dir </> "bad.lobj") `shouldReturn` False
    it "writes no object when it can't write one of them" $ \dir -> do
      writeFooOrg dir helloBlock
      writeFileText (dir </> "z.org") ":PROPERTIES:\n:ID:       00000000-0000-0000-0000-00000000c0b0\n:END:\n"
      createDirectory (dir </> "z.lobj")
      (exitCode, output) <- runIn dir "lilac" ["compile", "foo.org", "z.org"]
      exitCode `shouldBe` ExitFailure 1
      toString output `shouldContain` "could not write \"z.lobj\""
      doesFileExist (dir </> "foo.lobj") `shouldReturn` False
    it "leaves an object alone when it is the same" $ \dir -> do
      writeFooOrg dir helloBlock
      runInOk dir "lilac" ["compile", "foo.org"]
      makeReadOnly (dir </> "foo.lobj")
      runInOk dir "lilac" ["compile", "foo.org"]
    it "refuses two files that have the same object" $ \dir -> do
      writeFooOrg dir helloBlock
      writeFileText (dir </> "foo.txt") "x"
      (exitCode, output) <- runIn dir "lilac" ["compile", "index.org", "foo.org", "foo.txt"]
      exitCode `shouldBe` ExitFailure 1
      toString output `shouldContain` "same object:\n  foo.lobj: foo.org, foo.txt"
      doesFileExist (dir </> "foo.lobj") `shouldReturn` False
    it "compiles a file that is given twice only once" $ \dir -> do
      writeFooOrg dir helloBlock
      runInOk dir "lilac" ["compile", "foo.org", "./foo.org", "foo.org"]
      runInOk dir "lilac" ["compile", "index.org"]
      runInOk dir "lilac" ["archive", "index.lobj", "foo.lobj", "./foo.lobj", "--out-file", "project.larc"]

  describe "lilac archive" $ do
    it "makes the directory of --out-file" $ \dir -> do
      writeFooOrg dir helloBlock
      runInOk dir "lilac" ["compile", "index.org", "foo.org"]
      runInOk dir "lilac" ["archive", "index.lobj", "foo.lobj", "--out-file", "out/project.larc"]
      doesFileExist (dir </> "out" </> "project.larc") `shouldReturn` True
    it "names an --out-file that it cannot write" $ \dir -> do
      writeFooOrg dir helloBlock
      runInOk dir "lilac" ["compile", "index.org", "foo.org"]
      (exitCode, output) <-
        runIn dir "lilac" ["archive", "index.lobj", "--out-file", "Lilac.toml/project.larc"]
      exitCode `shouldBe` ExitFailure 1
      toString output `shouldContain` "could not write \"Lilac.toml/project.larc\""
      toString output `shouldNotContain` "HasCallStack"
    it "can write the archive to standard output" $ \dir -> do
      (exitCode, output) <- runIn dir "lilac" ["archive", "index.lobj", "--out-file", "/dev/stdout"]
      exitCode `shouldBe` ExitSuccess
      toString output `shouldContain` "\"objects\":"
    it "writes the archive to --out-file" $ \dir -> do
      writeFooOrg dir helloBlock
      buildFoo dir
      doesFileExist (dir </> "project.larc") `shouldReturn` True
    it "leaves the archive alone when it is the same" $ \dir -> do
      writeFooOrg dir helloBlock
      buildFoo dir
      makeReadOnly (dir </> "project.larc")
      buildFoo dir
    it "fails for a broken link" $ \dir -> do
      writeFooOrg dir "See [[nowhere]].\n"
      runInOk dir "lilac" ["compile", "index.org", "foo.org"]
      (exitCode, output) <-
        runIn dir "lilac" ["archive", "index.lobj", "foo.lobj", "--out-file", "project.larc"]
      exitCode `shouldBe` ExitFailure 1
      toString output `shouldContain` "Found broken links"
      doesFileExist (dir </> "project.larc") `shouldReturn` False
    it "refuses an object outside of the current directory" $ \dir -> do
      (exitCode, output) <-
        runIn dir "lilac" ["archive", "../foo.lobj", "--out-file", "project.larc"]
      exitCode `shouldBe` ExitFailure 1
      toString output `shouldContain` "must stay inside the current directory"
    it "says that an archive is not an object" $ \dir -> do
      writeFooOrg dir helloBlock
      buildFoo dir
      (exitCode, output) <-
        runIn dir "lilac" ["archive", "project.larc", "--out-file", "other.larc"]
      exitCode `shouldBe` ExitFailure 1
      toString output `shouldContain` "\"project.larc\" is an archive (from \"lilac archive\"), not an object"
    it "says what to do with an Org file" $ \dir -> do
      (exitCode, output) <- runIn dir "lilac" ["archive", "index.org", "--out-file", "other.larc"]
      exitCode `shouldBe` ExitFailure 1
      toString output
        `shouldContain` "\"index.org\" is not an object, nor JSON at all; if it is an Org file, compile it with \"lilac compile\""
      toString output `shouldNotContain` "another version of Lilac"
    it "doesn't read the project configuration, or the files that links lead to" $ \dir -> do
      writeFileText (dir </> "Lilac.toml") "not TOML"
      writeFooOrg dir "See [cite:@a] and [[file:nowhere.txt]].\n\n#+print_bibliography:\n"
      buildFoo dir

  describe "lilac tangle" $ do
    it "writes each root block to its file" $ \dir -> do
      writeFooOrg dir helloBlock
      buildFoo dir
      runInOk dir "lilac" ["tangle", "project.larc", "--out-dir", "."]
      readFileBS (dir </> "hello.txt") `shouldReturn` "hello\n"
    it "puts the files under --out-dir" $ \dir -> do
      writeFooOrg dir helloBlock
      buildFoo dir
      runInOk dir "lilac" ["tangle", "project.larc", "--out-dir", "out"]
      readFileBS (dir </> "out" </> "hello.txt") `shouldReturn` "hello\n"
      doesFileExist (dir </> "hello.txt") `shouldReturn` False
    it "fails for two tangle paths that lead to the same file" $ \dir -> do
      let block :: Text -> Text
          block path = "\n#+header: :tangle " <> path <> "\n#+begin_src txt\nx\n#+end_src\n"
      writeFooOrg dir $ helloBlock <> block "real/f" <> block "alias/f"
      createDirectory (dir </> "real")
      createDirectoryLink "real" (dir </> "alias")
      buildFoo dir
      (exitCode, output) <- runIn dir "lilac" ["tangle", "project.larc"]
      exitCode `shouldBe` ExitFailure 1
      toString output `shouldContain` "real/f: ./alias/f, ./real/f"
      doesFileExist (dir </> "hello.txt") `shouldReturn` False
    it "fails for a directory at a tangle path before writing anything" $ \dir -> do
      writeFooOrg dir $ helloBlock <> "\n#+header: :tangle sub/x.txt\n#+begin_src txt\nx\n#+end_src\n"
      buildFoo dir
      createDirectoryIfMissing True (dir </> "out" </> "sub" </> "x.txt")
      (exitCode, output) <- runIn dir "lilac" ["tangle", "project.larc", "--out-dir", "out"]
      exitCode `shouldBe` ExitFailure 1
      toString output `shouldContain` "Found output files that something on disk is in the way of:\n  out/sub/x.txt: is a directory\n"
      doesFileExist (dir </> "out" </> "hello.txt") `shouldReturn` False
      removeDirectoryRecursive (dir </> "out" </> "sub")
      writeFileText (dir </> "out" </> "sub") ""
      (_, output') <- runIn dir "lilac" ["tangle", "project.larc", "--out-dir", "out"]
      toString output' `shouldContain` "  out/sub/x.txt: out/sub is a file, not a directory"
      doesFileExist (dir </> "out" </> "hello.txt") `shouldReturn` False
    it "writes no file when a root block fails to expand" $ \dir -> do
      writeFooOrg dir
        $ helloBlock
        <> "\n#+name: two\n#+begin_src txt\n1\n2\n#+end_src\n"
        <> "\n#+header: :tangle bad.txt\n#+begin_src txt\n<<two>>, <<two>>\n#+end_src\n" --
      buildFoo dir
      (exitCode, output) <- runIn dir "lilac" ["tangle", "project.larc", "--out-dir", "out"]
      exitCode `shouldBe` ExitFailure 1
      toString output `shouldContain` "expands to more than one line"
      doesDirectoryExist (dir </> "out") `shouldReturn` False
    it "writes into the current directory without --out-dir" $ \dir -> do
      writeFooOrg dir helloBlock
      buildFoo dir
      runInOk dir "lilac" ["tangle", "project.larc"]
      readFileBS (dir </> "hello.txt") `shouldReturn` "hello\n"
    it "refuses an archive with a path outside of --out-dir, as weave does" $ \dir -> do
      writeFooOrg dir helloBlock
      buildFoo dir
      archive <- decodeUtf8 <$> readFileBS (dir </> "project.larc")
      let absolute = T.pack dir <> "/abs/"
      for_
        [ ("hello.txt", "../hello.txt", " (tangle path in foo.lobj)"), --
          ("hello.txt", absolute <> "hello.txt", " (tangle path in foo.lobj)"),
          ("foo.lobj", "../foo.lobj", " (object)"),
          ("foo.lobj", "sub/../../foo.lobj", " (object)"),
          ("foo.lobj", absolute <> "foo.lobj", " (object)")
        ]
        $ \(old, new, kind) -> do
          writeFileText (dir </> "edited.larc")
            $ T.replace ("\"" <> old <> "\"") ("\"" <> new <> "\"") archive
          for_ [["tangle"], ["weave", "--write-css"]] $ \args -> do
            (exitCode, output) <- runIn dir "lilac" $ args <> ["edited.larc", "--out-dir", "out"]
            exitCode `shouldBe` ExitFailure 1
            toString output
              `shouldContain` ("Found paths in \"edited.larc\" that lead outside of --out-dir:\n  " <> toString (new <> kind))
            for_ ["out", "abs", "hello.txt", "foo.html"] $ \path ->
              doesPathExist (dir </> path) `shouldReturn` False
    it "takes only one archive, as weave and lint do" $ \dir -> do
      writeFooOrg dir helloBlock
      buildFoo dir
      for_ ["tangle", "weave", "lint"] $ \subcommand -> do
        (exitCode, output) <- runIn dir "lilac" [subcommand, "project.larc", "project.larc"]
        exitCode `shouldBe` ExitFailure 1
        toString output `shouldContain` "Invalid argument `project.larc'"
    it "shows the current directory as the default --out-dir" $ \dir -> do
      for_ ["tangle", "weave", "lint"] $ \subcommand -> do
        (exitCode, output) <- runIn dir "lilac" [subcommand, "--help"]
        exitCode `shouldBe` ExitSuccess
        toString output `shouldContain` "(default: \".\")"
    it "says that an object is not an archive" $ \dir -> do
      writeFooOrg dir helloBlock
      buildFoo dir
      (exitCode, output) <- runIn dir "lilac" ["tangle", "foo.lobj"]
      exitCode `shouldBe` ExitFailure 1
      toString output `shouldContain` "\"foo.lobj\" is an object (from \"lilac compile\"), not an archive"
    it "says that an --out-dir that is a file is not a directory" $ \dir -> do
      writeFooOrg dir helloBlock
      buildFoo dir
      for_ ["tangle", "weave"] $ \subcommand -> do
        (exitCode, output) <-
          runIn dir "lilac" [subcommand, "project.larc", "--out-dir", "Lilac.toml"]
        exitCode `shouldBe` ExitFailure 1
        toString output
          `shouldContain` ("lilac " <> subcommand <> ": cannot write into \"Lilac.toml\": not a directory")
    it "leaves a file alone when its contents are the same" $ \dir -> do
      writeFooOrg dir helloBlock
      buildFoo dir
      runInOk dir "lilac" ["tangle", "project.larc"]
      makeReadOnly (dir </> "hello.txt")
      runInOk dir "lilac" ["tangle", "project.larc"]
    it "writes no file when it can't write one of them" $ \dir -> do
      let build text = do
            writeFooOrg dir
              $ "#+header: :tangle out/a.txt\n#+begin_src txt\n"
              <> text
              <> "\n#+end_src\n\n#+header: :tangle out/z.txt\n#+begin_src txt\n"
              <> text
              <> "\n#+end_src\n"
            buildFoo dir
      build "old"
      runInOk dir "lilac" ["tangle", "project.larc"]
      makeReadOnly (dir </> "out" </> "z.txt")
      build "new"
      (exitCode, output) <- runIn dir "lilac" ["tangle", "project.larc"]
      exitCode `shouldBe` ExitFailure 1
      toString output `shouldContain` "out/z.txt\": "
      readFileBS (dir </> "out" </> "a.txt") `shouldReturn` "old\n"
      (sort <$> listDirectory (dir </> "out")) `shouldReturn` ["a.txt", "z.txt"] --
    it "puts the files that it replaced back when it can't replace one of them" $ \dir -> do
      let build text names = do
            writeFooOrg dir
              $ T.concat
                [ "#+header: :tangle out/" <> name <> "\n#+begin_src txt\n" <> text <> "\n#+end_src\n\n"
                | name <- names
                ]
            buildFoo dir
      build "old" ["a.txt"]
      runInOk dir "lilac" ["tangle", "project.larc"]
      oldTime <- getModificationTime (dir </> "out" </> "a.txt")
      build "new" ["a.txt", "b.txt", T.replicate 256 "z"] --
      (exitCode, output) <- runIn dir "lilac" ["tangle", "project.larc"]
      exitCode `shouldBe` ExitFailure 1
      toString output `shouldContain` "could not write "
      readFileBS (dir </> "out" </> "a.txt") `shouldReturn` "old\n"
      getModificationTime (dir </> "out" </> "a.txt") `shouldReturn` oldTime
      listDirectory (dir </> "out") `shouldReturn` ["a.txt"]
      build "new" ["a.txt"]
      runInOk dir "lilac" ["tangle", "project.larc"]
      readFileBS (dir </> "out" </> "a.txt") `shouldReturn` "new\n"
      listDirectory (dir </> "out") `shouldReturn` ["a.txt"] --
    it "keeps the symbolic link and the mode of a file that it rewrites" $ \dir -> do
      writeFooOrg dir helloBlock
      buildFoo dir
      writeFileText (dir </> "real.txt") "old\n"
      permissions <- getPermissions (dir </> "real.txt")
      setPermissions (dir </> "real.txt") $ setOwnerExecutable True permissions
      createFileLink "real.txt" (dir </> "hello.txt")
      runInOk dir "lilac" ["tangle", "project.larc"]
      pathIsSymbolicLink (dir </> "hello.txt") `shouldReturn` True
      readFileBS (dir </> "real.txt") `shouldReturn` "hello\n"
      isExecutable (dir </> "real.txt") `shouldReturn` True
    it "makes a file with a shebang executable" $ \dir -> do
      writeFooOrg dir
        $ helloBlock
        <> "\n#+header: :tangle hello.sh\n#+header: :shebang #!/bin/sh\n#+begin_src sh\necho hello\n#+end_src\n"
      buildFoo dir
      runInOk dir "lilac" ["tangle", "project.larc", "--out-dir", "."]
      isExecutable (dir </> "hello.sh") `shouldReturn` True
      isExecutable (dir </> "hello.txt") `shouldReturn` False
      permissions <- getPermissions (dir </> "hello.sh")
      setPermissions (dir </> "hello.sh") $ setOwnerExecutable False permissions
      oldTime <- getModificationTime (dir </> "hello.sh") --
      runInOk dir "lilac" ["tangle", "project.larc", "--out-dir", "."]
      isExecutable (dir </> "hello.sh") `shouldReturn` True
      getModificationTime (dir </> "hello.sh") `shouldReturn` oldTime
    it "changes no file when it can't make one of them executable" $ \dir -> do
      let build text = do
            writeFooOrg dir
              $ "#+header: :tangle out/a.txt\n#+begin_src txt\n"
              <> text
              <> "\n#+end_src\n"
              <> T.concat
                [ "\n#+header: :tangle out/" <> name <> "\n#+header: :shebang #!/bin/sh\n#+begin_src sh\n:\n#+end_src\n"
                | name <- ["b.sh", "z.sh"]
                ]
            buildFoo dir
          script = dir </> "out" </> "b.sh"
      build "old"
      runInOk dir "lilac" ["tangle", "project.larc"]
      permissions <- getPermissions script
      setPermissions script $ setOwnerExecutable False permissions
      removeFile (dir </> "out" </> "z.sh")
      createFileLink "/dev/null" (dir </> "out" </> "z.sh") --
      build "new"
      (exitCode, output) <- runIn dir "lilac" ["tangle", "project.larc"]
      exitCode `shouldBe` ExitFailure 1
      toString output `shouldContain` "could not make \"./out/z.sh\" executable: "
      toString output `shouldNotContain` "Uncaught exception"
      toString output `shouldNotContain` "Tangled:"
      readFileBS (dir </> "out" </> "a.txt") `shouldReturn` "old\n"
      isExecutable script `shouldReturn` False
      (sort <$> listDirectory (dir </> "out")) `shouldReturn` ["a.txt", "b.sh", "z.sh"]

  describe "lilac weave" $ do
    it "works with any locale" $ \dir -> do
      let inC args = runIn dir "sh" ["-c", "LC_ALL=C lilac " <> args] --
      writeFooOrg dir "#+header: :tangle caf\233.txt\n#+begin_src txt\nx\n#+end_src\n"
      runInOk dir "sh" ["-c", "mv foo.org \"$(printf 'caf\\303\\251.org')\""]
      for_
        [ ("compile index.org caf*.org", ""),
          ("archive index.lobj caf*.lobj --out-file project.larc", ""),
          ("tangle project.larc --out-dir .", "caf\233.txt"),
          ("weave project.larc --out-dir out", "")
        ]
        $ \(args, message) -> do
          (exitCode, output) <- inC args
          exitCode `shouldBe` ExitSuccess
          toString output `shouldContain` message
      runInOk dir "sh" ["-c", "test -f out/caf*.html"]
    it "writes a page for each document" $ \dir -> do
      writeFooOrg dir helloBlock
      buildFoo dir
      runInOk dir "lilac" ["weave", "project.larc", "--out-dir", "out"]
      doesFileExist (dir </> "out" </> "index.html") `shouldReturn` True
      doesFileExist (dir </> "out" </> "foo.html") `shouldReturn` True
    it "takes a global option among its own arguments" $ \dir -> do
      writeFooOrg dir helloBlock
      buildFoo dir
      (exitCode, output) <-
        runIn dir "lilac" ["weave", "--verbose", "project.larc", "--out-dir", "out"]
      exitCode `shouldBe` ExitSuccess
      toString output `shouldContain` "Weaving project.larc"
    it "only says which archive it weaves with --verbose" $ \dir -> do
      writeFooOrg dir helloBlock
      buildFoo dir
      (exitCode, output) <- runIn dir "lilac" ["weave", "project.larc", "--out-dir", "out"]
      exitCode `shouldBe` ExitSuccess
      output `shouldBe` ""
      (exitCode', output') <-
        runIn dir "lilac" ["--verbose", "weave", "project.larc", "--out-dir", "out"]
      exitCode' `shouldBe` ExitSuccess
      toString output' `shouldContain` "Weaving project.larc"
    it "names a project configuration that it cannot parse" $ \dir -> do
      writeFooOrg dir helloBlock
      buildFoo dir
      writeFileText (dir </> "bad.toml") "name = 1\n"
      (exitCode, output) <-
        runIn dir "lilac" ["--project-conf", "bad.toml", "weave", "project.larc", "--out-dir", "out"]
      exitCode `shouldBe` ExitFailure 1
      toString output `shouldContain` "could not parse the project configuration \"bad.toml\":\n"
    it "writes the CSS and JavaScript only when asked to" $ \dir -> do
      writeFooOrg dir helloBlock
      buildFoo dir
      runInOk dir "lilac" ["weave", "project.larc", "--out-dir", "plain"]
      doesDirectoryExist (dir </> "plain" </> "css") `shouldReturn` False
      doesDirectoryExist (dir </> "plain" </> "js") `shouldReturn` False
      runInOk
        dir
        "lilac"
        ["weave", "project.larc", "--out-dir", "full", "--write-css", "--write-js"]
      doesDirectoryExist (dir </> "full" </> "css") `shouldReturn` True
      doesDirectoryExist (dir </> "full" </> "js") `shouldReturn` True
    it "leaves the CSS and JavaScript alone when they haven't changed" $ \dir -> do
      let args = ["weave", "--out-dir", "out", "--write-css", "--write-js"] :: [String]
          files = [dir </> "out" </> "css" </> "default.css", dir </> "out" </> "js" </> "lilac.js"]
      runInOk dir "lilac" args
      for_ files makeReadOnly
      runInOk dir "lilac" args
    it "leaves a page alone when its HTML is the same" $ \dir -> do
      writeFooOrg dir helloBlock
      buildFoo dir
      runInOk dir "lilac" ["weave", "project.larc", "--out-dir", "out"]
      makeReadOnly (dir </> "out" </> "foo.html")
      runInOk dir "lilac" ["weave", "project.larc", "--out-dir", "out"]
      writeFooOrg dir $ helloBlock <> "\nMore.\n" --
      buildFoo dir
      (exitCode, output) <- runIn dir "lilac" ["weave", "project.larc", "--out-dir", "out"]
      exitCode `shouldBe` ExitFailure 1
      toString output `shouldContain` "could not write \"out/foo.html\""
    it "links to the favicon only if there is one" $ \dir -> do
      writeFooOrg dir helloBlock
      buildFoo dir
      runInOk dir "lilac" ["weave", "project.larc", "--out-dir", "out"]
      withoutIcon <- readFileBS (dir </> "out" </> "foo.html")
      (decodeUtf8 withoutIcon :: String) `shouldNotContain` "favicon.png"
      writeFileText (dir </> "out" </> "favicon.png") ""
      runInOk dir "lilac" ["weave", "project.larc", "--out-dir", "out"]
      withIcon <- readFileBS (dir </> "out" </> "foo.html")
      (decodeUtf8 withIcon :: String) `shouldContain` "favicon.png"
    it "refuses a prefix that is not a path on the server" $ \dir -> do
      writeFooOrg dir helloBlock
      buildFoo dir
      for_ ["https://example.com/x/", "../up"] $ \prefix -> do
        (exitCode, output) <-
          runIn dir "lilac" ["weave", "project.larc", "--root-relative-prefix", prefix]
        exitCode `shouldBe` ExitFailure 1
        toString output `shouldContain` "the prefix must be a path on the server"
    it "links files to the repository if repoFilePrefix is set" $ \dir -> do
      writeFooOrg dir "See [[file:Makefile][the Makefile]].\n"
      buildFoo dir
      runInOk dir "lilac" ["weave", "project.larc", "--out-dir", "relative"]
      relative <- readFileBS (dir </> "relative" </> "foo.html")
      (decodeUtf8 relative :: String) `shouldContain` "href=\"Makefile\""
      appendFileText (dir </> "Lilac.toml") "repoFilePrefix = \"https://example.com/repo/\"\n"
      runInOk dir "lilac" ["weave", "project.larc", "--out-dir", "repo"]
      repo <- readFileBS (dir </> "repo" </> "foo.html")
      (decodeUtf8 repo :: String) `shouldContain` "href=\"https://example.com/repo/Makefile\""
    it "fails for a directory at the path of a page before writing anything" $ \dir -> do
      writeFooOrg dir helloBlock
      buildFoo dir
      createDirectoryIfMissing True (dir </> "out" </> "index.html")
      (exitCode, output) <- runIn dir "lilac" ["weave", "project.larc", "--out-dir", "out"]
      exitCode `shouldBe` ExitFailure 1
      toString output `shouldContain` "Found output files that something on disk is in the way of:\n  out/index.html: is a directory\n"
      doesFileExist (dir </> "out" </> "foo.html") `shouldReturn` False
    it "fails for a directory at the path of an image before writing anything" $ \dir -> do
      createDirectory (dir </> "img")
      writeFileText (dir </> "img" </> "a.svg") "<svg/>"
      writeFooOrg dir "#+caption: A.\n#+type: figure\n[[file:img/a.svg]]\n"
      buildFoo dir
      createDirectoryIfMissing True (dir </> "out" </> "img" </> "a.svg")
      (exitCode, output) <- runIn dir "lilac" ["weave", "project.larc", "--out-dir", "out", "--write-css"]
      exitCode `shouldBe` ExitFailure 1
      toString output `shouldContain` "  out/img/a.svg: is a directory\n"
      doesFileExist (dir </> "out" </> "foo.html") `shouldReturn` False
      doesFileExist (dir </> "out" </> "css" </> "default.css") `shouldReturn` False
    it "fails for two documents with the same page before writing anything" $ \dir -> do
      writeFooOrg dir helloBlock
      buildFoo dir
      writeFileBS (dir </> "index.obj") =<< readFileBS (dir </> "foo.lobj") --
      runInOk dir "lilac" ["archive", "index.lobj", "index.obj", "--out-file", "project.larc"]
      (exitCode, output) <- runIn dir "lilac" ["weave", "project.larc", "--out-dir", "out", "--write-css"]
      exitCode `shouldBe` ExitFailure 1
      toString output `shouldContain` "Found documents that have the same page:\n"
      toString output `shouldContain` "out/index.html: index.lobj, index.obj"
      doesDirectoryExist (dir </> "out") `shouldReturn` False
    it "writes no page when a page has an HTML id twice" $ \dir -> do
      writeFooOrg dir $ helloBlock <> "\n#+name: other\n#+begin_src txt\nx\n#+end_src\n"
      buildFoo dir
      archive <- readFileBS (dir </> "project.larc")
      writeFileText (dir </> "project.larc")
        . T.replace "\"name\":\"other\"" "\"name\":\"hello\"" --
        $ decodeUtf8 archive
      (exitCode, output) <- runIn dir "lilac" ["weave", "project.larc", "--out-dir", "out", "--write-css"]
      exitCode `shouldBe` ExitFailure 1
      toString output `shouldContain` "Found HTML ids used by more than one element"
      doesDirectoryExist (dir </> "out") `shouldReturn` False
    it "copies the images of figures into --out-dir" $ \dir -> do
      createDirectory (dir </> "img")
      writeFileText (dir </> "img" </> "a.svg") "<svg/>"
      writeFooOrg dir "#+caption: A.\n#+type: figure\n[[file:img/a.svg]]\n"
      buildFoo dir
      runInOk dir "lilac" ["weave", "project.larc", "--out-dir", "out"]
      readFileBS (dir </> "out" </> "img" </> "a.svg") `shouldReturn` "<svg/>"
      makeReadOnly (dir </> "out" </> "img" </> "a.svg")
      runInOk dir "lilac" ["weave", "project.larc", "--out-dir", "out"]
      runInOk dir "lilac" ["weave", "project.larc", "--out-dir", "."]
      readFileBS (dir </> "img" </> "a.svg") `shouldReturn` "<svg/>"
    it "fails for a file link to a path that doesn't exist" $ \dir -> do
      writeFooOrg dir "See [[file:z.txt]], [[file:a.txt]], and [[file:z.txt]].\n"
      buildFoo dir
      (exitCode, output) <- runIn dir "lilac" ["weave", "project.larc", "--out-dir", "out"]
      exitCode `shouldBe` ExitFailure 1
      toString output
        `shouldContain` "Found broken file paths (from \"[[file:...]]\" links):\n  a.txt (foo.lobj)\n  z.txt (foo.lobj)\n"
      T.count "z.txt" output `shouldBe` 1
    it "reads files that start with a byte order mark" $ \dir -> do
      let bom = "\xEF\xBB\xBF" :: ByteString
      conf <- readFileBS (dir </> "Lilac.toml")
      writeFileBS (dir </> "Lilac.toml") $ bom <> conf
      csl <- readFileBS "csl-styles/ieee.csl"
      writeFileBS (dir </> "ieee.csl") $ bom <> csl
      writeFileBS (dir </> "bib.json")
        $ bom
        <> "[{\"id\": \"a\", \"type\": \"book\", \"title\": \"A Book\"}]"
      writeFileText (dir </> "foo.org")
        $ ":PROPERTIES:\n:ID:       5f0c3a8e-7d1b-4c2a-9e6f-0a1b2c3d4e5f\n:END:\n#+title: Foo\n"
        <> "#+bibliography: bib.json\n#+cite_export: csl ieee.csl\n\nSee [cite:@a].\n\n#+print_bibliography:\n"
      buildFoo dir
      runInOk dir "lilac" ["weave", "project.larc", "--out-dir", "out"]
      foo <- readFileBS (dir </> "out" </> "foo.html")
      (decodeUtf8 foo :: String) `shouldContain` "A Book"
    it "says what is wrong with a bibliography or a style" $ \dir -> do
      writeFileText (dir </> "bad.json") "[{\"id\": \"a\""
      writeFileText (dir </> "bad.csl") "<style><info>"
      writeFileText
        (dir </> "dependent.csl")
        "<style><info><link href=\"https://example.org/parent\" rel=\"independent-parent\"/></info></style>"
      for_
        [ ("#+bibliography: bad.json", "could not parse the bibliography \"bad.json\": "),
          ("#+cite_export: csl bad.csl", "could not parse the CSL style \"bad.csl\": CiteprocXMLError: "),
          ("#+cite_export: csl dependent.csl", "only names another style to use: https://example.org/parent;")
        ]
        $ \(metaLine, message) -> do
          writeFileText (dir </> "foo.org")
            $ ":PROPERTIES:\n:ID:       5f0c3a8e-7d1b-4c2a-9e6f-0a1b2c3d4e5f\n:END:\n#+title: Foo\n"
            <> metaLine
            <> "\n\nSee [cite:@a].\n\n#+print_bibliography:\n"
          buildFoo dir
          (exitCode, output) <- runIn dir "lilac" ["weave", "project.larc", "--out-dir", "out"]
          exitCode `shouldBe` ExitFailure 1
          toString output `shouldContain` message

  describe "lilac lint" $ do
    it "passes when Git tracks every tangled file" $ \dir -> do
      runInOk dir "git" ["init", "--quiet"]
      runInOk
        dir
        "git"
        ["add", "Lilac.toml", "Makefile", ".gitignore", ".gitattributes", ".git-orderfile"]
      runInOk dir "lilac" ["lint", "hello-world.larc"]
    it "checks the tangle paths against the files in --out-dir" $ \dir -> do
      runInOk dir "git" ["init", "--quiet"]
      runInOk
        dir
        "git"
        ["add", "Lilac.toml", "Makefile", ".gitignore", ".gitattributes", ".git-orderfile"]
      createDirectory (dir </> "sub")
      runInOk
        (dir </> "sub")
        "lilac"
        ["--project-conf", "../Lilac.toml", "lint", "../hello-world.larc", "--out-dir", ".."]
    it "reports a tangled file that Git doesn't track" $ \dir -> do
      runInOk dir "git" ["init", "--quiet"]
      runInOk dir "git" ["add", "Lilac.toml", "Makefile", ".gitignore", ".gitattributes"]
      (exitCode, out, err) <-
        readProcess . setWorkingDir dir $ proc "lilac" ["lint", "hello-world.larc"]
      exitCode `shouldBe` ExitFailure 1
      out `shouldBe` ""
      toString (decodeUtf8 err :: Text) `shouldContain` "tangled but not tracked: .git-orderfile"
    it "passes for a tangled file that a pathspec leaves out" $ \dir -> do
      writeFooOrg dir "#+header: :tangle notes.org\n#+begin_src org\nNotes.\n#+end_src\n"
      buildFoo dir
      runInOk dir "lilac" ["tangle", "project.larc"]
      runInOk dir "git" ["init", "--quiet"]
      runInOk
        dir
        "git"
        ["add", "Lilac.toml", "Makefile", ".gitignore", ".gitattributes", ".git-orderfile", "notes.org"]
      runInOk dir "lilac" ["lint", "project.larc"]
    it "fails for a pathspec that doesn't exclude anything" $ \dir -> do
      runInOk dir "git" ["init", "--quiet"]
      writeFileText
        (dir </> "plain.toml")
        "name = \"x\"\nhomepage = \"\"\nversion = \"\"\nnonTangledPathspecs = [\":(exclude)*.org\", \":!a\", \"LICENSE\", \":(top)b\", \":/c\"]\n"
      (exitCode, output) <- runIn dir "lilac" ["--project-conf", "plain.toml", "lint", "hello-world.larc"]
      exitCode `shouldBe` ExitFailure 1
      toString output
        `shouldContain` "lilac lint: these nonTangledPathspecs of \"plain.toml\" leave nothing out, because they don't have the \"exclude\" magic word:\n  \"LICENSE\" (write it as \":(exclude)LICENSE\")\n  \":(top)b\" (write it as \":(exclude,top)b\")\n  \":/c\" (write it as \":!/c\")\n"
    it "explains why it fails outside of a Git repository" $ \dir -> do
      (exitCode, output) <- runIn dir "lilac" ["lint", "hello-world.larc"]
      exitCode `shouldBe` ExitFailure 1
      toString output `shouldContain` "run it inside a Git working tree"
      toString output `shouldNotContain` "HasCallStack"
    it "says that Git is missing, without a backtrace" $ \dir -> do
      (exitCode, output) <- runWithoutPath dir ["lint", "hello-world.larc"]
      exitCode `shouldBe` ExitFailure 1
      toString output `shouldContain` "lilac lint: could not start git, to list the files that it tracks: "
      toString output `shouldNotContain` "HasCallStack"
    it "names the pathspecs when Git can't read one of them" $ \dir -> do
      runInOk dir "git" ["init", "--quiet"]
      writeFileText
        (dir </> "bogus.toml")
        "name = \"x\"\nhomepage = \"\"\nversion = \"\"\nnonTangledPathspecs = [\":(exclude,bogus)x\"]\n"
      (exitCode, output) <- runIn dir "lilac" ["--project-conf", "bogus.toml", "lint", "hello-world.larc"]
      exitCode `shouldBe` ExitFailure 1
      toString output `shouldContain` "check that Git can read the nonTangledPathspecs of \"bogus.toml\""

  describe "lilac serve" $ do
    it "fails for a directory that doesn't exist" $ \dir -> do
      (exitCode, output) <- runIn dir "lilac" ["serve", "nope"]
      exitCode `shouldBe` ExitFailure 1
      toString output `shouldContain` "lilac serve: cannot serve \"nope\": no such directory"
      (exitCode', output') <- runIn dir "lilac" ["serve", "Lilac.toml"]
      exitCode' `shouldBe` ExitFailure 1
      toString output' `shouldContain` "lilac serve: cannot serve \"Lilac.toml\": not a directory"
    it "rejects a port that is out of range" $ \dir -> do
      (exitCode, output) <- runIn dir "lilac" ["serve", "site", "--port", "0"]
      exitCode `shouldBe` ExitFailure 1
      toString output `shouldContain` "Port must be between 1 and 65535"
    it "says when it can't use the host" $ \dir -> do
      (exitCode, output) <-
        runIn dir "lilac" ["serve", "site", "--host", "nosuchhost.invalid"]
      exitCode `shouldBe` ExitFailure 1
      toString output `shouldContain` "lilac serve: cannot serve at nosuchhost.invalid:8080: "
      toString output `shouldNotContain` "backtrace"
    it "puts brackets around an IPv6 address" $ \dir -> do
      (exitCode, output) <- runIn dir "lilac" ["serve", "site", "--host", "::nope"] --
      exitCode `shouldBe` ExitFailure 1
      toString output `shouldContain` "lilac serve: cannot serve at [::nope]:8080: "
    it "listens only on the loopback address by default" $ \dir -> do
      withServer dir "site" $ \port -> do
        response <- httpGet (127, 0, 0, 1) port "/index.html"
        toString (decodeUtf8 @Text $ fromMaybe "" response) `shouldContain` "200 OK"
        httpGet (127, 0, 0, 2) port "/index.html" `shouldReturn` Nothing --
    it "never redirects to another host" $ \dir -> do
      createDirectory (dir </> "site" </> "design")
      withServer dir "site" $ \port ->
        for_ ["//design", "///design", "//design/", "//design//"] $ \path -> do
          response <- toString . decodeUtf8 @Text . fromMaybe "" <$> httpGet (127, 0, 0, 1) port path --
          response `shouldContain` "Location: "
          response `shouldNotContain` "Location: //"
          response `shouldNotContain` "Location: http"
    it "serves no file that a symbolic link leads to outside of the directory" $ \dir -> do
      let page = "<html><body>secret</body></html>" :: Text
      createDirectory (dir </> "private")
      for_ ["index.htm", "page.html", "notes.txt"] $ \name -> writeFileText (dir </> "private" </> name) page
      createDirectory (dir </> "site" </> "sub")
      createDirectoryLink "../private" (dir </> "site" </> "out")
      createFileLink "../private/page.html" (dir </> "site" </> "page.html")
      createFileLink "../private/notes.txt" (dir </> "site" </> "notes.txt")
      createFileLink "../../private/index.htm" (dir </> "site" </> "sub" </> "index.htm")
      createFileLink "index.html" (dir </> "site" </> "inside.html")
      writeFileText (dir </> "site" </> "real.txt") "public"
      createFileLink "real.txt" (dir </> "site" </> "inside.txt")
      createDirectoryLink "site" (dir </> "linked-site") --
      for_ ["site", "linked-site"] $ \served ->
        withServer dir served $ \port -> do
          let get path = toString . decodeUtf8 @Text . fromMaybe "" <$> httpGet (127, 0, 0, 1) port path
          for_ ["/page.html", "/notes.txt", "/out/page.html", "/out/notes.txt", "/out", "/out/", "/sub/"] $ \path -> do
            response <- get path --
            response `shouldNotContain` "secret"
            response `shouldNotContain` "notes.txt"
          for_ ["/page.html", "/notes.txt", "/out/notes.txt"] $ \path -> do
            response <- get path
            response `shouldContain` "404 Not Found"
          for_ ["/inside.html", "/inside.txt"] $ \path -> do
            response <- get path
            response `shouldContain` "200 OK"

withProject :: (FilePath -> IO ()) -> IO ()
withProject test =
  withSystemTempDirectory "lilac-cli" $ \dir -> do
    runInOk dir "lilac" ["init"]
    test dir

runIn :: FilePath -> FilePath -> [String] -> IO (ExitCode, Text)
runIn dir program args = do
  (exitCode, out, err) <- readProcess . setWorkingDir dir $ proc program args
  pure (exitCode, decodeUtf8 out <> decodeUtf8 err)

runWithoutPath :: FilePath -> [String] -> IO (ExitCode, Text)
runWithoutPath dir args = do
  lilac <- makeAbsolute . fromMaybe "lilac" =<< findExecutable "lilac" --
  createDirectoryIfMissing True $ dir </> "empty"
  runIn dir "env" $ ["PATH=" <> dir </> "empty", lilac] <> args

runInOk :: FilePath -> FilePath -> [String] -> IO ()
runInOk dir program args = do
  (exitCode, output) <- runIn dir program args
  unless (exitCode == ExitSuccess)
    . expectationFailure
    $ program
    <> " "
    <> show args
    <> " failed with "
    <> show exitCode
    <> ":\n"
    <> toString output

writeFooOrg :: FilePath -> Text -> IO ()
writeFooOrg dir body =
  writeFileText (dir </> "foo.org")
    $ ":PROPERTIES:\n:ID:       5f0c3a8e-7d1b-4c2a-9e6f-0a1b2c3d4e5f\n:END:\n#+title: Foo\n\n"
    <> body

helloBlock :: Text
helloBlock = "#+name: hello\n#+header: :tangle hello.txt\n#+begin_src txt\nhello\n#+end_src\n"

buildFoo :: FilePath -> IO ()
buildFoo dir = do
  runInOk dir "lilac" ["compile", "index.org", "foo.org"]
  runInOk dir "lilac" ["archive", "index.lobj", "foo.lobj", "--out-file", "project.larc"]

isExecutable :: FilePath -> IO Bool
isExecutable path = fmap executable $ getPermissions path

makeReadOnly :: FilePath -> IO ()
makeReadOnly path = do
  permissions <- getPermissions path
  setPermissions path $ setOwnerWritable False permissions

withServer :: FilePath -> FilePath -> (N.PortNumber -> IO ()) -> IO ()
withServer dir served test = do
  port <- bracket newSocket N.close $ \sock -> do
    N.bind sock . N.SockAddrInet 0 $ N.tupleToHostAddress (127, 0, 0, 1) --
    N.socketPort sock
  let server =
        setWorkingDir dir
          . setStdout nullStream
          . setStderr nullStream
          $ proc "lilac" ["serve", served, "--port", show port]
      waitUntilUp :: Int -> IO ()
      waitUntilUp 0 = expectationFailure "lilac serve did not start"
      waitUntilUp n = do
        response <- httpGet (127, 0, 0, 1) port "/"
        when (isNothing response) $ do
          threadDelay 50_000
          waitUntilUp (n - 1)
  withProcessTerm server $ \_ -> do
    waitUntilUp 200 --
    test port
  where
    newSocket = N.socket N.AF_INET N.Stream N.defaultProtocol

httpGet :: (Word8, Word8, Word8, Word8) -> N.PortNumber -> ByteString -> IO (Maybe ByteString)
httpGet address port path = do
  result <-
    try @IOException
      . bracket (N.socket N.AF_INET N.Stream N.defaultProtocol) N.close
      $ \sock -> do
        N.connect sock . N.SockAddrInet port $ N.tupleToHostAddress address
        N.sendAll sock $ "GET " <> path <> " HTTP/1.0\r\n\r\n"
        receiveAll sock
  pure $ rightToMaybe result
  where
    receiveAll sock = do
      chunk <- N.recv sock 65536
      if chunk == ""
        then pure ""
        else (chunk <>) <$> receiveAll sock
