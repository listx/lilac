module Lilac.ServeSpec (spec) where

import Lilac.Serve qualified as LS
import Relude (Bool (False, True), toString, ($))
import Test.Hspec (Spec, describe, it, shouldBe)

spec :: Spec
spec = do
  describe "urlPathToHtmlPath" $ do
    it "drops the leading slash" $ do
      LS.urlPathToHtmlPath "/foo.html" `shouldBe` "foo.html"
    it "maps a directory to its index.html" $ do
      LS.urlPathToHtmlPath "/" `shouldBe` "index.html"
      LS.urlPathToHtmlPath "/design/" `shouldBe` "design/index.html"
    it "decodes percent-encoded characters" $ do
      LS.urlPathToHtmlPath "/a%20b.html" `shouldBe` "a b.html"
      LS.urlPathToHtmlPath "/caf%C3%A9.html" `shouldBe` "café.html"

  describe "staysInRoot" $ do
    it "accepts paths inside the served directory" $ do
      LS.staysInRoot "foo.html" `shouldBe` True
      LS.staysInRoot "design/index.html" `shouldBe` True
      LS.staysInRoot "a..b.html" `shouldBe` True
    it "rejects paths with a parent directory part" $ do
      LS.staysInRoot "../outside.html" `shouldBe` False
      LS.staysInRoot "design/../../outside.html" `shouldBe` False
    it "rejects encoded parent directory parts" $ do
      LS.staysInRoot (toString $ LS.urlPathToHtmlPath "/%2e%2e/outside.html")
        `shouldBe` False

  describe "addTrailingSlash" $ do
    it "adds a slash at the end" $ do
      LS.addTrailingSlash "/design" `shouldBe` "/design/"
      LS.addTrailingSlash "/a/b%20c" `shouldBe` "/a/b%20c/"
    it "never gives a path that names a host" $ do
      LS.addTrailingSlash "//design" `shouldBe` "/design/"
      LS.addTrailingSlash "///design" `shouldBe` "/design/"
      LS.addTrailingSlash "" `shouldBe` "/"
