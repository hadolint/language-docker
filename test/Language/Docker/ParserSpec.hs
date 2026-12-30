module Language.Docker.ParserSpec where

import Data.Default.Class (def)
import qualified Data.Text as Text
import Language.Docker.Syntax
import TestHelper
import Test.Hspec


spec :: Spec
spec = do
  describe "parse ARG" $ do
    it "no default" $
      assertAst "ARG FOO" [Arg "FOO" Nothing]
    it "empty default" $
      assertAst "ARG FOO=" [Arg "FOO" (Just "")]
    it "with default" $
      assertAst "ARG FOO=bar" [Arg "FOO" (Just "bar")]
    it "several arguments" $ do
      assertAst "ARG A B" [Arg "A" Nothing, Arg "B" Nothing]
      assertAst "ARG A=1  B C=3 " [Arg "A" (Just "1"), Arg "B" Nothing, Arg "C" (Just "3")]
      assertAst "ONBUILD ARG A B=2" [OnBuild (Arg "A" Nothing), OnBuild (Arg "B" (Just "2"))]
    it "several arguments on several lines" $ do
      assertAst "ARG A=1 \\\n    B=2 \\\n    C\nUSER foo" [Arg "A" (Just "1"), Arg "B" (Just "2"), Arg "C" Nothing, User "foo"]
      assertAst "ARG A=1\\\n    B=2" [Arg "A" (Just "1"), Arg "B" (Just "2")]
      assertAst "ARG A=1 \\\n# comment\n    B=2" [Arg "A" (Just "1"), Arg "B" (Just "2")]
      assertAst "ARG A=1\\\n2" [Arg "A" (Just "12")]
    it "values with quotes and escaped spaces" $ do
      assertAst "ARG A=\"x y\" B='z = \\' C" [Arg "A" (Just "\"x y\""), Arg "B" (Just "'z = \\'"), Arg "C" Nothing]
      assertAst "ARG A=\"x \\\" y\" B" [Arg "A" (Just "\"x \\\" y\""), Arg "B" Nothing]
      assertAst "ARG A=x\\ y B" [Arg "A" (Just "x\\ y"), Arg "B" Nothing]
      assertAst "ARG A=${X:-\"a b\"}c" [Arg "A" (Just "${X:-\"a b\"}c")]
    it "a missing closing quote is not an error" $
      assertAst "ARG A=it's\nUSER foo" [Arg "A" (Just "it's"), User "foo"]
  describe "parse FROM" $ do
    it "parse untagged image" $
      assertAst "FROM busybox" [From (untaggedImage "busybox")]
    it "parse tagged image" $
      assertAst
        "FROM busybox:5.12-dev"
        [From (taggedImage "busybox" "5.12-dev")]
    it "parse digested image" $
      assertAst
        "FROM ubuntu@sha256:0ef2e08ed3fab"
        [From (untaggedImage "ubuntu" `withDigest` "sha256:0ef2e08ed3fab")]
    it "parse digested image with tag" $
      assertAst
        "FROM ubuntu:14.04@sha256:0ef2e08ed3fab"
        [From (taggedImage "ubuntu" "14.04" `withDigest` "sha256:0ef2e08ed3fab")]
    it "parse image with spaces at the end" $
      assertAst
        "FROM dockerfile/mariadb "
        [From (untaggedImage "dockerfile/mariadb")]
  describe "parse aliased FROM" $ do
    it "parse untagged image" $
      assertAst "FROM busybox as foo" [From (untaggedImage "busybox" `withAlias` "foo")]
    it "parse tagged image" $
      assertAst
        "FROM busybox:5.12-dev AS foo-bar"
        [ From (taggedImage "busybox" "5.12-dev" `withAlias` "foo-bar")
        ]
    it "parse diggested image" $
      assertAst
        "FROM ubuntu@sha256:0ef2e08ed3fab AS foo"
        [ From (untaggedImage "ubuntu" `withDigest` "sha256:0ef2e08ed3fab" `withAlias` "foo")
        ]
  describe "parse FROM with platform" $ do
    it "parse untagged image with platform" $
      assertAst "FROM --platform=linux busybox" [From (untaggedImage "busybox" `withPlatform` "linux")]
    it "parse tagged image with platform" $
      assertAst "FROM --platform=linux busybox:foo" [From (taggedImage "busybox" "foo" `withPlatform` "linux")]
  describe "parse FROM with registry" $ do
    it "registry without port" $
      assertAst "FROM foo.com/node" [From (untaggedImage (Image (Just "foo.com") "node"))]
    it "parse with port and tag" $
      assertAst
        "FROM myregistry.com:5000/imagename:5.12-dev"
        [From (taggedImage (Image (Just "myregistry.com:5000") "imagename") "5.12-dev")]
    it "parse registry without a dot, with port and tag" $
      assertAst
        "FROM myregistry:443/imagename:tag"
        [From (taggedImage (Image (Just "myregistry:443") "imagename") "tag")]
    it "parse registry without a dot, with port and no tag" $
      assertAst
        "FROM myregistry:443/folder/imagename AS build"
        [From (untaggedImage (Image (Just "myregistry:443") "folder/imagename") `withAlias` "build")]
    it "parse localhost as registry" $ do
      assertAst "FROM localhost/imagename" [From (untaggedImage (Image (Just "localhost") "imagename"))]
      assertAst "FROM localhost:5000/imagename:1" [From (taggedImage (Image (Just "localhost:5000") "imagename") "1")]
    it "parse registry with a variable" $
      assertAst "FROM ${HOST}:5000/imagename:1" [From (taggedImage (Image (Just "${HOST}:5000") "imagename") "1")]
    it "Not a registry if the dot is after the first slash" $
      assertAst
        "FROM myfolder/my.folder/imagename:1"
        [From (taggedImage (Image Nothing "myfolder/my.folder/imagename") "1")]
    it "Image from string" $ do
      ("myregistry:443/imagename" :: Image) `shouldBe` Image (Just "myregistry:443") "imagename"
      ("localhost/imagename" :: Image) `shouldBe` Image (Just "localhost") "imagename"
      ("foo.com/folder/imagename" :: Image) `shouldBe` Image (Just "foo.com") "folder/imagename"
      ("folder/my.image" :: Image) `shouldBe` Image Nothing "folder/my.image"
      ("${HOST}:5000/imagename" :: Image) `shouldBe` Image (Just "${HOST}:5000") "imagename"
      ("${NAMESPACE:-foo}/imagename" :: Image) `shouldBe` Image Nothing "${NAMESPACE:-foo}/imagename"
      ("${REGISTRY:-docker.io/library}/imagename" :: Image)
        `shouldBe` Image Nothing "${REGISTRY:-docker.io/library}/imagename"
      ("${A:-${B}}.foo.com/imagename" :: Image) `shouldBe` Image (Just "${A:-${B}}.foo.com") "imagename"
    it "Not a registry if no TLD" $
      assertAst
        "FROM myfolder/imagename:5.12-dev"
        [From (taggedImage (Image Nothing "myfolder/imagename") "5.12-dev")]
  describe "parse FROM with variable expansion" $ do
    it "keeps ':' inside an expansion out of the tag" $
      assertAst
        "FROM ${IMAGE_PREFIX:?}${DISTRO:?}:${VERSION_DISTRO:?}"
        [From (taggedImage "${IMAGE_PREFIX:?}${DISTRO:?}" "${VERSION_DISTRO:?}")]
    it "handles :- and :+ operators" $
      assertAst
        "FROM ${BASE:-alpine}:${TAG:+edge}"
        [From (taggedImage "${BASE:-alpine}" "${TAG:+edge}")]
    it "handles a nested expansion" $
      assertAst "FROM ${BASE:-${DEFAULT}}" [From (untaggedImage "${BASE:-${DEFAULT}}")]
    it "keeps expansion with a slash in the registry" $
      assertAst
        "FROM ${REGISTRY:-docker.io/library}/myimage:tag"
        [From (taggedImage (Image Nothing "${REGISTRY:-docker.io/library}/myimage") "tag")]
    it "an unterminated ${ stays on its line" $
      assertAst
        "FROM ${BASE:x\nRUN y"
        [From (untaggedImage "${BASE:x"), Run "y"]
    it "an unterminated ${ keeps a following alias" $
      assertAst
        "FROM ${BASE AS build"
        [From (untaggedImage "${BASE" `withAlias` "build")]
    it "nested expansion with unterminated ${" $
      assertAst "FROM ${BASE:-${DEFAULT}" [From (untaggedImage "${BASE:-${DEFAULT}")]

  describe "parse LABEL" $ do
    it "parse label" $ assertAst "LABEL foo=bar" [Label [("foo", "bar")]]
    it "parse space separated label" $ assertAst "LABEL foo bar baz" [Label [("foo", "bar baz")]]
    it "parse quoted labels" $ assertAst "LABEL \"foo bar\"=baz" [Label [("foo bar", "baz")]]
    it "parses multiline labels" $
      let dockerfile = Text.unlines ["LABEL foo=bar \\", "hobo=mobo"]
          ast = [Label [("foo", "bar"), ("hobo", "mobo")]]
       in assertAst dockerfile ast
  describe "parse ENV" $ do
    it "parses unquoted pair" $ assertAst "ENV foo=bar" [Env [("foo", "bar")]]
    it "parse with space between key and value" $
      assertAst "ENV foo bar" [Env [("foo", "bar")]]
    it "parse with more then one (white)space between key and value" $
      let dockerfile = "ENV          NODE_VERSION  \t   v5.7.1"
       in assertAst dockerfile [Env [("NODE_VERSION", "v5.7.1")]]
    it "parse quoted value pair" $ assertAst "ENV foo=\"bar\"" [Env [("foo", "bar")]]
    it "escapes a dollar in single quotes" $ do
      assertAst "ENV A='$B'" [Env [("A", "\\$B")]]
      assertAst "ENV A='a$B$C'$D\"$E\"" [Env [("A", "a\\$B\\$C$D$E")]]
      assertAst "ENV A='$'" [Env [("A", "\\$")]]
      assertAst "LABEL a='costs $5'" [Label [("a", "costs \\$5")]]
    it "escapes the escape character before a dollar in single quotes" $
      assertAst "ENV A='x\\y\\$B'" [Env [("A", "x\\y\\\\\\$B")]]
    it "uses the escape directive for a dollar in single quotes" $
      assertAst "# escape = `\nENV A='$B'" [Pragma (Escape (EscapeChar '`')), Env [("A", "`$B")]]
    it "does not change a dollar in double quotes" $
      assertAst "ENV A=\"$B \\$C\"" [Env [("A", "$B \\$C")]]
    it "parse multiple unquoted pairs" $
      assertAst "ENV foo=bar baz=foo" [Env [("foo", "bar"), ("baz", "foo")]]
    it "parse multiple quoted pairs" $
      assertAst "ENV foo=\"bar\" baz=\"foo\"" [Env [("foo", "bar"), ("baz", "foo")]]
    it "env works before cmd" $
      let dockerfile = "ENV PATH=\"/root\"\nCMD [\"hadolint\",\"-i\"]"
          ast = [Env [("PATH", "/root")], Cmd ["hadolint", "-i"]]
       in assertAst dockerfile ast
    it "parse with two spaces between" $
      let dockerfile = "ENV NODE_VERSION=v5.7.1  DEBIAN_FRONTEND=noninteractive"
       in assertAst dockerfile [Env [("NODE_VERSION", "v5.7.1"), ("DEBIAN_FRONTEND", "noninteractive")]]
    it "have envs on multiple lines" $
      let dockerfile =
            Text.unlines
              [ "FROM busybox",
                "ENV NODE_VERSION=v5.7.1 \\",
                "DEBIAN_FRONTEND=noninteractive"
              ]
          ast =
            [ From (untaggedImage "busybox"),
              Env [("NODE_VERSION", "v5.7.1"), ("DEBIAN_FRONTEND", "noninteractive")]
            ]
       in assertAst dockerfile ast
    it "parses long env over multiple lines" $
      let dockerfile =
            Text.unlines
              [ "ENV LD_LIBRARY_PATH=\"/usr/lib/\" \\",
                "APACHE_RUN_USER=\"www-data\" APACHE_RUN_GROUP=\"www-data\""
              ]
          ast =
            [ Env
                [ ("LD_LIBRARY_PATH", "/usr/lib/"),
                  ("APACHE_RUN_USER", "www-data"),
                  ("APACHE_RUN_GROUP", "www-data")
                ]
            ]
       in assertAst dockerfile ast
    it "parse single var list" $
      assertAst "ENV foo val1 val2 val3 val4" [Env [("foo", "val1 val2 val3 val4")]]
    it "parses many env lines with an equal sign in the value" $
      let dockerfile =
            Text.unlines
              [ "ENV TOMCAT_VERSION 9.0.2",
                "ENV TOMCAT_URL foo.com?q=1"
              ]
          ast =
            [ Env [("TOMCAT_VERSION", "9.0.2")],
              Env [("TOMCAT_URL", "foo.com?q=1")]
            ]
       in assertAst dockerfile ast
    it "parses many env lines in mixed style" $
      let dockerfile =
            Text.unlines
              [ "ENV myName=\"John Doe\" myDog=Rex\\ The\\ Dog \\",
                "    myCat=fluffy"
              ]
          ast =
            [ Env
                [ ("myName", "John Doe"),
                  ("myDog", "Rex The Dog"),
                  ("myCat", "fluffy")
                ]
            ]
       in assertAst dockerfile ast
    it "parses many env with backslashes" $
      let dockerfile =
            Text.unlines
              [ "ENV JAVA_HOME=C:\\\\jdk1.8.0_112"
              ]
          ast =
            [ Env [("JAVA_HOME", "C:\\\\jdk1.8.0_112")]
            ]
       in assertAst dockerfile ast
    it "parses env with % in them" $
      let dockerfile =
            Text.unlines
              [ "ENV PHP_FPM_ACCESS_FORMAT=\"prefix \\\"quoted\\\" suffix\""
              ]
          ast =
            [ Env [("PHP_FPM_ACCESS_FORMAT", "prefix \"quoted\" suffix")]
            ]
       in assertAst dockerfile ast
    it "parses env with % in them" $
      let dockerfile =
            Text.unlines
              [ "ENV PHP_FPM_ACCESS_FORMAT=\"%R - %u %t \\\"%m %r\\\" %s\""
              ]
          ast =
            [ Env [("PHP_FPM_ACCESS_FORMAT", "%R - %u %t \"%m %r\" %s")]
            ]
       in assertAst dockerfile ast
  describe "parse SHELL" $
    it "quoted shell params" $
      assertAst "SHELL [\"/bin/bash\",  \"-c\"]" [Shell ["/bin/bash", "-c"]]
  describe "parse MAINTAINER" $ do
    it "maintainer of untagged scratch image" $
      assertAst
        "FROM scratch\nMAINTAINER hudu@mail.com"
        [From (untaggedImage "scratch"), Maintainer "hudu@mail.com"]
    it "maintainer with mail" $
      assertAst "MAINTAINER hudu@mail.com" [Maintainer "hudu@mail.com"]
    it "maintainer only mail after from" $
      let maintainerFromProg = "FROM busybox\nMAINTAINER hudu@mail.com"
          maintainerFromAst = [From (untaggedImage "busybox"), Maintainer "hudu@mail.com"]
       in assertAst maintainerFromProg maintainerFromAst
  describe "parse # comment " $ do
    it "multiple comments before run" $
      let dockerfile = Text.unlines ["# line 1", "# line 2", "RUN apt-get update"]
       in assertAst dockerfile [Comment " line 1", Comment " line 2", Run "apt-get update"]
    it "multiple comments after run" $
      let dockerfile = Text.unlines ["RUN apt-get update", "# line 1", "# line 2"]
       in assertAst
            dockerfile
            [Run "apt-get update", Comment " line 1", Comment " line 2"]
    it "empty comment" $
      let dockerfile = Text.unlines ["#", "# Hello"]
       in assertAst dockerfile [Comment "", Comment " Hello"]
    it "many escaped lines" $
      let dockerfile =
            Text.unlines
              [ "ENV A=\"a.sh\" \\",
                "    # comment a",
                "    B=\"b.sh\" \\",
                "    c=\"true\"",
                ""
              ]
       in assertAst
            dockerfile
            [ Env [("A", "a.sh"), ("B", "b.sh"), ("c", "true")]
            ]
    it "accepts backslash inside string" $
      let dockerfile = "RUN grep 'foo \\.'"
       in assertAst dockerfile [Run $ RunArgs (ArgumentsText "grep 'foo \\.'") def]
    it "tolerates spaces after a newline escape" $
      let dockerfile =
            Text.unlines
              [ "FROM busy\\     ",
                "box",
                "RUN echo\\    ",
                " hello"
              ]
       in assertAst
            dockerfile
            [ From (untaggedImage "busybox"),
              Run "echo hello"
            ]
    it "Correctly joins blank lines starting with comments" $
      let dockerfile =
            Text.unlines
              [ "FROM busybox",
                "# I forgot to remove the backslash \\",
                "# This is a comment",
                "RUN echo hello"
              ]
       in assertAst
            dockerfile
            [ From (untaggedImage "busybox"),
              Comment " I forgot to remove the backslash \\",
              Comment " This is a comment",
              Run "echo hello"
            ]
  describe "syntax" $ do
    it "should handle lowercase instructions (#7 - https://github.com/beijaflor-io/haskell-language-dockerfile/issues/7)" $
      let content = "from ubuntu"
       in assertAst content [From (untaggedImage "ubuntu")]
