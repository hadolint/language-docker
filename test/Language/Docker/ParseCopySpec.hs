module Language.Docker.ParseCopySpec where

import Data.Default
import qualified Data.Text as Text
import Language.Docker.Syntax
import TestHelper
import Test.Hspec


spec :: Spec
spec = do
  describe "regular Copy" $ do
    it "simple COPY" $
      let file = Text.unlines ["COPY . /app", "COPY baz /some/long/path"]
       in assertAst
            file
            [ Copy ( CopyArgs [ SourcePath "." ] ( TargetPath "/app" ) ) def,
              Copy
                ( CopyArgs
                    [ SourcePath "baz" ]
                    ( TargetPath "/some/long/path" )
                )
                def
            ]
    it "multifiles COPY" $
      let file = Text.unlines ["COPY foo bar baz /app"]
       in assertAst
            file
            [ Copy
                ( CopyArgs
                    (fmap SourcePath ["foo", "bar", "baz"])
                    (TargetPath "/app")
                )
                def
            ]
    it "COPY with a line continuation and no space before the backslash" $
      let file = Text.unlines ["COPY foo.json\\", "  /root/foo.json"]
       in assertAst
            file
            [ Copy
                ( CopyArgs [ SourcePath "foo.json" ] ( TargetPath "/root/foo.json" ) )
                def
            ]
    it "multifiles COPY with a line continuation and no space before the backslash" $
      let file = Text.unlines ["COPY foo bar\\", "  baz /app"]
       in assertAst
            file
            [ Copy
                ( CopyArgs
                    (fmap SourcePath ["foo", "bar", "baz"])
                    (TargetPath "/app")
                )
                def
            ]
    it "COPY with a line continuation that is not followed by whitespace" $
      -- Docker joins these two lines without inserting a space, which leaves
      -- COPY with a single argument.
      expectFail (Text.unlines ["COPY foo.json\\", "/root/foo.json"])
    it "list of quoted files" $
      let file = Text.unlines ["COPY [\"foo\", \"bar\", \"baz\", \"/app\"]"]
       in assertAst
            file
            [ Copy
                ( CopyArgs
                    (fmap SourcePath ["foo", "bar", "baz"])
                    (TargetPath "/app")
                )
                def
            ]
    it "fails on an empty list of quoted files" $
      expectFail "COPY []"
    it "fails on an empty list of quoted files in ONBUILD" $
      expectFail "ONBUILD COPY []"
    it "supports windows paths" $
      let file = Text.unlines ["COPY C:\\\\go C:\\\\go"]
       in assertAst
            file
            [ Copy
                ( CopyArgs
                    (fmap SourcePath ["C:\\\\go"])
                    (TargetPath "C:\\\\go")
                )
                def
            ]
    it "does not get confused with trailing whitespace" $
      let file = Text.unlines ["COPY a b  "]
       in assertAst
            file
            [ Copy ( CopyArgs [SourcePath "a"] (TargetPath "b") ) def ]

  describe "Copy with flags" $ do
    it "with chown flag" $
      let file = Text.unlines ["COPY --chown=user:group foo bar"]
       in assertAst
            file
            [ Copy
                ( CopyArgs [ SourcePath "foo" ] (TargetPath "bar") )
                ( CopyFlags ( Chown "user:group" ) NoChmod NoLink NoParents NoSource [])
            ]
    it "with chmod flag" $
      let file = Text.unlines ["COPY --chmod=777 foo bar"]
       in assertAst
            file
            [ Copy
                ( CopyArgs [ SourcePath "foo" ] (TargetPath "bar") )
                ( CopyFlags NoChown ( Chmod "777" ) NoLink NoParents NoSource [])
            ]

    it "with link flag" $
      let file = Text.unlines [ "COPY --link source /target" ]
       in assertAst
            file
            [ Copy
                ( CopyArgs [ SourcePath "source" ] ( TargetPath "/target" ) )
                ( CopyFlags NoChown NoChmod ( Link True ) NoParents NoSource [])
            ]

    it "with link flag explicit true" $
      let file = Text.unlines [ "COPY --link=true source /target" ]
       in assertAst
            file
            [ Copy
                ( CopyArgs [ SourcePath "source" ] ( TargetPath "/target" ) )
                ( CopyFlags NoChown NoChmod ( Link True ) NoParents NoSource [])
            ]

    it "with link flag explicit false" $
      let file = Text.unlines [ "COPY --link=false source /target" ]
       in assertAst
            file
            [ Copy
                ( CopyArgs [ SourcePath "source" ] ( TargetPath "/target" ) )
                ( CopyFlags NoChown NoChmod ( Link False ) NoParents NoSource [])
            ]

    it "with parents flag" $
      let file = Text.unlines [ "COPY --parents source /target" ]
       in assertAst
            file
            [ Copy
                ( CopyArgs [ SourcePath "source" ] ( TargetPath "/target" ) )
                ( CopyFlags NoChown NoChmod NoLink ( Parents True ) NoSource [])
            ]

    it "with parents flag explicit true" $
      let file = Text.unlines [ "COPY --parents=true source /target" ]
       in assertAst
            file
            [ Copy
                ( CopyArgs [ SourcePath "source" ] ( TargetPath "/target" ) )
                ( CopyFlags NoChown NoChmod NoLink ( Parents True ) NoSource [])
            ]

    it "with parents flag explicit false" $
      let file = Text.unlines [ "COPY --parents=false source /target" ]
       in assertAst
            file
            [ Copy
                ( CopyArgs [ SourcePath "source" ] ( TargetPath "/target" ) )
                ( CopyFlags NoChown NoChmod NoLink ( Parents False ) NoSource [])
            ]

    it "with from flag" $
      let file = Text.unlines ["COPY --from=node foo bar"]
       in assertAst
            file
            [ Copy
                ( CopyArgs [ SourcePath "foo" ] (TargetPath "bar") )
                ( CopyFlags NoChown NoChmod NoLink NoParents ( CopySource "node" ) [])
            ]
    it "with all flags" $
      let file =
            Text.unlines
              [ "COPY --from=node --chmod=751 --link --chown=user:group --parents foo bar" ]
       in assertAst
            file
            [ Copy
                ( CopyArgs [ SourcePath "foo" ] (TargetPath "bar") )
                ( CopyFlags
                    (Chown "user:group")
                    (Chmod "751")
                    ( Link True )
                    ( Parents True )
                    (CopySource "node")
                    []
                )
            ]
    it "with all flags in different order" $
      let file =
            Text.unlines
              [ "COPY --link --parents --chown=user:group --from=node --chmod=644 foo bar" ]
       in assertAst
            file
            [ Copy
                ( CopyArgs [ SourcePath "foo" ] (TargetPath "bar") )
                ( CopyFlags
                    (Chown "user:group")
                    (Chmod "644")
                    ( Link True )
                    ( Parents True )
                    (CopySource "node")
                    []
                )
            ]
    it "with exclude flag" $
      let file = Text.unlines ["COPY --exclude=*.tmp foo bar"]
       in assertAst
            file
            [ Copy
                ( CopyArgs [ SourcePath "foo" ] (TargetPath "bar") )
                ( CopyFlags NoChown NoChmod NoLink NoParents NoSource [Exclude "*.tmp"] )
            ]
    it "with multiple exclude flags" $
      let file = Text.unlines ["COPY --exclude=*.tmp --exclude=*.log foo bar"]
       in assertAst
            file
            [ Copy
                ( CopyArgs [ SourcePath "foo" ] (TargetPath "bar") )
                ( CopyFlags NoChown NoChmod NoLink NoParents NoSource [Exclude "*.tmp", Exclude "*.log"] )
            ]
    it "with exclude and other flags" $
      let file = Text.unlines ["COPY --chown=root:root --exclude=*.tmp foo bar"]
       in assertAst
            file
            [ Copy
                ( CopyArgs [ SourcePath "foo" ] (TargetPath "bar") )
                ( CopyFlags (Chown "root:root") NoChmod NoLink NoParents NoSource [Exclude "*.tmp"] )
            ]

  describe "Copy with Heredocs" $ do
    it "empty heredoc" $
      let file = Text.unlines ["COPY <<EOF /target", "EOF"]
       in assertAst
            file
              [ Copy
                  ( CopyArgs [SourcePath "EOF"] (TargetPath "/target") )
                  def
              ]
    it "foo heredoc" $
      let file = Text.unlines ["COPY <<FOO /target", "foo", "FOO"]
       in assertAst
            file
              [ Copy
                  ( CopyArgs [SourcePath "FOO"] (TargetPath "/target") )
                  def
              ]
    it "foo heredoc lowercase +extensions" $
      let file =
            Text.unlines
              [ "COPY <<foo.txt /target", "foo content", "line 2", "foo.txt" ]
       in assertAst
            file
              [ Copy
                  ( CopyArgs [SourcePath "foo.txt"] (TargetPath "/target") )
                  def
              ]
    it "foo heredoc single quoted marker" $
      let file = Text.unlines ["COPY <<\'FOO\' /target", "foo", "FOO"]
       in assertAst
            file
              [ Copy
                  ( CopyArgs [SourcePath "FOO"] (TargetPath "/target") )
                  def
              ]
    it "foo heredoc double quoted marker" $
      let file = Text.unlines ["COPY <<\"FOO\" /target", "foo", "FOO"]
       in assertAst
            file
              [ Copy
                  ( CopyArgs [SourcePath "FOO"] (TargetPath "/target") )
                  def
              ]
    it "foo heredoc +dash" $
      let file = Text.unlines ["COPY <<-FOO /target", "foo", "FOO"]
       in assertAst
            file
              [ Copy
                  ( CopyArgs [SourcePath "FOO"] (TargetPath "/target") )
                  def
              ]
    it "foo heredoc single quoted marker +dash" $
      let file = Text.unlines ["COPY <<-\'FOO\' /target", "foo", "FOO"]
       in assertAst
            file
              [ Copy
                  ( CopyArgs [ SourcePath "FOO" ] ( TargetPath "/target" ) )
                  def
              ]
    it "foo heredoc double quoted marker +dash" $
      let file = Text.unlines ["COPY <<-\"FOO\" /target", "foo", "FOO"]
       in assertAst
            file
              [ Copy
                  ( CopyArgs [ SourcePath "FOO" ] ( TargetPath "/target" ) )
                  def
              ]
    it "multiple heredocs" $
      let file =
            Text.unlines
              [ "COPY <<FOO <<BAR /target", "foo", "FOO", "bar", "BAR" ]
       in assertAst
            file
              [ Copy
                  ( CopyArgs
                      [ SourcePath "FOO", SourcePath "BAR" ]
                      ( TargetPath "/target" )
                  )
                  def
              ]
    it "multiple heredocs with single/double quotes and dash mixed" $
      let file =
            Text.unlines
              [ "COPY <<FOO <<-\"BAR\" <<\'FIZZ\' <<-BUZZ /target",
                "foo",
                "FOO",
                "bar",
                "BAR",
                "fizz",
                "FIZZ",
                "buss",
                "BUZZ"
              ]
       in assertAst
            file
              [ Copy
                  ( CopyArgs
                      [ SourcePath "FOO",
                        SourcePath "BAR",
                        SourcePath "FIZZ",
                        SourcePath "BUZZ"
                      ]
                      ( TargetPath "/target" )
                  )
                  def
              ]
    it "foo heredoc with line continuations" $
      let file = Text.unlines ["COPY <<FOO /target", "foo \\", "bar", "FOO"]
       in assertAst
            file
              [ Copy
                  ( CopyArgs [ SourcePath "FOO" ] ( TargetPath "/target" ) )
                  def
              ]
    it "heredoc followed by another instruction" $
      let file = Text.unlines ["COPY <<EOF /target", "content", "EOF", "COPY a b"]
       in assertAst
            file
              [ Copy
                  ( CopyArgs [ SourcePath "EOF" ] ( TargetPath "/target" ) )
                  def,
                Copy
                  ( CopyArgs [ SourcePath "a" ] ( TargetPath "b" ) )
                  def
              ]
    it "empty heredoc followed by a comment" $
      let file = Text.unlines ["COPY <<EOF /target", "EOF", "# comment"]
       in assertAst
            file
              [ Copy
                  ( CopyArgs [ SourcePath "EOF" ] ( TargetPath "/target" ) )
                  def,
                Comment " comment"
              ]
    it "heredoc +dash with tabs before the terminator" $
      let file =
            Text.unlines
              [ "COPY <<-EOF /target", "\tcontent", "\t\tEOF", "COPY a b" ]
       in assertAst
            file
              [ Copy
                  ( CopyArgs [ SourcePath "EOF" ] ( TargetPath "/target" ) )
                  def,
                Copy
                  ( CopyArgs [ SourcePath "a" ] ( TargetPath "b" ) )
                  def
              ]
    it "empty heredoc +dash with a tab before the terminator" $
      let file = "COPY <<-EOF /target\n\tEOF"
       in assertAst
            file
              [ Copy
                  ( CopyArgs [ SourcePath "EOF" ] ( TargetPath "/target" ) )
                  def
              ]
    it "heredoc without dash is not terminated by an indented marker" $
      expectFail $ Text.unlines ["COPY <<EOF /target", "content", "\tEOF"]
    it "heredoc +dash is not terminated by a marker indented with spaces" $
      expectFail $ Text.unlines ["COPY <<-EOF /target", "content", "  EOF"]
    it "heredoc with a marker that starts with a dash" $
      let file = Text.unlines ["COPY <<--FOO /target", "foo", "\t-FOO"]
       in assertAst
            file
              [ Copy
                  ( CopyArgs [ SourcePath "-FOO" ] ( TargetPath "/target" ) )
                  def
              ]
    it "heredoc that contains the marker of the next one" $
      let file =
            Text.unlines
              [ "COPY <<FOO <<-BAR /target/", "\tBAR", "FOO", "bar", "\tBAR" ]
       in assertAst
            file
              [ Copy
                  ( CopyArgs
                      [ SourcePath "FOO", SourcePath "BAR" ]
                      ( TargetPath "/target/" )
                  )
                  def
              ]
    it "heredoc that is not terminated, followed by an instruction" $
      expectFail $ Text.unlines ["COPY <<EOF /target", "RUN foo"]
