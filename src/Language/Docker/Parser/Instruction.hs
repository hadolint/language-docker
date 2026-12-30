{-# LANGUAGE ViewPatterns #-}

module Language.Docker.Parser.Instruction
  ( parseArgs,
    parseComment,
    parseEntryPoint,
    parseEscapePragma,
    parseInstructions,
    parseMaintainer,
    parseOnbuild,
    parsePragma,
    parseShell,
    parseStopSignal,
    parseSyntaxPragma,
    parseUser,
    parseVolume,
    parseWorkdir,
  )
where

import qualified Data.Text as T
import Language.Docker.Parser.Arguments (arguments)
import Language.Docker.Parser.Cmd (parseCmd)
import Language.Docker.Parser.Copy (parseAdd, parseCopy)
import Language.Docker.Parser.Expose (parseExpose)
import Language.Docker.Parser.From (parseFrom)
import Language.Docker.Parser.Healthcheck (parseHealthcheck)
import Language.Docker.Parser.Pairs (parseEnv, parseLabel)
import Language.Docker.Parser.Prelude
import Language.Docker.Parser.Run (parseRun)
import Language.Docker.Syntax

parseShell :: (?esc :: Char) => Parser (Instruction Text)
parseShell = do
  reserved "SHELL"
  Shell <$> arguments

parseStopSignal :: (?esc :: Char) => Parser (Instruction Text)
parseStopSignal = do
  reserved "STOPSIGNAL"
  args <- untilEol "the stop signal"
  return $ Stopsignal args

-- | An `ARG` instruction can declare several arguments. Each one becomes an
-- instruction of its own, just as if it had been written on a separate line.
parseArgs :: (?esc :: Char) => Parser [Instruction Text]
parseArgs = do
  reserved "ARG"
  map toArg <$> (argWord `sepEndBy1` try requiredWhitespace)
  where
    toArg word =
      case T.breakOn "=" word of
        ("", _) -> Arg word Nothing
        (_, "") -> Arg word Nothing
        -- An empty default is not the same as none
        (name, value) -> Arg name (Just (T.drop 1 value))

-- | A word that ends at a space, unless that is quoted or escaped. Quotes and
-- escape characters are kept. As in Docker, a missing closing quote is not an
-- error, and the word extends to the end of the line.
argWord :: (?esc :: Char) => Parser Text
argWord = mconcat <$> some piece <?> "the argument name"
  where
    piece =
      choice
        [ joinedLine,
          quoted '"',
          quoted '\'',
          escapedChar,
          takeWhile1P Nothing (\c -> not (isSpaceNl c) && c /= '"' && c /= '\'')
        ]

    -- An escaped line break without spaces around it does not end the word
    joinedLine = try $ do
      ws <- escapedLineBreaks
      when (ws == FoundWhitespace) $ fail "escaped line break separating two arguments"
      return ""

    escapedChar = try $ do
      notFollowedBy escapedLineBreaks
      void $ char ?esc
      maybe (T.singleton ?esc) (\c -> T.pack [?esc, c]) <$> optional (anySingleBut '\n')

    quoted q = do
      void $ char q
      content <- many $
        choice
          [ (\ws -> if ws == FoundWhitespace then " " else "") <$> escapedLineBreaks,
            if q == '"' then escapedChar else string (T.singleton ?esc),
            takeWhile1P Nothing (\c -> c /= q && c /= '\n' && c /= ?esc)
          ]
      close <- optional (char q)
      return $ T.singleton q <> mconcat content <> maybe "" T.singleton close

parseUser :: (?esc :: Char) => Parser (Instruction Text)
parseUser = do
  reserved "USER"
  username <- untilEol "the user"
  return $ User username

parseWorkdir :: (?esc :: Char) => Parser (Instruction Text)
parseWorkdir = do
  reserved "WORKDIR"
  directory <- untilEol "the workdir path"
  return $ Workdir directory

parseVolume :: (?esc :: Char) => Parser (Instruction Text)
parseVolume = do
  reserved "VOLUME"
  directory <- untilEol "the volume path"
  return $ Volume directory

parseMaintainer :: (?esc :: Char) => Parser (Instruction Text)
parseMaintainer = do
  reserved "MAINTAINER"
  name <- untilEol "the maintainer name"
  return $ Maintainer name

parseEntryPoint :: (?esc :: Char) => Parser (Instruction Text)
parseEntryPoint = do
  reserved "ENTRYPOINT"
  Entrypoint <$> arguments

parseOnbuild :: (?esc :: Char) => Parser [Instruction Text]
parseOnbuild = do
  reserved "ONBUILD"
  map OnBuild <$> parseInstructions

parsePragma :: (?esc :: Char) => Parser (Instruction Text)
parsePragma = do
  void $ lexeme' (char '#')
  choice
    [ parseEscapePragma <?> "an escape",
      parseSyntaxPragma <?> "a syntax"
    ]

parseEscapePragma :: Parser (Instruction Text)
parseEscapePragma = do
  void $ lexeme' (string "escape")
  void $ lexeme' (string "=")
  Pragma . Escape . EscapeChar <$> charLiteral

parseSyntaxPragma :: (?esc :: Char) => Parser (Instruction Text)
parseSyntaxPragma = do
  void $ lexeme' (string "syntax")
  void $ lexeme' (string "=")
  img <- untilEol "the syntax"
  return $ Pragma
      ( Syntax
          ( SyntaxImage
              ( Image
                  { registryName = Nothing,
                    imageName = img
                  }
              )
          )
      )

parseComment :: (?esc :: Char) => Parser (Instruction Text)
parseComment = (try parsePragma <?> "a pragma") <|> Comment <$> comment

-- | Parse one instruction of the Dockerfile. This gives more than one result
-- for an `ARG` that declares several arguments.
parseInstructions :: (?esc :: Char) => Parser [Instruction Text]
parseInstructions =
  choice
    [ parseOnbuild,
      parseArgs,
      pure <$> parseInstruction
    ]

parseInstruction :: (?esc :: Char) => Parser (Instruction Text)
parseInstruction =
  choice
    [ parseFrom,
      parseCopy,
      parseRun,
      parseWorkdir,
      parseEntryPoint,
      parseVolume,
      parseExpose,
      parseEnv,
      parseUser,
      parseLabel,
      parseStopSignal,
      parseCmd,
      parseShell,
      parseMaintainer,
      parseAdd,
      parseComment,
      parseHealthcheck
    ]
