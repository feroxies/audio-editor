{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

module IO.ParseMusic (parseScoreFile) where

import Text.Parsec
import Text.Parsec.String (Parser)
import qualified Text.Parsec.Token as Token
import Text.Parsec.Language (emptyDef)
import Music.Pitch
import Music.Notelength
import Music.Structure (NoteStructure(..))
import Control.Monad (void)
import System.IO (hPutStrLn, stderr)

-- для пробелов, комментариев и т.д.
lexer :: Token.TokenParser ()
lexer = Token.makeTokenParser style
  where
    style = emptyDef
      { Token.commentStart    = ""
      , Token.commentEnd      = ""
      , Token.commentLine     = "#"
      , Token.nestedComments  = False
      , Token.identStart      = letter
      , Token.identLetter     = alphaNum <|> oneOf "#"
      , Token.opStart         = Token.opLetter style
      , Token.opLetter        = oneOf ""
      , Token.reservedNames   = ["rest", "dotted", "doubleDotted", "triplet"]
      , Token.caseSensitive   = False
      }

-- синтаксические комбинаторы
whiteSpace = Token.whiteSpace lexer
lexeme     = Token.lexeme lexer
reserved   = Token.reserved lexer
identifier = Token.identifier lexer

-- парсинг длительности

parseNoteLength :: Parser Notelength
parseNoteLength = choice
  [ try (reserved "wn" >> return wn)
  , try (reserved "hn" >> return hn)
  , try (reserved "qn" >> return qn)
  , try (reserved "en" >> return en)
  ,      reserved "sn" >> return sn
  ]

-- модификаторы: dotted, triplet и т.д.
parseModifiedLength :: Parser Notelength
parseModifiedLength = 
  try (do
    reserved "triplet"
    nl <- parseNoteLength
    return (triplet nl)
  )
  <|>
  try (do
    reserved "doubleDotted"
    nl <- parseNoteLength
    return (doubleDotted nl)
  )
  <|>
  try (do
    reserved "dotted"
    nl <- parseNoteLength
    return (dotted nl)
  )
  <|>
  parseNoteLength

-- парсинг высоты ноты

parsePitch :: Parser Pitch
parsePitch =
  try (do
        name <- noteName
        oct <- lexeme $ many1 digit
        let octN = read oct :: Int
        return $ Pitch (Chromatic name (fromIntegral octN))
      )
  <|> do
        numStr <- many1 (digit <|> char '.')
        let freq = read numStr :: Hz
        return $ Pitch freq

noteName :: Parser ChromaticName
noteName = choice
  [ try (string "C#") >> return Cs
  , try (string "D#") >> return Ds
  , try (string "F#") >> return Fs
  , try (string "G#") >> return Gs
  , try (string "A#") >> return As
  , string "C" >> return C
  , string "D" >> return D
  , string "E" >> return E
  , string "F" >> return F
  , string "G" >> return G
  , string "A" >> return A
  , string "B" >> return B
  ]

-- парсинг одного элемента
parseNoteItem :: Parser NoteStructure
parseNoteItem =
  try (do
        p <- parsePitch
        whiteSpace
        nl <- parseModifiedLength
        return (Note nl p)
      )
  <|>
  try (do
        reserved "rest"
        nl <- parseModifiedLength
        return (Pause nl)
      )

-- парсинг всей партитуры
parseScore :: Parser NoteStructure
parseScore = do
  whiteSpace
  items <- many parseNoteItem
  whiteSpace
  eof
  return (Sequence items)

-- чтение из файла
parseScoreFile :: FilePath -> IO (Maybe NoteStructure)
parseScoreFile path = do
  contents <- readFile path
  case runParser parseScore () path contents of
    Left err -> do
      hPutStrLn stderr $ "Parse error in " ++ path ++ ": " ++ show err
      return Nothing
    Right score -> return (Just score)