-- Megaparsec lexer/parser for PostScript source text.
module PostScript.Lexer
  ( parsePostScript,
    parseOneToken,
  )
where

import Data.Char (isDigit, ord)
import Data.Void (Void)
import PostScript.Environment (isBuiltin)
import PostScript.Types
import Text.Megaparsec
import Text.Megaparsec.Char
import Text.Megaparsec.Char.Lexer qualified as L

type Parser = Parsec Void String

-- Skip PostScript whitespace (ASCII <= 0x20) and '%' line comments.
sc :: Parser ()
sc =
  L.space
    (takeWhile1P (Just "whitespace") (<= ' ') *> pure ())
    (L.skipLineComment "%")
    empty

lexeme :: Parser a -> Parser a
lexeme = L.lexeme sc

symbol :: String -> Parser String
symbol = L.symbol sc

-- PostScript delimiter characters that terminate identifiers.
isDelimiter :: Char -> Bool
isDelimiter c = c <= ' ' || c `elem` "%()<>[]{}/"

-- Parse signed integers, radix integers (base#digits), and reals (with optional exponent).
pNumber :: Parser Object
pNumber = lexeme $ do
  sign <- optional (char '+' <|> char '-')
  let signMult = if sign == Just '-' then -1.0 else 1.0
      pExp = (char 'e' <|> char 'E') *> ((:) <$> (char '+' <|> char '-' <|> digitChar) <*> many digitChar)
      fmtExp Nothing = ""
      fmtExp (Just (c : rest)) | c `elem` "+-" = 'e' : c : rest
      fmtExp (Just ex) = "e+" ++ ex

  leadingDigits <- optional (some digitChar)
  case leadingDigits of
    Just digits -> do
      mRadix <- optional (char '#' *> some alphaNumChar)
      case mRadix of
        Just rDigits -> parseRadix (round signMult) (read digits) rDigits
        Nothing -> do
          mDec <- optional (char '.' *> many digitChar)
          mExp <- optional pExp
          case (mDec, mExp) of
            (Nothing, Nothing) -> pure (PSInteger (round signMult * read digits))
            _ ->
              let fracStr = maybe "0" (\f -> if null f then "0" else f) mDec
               in pure (PSReal (signMult * read (digits ++ "." ++ fracStr ++ fmtExp mExp)))
    Nothing -> do
      _ <- char '.'
      frac <- some digitChar
      mExp <- optional pExp
      pure (PSReal (signMult * read ("0." ++ frac ++ fmtExp mExp)))

-- Decode a base#digits literal (bases 2..36).
parseRadix :: Int -> Int -> String -> Parser Object
parseRadix sign base rDigits
  | any (\c -> valDigit c >= base) rDigits = fail "invalid radix number"
  | otherwise =
      let val = foldl (\acc c -> acc * base + valDigit c) 0 rDigits
       in pure (PSInteger (sign * val))
  where
    valDigit c
      | isDigit c = ord c - ord '0'
      | c >= 'a' && c <= 'z' = ord c - ord 'a' + 10
      | c >= 'A' && c <= 'Z' = ord c - ord 'A' + 10
      | otherwise = 999

-- Immediately evaluated names (//name)
pImmName :: Parser Object
pImmName = lexeme $ do
  _ <- try (string "//")
  name <- some (satisfy (not . isDelimiter))
  pure (if isBuiltin name then PSOperator name else PSSymbol name)

pName :: Parser Object
pName = lexeme $ PSName <$> (char '/' *> some (satisfy (not . isDelimiter)))

pString :: Parser Object
pString = lexeme $ PSString <$> (char '(' *> pStringContent)

-- Parse (...) string contents, handling nested parentheses and backslash escapes.
pStringContent :: Parser String
pStringContent = concat <$> manyTill pChunk (char ')')
  where
    escapes = [('n', '\n'), ('r', '\r'), ('t', '\t'), ('b', '\b'), ('f', '\f'), ('\\', '\\'), ('(', '('), (')', ')')]
    pEscape = char '\\' *> choice ([r <$ char c | (c, r) <- escapes] ++ [anySingle])
    pChunk =
      choice
        [ try ((\inner -> "(" ++ inner ++ ")") <$> (char '(' *> pStringContent)),
          (: []) <$> (pEscape <|> noneOf "()")
        ]

pBlock :: Parser Object
pBlock = PSBlock <$> (symbol "{" *> many pObject <* symbol "}")

pDelimOp :: Parser Object
pDelimOp = PSSymbol <$> choice [try (symbol "<<"), try (symbol ">>"), symbol "[", symbol "]"]

pSymbol :: Parser Object
pSymbol = lexeme $ do
  ident <- some (satisfy (not . isDelimiter))
  pure $ case ident of
    "true" -> PSBoolean True
    "false" -> PSBoolean False
    "null" -> PSNull
    _ -> PSSymbol ident

pObject :: Parser Object
pObject =
  choice
    [ pBlock,
      pDelimOp,
      pImmName,
      pName,
      pString,
      try pNumber,
      pSymbol
    ]

-- Parse a full PostScript program into a token stream.
parsePostScript :: String -> Either String [Object]
parsePostScript input = case runParser (sc *> many pObject <* eof) "" input of
  Left bundle -> Left (errorBundlePretty bundle)
  Right objs -> Right objs

-- Parse a single token and return the remaining unconsumed input (used by 'token').
parseOneToken :: String -> Maybe (Object, String)
parseOneToken input = case runParser ((,) <$> (sc *> pObject) <*> getInput) "" input of
  Right res -> Just res
  Left _ -> Nothing