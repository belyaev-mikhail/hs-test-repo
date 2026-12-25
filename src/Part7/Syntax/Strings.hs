module Part7.Syntax.Strings (string, basicString, literalString) where

import Control.Applicative ((<|>), many)
import Part7.Parser
import Part7.Syntax.Lexical

string :: Parser String
string = multiline '"' (basicChar <|> continuation) <|> basicString
     <|> multiline '\'' ((:[]) <$> literalChar) <|> literalString
  where
    continuation = token "\\" <++> many wschar <++> newlineText

basicString :: Parser String
basicString = token "\"" <++> (concat <$> many basicChar) <++> token "\""

literalString :: Parser String
literalString = token "'" <++> many literalChar <++> token "'"

literalChar :: Parser Char
literalChar = satisfy (\c -> nonEol c && c /= '\'')

basicChar :: Parser String
basicChar = ((:[]) <$> unescaped) <|> token "\\" <++> escape
  where
    unescaped = satisfy (\c -> nonEol c && c /= '"' && c /= '\\')
    escape = ((:[]) <$> oneOf "\"\\befnrt")
         <|> token "x" <++> count 2 hexDig
         <|> token "u" <++> count 4 hexDig
         <|> token "U" <++> count 8 hexDig

multiline :: Char -> Parser String -> Parser String
multiline quote content = do
  let delim = replicate 3 quote
      chunk = content <|> newlineText <|> token [quote]
  stringP delim
  body <- manyTill chunk (stringP delim)
  extra <- atMost 2 (oneOf [quote])
  pure (delim ++ concat body ++ extra ++ delim)
