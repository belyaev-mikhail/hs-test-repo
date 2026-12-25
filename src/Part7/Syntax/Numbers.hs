module Part7.Syntax.Numbers (integer, float) where

import Control.Applicative (many, (<|>))
import Part7.Parser
import Part7.Syntax.Lexical

integer :: Parser String
integer = token "0x" <++> digits hexDig
      <|> token "0o" <++> digits (oneOf ['0'..'7'])
      <|> token "0b" <++> digits (oneOf "01")
      <|> decimal

float :: Parser String
float = decimal <++> (exponentPart <|> fraction <++> optional "" exponentPart)
    <|> sign <++> (token "inf" <|> token "nan")
  where
    fraction = token "." <++> digits digit
    exponentPart = (token "e" <|> token "E") <++> sign <++> digits digit

sign :: Parser String
sign = optional "" (token "-" <|> token "+")

decimal :: Parser String
decimal = sign <++> (token "0" <|> ((:) <$> oneOf ['1'..'9'] <*> digitsTail digit))

digits, digitsTail :: Parser Char -> Parser String
digits d = (:) <$> d <*> digitsTail d
digitsTail d = concat <$> many (optional "" (token "_") <++> ((:[]) <$> d))
