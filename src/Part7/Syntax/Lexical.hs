module Part7.Syntax.Lexical
  ( (<++>), token, digit, hexDig
  , ws, wschar, newline, newlineText, comment, nonEol, wsCommentNewline
  ) where

import Control.Applicative ((<|>), many)
import Control.Monad (void)
import Data.Char (isDigit, isHexDigit)
import Part7.Parser

infixr 5 <++>
(<++>) :: Parser String -> Parser String -> Parser String
(<++>) = liftA2 (++)

token :: String -> Parser String
token s = s <$ stringP s

digit :: Parser Char
digit = satisfy isDigit

hexDig :: Parser Char
hexDig = satisfy isHexDigit

ws :: Parser ()
ws = void (many wschar)

wschar :: Parser Char
wschar = oneOf " \t"

newline :: Parser ()
newline = void newlineText

newlineText :: Parser String
newlineText = token "\n" <|> token "\r\n"

comment :: Parser String
comment = token "#" <++> many (satisfy nonEol)

nonEol :: Char -> Bool
nonEol c = c == '\t' || (' ' <= c && c <= '~') || nonAscii c

nonAscii :: Char -> Bool
nonAscii c = ('\x80' <= c && c <= '\xd7ff') || ('\xe000' <= c && c <= '\x10ffff')

wsCommentNewline :: Parser ()
wsCommentNewline = void $ many (void wschar <|> (optional "" comment *> newline))
