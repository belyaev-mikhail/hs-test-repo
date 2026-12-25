module Part7.Syntax.Values (keyval) where

import Control.Applicative ((<|>))
import Part7.Parser
import Part7.Syntax.AST
import Part7.Syntax.DateTime (dateTime)
import Part7.Syntax.Keys (key)
import Part7.Syntax.Lexical (ws, wsCommentNewline)
import Part7.Syntax.Numbers (float, integer)
import Part7.Syntax.Strings (string)

keyval :: Parser KeyVal
keyval = (,) <$> key <* ws <* charP '=' <* ws <*> val

val :: Parser Value
val = (StringVal <$> string)
  <|> (Boolean <$> boolean)
  <|> (Array <$> collection '[' ']' val)
  <|> (InlineTable <$> collection '{' '}' keyval)
  <|> (DateTime <$> dateTime)
  <|> (FloatVal <$> float)
  <|> (IntegerVal <$> integer)

boolean :: Parser Bool
boolean = True <$ stringP "true" <|> False <$ stringP "false"

collection :: Char -> Char -> Parser a -> Parser [a]
collection open close item = between (charP open *> wsCommentNewline) (charP close) $
  optional [] (sepBy1 (item <* wsCommentNewline) comma <* optional () comma)
  where
    comma = charP ',' *> wsCommentNewline
