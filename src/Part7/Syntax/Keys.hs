module Part7.Syntax.Keys (key) where

import Control.Applicative ((<|>), some)
import Data.Char (isAscii, isAlphaNum)
import Part7.Parser
import Part7.Syntax.Lexical (ws)
import Part7.Syntax.Strings (basicString, literalString)

key :: Parser [String]
key = sepBy1 simpleKey (ws *> charP '.' <* ws)
  where
    simpleKey = basicString <|> literalString <|> some (satisfy bare)
    bare c = isAscii c && (isAlphaNum c || c == '-' || c == '_')
