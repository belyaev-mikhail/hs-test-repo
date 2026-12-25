module Part7.Syntax (parse, toml, module Part7.Syntax.AST) where

import Control.Applicative ((<|>))
import Part7.Parser
import Part7.Syntax.AST
import Part7.Syntax.Keys (key)
import Part7.Syntax.Lexical (ws, newline, comment)
import Part7.Syntax.Values (keyval)

parse :: String -> Either String Document
parse input = snd <$> runParser (toml <* eofP) input

toml :: Parser Document
toml = Document <$> sepBy1 expression newline

expression :: Parser Expression
expression = ws *> content <* ws <*> optional Nothing (Just <$> comment)
  where
    content = (Assignment <$> keyval) <|> (Header <$> table) <|> pure Empty

table :: Parser Table
table = (ArrayTable <$> header "[[" "]]") <|> (StdTable <$> header "[" "]")
  where
    header open close = between (stringP open *> ws) (ws *> stringP close) key
