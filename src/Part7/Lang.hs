module Part7.Lang (Lang(..), Value(..), parse, toml) where

import Part7.Lang.Resolve (Lang(..), Value(..), resolve)
import Part7.Parser (Parser(..), eofP)
import qualified Part7.Syntax as Syntax

parse :: String -> Either String Lang
parse input = snd <$> runParser toml input

toml :: Parser Lang
toml = do
  document <- Syntax.toml <* eofP
  either fail pure (resolve document)
