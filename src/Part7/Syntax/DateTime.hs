module Part7.Syntax.DateTime (dateTime) where

import Control.Applicative ((<|>), some)
import Part7.Parser
import Part7.Syntax.Lexical

dateTime :: Parser String
dateTime = date <++> optional "" (delimiter <++> time <++> optional "" offset)
       <|> time
  where
    two = count 2 digit
    date = count 4 digit <++> token "-" <++> two <++> token "-" <++> two
    delimiter = token "T" <|> token "t" <|> token " "
    hourMinute = two <++> token ":" <++> two
    time = hourMinute <++> optional "" (token ":" <++> two <++> optional "" fraction)
    fraction = token "." <++> some digit
    offset = token "Z" <|> token "z" <|> (token "+" <|> token "-") <++> hourMinute
