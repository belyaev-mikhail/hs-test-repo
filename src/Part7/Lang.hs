module Part7.Lang where

import Control.Applicative (many, some, (<|>))
import Data.Char (isDigit, isLowerCase, isUpperCase)
import Part7.Parser (Parser, anyCharP, charP, eofP, optional, runParser, sepBy1, stringP)
import Control.Monad (void)

newtype SymbolName = SymbolName String
  deriving (Show, Eq)

data Term
  = Variable String
  | Symbol SymbolName
  | Number Integer
  | StringLiteral String
  deriving (Show, Eq)

data Atom = Atom SymbolName [Term]
  deriving (Show, Eq)

data Statement
  = Fact Atom
  | Rule Atom [Atom]
  | Query [Atom]
  deriving (Show, Eq)

newtype Lang = Lang [Statement]
  deriving (Show, Eq)

pIf :: (Char -> Bool) -> Parser Char
pIf p = do
  c <- anyCharP
  if p c then pure c else fail "unexpected char"

-- whitespace ::= [ \t\r\n]+
-- comment    ::= "%" [^\n]*
pWhitespace :: Parser ()
pWhitespace = void $ some (pIf (`elem` " \t\r\n"))

pComment :: Parser ()
pComment = charP '%' >> void (many (pIf (/= '\n')))

pSkip :: Parser ()
pSkip = void $ many (pWhitespace <|> pComment)

pComma :: Parser ()
pComma = pSkip >> charP ',' >> pSkip

-- uppercase  ::= [A-Z]
-- lowercase  ::= [a-z]
-- digit      ::= [0-9]
-- identChar  ::= uppercase | lowercase | digit | "_"
pUpperCase :: Parser Char
pUpperCase = pIf isUpperCase

pLowerCase :: Parser Char
pLowerCase = pIf isLowerCase

pDigit :: Parser Char
pDigit = pIf isDigit

pIdentChar :: Parser Char
pIdentChar = pUpperCase <|> pLowerCase <|> pDigit <|> pIf (== '_')

-- variable   ::= uppercase identChar*
-- symbol     ::= lowercase identChar*
pIdent :: Parser Char -> Parser String
pIdent first = (:) <$> first <*> many pIdentChar

pVariable :: Parser Term
pVariable = Variable <$> pIdent pUpperCase

pSymbol :: Parser Term
pSymbol = Symbol . SymbolName <$> pIdent pLowerCase

-- number     ::= "-"? digit+
-- stringChar ::= все, кроме '"' и '\'
--              | '\"' | '\\' | '\n' | '\t'
-- string     ::= '"' stringChar* '"'
pNumber :: Parser Term
pNumber = do
  sign <- optional "" (charP '-' >> pure "-")
  digits <- some pDigit
  pure $ Number $ read (sign ++ digits)

pStringChar :: Parser Char
pStringChar =
  pIf (`notElem` "\"\\") <|> escapedP
  where
    escapedP = do
      charP '\\'
      c <- anyCharP
      case c of
        'n' -> pure '\n'
        't' -> pure '\t'
        '"' -> pure '"'
        '\\' -> pure '\\'
        _ -> fail "invalid escape sequence"

pString :: Parser Term
pString = do
  charP '"'
  content <- many pStringChar
  charP '"'
  pure $ StringLiteral content

-- term       ::= variable | symbol | number | string
pTerm :: Parser Term
pTerm = pVariable <|> pSymbol <|> pNumber <|> pString

-- terms      ::= term ("," term)*
pTerms :: Parser [Term]
pTerms = sepBy1 pTerm pComma

-- atom       ::= symbol "(" terms? ")"
pAtom :: Parser Atom
pAtom = do
  Symbol name <- pSymbol
  pSkip
  charP '('
  pSkip
  terms <- optional [] pTerms
  pSkip
  charP ')'
  pure $ Atom name terms

-- body       ::= atom ("," atom)*
pBody :: Parser [Atom]
pBody = sepBy1 pAtom pComma

-- query      ::= body "?"
pQuery :: Parser Statement
pQuery = do
  body <- pBody
  pSkip
  charP '?'
  pure $ Query body

-- fact       ::= atom "."
pFact :: Parser Statement
pFact = do
  atom <- pAtom
  pSkip
  charP '.'
  pure $ Fact atom

-- rule       ::= atom ":-" body "."
pRule :: Parser Statement
pRule = do
  atom <- pAtom
  pSkip
  stringP ":-"
  pSkip
  body <- pBody
  pSkip
  charP '.'
  pure $ Rule atom body

-- statement  ::= fact | rule | query
pStatement :: Parser Statement
pStatement = pFact <|> pRule <|> pQuery

-- program    ::= statement* EOF

pProgram :: Parser Lang
pProgram = do
  pSkip
  statements <- many (pStatement <* pSkip)
  eofP <|> void pStatement -- read pStatement again to get error
  pure $ Lang statements

parse :: String -> Either String Lang
parse input = snd <$> runParser pProgram input
