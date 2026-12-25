module Part7.Syntax.AST where

newtype Document = Document [Expression] deriving (Eq, Show)

data Expression
  = Empty (Maybe Comment)
  | Assignment KeyVal (Maybe Comment)
  | Header Table (Maybe Comment)
  deriving (Eq, Show)

data Table = StdTable Key | ArrayTable Key
  deriving (Eq, Show)

type Key = [String]
type KeyVal = (Key, Value)
type Comment = String

data Value
  = StringVal String
  | Boolean Bool
  | Array [Value]
  | InlineTable [KeyVal]
  | DateTime String
  | FloatVal String
  | IntegerVal String
  deriving (Eq, Show)
