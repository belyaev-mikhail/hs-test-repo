module Part7.Lang.Resolve (Lang(..), Value(..), resolve) where

import Control.Monad (foldM)
import Data.Bifunctor (first)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Part7.Lang.DateTime (validateDateTime)
import Part7.Lang.Decode (decodeKey, decodeString)
import qualified Part7.Syntax.AST as S

newtype Lang = Toml (Map String Value) deriving (Eq, Show)

data Value
  = StringVal String
  | Boolean Bool
  | IntegerVal String
  | FloatVal String
  | DateTime String
  | Array [Value]
  | Table (Map String Value)
  deriving (Eq, Show)

data Origin = Implicit | Header | Dotted

type Fields = Map String Entry
type Update = Fields -> Either String Fields
type Change = Maybe Entry -> Either String Entry

data Entry
  = Fixed Value
  | Open Origin Fields
  | Rows Fields [Fields]

finish :: Fields -> Map String Value
finish = Map.map toValue
  where
    toValue (Fixed v) = v
    toValue (Open _ fields) = Table (finish fields)
    toValue (Rows current previous) = Array (map (Table . finish) (reverse (current : previous)))

resolve :: S.Document -> Either String Lang
resolve (S.Document expressions) = do
  (_, root) <- foldM step ([], Map.empty) expressions
  pure (Toml (finish root))
  where
    step state (S.Empty _) = Right state
    step (_, root) (S.Header table _) = case table of
      S.StdTable key -> declare key standardTable root
      S.ArrayTable key -> declare key arrayTable root
    step (path, root) (S.Assignment pair _) = do
      updated <- foldr descend (assign pair) path root
      pure (path, updated)
    declare key change root = do
      path <- traverse decodeKey key
      updated <- insertPath descend change path root
      pure (path, updated)

standardTable :: Change
standardTable Nothing = Right (Open Header Map.empty)
standardTable (Just (Open Implicit fields)) = Right (Open Header fields)
standardTable _ = Left "Table already defined"

arrayTable :: Change
arrayTable Nothing = Right (Rows Map.empty [])
arrayTable (Just (Rows current older)) = Right (Rows Map.empty (current : older))
arrayTable _ = Left "Cannot append a table to an existing value or table"

descend :: String -> Update -> Update
descend k next = modifyField k enter
  where
    enter Nothing = Open Implicit <$> next Map.empty
    enter (Just (Open origin fields)) = Open origin <$> next fields
    enter (Just (Rows current older)) = do
      updated <- next current
      pure (Rows updated older)
    enter (Just (Fixed _)) = Left "Cannot extend a value or inline table"

assign :: S.KeyVal -> Update
assign (key, value) fields = do
  path <- traverse decodeKey key
  insertPath dotted set path fields
  where
    set Nothing = Fixed <$> resolveValue value
    set _ = Left "Duplicate key"

    dotted k next = modifyField k enter
      where
        enter Nothing = Open Dotted <$> next Map.empty
        enter (Just (Open Implicit nested)) = Open Dotted <$> next nested
        enter (Just (Open Dotted nested)) = Open Dotted <$> next nested
        enter _ = Left "Cannot redefine a value or table with a dotted key"

modifyField :: String -> Change -> Update
modifyField k change = Map.alterF update k
  where
    update entry = Just <$> first ((show k ++ ": ") ++) (change entry)

insertPath :: (String -> Update -> Update) -> Change -> S.Key -> Update
insertPath _ _ [] _ = Left "Missing key"
insertPath _ change [k] fields = modifyField k change fields
insertPath through change (k:ks) fields = through k (insertPath through change ks) fields

resolveValue :: S.Value -> Either String Value
resolveValue (S.StringVal s) = StringVal <$> decodeString s
resolveValue (S.Boolean b) = Right (Boolean b)
resolveValue (S.Array xs) = Array <$> traverse resolveValue xs
resolveValue (S.InlineTable pairs) = Table . finish <$> foldM (flip assign) Map.empty pairs
resolveValue (S.DateTime t) = DateTime <$> validateDateTime t
resolveValue (S.FloatVal n) = Right (FloatVal n)
resolveValue (S.IntegerVal n) = Right (IntegerVal n)
