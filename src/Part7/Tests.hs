module Part7.Tests where

import Control.Applicative (Alternative (empty, many, some, (<|>)))
import Control.Monad (ap, void)
import Control.Monad.State.Strict (lift, modify', runStateT)
import Data.Bifunctor (first)
import Data.Either (isLeft, isRight)
import Data.List (intercalate, isInfixOf, stripPrefix)
import qualified Data.Map.Strict as Map
import Data.Maybe (isNothing)
import qualified Data.Text as Text
import Test.Tasty.HUnit
import Test.Tasty.QuickCheck
import qualified Text.Parsec as R
import Text.Parsec.String (Parser)
import qualified Toml
import qualified Toml.Syntax as Toml

import qualified Part7.Parser as P
import qualified Part7.Lang as Lang
import Part7.Lang.Resolve (resolve)
import Part7.Stateful (stopIfT)
import qualified Part7.Syntax as Syntax
import Part7.TomlCases (tomlCases)

prop_toml_reference_examples :: Property
prop_toml_reference_examples = once $ conjoin [matchesToml s | (s, _) <- tomlCases]

prop_toml_reference :: Property
prop_toml_reference =
    forAllShrink (resize 8 (listOf1 line)) (shrinkList (const [])) (matchesToml . unlines)
  where
    line = oneof [elements ["[a]", "[a.b]", "[[a]]", "[[a.b]]", "# comment"], assignment]
    literals = [v | (s, _) <- tomlCases, Just v <- [stripPrefix "v = " s]]
    assignment = do
        key <- elements ["a", "b", "a.b", "'a.b'", "\"\\u0061\"", "'λ'"]
        value <- oneof
            [ show <$> (arbitrary :: Gen Int)
            , show <$> (arbitrary :: Gen Double)
            , elements literals
            ]
        pure (key ++ " = " ++ value)

matchesToml :: String -> Property
matchesToml source = counterexample ("input = " ++ show source) $
    case (Lang.parse source, Toml.parse input) of
        (Left _, Left _) -> property True
        (Right actual, Right expected) -> Right actual === (Lang.Toml <$> table expected)
        (actual, expected) -> counterexample (show actual ++ " vs " ++ show expected) False
  where
    input = Text.pack source
    table (Toml.MkTable fields) = Map.mapKeys Text.unpack <$> traverse (value . snd) fields
    value (Toml.Table' _ t) = Lang.Table <$> table t
    value (Toml.List' _ xs) = Lang.Array <$> traverse value xs
    value (Toml.Text' _ s) = Right (Lang.StringVal (Text.unpack s))
    value (Toml.Bool' _ b) = Right (Lang.Boolean b)
    value (Toml.Integer' p _) = Lang.IntegerVal <$> literal p
    value (Toml.Double' p _) = Lang.FloatVal <$> literal p
    value v = Lang.DateTime <$> literal (Toml.valueAnn v)

    -- Числа и даты в Lang хранят исходную запись. Берём границы токена у эталона.
    literal p = do
        let start = Toml.posIndex p
            suffix = Text.drop start input
        (_, Toml.Located end _) <- first show $ Toml.scanToken Toml.ValueContext (Toml.Located p suffix)
        pure (Text.unpack (Text.take (Toml.posIndex end - start) suffix))

unit_toml_abnf :: Assertion
unit_toml_abnf = mapM_ check tomlCases
  where
    check (source, expected) =
        assertEqual (show source) expected (either (const Nothing) Just (Syntax.parse source))

unit_toml_postprocessing :: Assertion
unit_toml_postprocessing = mapM_ check tomlCases
  where
    invalid = ["[a.b]\nx=1\n[a]\nb.y=2", "[a]\n[a]", "x=1\nx=2", "x=1\n[x]", "v = 2024-02-31"]
    check (source, expected) = do
        let actual = Lang.parse source
        assertEqual (show source) (isNothing expected || source `elem` invalid)
            (isLeft actual)
        assertEqual (show source) (Syntax.parse source >>= resolve) actual
        assertEqual (show source) ((,) "" <$> actual) (P.runParser Lang.toml source)

assertSemanticError :: String -> Assertion
assertSemanticError source = do
    assertBool ("Expected valid syntax: " ++ source) (isRight (Syntax.parse source))
    assertBool ("Expected semantic error: " ++ source) (isLeft (Lang.parse source))

unit_toml_date_time :: Assertion
unit_toml_date_time = do
    mapM_ valid
        [ "0001-01-01", "2000-02-29", "2024-02-29", "9999-12-31"
        , "00:00", "23:59:59.9999999999999999", "2000-01-01t00:00z"
        , "2024-02-29 12:34:56.001-23:59", "2000-01-01T12:34+23:59"
        , "2016-12-31T23:59:60Z", "2017-01-01T00:59:60.5+01:00"
        , "1990-12-31T15:59:60-08:00", "2015-06-30T23:59:60", "23:59:60"
        ]
    mapM_ (assertSemanticError . ("x=" ++)) $
        [ date ++ suffix
        | date <- ["1900-02-29", "2100-02-29", "2024-02-30", "2023-04-31",
                   "2000-00-01", "2000-13-01", "2000-01-00", "2000-01-32"]
        , suffix <- ["", "T12:34", " 12:34:56.7Z"]
        ] ++
        [ prefix ++ time
        | prefix <- ["", "2024-02-29T"]
        , time <- ["24:00", "12:60", "12:34:61"]
        ] ++
        [ "2000-01-01T12:30+24:00", "2000-01-01T12:30-00:60"
        , "2016-12-31T23:59:60+01:00", "2017-01-01T23:59:60Z"
        , "2015-06-29T23:59:60", "2017-01-01T23:59:60"
        ]
    assertSemanticError "x=[{t=2024-04-31}]"
  where
    valid t = assertEqual t (Right (Lang.Toml (Map.singleton "x" (Lang.DateTime t))))
                            (Lang.parse ("x=" ++ t))

unit_toml_syntax_before_semantics :: Assertion
unit_toml_syntax_before_semantics = mapM_ check
    ["[a]\nx=1\nx=\n[broken", "[a]\n[a]\nx=", "x=1\nx=2\n[broken", "x=2100-02-29\ny="]
  where
    check source = case Syntax.parse source of
        Left err -> Lang.parse source @?= Left err
        Right ast -> assertFailure (show ast)

unit_toml_semantic_errors :: Assertion
unit_toml_semantic_errors = do
    check "[a]\nx=1\nx=2" "\"a\": \"x\": Duplicate key"
    check "[a]\n[a]" "\"a\": Table already defined"
    check "x=[{k=1,k=2}]" "\"k\": Duplicate key"
    check "[server]\nstart=2100-02-29" "\"server\": \"start\": Invalid date: 2100-02-29"
  where
    check source message = case Lang.parse source of
        Left err -> assertBool err (message `isInfixOf` err)
        Right result -> assertFailure (show result)

unit_toml_maps :: Assertion
unit_toml_maps = do
    Lang.parse "# empty" @?= Right (Lang.Toml Map.empty)
    let expected = Right $ Lang.Toml $ Map.singleton "server" $ Lang.Table $
            Map.fromList [("port", Lang.IntegerVal "8080"), ("enabled", Lang.Boolean True)]
    mapM_ (\s -> assertEqual s expected (Lang.parse s))
        [ "server.port=8080\nserver.enabled=true"
        , "[server]\nenabled=true\nport=8080"
        , "server={port=8080,enabled=true}"
        , "server.\"port\"=8080\n'server'.enabled=true"
        ]

unit_toml_keys_and_strings :: Assertion
unit_toml_keys_and_strings = do
    let input = "\"a.b\"=\"\\x41\\u03bb\\U0001F600\"\na.b='\\n'\n''=\"\"\"\nfoo\\ \n bar\"\"\""
    Lang.parse input @?= Right (Lang.Toml (Map.fromList
        [ ("a.b", Lang.StringVal "Aλ😀")
        , ("a", Lang.Table (Map.singleton "b" (Lang.StringVal "\\n")))
        , ("", Lang.StringVal "foobar")
        ]))

unit_toml_table_paths :: Assertion
unit_toml_table_paths = do
    let input = "[a.b]\nx=1\n[a]\ny=2\n[a.c]\nz=[{k.v=3}]"
        field k v = Lang.Table (Map.singleton k v)
    Lang.parse input @?= Right (Lang.Toml (Map.singleton "a" (Lang.Table (Map.fromList
        [ ("b", field "x" (Lang.IntegerVal "1"))
        , ("y", Lang.IntegerVal "2")
        , ("c", field "z" (Lang.Array [field "k" (field "v" (Lang.IntegerVal "3"))]))
        ]))))

unit_toml_arrays_of_tables :: Assertion
unit_toml_arrays_of_tables = do
    let input = unlines
            [ "[[fruit]]", "name='apple'", "[fruit.info]", "red=true"
            , "[[fruit.variety]]", "id=1", "[[fruit.variety]]", "id=2"
            , "[[fruit]]", "name='pear'", "[fruit.info]", "red=false"
            ]
        variety n = Lang.Table (Map.singleton "id" (Lang.IntegerVal n))
        info red = Lang.Table (Map.singleton "red" (Lang.Boolean red))
        apple = Lang.Table (Map.fromList
            [ ("name", Lang.StringVal "apple"), ("info", info True)
            , ("variety", Lang.Array [variety "1", variety "2"]) ])
        pear = Lang.Table (Map.fromList [("name", Lang.StringVal "pear"), ("info", info False)])
    Lang.parse input @?= Right (Lang.Toml (Map.singleton "fruit" (Lang.Array [apple, pear])))

unit_toml_empty_tables :: Assertion
unit_toml_empty_tables = do
    let input = "root=1\r\n[empty] # no fields\r\n[[row]]\r\n[[row]]\r\nx=2"
        blank = Lang.Table Map.empty
        secondRow = Lang.Table (Map.singleton "x" (Lang.IntegerVal "2"))
    Lang.parse input @?= Right (Lang.Toml (Map.fromList
        [ ("root", Lang.IntegerVal "1")
        , ("empty", blank)
        , ("row", Lang.Array [blank, secondRow])
        ]))

unit_toml_conflicts :: Assertion
unit_toml_conflicts = mapM_ assertSemanticError
    [ "a=1\na=2", "a=1\n'a'=2", "a=1\n\"\\u0061\"=2"
    , "a=1\na.b=2", "a.b=2\na=1", "a.b=1\n[a]", "[a]\n[a]"
    , "[a.b]\n[a]\nb.x=1", "a={b=1}\na.c=2", "a={}\n[a.b]"
    , "a={b=1,b=2}", "a=[{x=1,x=2}]", "a=[]\n[[a]]", "[[a]]\n[a]"
    , "[a.b]\n[[a]]", "[a]\n[[a]]", "[[a.b]]\n[a]\nb.c=1"
    , "\"\\uD800\"=1", "a=\"\\U00110000\""
    ]

newtype Input = Input String deriving Show

instance Arbitrary Input where
    arbitrary = Input <$> listOf (elements "ab,")
    shrink (Input s) = map Input (shrink s)

data Step = Keep | ReadChar | Match | ReadTwo | Reject deriving (Show, Enum, Bounded)

instance Arbitrary Step where
    arbitrary = arbitraryBoundedEnum

step :: Step -> Char -> P.Parser Char
step Keep     c = pure c
step ReadChar _ = P.anyCharP
step Match    c = c <$ P.charP c
step ReadTwo  _ = P.anyCharP *> P.anyCharP
step Reject   c = fail [c]

parser :: Step -> P.Parser Char
parser op = step op 'a'

same :: (Eq a, Show a) => Input -> P.Parser a -> P.Parser a -> Property
same (Input s) p q = P.runParser p s === P.runParser q s

prop_functor_identity :: Input -> Step -> Property
prop_functor_identity s op = same s (fmap id p) p
  where p = parser op

prop_functor_composition :: Input -> Step -> Fun Char Char -> Fun Char Char -> Property
prop_functor_composition s op (Fun _ f) (Fun _ g) =
    same s (fmap (f . g) p) (fmap f (fmap g p))
  where p = parser op

prop_applicative_identity :: Input -> Step -> Property
prop_applicative_identity s op = same s (pure id <*> p) p
  where p = parser op

functionParser :: Step -> P.Parser (Char -> Char)
functionParser op = (\c x -> if x == c then 'b' else c) <$> parser op

prop_applicative_composition :: Input -> Step -> Step -> Step -> Property
prop_applicative_composition s a b c =
    same s (pure (.) <*> u <*> v <*> w) (u <*> (v <*> w))
  where
    u = functionParser a
    v = functionParser b
    w = parser c

prop_applicative_homomorphism :: Input -> Fun Char Char -> Char -> Property
prop_applicative_homomorphism s (Fun _ f) x =
    same s (pure f <*> pure x) (pure (f x))

prop_applicative_interchange :: Input -> Step -> Char -> Property
prop_applicative_interchange s op x = same s (u <*> pure x) (pure ($ x) <*> u)
  where u = functionParser op

prop_applicative_fmap :: Input -> Step -> Fun Char Char -> Property
prop_applicative_fmap s op (Fun _ f) = same s (pure f <*> p) (fmap f p)
  where p = parser op

prop_monad_left_identity :: Input -> Char -> Step -> Property
prop_monad_left_identity s x a = same s (pure x >>= step a) (step a x)

prop_monad_right_identity :: Input -> Step -> Property
prop_monad_right_identity s a = same s (p >>= pure) p
  where p = parser a

prop_monad_associativity :: Input -> Step -> Step -> Step -> Property
prop_monad_associativity s a b c =
    same s ((p >>= f) >>= g) (p >>= (\x -> f x >>= g))
  where
    p = parser a
    f = step b
    g = step c

prop_monad_ap :: Input -> Step -> Step -> Property
prop_monad_ap s a b = same s (u <*> p) (ap u p)
  where
    u = functionParser a
    p = parser b

prop_monadFail_left_zero :: Input -> String -> Step -> Property
prop_monadFail_left_zero s msg a = same s (fail msg >>= step a) (fail msg)

prop_monadFail_message :: String -> String -> Property
prop_monadFail_message msg s =
    P.runParser (fail msg :: P.Parser ()) s === Left msg

prop_alternative_left_identity :: Input -> Step -> Property
prop_alternative_left_identity s a = same s (empty <|> p) p
  where p = parser a

prop_alternative_right_identity :: Input -> Step -> Property
prop_alternative_right_identity s a = same s (p <|> empty) p
  where p = parser a

prop_alternative_associativity :: Input -> Step -> Step -> Step -> Property
prop_alternative_associativity s a b c =
    same s ((p <|> q) <|> r) (p <|> (q <|> r))
  where
    p = parser a
    q = parser b
    r = parser c

-- Сравнение с Parsec. Не требуем eof, чтобы видеть лишнее потребление ввода.
matches :: (Eq a, Show a) => P.Parser a -> Parser a -> String -> Property
matches p ref s = counterexample ("input = " ++ show s) $
    outcome (P.runParser p s) === outcome (R.parse withRest "" s)
  where
    -- У Parsec другой тип ошибки, поэтому сравниваем только факт отказа.
    outcome :: Either e b -> Either () b
    outcome = first (const ())

    withRest = do
        x <- ref
        rest <- R.getInput
        return (rest, x)

prop_eofP :: String -> Property
prop_eofP = matches P.eofP R.eof

prop_anyCharP :: String -> Property
prop_anyCharP = matches P.anyCharP R.anyChar

prop_charP :: Char -> String -> Property
prop_charP c s = conjoin [check s, check (c:s)]
  where check = matches (P.charP c) (void (R.char c))

prop_stringP :: String -> String -> Property
prop_stringP prefix s = conjoin [check s, check (prefix ++ s), check truncated]
  where
    truncated = take (length prefix - 1) prefix
    check = matches (P.stringP prefix) (void (R.string prefix))

prop_optional :: Input -> Property
prop_optional (Input s) =
    matches (P.optional False (True <$ P.stringP "ab"))
            (R.option False (True <$ R.try (R.string "ab"))) s

prop_succeeds :: Input -> Step -> Property
prop_succeeds (Input s) op =
    P.runParser (P.succeeds p) s === Right expected
  where
    p = parser op
    expected = case P.runParser p s of
        Left _          -> (s, False)
        Right (rest, _) -> (rest, True)

prop_stopIf :: Input -> Step -> Step -> Property
prop_stopIf (Input s) end next =
    P.runParser (P.stopIf (parser end) '!' (parser next)) s === expected
  where
    expected = case P.runParser (parser end) s of
        Right (rest, _) -> Right (rest, '!')
        Left _          -> P.runParser (parser next) s

unit_stopIfT :: Assertion
unit_stopIfT = do
    let next = modify' (+ 1) >> lift P.anyCharP
        run p = P.runParser (runStateT p (7 :: Int))
        parse = run (stopIfT (P.stringP "ab") '!' next)
    parse "abc" @?= Right ("c", ('!', 7))
    parse "ax" @?= Right ("x", ('a', 8))
    run (stopIfT (P.lookAhead P.anyCharP) '!' next) "abc" @?= Right ("abc", ('!', 7))
    run (stopIfT P.eofP '!' (fail "next failed")) "x" @?= Left "next failed"

unit_toml_field_scopes :: Assertion
unit_toml_field_scopes = do
    let field c = Syntax.Assignment (["x"], Syntax.StringVal (show [c])) Nothing
        row = Syntax.Header (Syntax.ArrayTable ["rows"]) Nothing
        body = Syntax.Document
            [field 'a', Syntax.Header (Syntax.StdTable ["nested"]) Nothing, field 'b',
             row, field 'c', row, field 'd']
        entry c = Map.singleton "x" (Lang.StringVal [c])
        nested c = Lang.Table (entry c)
        expected = Map.insert "nested" (nested 'b') $
            Map.insert "rows" (Lang.Array [nested 'c', nested 'd']) (entry 'a')
    resolve body @?= Right (Lang.Toml expected)
    let source = "x='a'\n[nested]\nx='b'\n[[rows]]\nx='c'\n[[rows]]\nx='d'"
    Lang.parse source @?= Right (Lang.Toml expected)

prop_alternative_backtracking :: Input -> Property
prop_alternative_backtracking (Input s) =
    matches (('x' <$ P.stringP "ab") <|> P.anyCharP)
            (('x' <$ R.try (R.string "ab")) <|> R.anyChar) s

-- Элемент состоит из префикса и значения. Если после запятой нет
-- целого элемента, наш many откатывает и запятую, и начало элемента.
item :: P.Parser Char
item = P.charP 'a' *> P.anyCharP

refItem :: Parser Char
refItem = R.try (R.char 'a' *> R.anyChar)

prop_alternative_many :: Input -> Property
prop_alternative_many (Input s) = matches (many item) (R.many refItem) s

prop_alternative_some :: Input -> Property
prop_alternative_some (Input s) = matches (some item) (R.many1 refItem) s

refSep :: Parser Char
refSep = R.try (R.char ',' <* R.lookAhead refItem)

listInputs :: String -> String -> [String]
listInputs xs suffix = [suffix, valid, valid ++ ",", valid ++ ",a", valid ++ suffix]
  where valid = intercalate "," (map (\x -> ['a', x]) xs)

prop_sepBy :: String -> Input -> Property
prop_sepBy xs (Input s) = conjoin (map check (listInputs xs s))
  where check = matches (P.sepBy item (P.charP ',')) (R.sepBy refItem refSep)

prop_sepBy1 :: String -> Input -> Property
prop_sepBy1 xs (Input s) = conjoin (map check (listInputs xs s))
  where check = matches (P.sepBy1 item (P.charP ',')) (R.sepBy1 refItem refSep)

unit_backtracking :: Assertion
unit_backtracking = do
    P.runParser (P.optional False (True <$ P.stringP "ab")) "ax" @?= Right ("ax", False)
    P.runParser (P.sepBy1 item (P.charP ',')) "ax,ay,a" @?= Right (",a", "xy")

prop_satisfy :: Fun Char Bool -> String -> Property
prop_satisfy (Fun _ predicate) = matches (P.satisfy predicate) (R.satisfy predicate)

prop_oneOf :: Input -> Input -> Property
prop_oneOf (Input chars) (Input s) = matches (P.oneOf chars) (R.oneOf chars) s

prop_noneOf :: Input -> Input -> Property
prop_noneOf (Input chars) (Input s) = matches (P.noneOf chars) (R.noneOf chars) s

prop_between :: Char -> String -> Property
prop_between c s = conjoin (map check [s, ['[', c], [c, ']'], ['[', c, ']'] ++ s])
  where
    check = matches (P.between (P.charP '[') (P.charP ']') P.anyCharP)
                    (R.between (R.char '[') (R.char ']') R.anyChar)

prop_count :: String -> Property
prop_count s = forAll (chooseInt (-1, 8)) $ \n ->
    matches (P.count n P.anyCharP) (R.count n R.anyChar) s

prop_atMost :: String -> Property
prop_atMost s = forAll (chooseInt (minBound, maxBound)) $ \hi ->
    P.runParser (P.atMost hi P.anyCharP) s === Right (drop hi s, take hi s)

unit_atMost_bounds :: Assertion
unit_atMost_bounds = do
    let check hi = P.runParser (P.atMost hi item) "axaya"
    check minBound @?= Right ("axaya", "")
    check (-1) @?= Right ("axaya", "")
    check 0 @?= Right ("axaya", "")
    check 1 @?= Right ("aya", "x")
    check maxBound @?= Right ("a", "xy")

prop_countBetween :: String -> Property
prop_countBetween xs =
    forAll (chooseInt (0, 6)) $ \lo ->
    forAll (chooseInt (lo, 8)) $ \hi ->
        let ref = R.choice [R.try (R.count n refItem) | n <- [hi, hi-1 .. lo]]
            check = matches (P.countBetween lo hi item) ref
            input n = concatMap (\c -> ['a', c]) (take n (xs ++ repeat 'b')) ++ "a"
        in conjoin [check (input n) | n <- [lo-1 .. hi+1]]

prop_lookAhead :: Input -> Property
prop_lookAhead (Input s) = matches (P.lookAhead item) (R.lookAhead refItem) s

prop_notFollowedBy :: Input -> Property
prop_notFollowedBy (Input s) =
    matches (P.notFollowedBy item) (R.notFollowedBy refItem) s

unit_notFollowedBy_empty_match :: Assertion
unit_notFollowedBy_empty_match =
    case P.runParser (P.notFollowedBy (pure ())) "abc" of
        Left _  -> return ()
        Right _ -> assertFailure "Ожидалась ошибка при успешном совпадении пустой строки"

unit_alternative_errors :: Assertion
unit_alternative_errors = do
    let p = P.charP '\n' <|> P.charP 'b'
    P.runParser p "\t" @?= Left "Expected '\\n', got '\\t'\nExpected 'b', got '\\t'"

unit_predicate_errors :: Assertion
unit_predicate_errors = do
    let check p = case P.runParser p "a" of
            Left msg -> assertBool "Пустая диагностика" (not (null msg))
            Right _  -> assertFailure "Ожидалась ошибка"
    check (P.satisfy (== 'b'))
    check (P.oneOf "bc")
    check (P.noneOf "ab")
    check (P.notFollowedBy P.anyCharP)

unit_manyTill_long_input :: Assertion
unit_manyTill_long_input = do
    let body = concat (replicate 10000 "ab")
    P.runParser (P.manyTill P.anyCharP (P.stringP "!!")) (body ++ "!!rest")
        @?= Right ("rest", body)

prop_manyTill :: Input -> Property
prop_manyTill (Input s) = conjoin (map check [s, "ab" ++ s, "aab" ++ s, s ++ "abab"])
  where
    check = matches (P.manyTill P.anyCharP (P.stringP "ab"))
                    (R.manyTill R.anyChar (R.try (R.string "ab")))
