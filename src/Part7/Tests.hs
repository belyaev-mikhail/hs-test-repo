module Part7.Tests where

import Data.Either (isLeft)
import Part7.Lang
import Part7.Parser
import Test.Tasty.HUnit
import Test.Tasty.QuickCheck

unit_primitives = do
  runParser anyCharP "abc" @?= Right ("bc", 'a')
  runParser (charP '(') "(X)" @?= Right ("X)", ())
  runParser (stringP ":-") ":- body" @?= Right (" body", ())
  runParser (stringP "") "abc" @?= Right ("abc", ())
  runParser eofP "" @?= Right ("", ())

unit_primitives_invalid = do
  assertBool "anyCharP at EOF" $ isLeft $ runParser anyCharP ""
  assertBool "charP at EOF" $ isLeft $ runParser (charP '(') ""
  assertBool "wrong character" $ isLeft $ runParser (charP '(') ")"
  assertBool "incomplete string" $ isLeft $ runParser (stringP ":-") ":"
  assertBool "wrong second character" $ isLeft $ runParser (stringP ":-") ":="
  assertBool "input left before EOF" $ isLeft $ runParser eofP "x"

rejects :: Parser a -> [String] -> Assertion
rejects parser = mapM_ checkInput
  where
    checkInput input =
      assertBool ("unexpected success on " ++ show input) $
        isLeft (runParser (parser <* eofP) input)

atom :: String -> [Term] -> Atom
atom name = Atom (SymbolName name)

symbol :: String -> Term
symbol = Symbol . SymbolName

unit_whitespace = do
  runParser pWhitespace " \t\r\nabc" @?= Right ("abc", ())
  runParser pWhitespace " " @?= Right ("", ())

unit_whitespace_invalid = rejects pWhitespace ["", "abc", "% comment"]

unit_comment = do
  runParser pComment "% hello\nx" @?= Right ("\nx", ())
  runParser pComment "%" @?= Right ("", ())

unit_comment_invalid = rejects pComment ["", "# hello", "// comment"]

unit_skip = do
  runParser pSkip " % first\n\t% second\r\nx" @?= Right ("x", ())
  runParser pSkip "" @?= Right ("", ())

unit_skip_invalid = runParser pSkip "# text" @?= Right ("# text", ())

unit_comma = runParser pComma " , % next\n X" @?= Right ("X", ())

unit_comma_invalid = rejects pComma [" ", ";", ",,"]

unit_uppercase = runParser pUpperCase "Ab" @?= Right ("b", 'A')

unit_uppercase_invalid = rejects pUpperCase ["a", "0", "_"]

unit_lowercase = runParser pLowerCase "aB" @?= Right ("B", 'a')

unit_lowercase_invalid = rejects pLowerCase ["A", "0", "_"]

unit_digit = runParser pDigit "09" @?= Right ("9", '0')

unit_digit_invalid = rejects pDigit ["x", "-", " "]

unit_identChar = do
  runParser pIdentChar "_x" @?= Right ("x", '_')
  runParser pIdentChar "7a" @?= Right ("a", '7')

unit_identChar_invalid = rejects pIdentChar ["-", ".", " "]

unit_variable = do
  runParser pVariable "X)" @?= Right (")", Variable "X")
  runParser pVariable "User_ID42," @?= Right (",", Variable "User_ID42")

unit_variable_invalid = rejects pVariable ["name", "_X", "1A", "X-Y"]

unit_symbol = runParser pSymbol "parentOf_2(" @?= Right ("(", symbol "parentOf_2")

unit_symbol_invalid = rejects pSymbol ["Name", "_name", "1a", "a-b"]

unit_number = do
  runParser pNumber "0." @?= Right (".", Number 0)
  runParser pNumber "-42," @?= Right (",", Number (-42))
  runParser pNumber "123456789012345678901" @?= Right ("", Number 123456789012345678901)

unit_number_invalid = rejects pNumber ["", "-", "+1", "--2", "1.5"]

unit_stringChar = do
  runParser pStringChar "a!" @?= Right ("!", 'a')
  runParser pStringChar "\\n!" @?= Right ("!", '\n')
  runParser pStringChar "\\t" @?= Right ("", '\t')
  runParser pStringChar "\\\"" @?= Right ("", '"')
  runParser pStringChar "\\\\" @?= Right ("", '\\')

unit_stringChar_invalid = rejects pStringChar ["\"", "\\", "\\q"]

unit_string = do
  runParser pString "\"\"." @?= Right (".", StringLiteral "")
  runParser pString "\"a, % \\\"b\\\"\\n\")" @?= Right (")", StringLiteral "a, % \"b\"\n")

unit_string_invalid = rejects pString ["abc", "\"abc", "\"\\q\"", "'abc'"]

unit_term = do
  runParser pTerm "X," @?= Right (",", Variable "X")
  runParser pTerm "bob)" @?= Right (")", symbol "bob")
  runParser pTerm "-3)" @?= Right (")", Number (-3))
  runParser pTerm "\"hi\"," @?= Right (",", StringLiteral "hi")

unit_term_invalid = rejects pTerm ["", "_", "f(x)", "?"]

unit_terms =
  runParser pTerms "X, bob, -7, \"a,b\")"
    @?= Right (")", [Variable "X", symbol "bob", Number (-7), StringLiteral "a,b"])

unit_atom = do
  runParser pAtom "ready()." @?= Right (".", atom "ready" [])
  runParser pAtom "edge ( a % source\n , B )?" @?= Right ("?", atom "edge" [symbol "a", Variable "B"])

unit_body =
  runParser pBody "a(X), b()?"
    @?= Right ("?", [atom "a" [Variable "X"], atom "b" []])

unit_query =
  runParser pQuery "a(X), b(X) ? next"
    @?= Right (" next", Query [atom "a" [Variable "X"], atom "b" [Variable "X"]])

unit_fact =
  runParser pFact "parent(alice,bob)."
    @?= Right ("", Fact (atom "parent" [symbol "alice", symbol "bob"]))

unit_rule =
  runParser pRule "path(X,Z) :- edge(X,Y), path(Y,Z) ."
    @?= Right
      ( "",
        Rule
          (atom "path" [Variable "X", Variable "Z"])
          [atom "edge" [Variable "X", Variable "Y"], atom "path" [Variable "Y", Variable "Z"]]
      )

unit_statement = do
  runParser pStatement "a().b()?" @?= Right ("b()?", Fact (atom "a" []))
  runParser pStatement "a():-b()." @?= Right ("", Rule (atom "a" []) [atom "b" []])
  runParser pStatement "a()?" @?= Right ("", Query [atom "a" []])

unit_program = do
  parse "" @?= Right (Lang [])
  parse " \t% no statements\r\n% end" @?= Right (Lang [])
  parse "% graph\nedge(a,b).path(X,Y) :-\n edge(X,Y).\npath(a,Who)? % end"
    @?= Right
      ( Lang
          [ Fact (atom "edge" [symbol "a", symbol "b"]),
            Rule (atom "path" [Variable "X", Variable "Y"]) [atom "edge" [Variable "X", Variable "Y"]],
            Query [atom "path" [symbol "a", Variable "Who"]]
          ]
      )
