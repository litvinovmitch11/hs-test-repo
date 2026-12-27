module Part7.Tests where

import Control.Applicative (empty, (<|>))
import Data.Char (isUpper, toUpper)
import Data.Either (isLeft)
import Part7.Lang (Lang (Graph), Statement (Edge, Node), parse)
import Part7.Parser (Parser, anyCharP, charP, eofP, optional, runParser, sepBy, sepBy1, stringP)
import Test.Tasty.HUnit (Assertion, assertBool, (@?=))

unit_anyCharP :: Assertion
unit_anyCharP = do
  runParser anyCharP "abc" @?= Right ("bc", 'a')
  runParser anyCharP "a" @?= Right ("", 'a')
  assertBool "anyCharP rejects empty input" (isLeft (runParser anyCharP ""))

unit_charP :: Assertion
unit_charP = do
  runParser (charP 'a') "abc" @?= Right ("bc", ())
  runParser (charP 'a') "a" @?= Right ("", ())
  assertBool "charP rejects a different character" (isLeft (runParser (charP 'a') "bc"))
  assertBool "charP rejects empty input" (isLeft (runParser (charP 'a') ""))

unit_eofP :: Assertion
unit_eofP = do
  runParser eofP "" @?= Right ("", ())
  assertBool "eofP rejects nonempty input" (isLeft (runParser eofP "abc"))

unit_fmap :: Assertion
unit_fmap = do
  runParser (toUpper <$> anyCharP) "abc" @?= Right ("bc", 'A')
  runParser (toUpper <$> anyCharP) "" @?= runParser anyCharP ""

unit_pure :: Assertion
unit_pure =
  runParser (pure (42 :: Int)) "abc" @?= Right ("abc", 42)

unit_applicativeSequence :: Assertion
unit_applicativeSequence = do
  let pair = (,) <$> anyCharP <*> anyCharP
      matchAB = charP 'a' *> charP 'b'
  runParser pair "abc" @?= Right ("c", ('a', 'b'))
  assertBool "a pair requires two characters" (isLeft (runParser pair "a"))
  runParser matchAB "bc" @?= runParser (charP 'a') "bc"
  runParser matchAB "ac" @?= runParser (charP 'b') "c"

prop_functorIdentity :: String -> Bool
prop_functorIdentity input =
  runParser (fmap id anyCharP) input == runParser anyCharP input

prop_functorComposition :: String -> Bool
prop_functorComposition input =
  runParser (fmap (show . toUpper) anyCharP) input
    == runParser (fmap show (fmap toUpper anyCharP)) input

prop_applicativeIdentity :: String -> Bool
prop_applicativeIdentity input =
  runParser (pure id <*> anyCharP) input == runParser anyCharP input

prop_applicativeComposition :: String -> Bool
prop_applicativeComposition input =
  let outer = not <$ anyCharP
      inner = isUpper <$ anyCharP
   in runParser (pure (.) <*> outer <*> inner <*> anyCharP) input
        == runParser (outer <*> (inner <*> anyCharP)) input

prop_applicativeHomomorphism :: Char -> String -> Bool
prop_applicativeHomomorphism c input =
  runParser (pure toUpper <*> pure c) input
    == runParser (pure (toUpper c)) input

prop_applicativeInterchange :: Char -> String -> Bool
prop_applicativeInterchange c input =
  let transform = toUpper <$ anyCharP
   in runParser (transform <*> pure c) input
        == runParser (pure ($ c) <*> transform) input

unit_monadSequence :: Assertion
unit_monadSequence = do
  let sameTwice = do
        first <- anyCharP
        charP first
        pure first
  runParser sameTwice "aabc" @?= Right ("bc", 'a')
  runParser sameTwice "bb!" @?= Right ("!", 'b')
  assertBool "the second character must match the first" (isLeft (runParser sameTwice "abbc"))
  runParser sameTwice "" @?= runParser anyCharP ""

unit_monadFail :: Assertion
unit_monadFail = do
  let failure = fail "bad" :: Parser Char
      matchA = do
        'a' <- anyCharP
        pure ()
  runParser failure "abc" @?= Left "bad"
  runParser (failure >>= charP) "abc" @?= Left "bad"
  runParser matchA "abc" @?= Right ("bc", ())
  assertBool "a mismatched pattern in do causes a parse failure" (isLeft (runParser matchA "bbc"))

prop_monadLeftIdentity :: Char -> String -> Bool
prop_monadLeftIdentity c input =
  runParser (pure c >>= charP) input == runParser (charP c) input

prop_monadRightIdentity :: String -> Bool
prop_monadRightIdentity input =
  runParser (anyCharP >>= pure) input == runParser anyCharP input

prop_monadAssociativity :: String -> Bool
prop_monadAssociativity input =
  let readSecond first = (,) first <$> anyCharP
      readThird (first, second) = (,,) first second <$> anyCharP
   in runParser ((anyCharP >>= readSecond) >>= readThird) input
        == runParser (anyCharP >>= (\first -> readSecond first >>= readThird)) input

prop_applicativeMonadAgreement :: String -> Bool
prop_applicativeMonadAgreement input =
  let pair = do
        first <- anyCharP
        second <- anyCharP
        pure (first, second)
   in runParser ((,) <$> anyCharP <*> anyCharP) input == runParser pair input

unit_alternativeChoice :: Assertion
unit_alternativeChoice = do
  let matchAB = charP 'a' *> charP 'b'
      matchAC = charP 'a' *> charP 'c'
  runParser (pure 'x' <|> pure 'y') "abc" @?= Right ("abc", 'x')
  runParser (matchAB <|> matchAC) "ac!" @?= Right ("!", ())
  runParser (matchAB <|> pure ()) "ac!" @?= Right ("ac!", ())

unit_alternativeErrors :: Assertion
unit_alternativeErrors = do
  let first = fail "first error" :: Parser Char
      second = fail "second error" :: Parser Char
  runParser (empty :: Parser Char) "abc" @?= Left ""
  runParser (first <|> second) "abc" @?= Left "second error"
  runParser (first <|> empty) "abc" @?= Left "first error"
  runParser (empty <|> second) "abc" @?= Left "second error"

prop_alternativeIdentity :: String -> Bool
prop_alternativeIdentity input =
  runParser (empty <|> anyCharP) input == runParser anyCharP input
    && runParser (anyCharP <|> empty) input == runParser anyCharP input

prop_alternativeAssociativity :: String -> Bool
prop_alternativeAssociativity input =
  let first = charP 'a' *> charP 'b'
      second = charP 'a' *> charP 'c'
      third = charP 'd'
   in runParser ((first <|> second) <|> third) input
        == runParser (first <|> (second <|> third)) input

unit_stringP :: Assertion
unit_stringP = do
  runParser (stringP "->") "->exit" @?= Right ("exit", ())
  runParser (stringP "") "abc" @?= Right ("abc", ())
  assertBool "stringP rejects a different character" (isLeft (runParser (stringP "->") "-exit"))
  assertBool "stringP rejects an incomplete prefix" (isLeft (runParser (stringP "->") "-"))

unit_optional :: Assertion
unit_optional = do
  runParser (optional 'x' anyCharP) "abc" @?= Right ("bc", 'a')
  runParser (optional 'x' anyCharP) "" @?= Right ("", 'x')
  let optionalAB = optional "default" ("matched" <$ stringP "ab")
  runParser optionalAB "ac!" @?= Right ("ac!", "default")

letterAB :: Parser Char
letterAB = ('a' <$ charP 'a') <|> ('b' <$ charP 'b')

unit_sepBy :: Assertion
unit_sepBy = do
  let letters = sepBy letterAB (charP ',')
  runParser letters "" @?= Right ("", "")
  runParser letters "!" @?= Right ("!", "")
  runParser letters "a" @?= Right ("", "a")
  runParser letters "a,b!" @?= Right ("!", "ab")
  runParser letters "a," @?= Right (",", "a")
  runParser (letters <* eofP) "a,b" @?= Right ("", "ab")
  assertBool "a complete list rejects a trailing comma" (isLeft (runParser (letters <* eofP) "a,"))

unit_sepBy1 :: Assertion
unit_sepBy1 = do
  let letters = sepBy1 letterAB (charP ',')
  runParser letters "a!" @?= Right ("!", "a")
  runParser letters "a,b,a!" @?= Right ("!", "aba")
  assertBool "sepBy1 needs an element" (isLeft (runParser letters ""))
  assertBool "sepBy1 cannot start with a separator" (isLeft (runParser letters ",a"))

unit_parseEmptyGraph :: Assertion
unit_parseEmptyGraph = do
  parse "digraph {}" @?= Right (Graph Nothing [])
  parse "digraph{}" @?= Right (Graph Nothing [])

unit_parseNamedEmptyGraph :: Assertion
unit_parseNamedEmptyGraph = do
  parse "  digraph CFG {\n}\n" @?= Right (Graph (Just "CFG") [])
  parse "\tDiGraph _cfg2\t{\r\n}\r\n" @?= Right (Graph (Just "_cfg2") [])

unit_parseMalformedGraph :: Assertion
unit_parseMalformedGraph = do
  assertBool "the graph needs an opening brace" (isLeft (parse "digraph }"))
  assertBool "the graph needs a closing brace" (isLeft (parse "digraph {"))
  assertBool "the input must end after the graph" (isLeft (parse "digraph {} extra"))
  assertBool "digraph must be a separate word" (isLeft (parse "digraphCFG {}"))
  assertBool "a bare name cannot be a keyword" (isLeft (parse "digraph NODE {}"))

unit_parseNode :: Assertion
unit_parseNode = do
  parse "digraph { entry; }" @?= Right (Graph Nothing [Node "entry" []])
  parse "digraph { entry }" @?= Right (Graph Nothing [Node "entry" []])

unit_parseEdge :: Assertion
unit_parseEdge = do
  parse "digraph { entry -> exit }" @?= Right (Graph Nothing [Edge "entry" "exit" []])
  parse "digraph{entry->exit;}" @?= Right (Graph Nothing [Edge "entry" "exit" []])

unit_parseStatements :: Assertion
unit_parseStatements = do
  parse "digraph { a; b; a -> b; }"
    @?= Right (Graph Nothing [Node "a" [], Node "b" [], Edge "a" "b" []])
  parse "digraph CFG {\nentry -> exit\nentry; exit\n}"
    @?= Right (Graph (Just "CFG") [Edge "entry" "exit" [], Node "entry" [], Node "exit" []])

unit_parseMalformedEdge :: Assertion
unit_parseMalformedEdge = do
  assertBool "an edge needs a target" (isLeft (parse "digraph { a -> }"))
  assertBool "a semicolon cannot be an edge target" (isLeft (parse "digraph { a -> ; }"))
  assertBool "the arrow cannot contain whitespace" (isLeft (parse "digraph { a - > b }"))

unit_parseNodeAttributes :: Assertion
unit_parseNodeAttributes = do
  parse "digraph { a [shape=box]; b []; }"
    @?= Right (Graph Nothing [Node "a" [("shape", "box")], Node "b" []])

unit_parseEdgeAttributes :: Assertion
unit_parseEdgeAttributes = do
  parse "digraph { a -> b [label=\"yes, continue\", color=green]; }"
    @?= Right (Graph Nothing [Edge "a" "b" [("label", "yes, continue"), ("color", "green")]])
  parse "digraph { a -> b []; }"
    @?= Right (Graph Nothing [Edge "a" "b" []])

unit_parseQuotedIdentifiers :: Assertion
unit_parseQuotedIdentifiers = do
  parse "digraph \"my graph\" { \"node\" -> \"exit block\" [\"label text\"=\"\"]; }"
    @?= Right (Graph (Just "my graph") [Edge "node" "exit block" [("label text", "")]])
  parse "digraph { a [label=\"  , ] = ; ->  \"]; }"
    @?= Right (Graph Nothing [Node "a" [("label", "  , ] = ; ->  ")]])
  parse "digraph { a [label=\"say \\\"hi\\\"\\l\"]; }"
    @?= Right (Graph Nothing [Node "a" [("label", "say \"hi\"\\l")]])
  parse "digraph { a [label=\"a\\\\\"]; }"
    @?= Right (Graph Nothing [Node "a" [("label", "a\\\\")]])
  parse "digraph { a [label=\"a\\\nb\"]; }"
    @?= Right (Graph Nothing [Node "a" [("label", "ab")]])

unit_parseMalformedAttributes :: Assertion
unit_parseMalformedAttributes = do
  assertBool "a quoted value needs a closing quote" (isLeft (parse "digraph { a [label=\"abc]; }"))
  assertBool "attributes need a closing bracket" (isLeft (parse "digraph { a [color=red }"))
  assertBool "a comma must be followed by an attribute" (isLeft (parse "digraph { a [color=red,]; }"))
  assertBool "an attribute needs a value" (isLeft (parse "digraph { a [color=]; }"))

unit_parseCFG :: Assertion
unit_parseCFG = do
  let source =
        unlines
          [ "digraph CFG {",
            "  entry;",
            "  check [shape=diamond, label=\"x > 0\"];",
            "  \"then block\" [label=\"increment x\"];",
            "  exit",
            "  entry -> check;",
            "  check -> \"then block\" [label=\"true\"];",
            "  check -> exit [label=\"false, skip\"];",
            "  \"then block\" -> exit;",
            "}"
          ]
      expected =
        Graph
          (Just "CFG")
          [ Node "entry" [],
            Node "check" [("shape", "diamond"), ("label", "x > 0")],
            Node "then block" [("label", "increment x")],
            Node "exit" [],
            Edge "entry" "check" [],
            Edge "check" "then block" [("label", "true")],
            Edge "check" "exit" [("label", "false, skip")],
            Edge "then block" "exit" []
          ]
  parse source @?= Right expected

unit_parseReportsSpecificErrors :: Assertion
unit_parseReportsSpecificErrors = do
  parse "digraph { a -> }" @?= Left "Expected an edge target after '->'"
  parse "digraph { a [color=]; }" @?= Left "Expected an attribute value"
  parse "digraph { a [color=red }" @?= Left "Expected ']'"
  parse "digraph { a [label=\"abc]; }" @?= Left "Unterminated quoted string"
  parse "digraph \"unfinished {}" @?= Left "Unterminated quoted string"
  parse "digraph { a [label=\"x\0y\"] }" @?= Left "NUL is not allowed in DOT input"

unit_parseSubsetBoundaries :: Assertion
unit_parseSubsetBoundaries = do
  assertBool "strict is outside the subset" (isLeft (parse "strict digraph { a -> b }"))
  assertBool "comments outside strings are outside the subset" (isLeft (parse "digraph { a /* note */ -> b }"))
  assertBool "default attributes are outside the subset" (isLeft (parse "digraph { node [shape=box]; a }"))
  assertBool "only one attribute block is allowed" (isLeft (parse "digraph { a [color=red][shape=box] }"))
  assertBool "subgraphs are outside the subset" (isLeft (parse "digraph { a -> { b c } }"))
  assertBool "chains are outside the subset" (isLeft (parse "digraph { a -> b -> c }"))
  assertBool "ports are outside the subset" (isLeft (parse "digraph { a:p -> b }"))
