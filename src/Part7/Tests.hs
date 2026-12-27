module Part7.Tests where

import Data.Char (isUpper, toUpper)
import Data.Either (isLeft)
import Part7.Parser (anyCharP, charP, eofP, runParser)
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
