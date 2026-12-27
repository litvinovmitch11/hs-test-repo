module Part7.Tests where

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
