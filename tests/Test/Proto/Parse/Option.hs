
module Test.Proto.Parse.Option (testTree) where

import Hedgehog (Property, forAll, property, (===))
import qualified Hedgehog as Hedgehog
import qualified Hedgehog.Gen as Gen
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=), (@?))
import Test.Tasty.Hedgehog (testProperty)

import Test.Proto.Parse.Core (runParseTest, parseTrip)
import qualified Test.Proto.Parse.Gen as Gen

import qualified Data.Char as Char
import Data.Either (isLeft)
import Data.List.NonEmpty (NonEmpty (..))
import Text.PrettyPrint (render)
import Text.PrettyPrint.HughesPJClass (pPrint)
import Text.Parsec (ParseError)

import Proto3.Suite.DotProto.AST (DotProtoIdentifier (..), Path (..), ProtoName (..))
import qualified Proto3.Suite.DotProto.Parsing as Proto3
import Proto3.Suite.DotProto.Rendering () -- orphan Pretty DotProtoIdentifier

--------------------------------------------------------------------------------

testTree :: TestTree
testTree =
  testGroup
    "Test.Proto.Parse.Option"
    [ testProperty "Unqualified Option Identifier" propParseName
    , testProperty "Qualified Option Identifier" propParseQName
    , testProperty "Parenthesized Parts Option Identifier" propParsePartsName
    , testsOptionNameParts
    , testProperty "Keyword 'Option'" propParseOptionKw
    , testsOptionKw
    ]

propParseName :: Property
propParseName = property $ do
  idt <- forAll Gen.optionName
  parseTrip idt Proto3.pOptionId

propParseQName :: Property
propParseQName = property $ do
  idt <- forAll Gen.optionQName
  parseTrip idt Proto3.pOptionId

propParsePartsName :: Property
propParsePartsName = property $ do
  idt <- forAll Gen.optionPartsName
  parseTrip idt Proto3.pOptionId

-- | Option names whose parenthesized (extension) parts appear at various
-- positions. Each must parse to the expected parts and print back unchanged.
testsOptionNameParts :: TestTree
testsOptionNameParts =
  testGroup
    "Test.Proto.Parse.Option.Parts"
    [ check "x.y.(z)"
        (ProtoName "x" :| [ProtoName "y", ProtoPath (Path ("z" :| []))])
    , check "a.(b).c"
        (ProtoName "a" :| [ProtoPath (Path ("b" :| [])), ProtoName "c"])
    , check "(my_opt)"
        (ProtoPath (Path ("my_opt" :| [])) :| [])
    , check "(my.ext)"
        (ProtoPath (Path ("my" :| ["ext"])) :| [])
    , check "features.(pb.cpp).string_type"
        (ProtoName "features" :| [ProtoPath (Path ("pb" :| ["cpp"])), ProtoName "string_type"])
    , testCase "a.(b).c differs from a.b.c" $
        (runParseTest Proto3.pOptionId "a.(b).c" /= runParseTest Proto3.pOptionId "a.b.c")
          @? "parenthesized and plain names parsed to the same identifier"
    ]
  where
    check :: String -> NonEmpty ProtoName -> TestTree
    check src parts = testCase src $ do
      let expected = DotProtoIdentifier parts
      either (Left . show) Right (runParseTest Proto3.pOptionId src) @?= Right expected
      render (pPrint expected) @?= src

--------------------------------------------------------------------------------

testsOptionKw :: TestTree
testsOptionKw =
  testGroup
    "Test.Proto.Parse.Option.Keyword"
    [ testProperty "Keyword 'Option'" propParseOptionKw
    , testProperty "Keyword Malformed" propParseOptionKwMalformed
    ]

propParseOptionKw :: Property
propParseOptionKw = property $ do
  str <- forAll Gen.optionKw
  case runParseTest Proto3.pOptionKw str of
    Left err -> Hedgehog.footnoteShow err >> Hedgehog.failure
    Right () -> Hedgehog.success

-- | Ensure the parser handling the keyword "option" must be followed by a
-- non-alphanumeric, otherwise the parser should fail.
propParseOptionKwMalformed :: Property
propParseOptionKwMalformed = property $ do
  chr <- forAll Gen.ascii
  let result :: Either ParseError ()
      result = runParseTest Proto3.pOptionKw ("option" ++ [chr])
   in if Char.isAlphaNum chr
        then Hedgehog.assert (isLeft result)
        else result === Right ()
