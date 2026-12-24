
module Test.Proto.Parse.Gen
  ( optionId,
    optionName,
    optionQName,
    optionPartsName,
    optionKw,
  )
where

import Hedgehog (Gen)
import qualified Hedgehog.Gen as Gen
import qualified Hedgehog.Range as Range

import qualified Data.List.NonEmpty as NonEmpty

import Proto3.Suite.DotProto.AST

optionId :: Gen DotProtoIdentifier
optionId = Gen.choice [optionName, optionQName, optionPartsName]

optionQName :: Gen DotProtoIdentifier
optionQName = do
  qualifier <- gNames
  rest      <- gNames
  pure (DotProtoIdentifier (ProtoPath (Path qualifier) NonEmpty.:| NonEmpty.toList (ProtoName <$> rest)))

-- | An option name with at least one parenthesized part, at any position,
-- such as @a.(b.c).d@ or @x.y.(z)@.
optionPartsName :: Gen DotProtoIdentifier
optionPartsName = do
  before <- Gen.list (Range.linear 0 3) gPart
  path   <- gPath
  after  <- Gen.list (Range.linear 0 3) gPart
  pure (DotProtoIdentifier (foldr NonEmpty.cons (path NonEmpty.:| after) before))
  where
    gPart :: Gen ProtoName
    gPart = Gen.choice [ProtoName <$> gNameString, gPath]

    gPath :: Gen ProtoName
    gPath = ProtoPath . Path <$> Gen.nonEmpty (Range.linear 1 3) gNameString

optionName :: Gen DotProtoIdentifier
optionName = DotProtoIdentifier . fmap ProtoName <$> gNames

-- | One or more plain name components.
gNames :: Gen (NonEmpty.NonEmpty String)
gNames =
  Gen.sized $ \s ->
    Gen.nonEmpty (Range.linear 1 (fromIntegral s)) gNameString

gNameString :: Gen String
gNameString =
  Gen.sized $ \s -> do
    let range = Range.linear 1 (fromIntegral s)
    chr <- Gen.alpha
    chrs <- Gen.list range Gen.alphaNum
    pure (chr : chrs)

optionKw :: Gen String
optionKw = do
  lspace <- whitespace
  rspace <- whitespace
  pure (lspace ++ "option" ++ rspace)

whitespace :: Gen String
whitespace =
  Gen.sized $ \s -> do
    len <- Gen.int (Range.linear 0 (fromIntegral s))
    pure (replicate len ' ')
