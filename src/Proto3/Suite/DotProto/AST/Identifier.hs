{-# LANGUAGE DeriveDataTypeable #-}
{-# LANGUAGE DeriveGeneric      #-}

module Proto3.Suite.DotProto.AST.Identifier
  ( -- * DotProtoIdentifier
    DotProtoIdentifier(..)
    -- ** Basic Operations
  , plainPath
    -- * ProtoName
  , ProtoName(..)
    -- * Path
  , Path(..)
    -- ** Basic Operations
  , fakePath
  ) where

import Data.Data (Data)
import Data.Foldable (toList)
import Data.List.NonEmpty qualified as NE

import GHC.Generics (Generic)

import Text.PrettyPrint qualified as PP
import Text.PrettyPrint.HughesPJClass (Pretty(..))

--------------------------------------------------------------------------------

concatDots :: Foldable f => f PP.Doc -> PP.Doc
concatDots = PP.hcat . PP.punctuate (PP.text ".") . toList

-- DotProtoIdentifier ----------------------------------------------------------

-- | A possibly dotted protobuf name.
--
-- Parenthesized parts ('ProtoPath') name extensions and occur only in option
-- names, where protobuf allows them at any position, e.g. @a.(b.c).d@.
newtype DotProtoIdentifier = DotProtoIdentifier
  { getDotProtoIdentifier :: NE.NonEmpty ProtoName }
  deriving (Data, Eq, Generic, Ord, Show)

instance Pretty DotProtoIdentifier where
  pPrint = concatDots . fmap pPrint . getDotProtoIdentifier

-- DotProtoIdentifier - Basic Operations ---------------------------------------

-- | The components of the identifier, if no part is parenthesized.
plainPath :: DotProtoIdentifier -> Maybe (NE.NonEmpty String)
plainPath = traverse plainName . getDotProtoIdentifier
  where
    plainName (ProtoName name) = Just name
    plainName (ProtoPath _)    = Nothing

-- ProtoName -------------------------------------------------------------------

-- | One dot-separated part of a 'DotProtoIdentifier'.
data ProtoName
  = ProtoName String
  -- ^ @x@ is @'ProtoName' "x"@.
  | ProtoPath Path
  -- ^ @(x.y.z)@ is @'ProtoPath' ('Path' ("x" :| ["y", "z"]))@.
  deriving (Data, Eq, Generic, Ord, Show)

instance Pretty ProtoName where
  pPrint (ProtoName name) = PP.text name
  pPrint (ProtoPath path) = PP.parens (pPrint path)

-- Path ------------------------------------------------------------------------

newtype Path = Path
  { components :: NE.NonEmpty String }
  deriving (Data, Eq, Generic, Ord, Show)

instance Pretty Path where
  pPrint (Path names) = concatDots (PP.text <$> names)

-- Used for testing
fakePath :: Path
fakePath = Path ("fakePath" NE.:| [])
