module Main.Syntax.Lexer.Model
  ( Func (Func, fBody, fSig),
    Model,
    Number (Number, mant, dec, exp, sign),
    Nested (InBracketsNested, IndentedNested, EmptyNested, ibExprs, ibKind, enAnchored, enKind),
    BodyExpr
      ( AlphaNumBodyExpr,
        CapAlphaNumBodyExpr,
        SpecBodyExpr,
        NumberBodyExpr,
        WildcardBodyExpr,
        TextBodyExpr,
        HigherPriorityExpr
      ),
    ParamSigExpr
      ( AlphaNumParamSigExpr,
        HpParamSigExpr
      ),
    NameSigExpr
      ( AlphaNumNameSigExpr,
        SpecNameSigExpr
      ),
    HpParamSigExpr (FoParamSigExpr, HoParamSigExpr, hpseName, hpseParams, hpseKind, fpseName, fpseKind),
    HoParamParams (HoInfixParamParams, HoPrefixParamParams),
    ExprsBlock (ExprsBlock),
    FuncSig (FuncSig, fsName, fsParams, fsPath),
    FuncBody (FuncBody),
    FuncSigParams (PrefixSigParams, InfixSigParams),
  )
where

import Data.Bool (Bool)
import Data.Eq (Eq)
import Data.Function ((.))
import Data.Hashable (Hashable)
import Data.Kind (Type)
import Data.List.NonEmpty (NonEmpty)
import Data.Maybe (Maybe)
import Data.Ord (Ord)
import Data.String (fromString)
import Data.Text (Text)
import GHC.Generics (Generic)
import GHC.Integer (Integer)
import Shared.Location.Data (Anchored, BracketsKind, OcAnchored)
import Text.Shakespeare.Text as ST (ToText (toText))
import Text.Show (Show, show)

type Number :: Type
data Number = Number
  { mant :: Integer,
    dec :: Maybe Integer,
    exp :: Maybe Integer,
    sign :: Bool
  }
  deriving stock (Eq, Ord, Generic, Show)

type ExprsBlock :: Type
newtype ExprsBlock = ExprsBlock (NonEmpty BodyExpr)
  deriving stock (Eq, Ord, Generic, Show)

type Nested :: Type
data Nested
  = IndentedNested (NonEmpty ExprsBlock)
  | InBracketsNested {ibExprs :: OcAnchored (NonEmpty ExprsBlock), ibKind :: BracketsKind}
  | EmptyNested {enAnchored :: OcAnchored (), enKind :: BracketsKind}
  deriving stock (Eq, Ord, Generic, Show)

type BodyExpr :: Type
data BodyExpr
  = AlphaNumBodyExpr (Anchored Text)
  | CapAlphaNumBodyExpr (Anchored Text)
  | SpecBodyExpr (Anchored Text)
  | NumberBodyExpr (Anchored Number)
  | WildcardBodyExpr (Anchored Text)
  | TextBodyExpr (Anchored Text)
  | HigherPriorityExpr Nested
  deriving stock (Eq, Ord, Generic, Show)

type HoParamParams :: Type
data HoParamParams = HoInfixParamParams (Anchored Text) (Anchored Text) | HoPrefixParamParams [Anchored Text]
  deriving stock (Eq, Ord, Generic, Show)

type NameSigExpr :: Type
data NameSigExpr = AlphaNumNameSigExpr (Anchored Text) | SpecNameSigExpr (Anchored Text)
  deriving stock (Eq, Ord, Generic, Show)

type HpParamSigExpr :: Type
data HpParamSigExpr
  = HoParamSigExpr {hpseName :: NameSigExpr, hpseParams :: HoParamParams, hpseKind :: BracketsKind}
  | FoParamSigExpr {fpseName :: Anchored Text, fpseKind :: BracketsKind}
  deriving stock (Eq, Ord, Generic, Show)

type ParamSigExpr :: Type
data ParamSigExpr
  = AlphaNumParamSigExpr (Anchored Text)
  | HpParamSigExpr (OcAnchored HpParamSigExpr)
  deriving stock (Eq, Ord, Generic, Show)

type FuncBody :: Type
newtype FuncBody = FuncBody (Anchored (NonEmpty ExprsBlock))
  deriving stock (Eq, Generic, Show)

type FuncSigParams :: Type
data FuncSigParams = PrefixSigParams [ParamSigExpr] | InfixSigParams ParamSigExpr ParamSigExpr
  deriving stock (Eq, Generic, Show)

type FuncSig :: Type
data FuncSig = FuncSig
  { fsName :: NameSigExpr,
    fsParams :: FuncSigParams,
    fsPath :: Text
  }
  deriving stock (Eq, Generic, Show)

type Func :: Type
data Func = Func
  { fSig :: FuncSig,
    fBody :: FuncBody
  }
  deriving stock (Eq, Generic, Show)

type Model :: Type
type Model = [Anchored Func]

instance Hashable Number

instance Hashable HoParamParams

instance Hashable HpParamSigExpr

instance Hashable ParamSigExpr

instance Hashable NameSigExpr

instance Hashable Nested

instance Hashable BodyExpr

instance Hashable ExprsBlock

instance Hashable FuncSigParams

instance Hashable FuncSig

instance Hashable FuncBody

instance Hashable Func

instance ToText Number where
  toText = fromString . show

instance ToText ParamSigExpr where
  toText = fromString . show

instance ToText HpParamSigExpr where
  toText = fromString . show

instance ToText ExprsBlock where
  toText = fromString . show

instance ToText (NonEmpty ExprsBlock) where
  toText = fromString . show

instance ToText [ExprsBlock] where
  toText = fromString . show

instance ToText FuncSig where
  toText = fromString . show

instance ToText BodyExpr where
  toText = fromString . show

instance ToText [BodyExpr] where
  toText = fromString . show

instance ToText (NonEmpty BodyExpr) where
  toText = fromString . show

instance ToText [[BodyExpr]] where
  toText = fromString . show

instance ToText Func where
  toText = fromString . show

instance ToText Model where
  toText = fromString . show
