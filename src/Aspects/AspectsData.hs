{-# OPTIONS_GHC -Wno-unused-top-binds #-}

module Aspects.AspectsData
  ( FunctionAspects (FunctionAspects),
    BindingNameExprAspects (BindingNameExprAspects),
    ParamExprAspects (ParamExprAspects),
    TextExprAspects (TextExprAspects),
    NumberExprAspects (NumberExprAspects),
    FunctionCallExprAspects (FunctionCallExprAspects),
    MatchingExprAspects (MatchingExprAspects),
    MatchingBranchExprAspects (MatchingBranchExprAspects),
    AdtExprAspects (AdtExprAspects),
    AdtOrExprAspects (AdtOrExprAspects),
    AdtConstrExprAspects (AdtConstrExprAspects),
    IndexExtractionExprAspects (IndexExtractionExprAspects),
    FromContextExprAspects (FromContextExprAspects),
    FunctionSignatureAspects (FunctionSignatureAspects),
    BindingPatternAspects (BindingPatternAspects),
    BindedNameAspects (BindedNameAspects),
    LambdaAspects (LambdaAspects),
  )
where

import Data.Eq (Eq)
import Data.Function ((.))
import Data.Kind (Type)
import Data.String (fromString)
import GHC.Generics (Generic)
import GHC.Show (show)
import Text.Shakespeare.Text as ST (ToText (toText))
import Text.Show (Show)

type FunctionSignatureAspects :: Type
data FunctionSignatureAspects = FunctionSignatureAspects {}
  deriving stock (Eq, Show, Generic)

type ParamExprAspects :: Type
data ParamExprAspects = ParamExprAspects {}
  deriving stock (Eq, Show, Generic)

type FunctionAspects :: Type
data FunctionAspects = FunctionAspects {}
  deriving stock (Eq, Show, Generic)

instance ToText FunctionAspects where
  toText = fromString . show

-- { faImportResolution :: IR.FunctionDirectives
-- }

type BindingNameExprAspects :: Type
data BindingNameExprAspects = BindingNameExprAspects {}
  deriving stock (Eq, Show, Generic)

type TextExprAspects :: Type
data TextExprAspects = TextExprAspects {}
  deriving stock (Eq, Show, Generic)

type NumberExprAspects :: Type
data NumberExprAspects = NumberExprAspects {}
  deriving stock (Eq, Show, Generic)

type FunctionCallExprAspects :: Type
data FunctionCallExprAspects = FunctionCallExprAspects {}
  deriving stock (Eq, Show, Generic)

type MatchingExprAspects :: Type
data MatchingExprAspects = MatchingExprAspects {}
  deriving stock (Eq, Show, Generic)

type MatchingBranchExprAspects :: Type
data MatchingBranchExprAspects = MatchingBranchExprAspects {}
  deriving stock (Eq, Show, Generic)

type AdtExprAspects :: Type
data AdtExprAspects = AdtExprAspects {}
  deriving stock (Eq, Show, Generic)

type AdtOrExprAspects :: Type
data AdtOrExprAspects = AdtOrExprAspects {}
  deriving stock (Eq, Show, Generic)

type AdtConstrExprAspects :: Type
data AdtConstrExprAspects = AdtConstrExprAspects {}
  deriving stock (Eq, Show, Generic)

type IndexExtractionExprAspects :: Type
data IndexExtractionExprAspects = IndexExtractionExprAspects {}
  deriving stock (Eq, Show, Generic)

type FromContextExprAspects :: Type
data FromContextExprAspects = FromContextExprAspects {}
  deriving stock (Eq, Show, Generic)

type LambdaExprAspects :: Type
data LambdaExprAspects = LambdaExprAspects {}
  deriving stock (Eq, Show, Generic)

type LambdaParameterExprAspects :: Type
data LambdaParameterExprAspects = LambdaParameterExprAspects {}
  deriving stock (Eq, Show, Generic)

type BindingPatternAspects :: Type
data BindingPatternAspects = BindingPatternAspects {}
  deriving stock (Eq, Show, Generic)

type BindedNameAspects :: Type
data BindedNameAspects = BindedNameAspects {}
  deriving stock (Eq, Show, Generic)

type LambdaAspects :: Type
data LambdaAspects = LambdaAspects {}
  deriving stock (Eq, Show, Generic)
