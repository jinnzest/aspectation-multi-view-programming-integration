module Main.Syntax.Lexer.Parsing.Shared
  ( getBodyExprSpaces,
    getBodyExprRange,
    getParamSigExprRange,
    getNameSigExprRange,
    getBodyExprsRange,
    getBodyBlockExprsRange,
  )
where

import Data.Function (($))
import Data.List.NonEmpty as NE (NonEmpty ((:|)), head, last)
import Data.Text (Text)
import Main.Syntax.Lexer.Model
  ( BodyExpr
      ( AlphaNumBodyExpr,
        CapAlphaNumBodyExpr,
        HigherPriorityExpr,
        NumberBodyExpr,
        SpecBodyExpr,
        TextBodyExpr,
        WildcardBodyExpr
      ),
    ExprsBlock (ExprsBlock),
    NameSigExpr (AlphaNumNameSigExpr, SpecNameSigExpr),
    Nested (EmptyNested, InBracketsNested, IndentedNested, enAnchored, ibExprs),
    ParamSigExpr (AlphaNumParamSigExpr, HpParamSigExpr),
  )
import Shared.Location.Data
  ( Anchored (adRange, adSpaces),
    OcAnchored (OcAnchored, oAdSpaces, ocAdRange),
    Range (Range, from, to),
  )

getBodyExprSpaces :: BodyExpr -> Text
getBodyExprSpaces (AlphaNumBodyExpr i) = adSpaces i
getBodyExprSpaces (CapAlphaNumBodyExpr i) = adSpaces i
getBodyExprSpaces (SpecBodyExpr i) = adSpaces i
getBodyExprSpaces (WildcardBodyExpr i) = adSpaces i
getBodyExprSpaces (NumberBodyExpr i) = adSpaces i
getBodyExprSpaces (TextBodyExpr i) = adSpaces i
getBodyExprSpaces (HigherPriorityExpr (IndentedNested expressions)) =
  let ExprsBlock exprs = NE.head expressions
   in getBodyExprSpaces $ NE.head exprs
getBodyExprSpaces (HigherPriorityExpr (InBracketsNested {ibExprs = e})) = oAdSpaces e
getBodyExprSpaces (HigherPriorityExpr (EmptyNested {enAnchored = OcAnchored {oAdSpaces}})) = oAdSpaces

getBodyExprRange :: BodyExpr -> Range
getBodyExprRange (AlphaNumBodyExpr i) = adRange i
getBodyExprRange (CapAlphaNumBodyExpr i) = adRange i
getBodyExprRange (SpecBodyExpr i) = adRange i
getBodyExprRange (WildcardBodyExpr i) = adRange i
getBodyExprRange (NumberBodyExpr i) = adRange i
getBodyExprRange (TextBodyExpr i) = adRange i
getBodyExprRange (HigherPriorityExpr (IndentedNested expressions)) =
  Range
    { from = from $ getBodyBlockExprRange $ NE.head expressions,
      to = to $ getBodyBlockExprRange $ NE.last expressions
    }
getBodyExprRange (HigherPriorityExpr (InBracketsNested {ibExprs = e})) = ocAdRange e
getBodyExprRange (HigherPriorityExpr (EmptyNested {enAnchored = OcAnchored {ocAdRange}})) = ocAdRange

getBodyExprsRange :: NonEmpty BodyExpr -> Range
getBodyExprsRange exprs@((HigherPriorityExpr (EmptyNested {})) :| nextExpr : _) =
  Range {from = from $ getBodyExprRange nextExpr, to = to $ getBodyExprRange $ NE.last exprs}
getBodyExprsRange exprs =
  Range {from = from $ getBodyExprRange $ NE.head exprs, to = to $ getBodyExprRange $ NE.last exprs}

getBodyBlockExprRange :: ExprsBlock -> Range
getBodyBlockExprRange (ExprsBlock exprs) =
  Range
    { from = from $ getBodyExprRange $ NE.head exprs,
      to = to $ getBodyExprRange $ NE.last exprs
    }

getBodyBlockExprsRange :: NonEmpty ExprsBlock -> Range
getBodyBlockExprsRange exprs =
  Range
    { from = from $ getBodyBlockExprRange $ NE.head exprs,
      to = to $ getBodyBlockExprRange $ NE.last exprs
    }

getParamSigExprRange :: ParamSigExpr -> Range
getParamSigExprRange (AlphaNumParamSigExpr i) = adRange i
getParamSigExprRange (HpParamSigExpr e) = ocAdRange e

getNameSigExprRange :: NameSigExpr -> Range
getNameSigExprRange (AlphaNumNameSigExpr i) = adRange i
getNameSigExprRange (SpecNameSigExpr i) = adRange i
