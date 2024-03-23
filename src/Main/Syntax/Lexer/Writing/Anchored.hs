module Main.Syntax.Lexer.Writing.Anchored
  ( writeFuncs,
  )
where

import Data.Function (flip, ($), (.))
import Data.Int (Int)
import Data.List as L (length, map, zipWith)
import Data.List.NonEmpty as NE (NonEmpty, fromList, head, last, map, toList)
import Data.Maybe (Maybe (Just, Nothing))
import Data.Monoid (Monoid (mconcat))
import Data.Text as T (Text)
import GHC.Num (Num ((+)))
import Main.Syntax.Lexer.Model (BodyExpr (AlphaNumBodyExpr, CapAlphaNumBodyExpr, HigherPriorityExpr, NumberBodyExpr, SpecBodyExpr, TextBodyExpr, WildcardBodyExpr), ExprsBlock (ExprsBlock), Func (Func, fBody, fSig), FuncBody (FuncBody), FuncSig (FuncSig, fsName, fsParams), FuncSigParams (InfixSigParams, PrefixSigParams), HoParamParams (HoInfixParamParams, HoPrefixParamParams), HpParamSigExpr (FoParamSigExpr, HoParamSigExpr, fpseName, hpseName, hpseParams), NameSigExpr (AlphaNumNameSigExpr, SpecNameSigExpr), Nested (EmptyNested, InBracketsNested, IndentedNested, enAnchored, ibExprs), Number (Number, dec, exp, mant, sign), ParamSigExpr (AlphaNumParamSigExpr, HpParamSigExpr))
import Main.Syntax.Lexer.Parsing.Shared (getBodyExprRange, getNameSigExprRange, getParamSigExprRange)
import Shared.Location.Data (Anchored (adItem, adRange), OcAnchored (ocAdItem, ocAdRange), Range (Range, from, to))
import Shared.Text.Utils (indent, nL)
import Text.Shakespeare.Text (ToText (toText), st)
import Text.Show (Show (show))

nlIndent :: Int -> Text
nlIndent ind = [st|#{nL}#{indent ind}|]

writeAnchored :: Text -> (Int -> a -> Text) -> Anchored a -> Int -> Text
writeAnchored label builder anchored ind =
  let nextInd = ind + 1
      built = builder nextInd $ adItem anchored
   in [st|#{nlIndent ind}#{adRange anchored} #{label}#{built}|]

writeOcAnchored :: Text -> (Int -> a -> Text) -> OcAnchored a -> Int -> Text
writeOcAnchored label builder anchored ind =
  let nextInd = ind + 1
      built = builder nextInd $ ocAdItem anchored
   in [st|#{nlIndent ind}#{ocAdRange anchored} #{label}#{built}|]

writeIndented :: Int -> Text -> Text
writeIndented ind identifier = [st|#{nL}#{indent ind}#{identifier}|]

writeExprsBlock :: Int -> ExprsBlock -> Text
writeExprsBlock ind eb@(ExprsBlock exprs) =
  let nextInd = ind + 1
      exprsBlockRange = toText $ getExprsBlockRange eb
      exprsBlockText = mconcat $ L.map (`writeBodyExpr` nextInd) $ NE.toList exprs
   in [st|#{nlIndent ind}#{exprsBlockRange} expressions block#{exprsBlockText}|]

getExprsBlockRange :: ExprsBlock -> Range
getExprsBlockRange (ExprsBlock exprs) = Range {from = from $ getBodyExprRange $ NE.head exprs, to = to $ getBodyExprRange $ NE.last exprs}

writeNameExpr :: NameSigExpr -> Int -> Text
writeNameExpr (AlphaNumNameSigExpr anchored) = writeAnchored "alphnumeric identifier" writeIndented anchored
writeNameExpr (SpecNameSigExpr anchored) = writeAnchored "special identifier" writeIndented anchored

writeHpParamSigExpr :: HpParamSigExpr -> Int -> Text
writeHpParamSigExpr HoParamSigExpr {hpseName = name, hpseParams = HoInfixParamParams _ _} ind =
  let nextInd = ind + 1
   in [st|#{nlIndent ind}higher order infix parameter#{writeNameExpr name nextInd}|]
writeHpParamSigExpr HoParamSigExpr {hpseName = name, hpseParams = HoPrefixParamParams params} ind =
  let nextInd = ind + 1
      nextNextInd = nextInd + 1
      nextNextNextInd = nextNextInd + 1
   in [st|#{nlIndent ind}higher order prefix parameter#{writeNameExpr name nextNextInd}#{nlIndent nextNextInd}params count#{nlIndent nextNextNextInd}#{length params}|]
writeHpParamSigExpr (FoParamSigExpr {fpseName}) ind =
  let nextInd = ind + 1
      paramText = writeAnchored "alphnumeric identifier" writeIndented fpseName nextInd
   in [st|#{nlIndent ind}first order parameter#{paramText}|]

writeParamSigExpr :: ParamSigExpr -> Int -> Text
writeParamSigExpr (AlphaNumParamSigExpr anchored) = writeAnchored "alphnumeric identifier" writeIndented anchored
writeParamSigExpr (HpParamSigExpr pp) =
  writeOcAnchored "higher priority parameter" (flip writeHpParamSigExpr) pp

writeBodyExpr :: BodyExpr -> Int -> Text
writeBodyExpr (AlphaNumBodyExpr anchored) = writeAnchored "alphnumeric identifier" writeIndented anchored
writeBodyExpr (CapAlphaNumBodyExpr anchored) = writeAnchored "alphnumeric identifier" writeIndented anchored
writeBodyExpr (SpecBodyExpr anchored) = writeAnchored "special identifier" writeIndented anchored
writeBodyExpr (NumberBodyExpr anchored) =
  writeAnchored
    "number"
    ( \ind Number {mant, dec, exp, sign} ->
        let nextInd = ind + 1
            decText = case dec of
              Nothing -> ""
              Just d -> [st|#{nlIndent ind}decimal#{nlIndent nextInd}#{show d}|]
            expText = case exp of
              Nothing -> ""
              Just e -> [st|#{nlIndent ind}exponent#{nlIndent nextInd}#{show e}|]
            signed = if sign then [st|#{nlIndent ind}signed|] else ""
         in [st|#{nlIndent ind}integer#{nlIndent nextInd}#{show mant}#{decText}#{expText}#{signed}|]
    )
    anchored
writeBodyExpr (TextBodyExpr anchored) = writeAnchored "text" writeIndented anchored
writeBodyExpr (HigherPriorityExpr (IndentedNested expressions)) = \ind ->
  let expressionsText = mconcat $ L.map (writeExprsBlock (ind + 1)) $ NE.toList expressions
      exprRange = Range {from = from $ getExprsBlockRange $ NE.head expressions, to = to $ getExprsBlockRange $ NE.last expressions}
   in [st|#{nlIndent ind}#{exprRange} indented nested expressions#{expressionsText}|]
writeBodyExpr (HigherPriorityExpr InBracketsNested {ibExprs}) =
  writeOcAnchored "nested expressions in brackets" (\nextInd expr -> mconcat $ NE.toList $ NE.map (writeExprsBlock nextInd) expr) ibExprs
writeBodyExpr (HigherPriorityExpr (EmptyNested {enAnchored})) = writeOcAnchored "empty higher priority expression" (\_ _ -> "") enAnchored
writeBodyExpr (WildcardBodyExpr anchored) =
  writeAnchored "underscore" (\_ _ -> "") anchored

writeBody :: Anchored (NonEmpty ExprsBlock) -> Int -> Text
writeBody =
  writeAnchored
    "function body"
    (\nextInd expression -> let expressionTexts = NE.map (writeExprsBlock nextInd) expression in mconcat $ NE.toList expressionTexts)

writeInfixParams :: ParamSigExpr -> ParamSigExpr -> Int -> Text
writeInfixParams leftParam rightParam ind =
  let nextInd = ind + 1
      nextNextInd = nextInd + 1
      argsText = [st|#{nlIndent nextInd}#{getParamSigExprRange leftParam} left parameter #{writeParamSigExpr leftParam nextNextInd}#{nlIndent nextInd}#{getParamSigExprRange rightParam} right parameter #{writeParamSigExpr rightParam nextNextInd}|]
      f = from $ getParamSigExprRange leftParam
      t = to $ getParamSigExprRange rightParam
      argsRange = [st|#{f} - #{t}|]
   in [st|#{nlIndent ind}#{argsRange} parameters#{argsText}|]

writePrefixParams :: [ParamSigExpr] -> Int -> Text
writePrefixParams [] _ = ""
writePrefixParams args ind = writePrefixParamsNE ind $ NE.fromList args

writePrefixParamsNE :: Int -> NonEmpty ParamSigExpr -> Text
writePrefixParamsNE ind args =
  let nextInd = ind + 1
      nextNextInd = nextInd + 1
      argsText =
        mconcat
          $ zipWith
            ( \i a ->
                let argRange = getParamSigExprRange a
                 in [st|#{nlIndent nextInd}#{argRange} parameter #{i}#{writeParamSigExpr a nextNextInd}|]
            )
            [1 :: Int ..]
          $ NE.toList args
      f = from $ getParamSigExprRange $ NE.head args
      t = to $ getParamSigExprRange $ NE.last args
      argsRange = [st|#{f} - #{t}|]
   in [st|#{nlIndent ind}#{argsRange} parameters#{argsText}|]

writeFuncSig :: FuncSig -> Int -> Text
writeFuncSig FuncSig {fsName, fsParams = PrefixSigParams params} ind =
  let nextInd = ind + 1
      nextNextInd = nextInd + 1
      namesRange = getNameSigExprRange fsName
      namesText = writeIndented nextInd [st|#{namesRange} name#{writeNameExpr fsName nextNextInd}|]
      argsText = writePrefixParams params nextInd
      itemsRange = getNameSigExprRange fsName
   in [st|#{nlIndent ind}#{itemsRange} prefix function signature#{namesText}#{argsText}|]
writeFuncSig FuncSig {fsName, fsParams = InfixSigParams leftParam rightParam} ind =
  let nextInd = ind + 1
      nextNextInd = nextInd + 1
      namesRange = getNameSigExprRange fsName
      namesText = writeIndented nextInd [st|#{namesRange} name#{writeNameExpr fsName nextNextInd}|]
      argsText = writeInfixParams leftParam rightParam nextInd
      itemsRange = getNameSigExprRange fsName
   in [st|#{nlIndent ind}#{itemsRange} infix function signature#{namesText}#{argsText}|]

writeFunc :: Anchored Func -> Int -> Text
writeFunc anchored =
  writeAnchored
    ( case adItem anchored of
        Func {} -> "function"
    )
    ( \nextInd c -> case c of
        Func {fSig = signature, fBody = FuncBody body} ->
          let signatureText = writeFuncSig signature nextInd
              bodyText = writeBody body nextInd
           in [st|#{signatureText}#{bodyText}|]
    )
    anchored

writeFuncs :: [Anchored Func] -> Text
writeFuncs = mconcat . L.map (`writeFunc` 0)
