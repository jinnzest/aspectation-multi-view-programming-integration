module Main.Syntax.Lexer.Parsing.Layouting (mkLayouts) where

import Data.Bool (Bool (False, True), not, otherwise, (&&))
import Data.Eq ((==))
import Data.Function (($), (.))
import Data.Int (Int)
import Data.Kind (Type)
import Data.List as L (foldr, init, last, reverse)
import Data.List.NonEmpty as NE
  ( NonEmpty ((:|)),
    appendList,
    filter,
    fromList,
    head,
    last,
    singleton,
    (<|),
  )
import Data.Ord (Ord ((<), (<=), (>)))
import Data.Tuple (snd)
import GHC.Show (Show)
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
    Nested (InBracketsNested, IndentedNested, ibExprs),
  )
import Main.Syntax.Lexer.Parsing.Shared (getBodyExprRange)
import Shared.Location.Data
  ( Anchored (Anchored, adSemicolon),
    OcAnchored (OcAnchored, ocAdSemicolon),
    Position (column, line),
    Range (from, to),
  )

type LayoutingCtx :: Type
data LayoutingCtx = LayoutingCtx
  { baseBlockIndent :: Int,
    baseBlockLine :: Int,
    processed :: [ExprsBlock],
    unprocessed :: [ExprsBlock]
  }
  deriving stock (Show)

lineExprStarts :: BodyExpr -> Int
lineExprStarts = line . from . getBodyExprRange

lineExprEnds :: BodyExpr -> Int
lineExprEnds = line . to . getBodyExprRange

hasSemicolonBefore :: BodyExpr -> Bool
hasSemicolonBefore (AlphaNumBodyExpr Anchored {adSemicolon}) = adSemicolon
hasSemicolonBefore (CapAlphaNumBodyExpr Anchored {adSemicolon}) = adSemicolon
hasSemicolonBefore (SpecBodyExpr Anchored {adSemicolon}) = adSemicolon
hasSemicolonBefore (NumberBodyExpr Anchored {adSemicolon}) = adSemicolon
hasSemicolonBefore (WildcardBodyExpr Anchored {adSemicolon}) = adSemicolon
hasSemicolonBefore (TextBodyExpr Anchored {adSemicolon}) = adSemicolon
hasSemicolonBefore (HigherPriorityExpr InBracketsNested {ibExprs = OcAnchored {ocAdSemicolon}}) = ocAdSemicolon
hasSemicolonBefore _ = False

foldByLines :: BodyExpr -> (Int, [ExprsBlock]) -> (Int, [ExprsBlock])
foldByLines _ (_, []) = (0, [])
foldByLines expr (lastLineFrom, block@(ExprsBlock exprs@(headExpr :| _) : tail)) =
  let semicolonBefore = hasSemicolonBefore headExpr
      currLineFrom = lineExprStarts expr
      currLineTo = lineExprEnds expr
      newBlock
        | currLineTo == lastLineFrom && not semicolonBefore =
            ExprsBlock (expr <| exprs) : tail
        | otherwise = ExprsBlock (singleton expr) : block
   in (currLineFrom, newBlock)

splitByLines :: [BodyExpr] -> [ExprsBlock]
splitByLines [] = []
splitByLines exprs =
  let lastExpr = L.last exprs
      initExprs = L.init exprs
      lastExprBlock = [ExprsBlock (singleton lastExpr)]
      lineLastExprStarts = lineExprStarts lastExpr
      result = foldr foldByLines (lineLastExprStarts, lastExprBlock) initExprs
      blocks = snd result
   in blocks

layoutingByIndent :: LayoutingCtx -> LayoutingCtx
layoutingByIndent ctx@LayoutingCtx {unprocessed = []} = ctx
layoutingByIndent ctx@LayoutingCtx {processed = [], unprocessed = unprocessedHead : unprocessedTail} =
  layoutingByIndent ctx {processed = [unprocessedHead], unprocessed = unprocessedTail}
layoutingByIndent
  ctx@LayoutingCtx
    { baseBlockIndent,
      baseBlockLine,
      processed = processedExprs@(processedExprsHead@(ExprsBlock processedBlock) : processedTail),
      unprocessed = unprocessedExprs@(unprocessedHead@(ExprsBlock unprocessedBlock) : unprocessedTail)
    } =
    let itemIndent = column . from . getBodyExprRange
        processedExprsLine = lineExprEnds $ NE.last processedBlock
        filterOutNestedExpr = NE.filter (\case (HigherPriorityExpr (IndentedNested _)) -> False; _ -> True)
        exprsBlockHeadIndent (ExprsBlock ebExprs) =
          case filterOutNestedExpr ebExprs of
            [] -> 0
            headExpr : _ -> itemIndent headExpr
        processedIndent
          | baseBlockLine == processedExprsLine = 0
          | otherwise = exprsBlockHeadIndent processedExprsHead
        unprocessedIndent = itemIndent $ NE.head unprocessedBlock
        layoutSmallerIndention =
          layoutingByIndent
            ctx
              { processed =
                  [ ExprsBlock
                      ( HigherPriorityExpr
                          ( IndentedNested
                              (NE.fromList $ L.reverse processedExprs)
                          )
                          <| unprocessedBlock
                      )
                  ],
                unprocessed = unprocessedTail
              }
        layoutEqualIndention =
          layoutingByIndent
            ctx
              { processed = unprocessedHead : processedExprs,
                unprocessed = unprocessedTail
              }
        layoutBiggerIndention =
          let nested =
                layoutingByIndent
                  ctx
                    { baseBlockIndent = processedIndent,
                      processed = [],
                      unprocessed = unprocessedExprs
                    }
              processedNested = L.reverse $ processed nested
              unprocessedNested = unprocessed nested
           in layoutingByIndent
                ctx
                  { baseBlockIndent,
                    processed =
                      ExprsBlock
                        ( NE.appendList
                            processedBlock
                            [ HigherPriorityExpr
                                ( IndentedNested (NE.fromList processedNested)
                                )
                            ]
                        )
                        : processedTail,
                    unprocessed = unprocessedNested
                  }
     in if
            | hasSemicolonBefore (NE.head unprocessedBlock) && hasSemicolonBefore (NE.head processedBlock) -> layoutEqualIndention
            | hasSemicolonBefore (NE.head unprocessedBlock) && not (hasSemicolonBefore (NE.head processedBlock)) -> layoutBiggerIndention
            | unprocessedIndent <= baseBlockIndent -> ctx
            | unprocessedIndent > processedIndent -> layoutBiggerIndention
            | unprocessedIndent < processedIndent -> layoutSmallerIndention
            | otherwise -> layoutEqualIndention

mkLayouts :: Int -> [BodyExpr] -> NonEmpty ExprsBlock
mkLayouts baseBlockLine expressions =
  NE.fromList $
    L.reverse $
      processed $
        layoutingByIndent
          LayoutingCtx
            { baseBlockIndent = 0,
              baseBlockLine,
              processed = [],
              unprocessed = splitByLines expressions
            }
