module Pure.Main.Syntax.Shared
  ( mkRange,
    mkAnchored,
    mkOcAnchored,
    mkOcAnchoredWS,
    mkRangedWS,
  )
where

import Data.Bool (Bool (False))
import Data.Int (Int)
import Data.Text (Text)
import Shared.Location.Data
  ( Anchored (Anchored),
    OcAnchored (OcAnchored),
    Position (Position),
    Range (Range),
    adItem,
    adRange,
    adSemicolon,
    adSpaces,
    cAdSpaces,
    column,
    from,
    line,
    oAdSpaces,
    ocAdItem,
    ocAdRange,
    ocAdSemicolon,
    to,
  )

mkRangedWS :: Int -> Int -> Int -> Int -> Text -> a -> Anchored a
mkRangedWS lineFrom columnFrom lineTo columnTo adSpaces adItem =
  Anchored
    { adItem,
      adRange = mkRange lineFrom columnFrom lineTo columnTo,
      adSpaces,
      adSemicolon = False
    }

mkRange :: Int -> Int -> Int -> Int -> Range
mkRange lineFrom columnFrom lineTo columnTo =
  Range
    { from = Position {line = lineFrom, column = columnFrom},
      to = Position {line = lineTo, column = columnTo}
    }

mkAnchored :: Int -> Int -> Int -> Int -> a -> Anchored a
mkAnchored lineFrom columnFrom lineTo columnTo = mkRangedWS lineFrom columnFrom lineTo columnTo ""

mkOcAnchoredWS :: Int -> Int -> Int -> Int -> Text -> Text -> a -> OcAnchored a
mkOcAnchoredWS lineFrom columnFrom lineTo columnTo oAdSpaces cAdSpaces ocAdItem =
  OcAnchored
    { ocAdItem,
      ocAdSemicolon = False,
      ocAdRange = mkRange lineFrom columnFrom lineTo columnTo,
      oAdSpaces,
      cAdSpaces
    }

mkOcAnchored :: Int -> Int -> Int -> Int -> a -> OcAnchored a
mkOcAnchored lineFrom columnFrom lineTo columnTo = mkOcAnchoredWS lineFrom columnFrom lineTo columnTo "" ""
