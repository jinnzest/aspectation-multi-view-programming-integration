module Shared.Location.Location
  ( anchored,
    spaces,
    keyword,
    ocAnchored,
    bracketsAnchored,
    toAnchor,
    toOcAnchor,
    Indent (Indented, NotIndented),
  )
where

import Control.Monad (return, void)
import Data.Bool (Bool)
import Data.Char (Char)
import Data.Eq (Eq)
import Data.Function (($))
import Data.Functor (($>))
import Data.Int (Int)
import Data.Kind (Type)
import Data.List (elem)
import Data.Maybe (Maybe (Nothing))
import Data.Ord (Ordering (EQ, GT))
import Data.Text (Text, pack)
import GHC.Show (Show)
import Shared.Conditional.Debug (dbg)
import Shared.Lexer.Data (Lexer)
import Shared.Location.Data
  ( Anchor (Anchor, aRange, aSemicolon, aSpaces),
    Anchored (Anchored, adItem, adRange, adSemicolon, adSpaces),
    BracketsKind (CurlyBrackets, RoundBrackets, SquareBrackets),
    OcAnchor (OcAnchor, cOcaSpaces, oOcaSpaces, ocaRange),
    OcAnchored
      ( OcAnchored,
        cAdSpaces,
        oAdSpaces,
        ocAdItem,
        ocAdRange,
        ocAdSemicolon
      ),
    Position (Position, column, line),
    Range (Range, from, to),
  )
import Text.Megaparsec (MonadParsec (hidden), SourcePos (sourceColumn), getSourcePos, many, (<?>), (<|>))
import Text.Megaparsec.Char (char, string)
import Text.Megaparsec.Char.Lexer as TL (indentGuard)
import Text.Megaparsec.Pos (SourcePos (sourceLine), pos1, unPos)

type Indent :: Type
data Indent = Indented | NotIndented deriving stock (Eq)

position :: Lexer Position
position = do
  pos <- getSourcePos
  return
    Position
      { line = unPos $ sourceLine pos,
        column = unPos $ sourceColumn pos
      }

spaces :: Lexer (Text, Bool)
spaces =
  dbg "spaces" $ do
    spcs <- many (char '\n' <|> char '\r' <|> char '\t' <|> char ' ' <|> (hidden (char ';') <?> "semicolon"))
    return (pack spcs, ';' `elem` spcs)

indentGuard :: Indent -> Lexer ()
indentGuard Indented = TL.indentGuard (return ()) GT pos1 $> ()
indentGuard NotIndented = TL.indentGuard (return ()) EQ pos1 $> ()

anchored :: Indent -> Lexer a -> Lexer (Anchored a)
anchored indented parser = do
  (adSpaces, adSemicolon) <- spaces
  Shared.Location.Location.indentGuard indented
  from <- position
  adItem <- parser
  to <- position
  let adRange = Range {from, to}
  return $ Anchored {adSpaces, adItem, adRange, adSemicolon}

toAnchor :: Anchored a -> Anchor
toAnchor Anchored {adRange, adSpaces} = Anchor {aSpaces = adSpaces, aRange = adRange, aSemicolon = Nothing}

toOcAnchor :: OcAnchored a -> OcAnchor
toOcAnchor OcAnchored {oAdSpaces, ocAdRange, cAdSpaces} = OcAnchor {oOcaSpaces = oAdSpaces, ocaRange = ocAdRange, cOcaSpaces = cAdSpaces}

keyword :: Indent -> Text -> Lexer (Anchored Text)
keyword indented word = anchored indented $ string word

ocAnchored :: (Show a) => Lexer (Anchored ()) -> Lexer (Anchored ()) -> (Int -> Lexer a) -> Lexer (OcAnchored a)
ocAnchored openRangeParser closeRangeParse parser = dbg "ocAnchored" $ do
  oRanged <- openRangeParser
  let bracketLine = line $ from $ adRange oRanged
  ocAdItem <- parser bracketLine
  cRanged <- closeRangeParse
  let ocAdRange =
        Range
          { from = from $ adRange oRanged,
            to = to $ adRange cRanged
          }
  return $
    OcAnchored
      { oAdSpaces = adSpaces oRanged,
        cAdSpaces = adSpaces cRanged,
        ocAdSemicolon = adSemicolon oRanged,
        ocAdItem,
        ocAdRange
      }

keychar :: Indent -> Char -> Lexer (Anchored ())
keychar indented kc = anchored indented (void (char kc))

openBracket :: BracketsKind -> Indent -> Lexer (Anchored ())
openBracket RoundBrackets ind = keychar ind '(' <?> "open bracket"
openBracket SquareBrackets ind = keychar ind '[' <?> "open bracket"
openBracket CurlyBrackets ind = keychar ind '{' <?> "open bracket"

closeBracket :: BracketsKind -> Lexer (Anchored ())
closeBracket RoundBrackets = keychar Indented ')' <?> "close bracket"
closeBracket SquareBrackets = keychar Indented ']' <?> "close bracket"
closeBracket CurlyBrackets = keychar Indented '}' <?> "close bracket"

bracketsAnchored :: (Show a) => BracketsKind -> Indent -> (Int -> Lexer a) -> Lexer (OcAnchored a)
bracketsAnchored bracketsKind ind = ocAnchored (openBracket bracketsKind ind) (closeBracket bracketsKind)
