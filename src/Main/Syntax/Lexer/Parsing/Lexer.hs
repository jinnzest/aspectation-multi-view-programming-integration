module Main.Syntax.Lexer.Parsing.Lexer
  ( Lexer,
    lexing,
  )
where

import Control.Applicative ((<$>), (<*))
import Control.Monad (Monad (return), MonadFail (fail), void, when)
import Data.Bool ((||))
import Data.Char (Char, isLowerCase, isUpperCase)
import Data.Eq (Eq ((==)))
import Data.Function (($))
import Data.Functor (($>))
import Data.List.NonEmpty as NE (fromList)
import Data.Maybe (Maybe (Just))
import Data.Text as T (Text, pack, singleton)
import GHC.Num (Num ((*)))
import GHC.Num.Integer (Integer)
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
    ExprsBlock,
    Func (Func, fBody, fSig),
    FuncBody (FuncBody),
    FuncSig (FuncSig, fsName, fsParams, fsPath),
    FuncSigParams (InfixSigParams, PrefixSigParams),
    HoParamParams (HoInfixParamParams, HoPrefixParamParams),
    HpParamSigExpr (FoParamSigExpr, HoParamSigExpr, fpseKind, fpseName, hpseKind, hpseName, hpseParams),
    NameSigExpr (AlphaNumNameSigExpr, SpecNameSigExpr),
    Nested (EmptyNested, InBracketsNested, enAnchored, enKind, ibExprs, ibKind),
    Number (Number, dec, exp, mant, sign),
    ParamSigExpr (AlphaNumParamSigExpr, HpParamSigExpr),
  )
import Main.Syntax.Lexer.Parsing.Layouting (mkLayouts)
import Shared.Conditional.Debug (dbg)
import Shared.Lexer.Data (Lexer)
import Shared.Location.Data
  ( Anchored (adRange),
    BracketsKind (CurlyBrackets, RoundBrackets, SquareBrackets),
    OcAnchored (OcAnchored, cAdSpaces, oAdSpaces, ocAdItem, ocAdRange, ocAdSemicolon),
    Position (line),
    Range (from),
  )
import Shared.Location.Location
  ( Indent (Indented, NotIndented),
    anchored,
    bracketsAnchored,
    keyword,
    spaces,
  )
import System.Directory.Internal.Prelude (Int)
import Text.Megaparsec
  ( anySingleBut,
    eof,
    hidden,
    many,
    notFollowedBy,
    optional,
    some,
    try,
    (<?>),
    (<|>),
  )
import Text.Megaparsec.Char as TMC (alphaNumChar, char, letterChar, string)
import Text.Megaparsec.Char.Lexer (decimal)

specChar :: Lexer Char
specChar =
  char '+'
    <|> char '-'
    <|> char '='
    <|> char '*'
    <|> char '/'
    <|> char '^'
    <|> char '&'
    <|> char ','
    <|> char '<'
    <|> char '>'
    <|> char '|'
    <|> char '?'
    <|> char '\''
    <|> char '%'
    <|> char ':'
    <|> char '.'
    <|> char '~'
    <|> char '!'
    <|> char '#'
    <|> char '@'
    <|> char '$'
    <|> char '`'
    <|> char '\\'

underscoreChar :: Lexer Char
underscoreChar = char '_' <?> "underscore"

specBody :: Lexer Text
specBody = (pack <$> some specChar) <?> "special characters identifier"

specSig :: Lexer Text
specSig =
  dbg
    "specSig"
    ( hidden
        ( do
            res <- pack <$> some specChar
            when (res == "->") $ fail "\"->\" is not allowed inside function signature" :: Lexer ()
            return res
        )
        <?> "special characters identifier"
    )

alphaNumChar :: Lexer Char
alphaNumChar = TMC.alphaNumChar <|> underscoreChar

alphaNum :: Lexer Text
alphaNum =
  dbg
    "alphaNum"
    $ do
      an <-
        hidden
          ( do
              firstChar <- try letterChar <|> try underscoreChar
              if firstChar == '_' || isLowerCase firstChar
                then do
                  chars <- many Main.Syntax.Lexer.Parsing.Lexer.alphaNumChar
                  return (pack $ firstChar : chars)
                else fail "non capitalized alphanumeric is expected"
          )
          <?> "alphanumeric identifier"
      if an == "_" then fail "an alphanumeric is expected" else return an

capAlphaNum :: Lexer Text
capAlphaNum =
  dbg
    "capAlphaNum"
    $ do
      an <-
        hidden
          ( do
              firstChar <- try letterChar <|> try underscoreChar
              if firstChar == '_' || isUpperCase firstChar
                then do
                  chars <- many Main.Syntax.Lexer.Parsing.Lexer.alphaNumChar
                  return (pack $ firstChar : chars)
                else fail "a capitalized alphanumeric is expected"
          )
          <?> "alphanumeric identifier"
      if an == "_" then fail "an alphanumeric is expected" else return an

number :: Lexer Number
number =
  dbg
    "number"
    ( ( ( do
            signed <- optional $ char '-'
            let sign = signed == Just '-'
            mant <- hidden decimal
            dec <- optional $ try $ do
              void $ hidden $ char '.'
              hidden decimal
            exp <- optional $ try $ do
              void $ hidden (char 'e' <|> char 'E')
              expSigned <- optional $ char '-'
              let expSign :: Integer
                  expSign = if expSigned == Just '-' then -1 else 1
              expDec <- hidden decimal
              return $ expSign * expDec
            notFollowedBy letterChar
            return Number {mant, dec, exp, sign}
        )
          <?> "number"
      )
        <* notFollowedBy (char '_' <|> TMC.alphaNumChar)
    )

escapeQuotes :: Lexer Char
escapeQuotes = string "\"\"" $> '\"'

text :: Lexer Text
text =
  ( do
      void $ char '"'
      txt <- many (try (anySingleBut '\"') <|> try escapeQuotes)
      void $ char '"'
      return $ pack txt
  )
    <?> "text"

bodyBlocks :: Int -> Lexer [ExprsBlock]
bodyBlocks baseLine = do
  exprs <- many bodyExpr
  return $ mkLayouts baseLine exprs

tryBrackets :: BracketsKind -> Indent -> Lexer (BracketsKind, OcAnchored [ExprsBlock])
tryBrackets kind ind = try ((kind,) <$> bracketsAnchored kind ind bodyBlocks)

inBracketsExpr :: Indent -> Lexer Nested
inBracketsExpr ind = dbg "inBracketsExpr" $ do
  (ibKind, rangedExprs) <-
    tryBrackets RoundBrackets ind
      <|> tryBrackets SquareBrackets ind
      <|> tryBrackets CurlyBrackets ind
  let exprs = ocAdItem rangedExprs
  case exprs of
    [] ->
      return $
        EmptyNested
          { enAnchored =
              OcAnchored
                { ocAdItem = (),
                  ocAdRange = ocAdRange rangedExprs,
                  oAdSpaces = oAdSpaces rangedExprs,
                  cAdSpaces = cAdSpaces rangedExprs,
                  ocAdSemicolon = ocAdSemicolon rangedExprs
                },
            enKind = ibKind
          }
    _ ->
      return
        InBracketsNested
          { ibExprs =
              OcAnchored
                { ocAdItem = NE.fromList exprs,
                  ocAdRange = ocAdRange rangedExprs,
                  oAdSpaces = oAdSpaces rangedExprs,
                  cAdSpaces = cAdSpaces rangedExprs,
                  ocAdSemicolon = ocAdSemicolon rangedExprs
                },
            ibKind
          }

rangedWildcard :: Lexer (Anchored Text)
rangedWildcard =
  dbg "rangedSingleWildcard" $
    anchored Indented (T.singleton <$> underscoreChar)

bodyExpr :: Lexer BodyExpr
bodyExpr =
  dbg "bodyExpr" $
    try (HigherPriorityExpr <$> inBracketsExpr Indented)
      <|> try (NumberBodyExpr <$> anchored Indented number)
      <|> try (AlphaNumBodyExpr <$> anchored Indented alphaNum)
      <|> try (CapAlphaNumBodyExpr <$> anchored Indented capAlphaNum)
      <|> try (WildcardBodyExpr <$> rangedWildcard)
      <|> try (SpecBodyExpr <$> anchored Indented specBody)
      <|> try (TextBodyExpr <$> anchored Indented text)

funcBody :: Lexer FuncBody
funcBody =
  dbg "funcBody" $
    FuncBody
      <$> anchored
        Indented
        ( do
            arrowItem <- keyword Indented "->"
            exprs <- some bodyExpr
            let arrowLine = line $ from $ adRange arrowItem
            return $ NE.fromList $ mkLayouts arrowLine exprs
        )

infixHoParametrizedParamSigExpr :: BracketsKind -> Lexer HpParamSigExpr
infixHoParametrizedParamSigExpr hpseKind = dbg "infixHoParametrizedParamSigExpr" $ do
  leftParam <- rangedWildcard
  hpseName <- try (AlphaNumNameSigExpr <$> anchored Indented alphaNum) <|> try (SpecNameSigExpr <$> anchored Indented specSig)
  rightParam <- rangedWildcard
  return HoParamSigExpr {hpseName, hpseKind, hpseParams = HoInfixParamParams leftParam rightParam}

prefixHoParametrizedParamSigExpr :: BracketsKind -> Lexer HpParamSigExpr
prefixHoParametrizedParamSigExpr hpseKind = dbg "prefixHoParametrizedParamSigExpr" $ do
  hpseName <- try (AlphaNumNameSigExpr <$> anchored Indented alphaNum) <|> try (SpecNameSigExpr <$> anchored Indented specSig)
  params <- some $ try rangedWildcard
  return HoParamSigExpr {hpseName, hpseKind, hpseParams = HoPrefixParamParams params}

hpFirstOrderParamSigExpr :: BracketsKind -> Lexer HpParamSigExpr
hpFirstOrderParamSigExpr bracketsKind = dbg "hpFirstOrderParamSigExpr" $ do
  fpseName <- anchored Indented alphaNum
  return FoParamSigExpr {fpseName, fpseKind = bracketsKind}

hpParamSigExprBrackets :: BracketsKind -> Indent -> Lexer (OcAnchored HpParamSigExpr)
hpParamSigExprBrackets bracketsKind ind =
  bracketsAnchored
    bracketsKind
    ind
    ( \_ ->
        try (prefixHoParametrizedParamSigExpr bracketsKind)
          <|> try (hpFirstOrderParamSigExpr bracketsKind)
          <|> try (infixHoParametrizedParamSigExpr bracketsKind)
    )

hpParamSigExpr :: Indent -> Lexer (OcAnchored HpParamSigExpr)
hpParamSigExpr ind = do
  dbg "hpParamSigExpr" $
    try (hpParamSigExprBrackets RoundBrackets ind) <|> try (hpParamSigExprBrackets SquareBrackets ind) <|> try (hpParamSigExprBrackets CurlyBrackets ind)

paramSigExpr :: Indent -> Lexer ParamSigExpr
paramSigExpr ind =
  dbg "paramSigExpr" $
    try (AlphaNumParamSigExpr <$> anchored ind alphaNum)
      <|> try (HpParamSigExpr <$> hpParamSigExpr ind)

specName :: Indent -> Lexer NameSigExpr
specName ind = dbg "specName" $ SpecNameSigExpr <$> anchored ind specSig <* notFollowedBy (decimal :: Lexer Integer)

alphaNumName :: Indent -> Lexer NameSigExpr
alphaNumName ind = dbg "alphaNumName" $ AlphaNumNameSigExpr <$> anchored ind alphaNum

funcName :: Indent -> Lexer NameSigExpr
funcName ind = dbg "funcName" $ try (alphaNumName ind) <|> try (specName ind)

alphaNumInfixFuncSig :: Indent -> Text -> Lexer FuncSig
alphaNumInfixFuncSig ind fsPath = dbg "alphaNumInfixFuncSig" $ do
  leftParam <- HpParamSigExpr <$> hpParamSigExpr ind
  fsName <- alphaNumName Indented
  rightParam <- HpParamSigExpr <$> hpParamSigExpr Indented
  return
    FuncSig
      { fsName,
        fsParams = InfixSigParams leftParam rightParam,
        fsPath
      }

specInfixFuncSig :: Indent -> Text -> Lexer FuncSig
specInfixFuncSig ind fsPath = dbg "specInfixFuncSig" $ do
  leftParam <- paramSigExpr ind
  fsName <- specName Indented
  rightParam <- paramSigExpr Indented
  return
    FuncSig
      { fsName,
        fsParams = InfixSigParams leftParam rightParam,
        fsPath
      }

prefixFuncSig :: Indent -> Text -> Lexer FuncSig
prefixFuncSig ind fsPath = dbg "prefixFuncSig" $ do
  fsName <- funcName ind
  fsParams <- many (paramSigExpr Indented)
  return
    FuncSig
      { fsName,
        fsParams = PrefixSigParams fsParams,
        fsPath
      }

infixFuncSig :: Indent -> Text -> Lexer FuncSig
infixFuncSig ind fsPath = try (alphaNumInfixFuncSig ind fsPath) <|> try (specInfixFuncSig ind fsPath)

funcSig :: Text -> Lexer FuncSig
funcSig fPath =
  dbg "funcSig" $
    try (infixFuncSig NotIndented fPath) <|> try (prefixFuncSig NotIndented fPath)

func :: Text -> Lexer Func
func fPath = dbg "func" $ do
  fSig <- funcSig fPath
  fBody <- funcBody
  return Func {fSig, fBody}

lexing :: Text -> Lexer ([Anchored Func], Text)
lexing fileURL = do
  funcs <- dbg "funcs" $ some $ try $ anchored NotIndented (func fileURL)
  (sp, _) <- spaces
  eof
  return (funcs, sp)
