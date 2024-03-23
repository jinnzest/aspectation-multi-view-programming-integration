module Pure.Main.Syntax.Lexer.LexerSourceTests
  ( lexerFormattedWritingTests,
  )
where

import Data.Either (Either (Left, Right))
import Data.Function (($))
import Data.Text (Text, unpack)
import Main.Syntax.Lexer.Parsing.Lexer (lexing)
import Main.Syntax.Lexer.Writing.Source (writeFuncs)
import Pure.Main.Syntax.Lexer.Runner (runLexer)
import Shared.Errors (Error (Error), Errors (Errors))
import Shared.Text.Utils (withBorder)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, assertEqual, testCase)
import Text.Shakespeare.Text (sbt, st)
import Text.Show (Show (show))

assertWrittenParsedEqualsSource :: Text -> Assertion
assertWrittenParsedEqualsSource source =
  let parsed = runLexer source (lexing "")
      written = case parsed of
        Left (Errors [Error error]) -> Left [st|"Error: '#{error}'"|]
        Left errors -> Left [st|"Errors: '#{show errors}'"|]
        Right (funcs, spaces) -> Right [st|#{writeFuncs funcs}#{spaces}|]
   in assertEqual "" (Right source) written

testCaseParseFormatted :: Text -> TestTree
testCaseParseFormatted source =
  testCase (unpack $ withBorder source) $ assertWrittenParsedEqualsSource source

lexerFormattedWritingTests :: TestTree
lexerFormattedWritingTests =
  testGroup
    "Parsed and then written back code lexer tests"
    [ testCaseParseFormatted "functionName ->   id",
      testCaseParseFormatted "functionName\t->\tid",
      testCaseParseFormatted "functionName parameter\t->\t5",
      testCaseParseFormatted "function1 (parameter) name\t->\t6.7",
      testCaseParseFormatted "function2_with_params (parametrized_param_one _) (parameterized_param_two _)\t->\t\"some text\"",
      testCaseParseFormatted "(parameter_one) => (parameter_two)\t->\t*:",
      testCaseParseFormatted "function3\t->\t->",
      testCaseParseFormatted "function4\t->\n\t1\t2\t3.4\t\"some text\"",
      testCaseParseFormatted "function5\t->\n\t1\t2\n\t\tsub1\t\tsub2\n\t3.4\t\"some text\"",
      testCaseParseFormatted "function6\t->\t...\tsome\tindex\ttype",
      testCaseParseFormatted "function15\n\t->\n\t\ta\n\t;b\n\t\tc",
      testCaseParseFormatted "first_param + second_param -> x",
      testCaseParseFormatted "( first_param ) +(  second_param)-> x",
      testCaseParseFormatted "( first_param ) +   (  second_param) -> x ",
      testCaseParseFormatted "! x -> x",
      testCaseParseFormatted "f1 x y -> x",
      testCaseParseFormatted "f a1 a2 a3 a4 a5 a6 a7 a8 a9 a10 a11 a12 a13 a14-> x",
      testCaseParseFormatted "f -> x-y",
      testCaseParseFormatted "(left_param) plus (right_param ) -> x",
      testCaseParseFormatted "(left_param)plus(right_param)->x",
      testCaseParseFormatted "(  _G0 )*<$  (        arg_2)->2",
      testCaseParseFormatted "number_body_func ->      9e-10",
      testCaseParseFormatted "func1 a1\t->\ta1\nfunc2\t->\n\t1\t2\nfunc3 f3\t->\tf3",
      testCaseParseFormatted "func1\ta1\ta2->\n\ta1\ta2\nfunc2\t->\n\t3234\tsdfsdf\nfunc3 f3 e3\t->\n\tf3\te3",
      testCaseParseFormatted
        [sbt|
            |while cond body -> 
            |	cond ?
            |		true -> 
            |			***body
            |			***cond
            |			while newCond body
            |		false -> _
            |	***
            |],
      testCaseParseFormatted "# some -> some",
      testCaseParseFormatted "#b -> t",
      testCaseParseFormatted "# some -> one | another",
      testCaseParseFormatted "# some -> \n\tone | \n\tanother",
      testCaseParseFormatted "# \n\tsome\n\tdata\n\ttype -> \n\tone | \n\tanother",
      testCaseParseFormatted "\nyrTK ( _ kPq _) ->1",
      testCaseParseFormatted "fnk->\n\tf   ;\n\t\t\n\t \t\t,^+0.0e0"
    ]
