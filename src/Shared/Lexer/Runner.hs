module Shared.Lexer.Runner
  ( runLexer,
  )
where

import Control.Monad (Monad (return))
import Control.Monad.Except (ExceptT, throwError)
import Data.Either (Either (Left, Right))
import Data.Function (($))
import Data.Functor.Identity (Identity)
import Data.Text (Text, pack, unpack)
import Main.Syntax.Lexer.Model (Func)
import Shared.Errors (Error (Error), Errors (Errors, errors))
import Shared.Lexer.Data (Lexer)
import Shared.Location.Data (Anchored)
import Text.Megaparsec as MP (parse)
import Text.Megaparsec.Error (errorBundlePretty)
import Text.Shakespeare.Text ()

runLexer :: Text -> Text -> Lexer ([Anchored Func], Text) -> ExceptT Errors Identity ([Anchored Func], Text)
runLexer filePath fileBody lexer = case parse lexer (unpack filePath) fileBody of
  Left bundle -> throwError $ Errors {errors = [Error $ pack $ errorBundlePretty bundle]}
  Right res -> return res
