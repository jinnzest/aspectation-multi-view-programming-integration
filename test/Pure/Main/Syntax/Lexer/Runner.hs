module Pure.Main.Syntax.Lexer.Runner (Pure.Main.Syntax.Lexer.Runner.runLexer) where

import Control.Monad.Except (runExceptT)
import Data.Either (Either)
import Data.Function (($))
import Data.Functor.Identity (Identity (runIdentity))
import Data.Text (Text)
import Main.Syntax.Lexer.Model (Func)
import Shared.Errors (Errors)
import Shared.Lexer.Data (Lexer)
import Shared.Lexer.Runner as Runner (runLexer)
import Shared.Location.Data (Anchored)

runLexer :: Text -> Lexer ([Anchored Func], Text) -> Either Errors ([Anchored Func], Text)
runLexer body lexer = runIdentity $ runExceptT $ Runner.runLexer "" body lexer
