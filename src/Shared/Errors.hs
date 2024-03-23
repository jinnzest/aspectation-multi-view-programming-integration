module Shared.Errors
  ( ErrorMessage (SimpleErrorMessage, DiffErrorMessage, expected, actual),
    Errors (Errors),
    errors,
    Error
      ( MultiRangedError,
        ranges,
        mrError,
        RangedError,
        rError,
        eRange,
        PositionedError,
        position,
        pError,
        Error
      ),
  )
where

import Data.Eq (Eq)
import Data.Function ((.))
import Data.Kind (Type)
import Data.String (fromString)
import Data.Text (Text)
import GHC.Generics (Generic)
import Shared.Location.Data (Position, Range)
import Text.Shakespeare.Text (ToText (toText))
import Text.Show (Show (show))

type Errors :: Type
newtype Errors = Errors
  { errors :: [Error]
  }
  deriving stock (Eq, Generic, Show)

type ErrorMessage :: Type
data ErrorMessage = SimpleErrorMessage Text | DiffErrorMessage {expected :: Text, actual :: Text}
  deriving stock (Eq, Generic, Show)

type Error :: Type
data Error
  = MultiRangedError {ranges :: [Range], mrError :: ErrorMessage}
  | RangedError {eRange :: Range, rError :: ErrorMessage}
  | PositionedError {position :: Position, pError :: ErrorMessage}
  | Error Text
  deriving stock (Eq, Generic, Show)

instance ToText Errors where
  toText = fromString . show
