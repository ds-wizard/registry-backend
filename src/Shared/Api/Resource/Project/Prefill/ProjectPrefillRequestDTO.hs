module Shared.Api.Resource.Project.Prefill.ProjectPrefillRequestDTO where

import Data.Aeson
import GHC.Generics

data ProjectPrefillRequestDTO
  = SinglePrefillMode
      { sourcePath :: String
      , item :: ProjectPrefillItemDTO
      }
  | ClearPrefillMode
      { sourcePath :: String
      }
  deriving (Show, Eq, Generic)

data ProjectPrefillItemDTO = ProjectPrefillItemDTO
  { value :: String
  , raw :: Value
  }
  deriving (Show, Eq, Generic)
