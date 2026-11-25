module Shared.Api.Resource.Project.Prefill.ProjectPrefillRequestJM where

import Data.Aeson

import Shared.Api.Resource.Project.Prefill.ProjectPrefillRequestDTO
import Shared.Util.Aeson

instance FromJSON ProjectPrefillRequestDTO where
  parseJSON = genericParseJSON (jsonOptionsWithTypeField "mode")

instance ToJSON ProjectPrefillRequestDTO where
  toJSON = genericToJSON (jsonOptionsWithTypeField "mode")

instance FromJSON ProjectPrefillItemDTO where
  parseJSON = genericParseJSON jsonOptions

instance ToJSON ProjectPrefillItemDTO where
  toJSON = genericToJSON jsonOptions
