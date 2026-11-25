module Shared.Api.Resource.Project.Prefill.ProjectPrefillJM where

import Data.Aeson

import Shared.Api.Resource.Localization.LocaleRecordJM ()
import Shared.Api.Resource.Project.Prefill.ProjectPrefillDTO
import Shared.Api.Resource.Project.ProjectReplyJM ()
import Shared.Util.Aeson

instance FromJSON ProjectPrefillDTO where
  parseJSON = genericParseJSON jsonOptions

instance ToJSON ProjectPrefillDTO where
  toJSON = genericToJSON jsonOptions

instance FromJSON ProjectPrefillChangeDTO where
  parseJSON = genericParseJSON jsonOptions

instance ToJSON ProjectPrefillChangeDTO where
  toJSON = genericToJSON jsonOptions

instance FromJSON ProjectPrefillChangeKind

instance ToJSON ProjectPrefillChangeKind

instance FromJSON ProjectPrefillFreshnessDTO where
  parseJSON = genericParseJSON jsonOptions

instance ToJSON ProjectPrefillFreshnessDTO where
  toJSON = genericToJSON jsonOptions
