module Shared.Util.Uuid where

import Data.Maybe (fromJust)
import qualified Data.UUID as U
import Data.UUID.V4 (nextRandom)

generateUuid :: IO U.UUID
generateUuid = nextRandom

u' :: String -> U.UUID
u' = fromJust . U.fromString
