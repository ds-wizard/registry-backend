module Shared.Database.Mapping.Project.Invitation.ProjectInvitation where

import Database.PostgreSQL.Simple
import Database.PostgreSQL.Simple.FromRow
import Database.PostgreSQL.Simple.ToField
import Database.PostgreSQL.Simple.ToRow
import Database.PostgreSQL.Simple.Types

import Shared.Model.Project.Invitation.ProjectInvitation

instance ToRow ProjectInvitation where
  toRow ProjectInvitation {..} =
    [ toField uuid
    , toField projectUuid
    , toField email
    , toField . PGArray $ perms
    , toField hash
    , toField invitedBy
    , toField expiresAt
    , toField createdAt
    , toField updatedAt
    , toField tenantUuid
    ]

instance FromRow ProjectInvitation where
  fromRow = do
    uuid <- field
    projectUuid <- field
    email <- field
    perms <- fromPGArray <$> field
    hash <- field
    invitedBy <- field
    expiresAt <- field
    createdAt <- field
    updatedAt <- field
    tenantUuid <- field
    return ProjectInvitation {..}
