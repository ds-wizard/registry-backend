module Shared.Service.KnowledgeModel.Metamodel.Migrator.Migrations.Migration0020 (
  migrateEventValue,
) where

import Data.Aeson
import qualified Data.Text as T

import Shared.Service.KnowledgeModel.Metamodel.Migrator.Migrations.MigrationContext
import Shared.Service.KnowledgeModel.Metamodel.Migrator.Migrations.Utils

migrateEventValue :: MigrationContext -> Value -> Either String [Value]
migrateEventValue _ input = Right [migrate input]

runMigration :: T.Text -> Object -> Object
runMigration "AddQuestionEvent" = runBasicOps [Insert "prefill" Null]
runMigration "EditQuestionEvent" = runBasicOps [Insert "prefill" unchangedValue]
runMigration _ = id

migrate :: Value -> Value
migrate = migrateEventContent (migrateByEventType runMigration)
