module Shared.Service.DocumentTemplate.Draft.DocumentTemplateDraftValidation where

import Control.Monad (when)
import Control.Monad.Except (throwError)
import Data.Foldable (traverse_)
import qualified Data.UUID as U

import Shared.Api.Resource.DocumentTemplate.Draft.DocumentTemplateDraftChangeDTO
import Shared.Database.DAO.DocumentTemplate.DocumentTemplateDAO
import Shared.Localization.Messages.Mcp.Public
import Shared.Localization.Messages.WizardPublic
import Shared.Model.Context.WizardRequestContext
import Shared.Model.Coordinate.Coordinate
import Shared.Model.DocumentTemplate.DocumentTemplate
import Shared.Model.Error.Error
import Shared.Service.Coordinate.CoordinateValidation
import Shared.Service.DocumentTemplate.DocumentTemplateValidation (validateDocumentTemplateIdUniqueness)
import Shared.Service.KnowledgeModel.Package.KnowledgeModelPackageValidation (validateIsVersionHigher)
import Shared.Util.Reference (splitVersion)

validateChangeDto :: WizardRequestContextC s m => DocumentTemplateDraftChangeDTO -> DocumentTemplate -> m ()
validateChangeDto reqDto dt = do
  validateIdentifierFormat "id" reqDto.id
  let newCoordinate = Coordinate reqDto.id reqDto.version
  when
    (reqDto.id /= dt.id || reqDto.version /= dt.version)
    (validateDocumentTemplateIdUniqueness newCoordinate dt.workspaceUuid)
  validatePhase dt.uuid reqDto.phase
  when (reqDto.phase == ReleasedDocumentTemplatePhase) (validateReleasedVersion reqDto dt)

validateReleasedVersion :: WizardRequestContextC s m => DocumentTemplateDraftChangeDTO -> DocumentTemplate -> m ()
validateReleasedVersion reqDto dt = do
  dts <- findDocumentTemplatesByIdInWorkspace reqDto.id dt.workspaceUuid
  let released = filter (\t -> t.uuid /= dt.uuid && t.phase /= DraftDocumentTemplatePhase && sameLine 1 t.version) dts
  let sameMinor = filter (sameLine 2 . (.version)) released
  traverse_ (validateIsVersionHigher reqDto.version . (.version)) (if null sameMinor then released else sameMinor)
  where
    sameLine n version = take n (splitVersion version) == take n (splitVersion reqDto.version)

validatePhase :: WizardRequestContextC s m => U.UUID -> DocumentTemplatePhase -> m ()
validatePhase dtUuid newPhase = do
  when
    (newPhase == DeprecatedDocumentTemplatePhase)
    (throwError . UserError $ _ERROR_VALIDATION__DOC_TML_UNSUPPORTED_STATE (U.toString dtUuid) (show newPhase))

validateDraftPhase :: WizardRequestContextC s m => DocumentTemplate -> m ()
validateDraftPhase dt =
  when (dt.phase /= DraftDocumentTemplatePhase) $
    throwError . UserError $
      _ERROR_SERVICE_MCP__NOT_A_DRAFT (U.toString dt.uuid)
