module Shared.Service.DocumentTemplate.Draft.DocumentTemplateDraftMapper where

import Data.Time
import qualified Data.UUID as U

import Shared.Api.Resource.DocumentTemplate.Draft.DocumentTemplateDraftChangeDTO
import Shared.Api.Resource.DocumentTemplate.Draft.DocumentTemplateDraftCreateDTO
import Shared.Api.Resource.DocumentTemplate.Draft.DocumentTemplateDraftDataChangeDTO
import Shared.Api.Resource.DocumentTemplate.Draft.DocumentTemplateDraftDataDTO
import Shared.Constant.DocumentTemplate
import Shared.Model.DocumentTemplate.DocumentTemplate
import Shared.Model.DocumentTemplate.DocumentTemplateDraftData
import Shared.Model.DocumentTemplate.DocumentTemplateDraftDetail
import Shared.Model.DocumentTemplate.DocumentTemplateDraftList
import Shared.Model.KnowledgeModel.Editor.KnowledgeModelEditorSuggestion
import Shared.Model.Project.ProjectSuggestion

toDraftList :: DocumentTemplate -> DocumentTemplateDraftList
toDraftList dt =
  DocumentTemplateDraftList
    { uuid = dt.uuid
    , name = dt.name
    , id = dt.id
    , version = dt.version
    , description = dt.description
    , createdAt = dt.createdAt
    , updatedAt = dt.updatedAt
    , workspaceUuid = dt.workspaceUuid
    }

toDraftDetail :: DocumentTemplate -> [DocumentTemplateFormat] -> DocumentTemplateDraftData -> Maybe ProjectSuggestion -> Maybe KnowledgeModelEditorSuggestion -> DocumentTemplateDraftDetail
toDraftDetail draft formats draftData mProject mKmEditor =
  DocumentTemplateDraftDetail
    { uuid = draft.uuid
    , name = draft.name
    , id = draft.id
    , version = draft.version
    , description = draft.description
    , readme = draft.readme
    , license = draft.license
    , allowedPackages = draft.allowedPackages
    , language = draft.language
    , formats = formats
    , projectUuid = draftData.projectUuid
    , project = mProject
    , knowledgeModelEditorUuid = draftData.knowledgeModelEditorUuid
    , knowledgeModelEditor = mKmEditor
    , formatUuid = draftData.formatUuid
    , workspaceUuid = draft.workspaceUuid
    , createdAt = draft.createdAt
    , updatedAt = draft.updatedAt
    }

toDraftDetail' :: DocumentTemplate -> [DocumentTemplateFormat] -> DocumentTemplateDraftDetail
toDraftDetail' draft formats =
  DocumentTemplateDraftDetail
    { uuid = draft.uuid
    , name = draft.name
    , id = draft.id
    , version = draft.version
    , description = draft.description
    , readme = draft.readme
    , license = draft.license
    , allowedPackages = draft.allowedPackages
    , language = draft.language
    , formats = formats
    , projectUuid = Nothing
    , project = Nothing
    , knowledgeModelEditorUuid = Nothing
    , knowledgeModelEditor = Nothing
    , formatUuid = Nothing
    , workspaceUuid = draft.workspaceUuid
    , createdAt = draft.createdAt
    , updatedAt = draft.updatedAt
    }

toDraftDataDTO :: DocumentTemplateDraftData -> Maybe ProjectSuggestion -> Maybe KnowledgeModelEditorSuggestion -> DocumentTemplateDraftDataDTO
toDraftDataDTO draftData mProject mKmEditor =
  DocumentTemplateDraftDataDTO
    { projectUuid = draftData.projectUuid
    , project = mProject
    , knowledgeModelEditorUuid = draftData.knowledgeModelEditorUuid
    , knowledgeModelEditor = mKmEditor
    , formatUuid = draftData.formatUuid
    }

toChangeDTO :: DocumentTemplate -> DocumentTemplateDraftChangeDTO
toChangeDTO dt =
  DocumentTemplateDraftChangeDTO
    { name = dt.name
    , id = dt.id
    , version = dt.version
    , phase = dt.phase
    , description = dt.description
    , readme = dt.readme
    , license = dt.license
    , allowedPackages = dt.allowedPackages
    , language = dt.language
    , formats = []
    }

fromCreateDTO :: DocumentTemplateDraftCreateDTO -> U.UUID -> DocumentTemplate -> [DocumentTemplateFormat] -> Maybe U.UUID -> UTCTime -> (DocumentTemplate, [DocumentTemplateFormat])
fromCreateDTO dto uuid dt formats workspaceUuid now =
  ( DocumentTemplate
      { uuid = uuid
      , name = dto.name
      , id = dto.id
      , version = dto.version
      , phase = DraftDocumentTemplatePhase
      , metamodelVersion = documentTemplateMetamodelVersion
      , description = dt.description
      , readme = dt.readme
      , license = dt.license
      , allowedPackages = dt.allowedPackages
      , nonEditable = False
      , language = dt.language
      , potFileReady = False
      , tenantUuid = dt.tenantUuid
      , createdAt = now
      , updatedAt = now
      , workspaceUuid = workspaceUuid
      }
  , fmap
      ( \f ->
          f
            { documentTemplateUuid = uuid
            , steps =
                fmap
                  ( \s ->
                      s
                        { documentTemplateUuid = uuid
                        , createdAt = now
                        , updatedAt = now
                        }
                        :: DocumentTemplateFormatStep
                  )
                  f.steps
            , createdAt = now
            , updatedAt = now
            }
            :: DocumentTemplateFormat
      )
      formats
  )

fromCreateDTO' :: DocumentTemplateDraftCreateDTO -> U.UUID -> U.UUID -> Maybe U.UUID -> UTCTime -> DocumentTemplate
fromCreateDTO' dto uuid tenantUuid workspaceUuid now =
  DocumentTemplate
    { uuid = uuid
    , name = dto.name
    , id = dto.id
    , version = dto.version
    , phase = DraftDocumentTemplatePhase
    , metamodelVersion = documentTemplateMetamodelVersion
    , description = ""
    , readme = ""
    , license = ""
    , allowedPackages = []
    , nonEditable = False
    , language = "en"
    , potFileReady = False
    , tenantUuid = tenantUuid
    , createdAt = now
    , updatedAt = now
    , workspaceUuid = workspaceUuid
    }

fromChangeDTO :: DocumentTemplateDraftChangeDTO -> DocumentTemplate -> UTCTime -> DocumentTemplate
fromChangeDTO dto dt now =
  DocumentTemplate
    { uuid = dt.uuid
    , name = dto.name
    , id = dto.id
    , version = dto.version
    , phase = dto.phase
    , metamodelVersion = if isDocumentTemplateSupported dt.metamodelVersion then documentTemplateMetamodelVersion else dt.metamodelVersion
    , description = dto.description
    , readme = dto.readme
    , license = dto.license
    , allowedPackages = dto.allowedPackages
    , nonEditable = dt.nonEditable
    , language = dto.language
    , potFileReady = dt.potFileReady
    , tenantUuid = dt.tenantUuid
    , createdAt = now
    , updatedAt = now
    , workspaceUuid = dt.workspaceUuid
    }

fromCreateDraftData :: DocumentTemplate -> DocumentTemplateDraftData
fromCreateDraftData draft =
  DocumentTemplateDraftData
    { documentTemplateUuid = draft.uuid
    , projectUuid = Nothing
    , knowledgeModelEditorUuid = Nothing
    , formatUuid = Nothing
    , tenantUuid = draft.tenantUuid
    , createdAt = draft.createdAt
    , updatedAt = draft.updatedAt
    }

fromDraftDataChangeDTO :: DocumentTemplateDraftData -> DocumentTemplateDraftDataChangeDTO -> DocumentTemplateDraftData
fromDraftDataChangeDTO draftData reqDto =
  DocumentTemplateDraftData
    { documentTemplateUuid = draftData.documentTemplateUuid
    , projectUuid = reqDto.projectUuid
    , knowledgeModelEditorUuid = reqDto.knowledgeModelEditorUuid
    , formatUuid = reqDto.formatUuid
    , tenantUuid = draftData.tenantUuid
    , createdAt = draftData.createdAt
    , updatedAt = draftData.updatedAt
    }
