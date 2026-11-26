module Shared.Service.Project.ProjectMapper where

import qualified Data.Aeson as A
import qualified Data.Map.Strict as M
import Data.Time
import qualified Data.UUID as U

import Shared.Api.Resource.DocumentTemplate.DocumentTemplateDTO
import Shared.Api.Resource.Mcp.Project.McpProjectDTO
import Shared.Api.Resource.Mcp.Project.McpProjectDetailDTO
import Shared.Api.Resource.Mcp.Project.McpProjectQuestionnaireDTO
import Shared.Api.Resource.Project.Acl.ProjectPermChangeDTO
import Shared.Api.Resource.Project.Acl.ProjectPermDTO
import Shared.Api.Resource.Project.Detail.ProjectDetailDTO
import Shared.Api.Resource.Project.Detail.ProjectDetailQuestionnaireDTO
import Shared.Api.Resource.Project.Detail.ProjectDetailWsDTO
import Shared.Api.Resource.Project.Invitation.ProjectInvitationDTO
import Shared.Api.Resource.Project.ProjectContentChangeDTO
import Shared.Api.Resource.Project.ProjectContentDTO
import Shared.Api.Resource.Project.ProjectCreateDTO
import Shared.Api.Resource.Project.ProjectCreateFromTemplateDTO
import Shared.Api.Resource.Project.ProjectDTO
import Shared.Api.Resource.Project.ProjectReportDTO
import Shared.Api.Resource.Project.ProjectSettingsChangeDTO
import Shared.Api.Resource.Project.ProjectShareChangeDTO
import Shared.Api.Resource.User.UserDTO
import Shared.Constant.DocumentTemplate
import Shared.Model.DocumentTemplate.DocumentTemplate
import Shared.Model.DocumentTemplate.DocumentTemplateFormatSimple
import Shared.Model.DocumentTemplate.DocumentTemplateState
import Shared.Model.KnowledgeModel.KnowledgeModel
import Shared.Model.KnowledgeModel.Package.KnowledgeModelPackage
import Shared.Model.Project.Acl.ProjectPerm
import Shared.Model.Project.Comment.ProjectCommentList
import Shared.Model.Project.Detail.ProjectDetail
import Shared.Model.Project.Detail.ProjectDetailQuestionnaire
import Shared.Model.Project.Event.ProjectEvent
import Shared.Model.Project.Event.ProjectEventList
import Shared.Model.Project.Project
import Shared.Model.Project.ProjectContent
import Shared.Model.Project.ProjectList
import Shared.Model.Project.ProjectReply
import Shared.Model.Project.ProjectSimple
import Shared.Model.Project.ProjectState
import Shared.Model.Project.ProjectSuggestion
import Shared.Model.Project.Version.ProjectVersionList
import Shared.Model.Report.Report
import Shared.Model.User.User
import Shared.Model.User.UserGroup
import Shared.Service.Acl.AclMapper
import qualified Shared.Service.KnowledgeModel.Package.KnowledgeModelPackageMapper as SPM
import Shared.Service.Project.Event.ProjectEventMapper
import Shared.Util.Date (batchTimestamps)

toDTO :: Project -> KnowledgeModelPackage -> KnowledgeModelProjectState -> Maybe DocumentTemplateProjectState -> [ProjectPermDTO] -> ProjectDTO
toDTO project kmPackage knowledgeModelState documentTemplateState permissions =
  ProjectDTO
    { uuid = project.uuid
    , name = project.name
    , description = project.description
    , visibility = project.visibility
    , sharing = project.sharing
    , knowledgeModelState = knowledgeModelState
    , documentTemplateState = documentTemplateState
    , knowledgeModelPackage = SPM.toSimple kmPackage
    , permissions = permissions
    , isTemplate = project.isTemplate
    , createdAt = project.createdAt
    , updatedAt = project.updatedAt
    , workspaceUuid = project.workspaceUuid
    }

toDTO' :: ProjectList -> ProjectDTO
toDTO' project =
  ProjectDTO
    { uuid = project.uuid
    , name = project.name
    , description = project.description
    , visibility = project.visibility
    , sharing = project.sharing
    , knowledgeModelState = project.knowledgeModelState
    , documentTemplateState = project.documentTemplateState
    , knowledgeModelPackage = project.knowledgeModelPackage
    , permissions = project.permissions
    , isTemplate = project.isTemplate
    , createdAt = project.createdAt
    , updatedAt = project.updatedAt
    , workspaceUuid = project.workspaceUuid
    }

toSimpleDTO :: Project -> KnowledgeModelPackage -> KnowledgeModelProjectState -> Maybe DocumentTemplateProjectState -> [ProjectPermDTO] -> ProjectDTO
toSimpleDTO project kmPackage knowledgeModelState documentTemplateState permissions =
  ProjectDTO
    { uuid = project.uuid
    , name = project.name
    , description = project.description
    , visibility = project.visibility
    , sharing = project.sharing
    , knowledgeModelState = knowledgeModelState
    , documentTemplateState = documentTemplateState
    , knowledgeModelPackage = SPM.toSimple kmPackage
    , permissions = permissions
    , isTemplate = project.isTemplate
    , createdAt = project.createdAt
    , updatedAt = project.updatedAt
    , workspaceUuid = project.workspaceUuid
    }

toDetailDTO :: ProjectDetail -> [ProjectInvitationDTO] -> ProjectDetailDTO
toDetailDTO ProjectDetail {..} invitations =
  ProjectDetailDTO {..}

toDetailProjectDTO :: ProjectDetailQuestionnaire -> M.Map String (M.Map U.UUID Int) -> M.Map String (M.Map U.UUID Int) -> KnowledgeModel -> Maybe U.UUID -> M.Map String Reply -> M.Map String [U.UUID] -> Maybe A.Value -> ProjectDetailQuestionnaireDTO
toDetailProjectDTO ProjectDetailQuestionnaire {..} unresolvedCommentCounts resolvedCommentCounts knowledgeModel phaseUuid replies labels locale =
  let fileCount = length files
   in ProjectDetailQuestionnaireDTO {..}

toDetailWsDTO :: Project -> Maybe DocumentTemplateDTO -> Maybe DocumentTemplateFormatSimple -> [ProjectPermDTO] -> M.Map String [U.UUID] -> M.Map String (M.Map U.UUID Int) -> M.Map String (M.Map U.UUID Int) -> ProjectDetailWsDTO
toDetailWsDTO project mTemplate mFormat projectPerms labels unresolvedCommentCounts resolvedCommentCounts =
  ProjectDetailWsDTO
    { name = project.name
    , description = project.description
    , visibility = project.visibility
    , sharing = project.sharing
    , projectTags = project.projectTags
    , documentTemplateUuid = project.documentTemplateUuid
    , documentTemplate = mTemplate
    , formatUuid = project.formatUuid
    , format = mFormat
    , documentTemplateLanguage = project.documentTemplateLanguage
    , permissions = projectPerms
    , isTemplate = project.isTemplate
    , labels = labels
    , unresolvedCommentCounts = unresolvedCommentCounts
    , resolvedCommentCounts = resolvedCommentCounts
    }

toContentDTO
  :: ProjectContent
  -> M.Map String [ProjectCommentThreadList]
  -> [ProjectEventList]
  -> [ProjectVersionList]
  -> ProjectContentDTO
toContentDTO projectContent threads events versions =
  ProjectContentDTO
    { phaseUuid = projectContent.phaseUuid
    , replies = projectContent.replies
    , commentThreadsMap = threads
    , labels = projectContent.labels
    , events = events
    , versions = versions
    }

toProjectReportDTO :: [Indication] -> ProjectReportDTO
toProjectReportDTO indications = ProjectReportDTO {indications = indications}

toChangeDTO :: Project -> ProjectShareChangeDTO
toChangeDTO project =
  ProjectShareChangeDTO
    { visibility = project.visibility
    , sharing = project.sharing
    , permissions = fmap toProjectPermChangeDTO project.permissions
    , invitations = Nothing
    }

toUserProjectPerm :: U.UUID -> U.UUID -> [String] -> U.UUID -> ProjectPerm
toUserProjectPerm projectUuid userUuid perms tenantUuid =
  ProjectPerm
    { projectUuid = projectUuid
    , memberType = UserProjectPermType
    , memberUuid = userUuid
    , perms = perms
    , tenantUuid = tenantUuid
    }

toUserGroupProjectPerm :: U.UUID -> U.UUID -> [String] -> U.UUID -> ProjectPerm
toUserGroupProjectPerm projectUuid userGroupUuid perms tenantUuid =
  ProjectPerm
    { projectUuid = projectUuid
    , memberType = UserGroupProjectPermType
    , memberUuid = userGroupUuid
    , perms = perms
    , tenantUuid = tenantUuid
    }

toUserProjectPermDTO :: ProjectPerm -> User -> ProjectPermDTO
toUserProjectPermDTO projectPerm user =
  ProjectPermDTO
    { projectUuid = projectPerm.projectUuid
    , member = toUserMemberDTO user
    , perms = projectPerm.perms
    }

toUserGroupProjectPermDTO :: ProjectPerm -> UserGroup -> ProjectPermDTO
toUserGroupProjectPermDTO projectPerm userGroup =
  ProjectPermDTO
    { projectUuid = projectPerm.projectUuid
    , member = toUserGroupMemberDTO userGroup
    , perms = projectPerm.perms
    }

toProjectPermChangeDTO :: ProjectPerm -> ProjectPermChangeDTO
toProjectPermChangeDTO projectPerm =
  ProjectPermChangeDTO
    { memberUuid = projectPerm.memberUuid
    , memberType = projectPerm.memberType
    , perms = projectPerm.perms
    }

toSimple :: Project -> ProjectSimple
toSimple project = ProjectSimple {uuid = project.uuid, name = project.name}

toSuggestion :: Project -> ProjectSuggestion
toSuggestion project = ProjectSuggestion {uuid = project.uuid, name = project.name, description = project.description}

toCreateFromTemplateDTO :: Project -> ProjectCreateFromTemplateDTO
toCreateFromTemplateDTO project =
  ProjectCreateFromTemplateDTO
    { name = project.name
    , projectUuid = project.uuid
    }

toProjectDetailTemplateSupportState :: Maybe DocumentTemplate -> Maybe DocumentTemplateState
toProjectDetailTemplateSupportState =
  fmap
    ( \tml ->
        if isDocumentTemplateUnsupported tml.metamodelVersion
          then UnsupportedMetamodelVersionDocumentTemplateState
          else DefaultDocumentTemplateState
    )

fromShareChangeDTO :: Project -> ProjectShareChangeDTO -> ProjectVisibility -> ProjectSharing -> UTCTime -> Project
fromShareChangeDTO project dto visibility sharing now =
  Project
    { uuid = project.uuid
    , name = project.name
    , description = project.description
    , visibility = visibility
    , sharing = sharing
    , language = project.language
    , knowledgeModelPackageUuid = project.knowledgeModelPackageUuid
    , selectedQuestionTagUuids = project.selectedQuestionTagUuids
    , projectTags = project.projectTags
    , documentTemplateUuid = project.documentTemplateUuid
    , formatUuid = project.formatUuid
    , documentTemplateLanguage = project.documentTemplateLanguage
    , creatorUuid = project.creatorUuid
    , permissions = fmap (fromProjectPermChangeDTO project.uuid project.tenantUuid) dto.permissions
    , isTemplate = project.isTemplate
    , squashed = project.squashed
    , tenantUuid = project.tenantUuid
    , createdAt = project.createdAt
    , updatedAt = now
    , workspaceUuid = project.workspaceUuid
    }

toSettingsChangeDTO :: Project -> ProjectSettingsChangeDTO
toSettingsChangeDTO project =
  ProjectSettingsChangeDTO
    { name = project.name
    , description = project.description
    , projectTags = project.projectTags
    , documentTemplateUuid = project.documentTemplateUuid
    , formatUuid = project.formatUuid
    , isTemplate = project.isTemplate
    , language = project.language
    , documentTemplateLanguage = project.documentTemplateLanguage
    }

toMcpProjectDTO :: Project -> McpProjectDTO
toMcpProjectDTO Project {..} = McpProjectDTO {..}

toMcpProjectDetailDTO :: Project -> ProjectDTO -> McpProjectDetailDTO
toMcpProjectDetailDTO project dto =
  McpProjectDetailDTO
    { project = toMcpProjectDTO project
    , permissions = dto.permissions
    , knowledgeModelState = dto.knowledgeModelState
    , documentTemplateState = dto.documentTemplateState
    }

toMcpProjectQuestionnaireDTO :: Project -> ProjectContent -> McpProjectQuestionnaireDTO
toMcpProjectQuestionnaireDTO project content =
  McpProjectQuestionnaireDTO
    { project = toMcpProjectDTO project
    , phaseUuid = content.phaseUuid
    , replies = content.replies
    , labels = content.labels
    }

fromSettingsChangeDTO :: Project -> ProjectSettingsChangeDTO -> Bool -> UTCTime -> Project
fromSettingsChangeDTO project dto hasProjectTemplatesManageRolePermission now =
  Project
    { uuid = project.uuid
    , name = dto.name
    , description = dto.description
    , visibility = project.visibility
    , sharing = project.sharing
    , knowledgeModelPackageUuid = project.knowledgeModelPackageUuid
    , selectedQuestionTagUuids = project.selectedQuestionTagUuids
    , projectTags = dto.projectTags
    , language = dto.language
    , documentTemplateUuid = dto.documentTemplateUuid
    , formatUuid = dto.formatUuid
    , documentTemplateLanguage = dto.documentTemplateLanguage
    , creatorUuid = project.creatorUuid
    , permissions = project.permissions
    , isTemplate =
        if hasProjectTemplatesManageRolePermission
          then dto.isTemplate
          else project.isTemplate
    , squashed = project.squashed
    , tenantUuid = project.tenantUuid
    , createdAt = project.createdAt
    , updatedAt = now
    , workspaceUuid = project.workspaceUuid
    }

fromProjectCreateDTO
  :: ProjectCreateDTO
  -> U.UUID
  -> ProjectVisibility
  -> ProjectSharing
  -> Maybe U.UUID
  -> [ProjectPerm]
  -> U.UUID
  -> U.UUID
  -> Maybe U.UUID
  -> U.UUID
  -> U.UUID
  -> UTCTime
  -> (Project, [ProjectEvent])
fromProjectCreateDTO dto projectUuid visibility sharing mCurrentUserUuid permissions pkgUuid phaseEventUuid mPhase tenantUuid workspaceUuid now =
  ( Project
      { uuid = projectUuid
      , name = dto.name
      , description = Nothing
      , visibility = visibility
      , sharing = sharing
      , knowledgeModelPackageUuid = pkgUuid
      , selectedQuestionTagUuids = dto.questionTagUuids
      , projectTags = []
      , language = dto.language
      , documentTemplateUuid = dto.documentTemplateUuid
      , formatUuid = dto.formatUuid
      , documentTemplateLanguage = dto.documentTemplateLanguage
      , creatorUuid = mCurrentUserUuid
      , permissions = permissions
      , isTemplate = False
      , squashed = True
      , tenantUuid = tenantUuid
      , createdAt = now
      , updatedAt = now
      , workspaceUuid = workspaceUuid
      }
  , case mPhase of
      Just phase ->
        [ SetPhaseEvent' $
            SetPhaseEvent
              { uuid = phaseEventUuid
              , phaseUuid = Just phase
              , provenance = Nothing
              , projectUuid = projectUuid
              , tenantUuid = tenantUuid
              , createdBy = mCurrentUserUuid
              , createdAt = now
              }
        ]
      Nothing -> []
  )

fromContentChangeDTO :: Project -> [ProjectEvent] -> ProjectContentChangeDTO -> Maybe UserDTO -> UTCTime -> (Project, [ProjectEvent])
fromContentChangeDTO project events dto mCurrentUser now =
  let newTodoEvents = zipWith (\createdAt e -> fromEventChangeDTO e project.uuid project.tenantUuid (fmap (.uuid) mCurrentUser) createdAt) (batchTimestamps now) dto.events
      updatedEvents = events ++ newTodoEvents
   in (project {updatedAt = now}, updatedEvents)

fromProjectPermChangeDTO :: U.UUID -> U.UUID -> ProjectPermChangeDTO -> ProjectPerm
fromProjectPermChangeDTO projectUuid tenantUuid dto =
  ProjectPerm
    { projectUuid = projectUuid
    , memberType = dto.memberType
    , memberUuid = dto.memberUuid
    , perms = dto.perms
    , tenantUuid = tenantUuid
    }
