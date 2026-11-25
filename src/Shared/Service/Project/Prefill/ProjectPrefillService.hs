module Shared.Service.Project.Prefill.ProjectPrefillService where

import Control.Monad.Except (MonadError, throwError)
import Control.Monad.Reader (liftIO)
import qualified Data.Map.Strict as M
import qualified Data.UUID as U

import Shared.Api.Resource.Project.Prefill.ProjectPrefillDTO
import Shared.Api.Resource.Project.Prefill.ProjectPrefillRequestDTO
import Shared.Constant.Project
import Shared.Database.DAO.Project.ProjectDAO
import Shared.Database.DAO.Project.ProjectEventDAO
import Shared.Localization.Messages.WizardPublic
import Shared.Model.Context.WizardRequestContext
import Shared.Model.Error.Error
import Shared.Model.Error.FieldError
import Shared.Model.KnowledgeModel.KnowledgeModel
import Shared.Model.Project.Prefill.PrefillTarget
import Shared.Model.Project.Project
import Shared.Model.Project.ProjectContent
import Shared.Model.Project.ProjectReply
import Shared.Service.Project.Compiler.ProjectCompilerService
import Shared.Service.Project.Event.ProjectEventValidation
import Shared.Service.Project.Prefill.PrefillRenderer
import Shared.Service.Project.Prefill.PrefillScope
import Shared.Service.Project.Prefill.ProjectPrefillMapper
import Shared.Service.Project.ProjectAcl
import Shared.Service.Project.ProjectUtil

computeProjectPrefill :: WizardRequestContextC s m => U.UUID -> ProjectPrefillRequestDTO -> m ProjectPrefillDTO
computeProjectPrefill projectUuid reqDto = do
  project <- findProjectByUuid projectUuid
  checkEditPermissionToProject project.workspaceUuid project.visibility project.sharing project.permissions
  km <- compileProjectKnowledgeModel project.knowledgeModelPackageUuid project.selectedQuestionTagUuids
  replies <- (.replies) . compileProjectEvents <$> findProjectEventListsByProjectUuid projectUuid
  source <- findPrefillSource km replies reqDto.sourcePath
  targets <- liftIO $ renderRequestTargets km projectEventBatchLimit reqDto (findPrefillTargets km reqDto.sourcePath source.uuid)
  return $ toProjectPrefillDTO km projectEventBatchLimit replies reqDto.sourcePath targets

findPrefillSource :: MonadError AppError m => KnowledgeModel -> M.Map String Reply -> String -> m IntegrationQuestion
findPrefillSource km replies sourcePath =
  case findQuestionByPath km (Just (fmap (.value) replies)) sourcePath of
    Right (IntegrationQuestion' question) -> return question
    _ -> throwError $ fieldValidationError [] [("sourcePath", _ERROR_VALIDATION__PROJECT_PREFILL_SOURCE sourcePath)]

renderRequestTargets :: KnowledgeModel -> Int -> ProjectPrefillRequestDTO -> [(String, Question)] -> IO [PrefillTarget]
renderRequestTargets km limit (SinglePrefillMode _ item) = renderPrefillTargets km limit item.raw
renderRequestTargets _ _ (ClearPrefillMode _) = return . fmap emptyPrefillTarget
