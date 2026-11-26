module Shared.Localization.Messages.Project.Public where

import Shared.Model.Localization.LocaleRecord

_ERROR_SERVICE_PROJECT_INVITATION__DISABLED = LocaleRecord "error.service.project_invitation.disabled" "Invitations by e-mail are disabled" []

_ERROR_SERVICE_PROJECT_INVITATION__EXPIRED = LocaleRecord "error.service.project_invitation.expired" "The invitation has expired" []

_ERROR_SERVICE_PROJECT_INVITATION__NOT_FOUND = LocaleRecord "error.service.project_invitation.not_found" "The invitation does not exist" []

_ERROR_SERVICE_PROJECT_INVITATION__RATE_LIMIT limit = LocaleRecord "error.service.project_invitation.rate_limit" "You can send at most %s invitations in 24 hours" [show limit]

_ERROR_VALIDATION__PROJECT_INVITATION_INVALID_EMAIL email = LocaleRecord "error.validation.project_invitation_invalid_email" "'%s' is not a valid e-mail address" [email]

_ERROR_VALIDATION__PROJECT_INVITATION_DUPLICATE_EMAIL email = LocaleRecord "error.validation.project_invitation_duplicate_email" "'%s' is invited more than once" [email]

_ERROR_VALIDATION__PROJECT_INVITATION_INVALID_PERMS = LocaleRecord "error.validation.project_invitation_invalid_perms" "The invitation permissions must be one of the project roles" []
