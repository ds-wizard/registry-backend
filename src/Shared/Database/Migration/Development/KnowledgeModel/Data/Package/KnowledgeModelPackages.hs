module Shared.Database.Migration.Development.KnowledgeModel.Data.Package.KnowledgeModelPackages where

import qualified Data.List as L
import Data.Maybe (fromJust)
import Data.Time
import qualified Data.UUID as U

import Shared.Constant.KnowledgeModel
import Shared.Constant.Workspace
import Shared.Database.Migration.Development.KnowledgeModel.Data.Event.KnowledgeModelEvents
import Shared.Database.Migration.Development.KnowledgeModel.Data.Event.KnowledgeModelPrefillEvents
import Shared.Model.Coordinate.Coordinate
import Shared.Model.KnowledgeModel.Event.KnowledgeModelEvent
import Shared.Model.KnowledgeModel.Package.KnowledgeModelPackage
import Shared.Model.KnowledgeModel.Package.KnowledgeModelPackageEvent
import Shared.Model.KnowledgeModel.Package.KnowledgeModelPackageGroup
import Shared.Model.KnowledgeModel.Package.KnowledgeModelPackagePattern
import Shared.Service.KnowledgeModel.Package.KnowledgeModelPackageMapper
import Shared.Util.Uuid

globalKmPackageEmpty :: KnowledgeModelPackage
globalKmPackageEmpty =
  KnowledgeModelPackage
    { uuid = u' "27e06879-3f42-40fa-901d-1849acf50888"
    , name = "Global Knowledge Model"
    , id = "global.core"
    , version = "0.0.1"
    , phase = ReleasedKnowledgeModelPackagePhase
    , metamodelVersion = knowledgeModelMetamodelVersion
    , description = "Empty package"
    , readme = "# Global Knowledge Model"
    , license = "Apache-2.0"
    , language = "en"
    , previousPackageUuid = Nothing
    , forkOfPackageId = Nothing
    , mergeCheckpointPackageId = Nothing
    , nonEditable = False
    , public = False
    , tenantUuid = U.nil
    , workspaceUuid = Nothing
    , createdAt = UTCTime (fromJust $ fromGregorianValid 2018 1 21) 0
    }

globalKmPackageEmptyEvents :: [KnowledgeModelPackageEvent]
globalKmPackageEmptyEvents =
  fmap
    (toPackageEvent globalKmPackageEmpty.uuid U.nil)
    [a_km1_ch1_q1]

globalKmPackage :: KnowledgeModelPackage
globalKmPackage =
  KnowledgeModelPackage
    { uuid = u' "5afc40d0-f1a6-4d87-9325-286ce4193ea6"
    , name = "Global Knowledge Model"
    , id = "global.core"
    , version = "1.0.0"
    , phase = ReleasedKnowledgeModelPackagePhase
    , metamodelVersion = knowledgeModelMetamodelVersion
    , description = "First Release"
    , readme = "# Global Knowledge Model"
    , license = "Apache-2.0"
    , language = "en"
    , previousPackageUuid = Nothing
    , forkOfPackageId = Nothing
    , mergeCheckpointPackageId = Nothing
    , nonEditable = False
    , public = True
    , tenantUuid = U.nil
    , workspaceUuid = Nothing
    , createdAt = UTCTime (fromJust $ fromGregorianValid 2018 1 21) 0
    }

globalKmPackageEvents :: [KnowledgeModelPackageEvent]
globalKmPackageEvents =
  fmap
    (toPackageEvent globalKmPackage.uuid U.nil)
    [ a_km1
    , a_km1_mtrF
    , a_km1_mtrA
    , a_km1_mtrI
    , a_km1_mtrR
    , a_km1_mtrG
    , a_km1_mtrO
    , a_km1_phs1
    , a_km1_phs2
    , a_km1_phs3
    , a_km1_tds
    , a_km1_tbi
    , a_km1_ir
    , a_km1_io
    , a_km1_rc1
    , a_km1_rc1_rp1
    , a_km1_rc1_rp2
    , a_km1_rc2
    , a_km1_rc2_rp1
    ]

globalKmPackageDeprecated :: KnowledgeModelPackage
globalKmPackageDeprecated =
  globalKmPackage
    { phase = DeprecatedKnowledgeModelPackagePhase
    }

globalKmPackageGroup :: KnowledgeModelPackageGroup
globalKmPackageGroup =
  KnowledgeModelPackageGroup
    { id = globalKmPackage.id
    , versions = L.intercalate "," [globalKmPackageEmpty.version, globalKmPackage.version]
    }

netherlandsKmPackage :: KnowledgeModelPackage
netherlandsKmPackage =
  KnowledgeModelPackage
    { uuid = u' "e19181bd-a034-4e49-af95-7fe1791e6c0f"
    , name = "Netherlands Knowledge Model"
    , id = "org.nl.core-nl"
    , version = "1.0.0"
    , phase = ReleasedKnowledgeModelPackagePhase
    , metamodelVersion = knowledgeModelMetamodelVersion
    , description = "First Release"
    , readme = "# Netherlands Knowledge Model"
    , license = "Apache-2.0"
    , language = "en"
    , previousPackageUuid = Just globalKmPackage.uuid
    , forkOfPackageId = Just . createCoordinate $ globalKmPackage
    , mergeCheckpointPackageId = Just . createCoordinate $ globalKmPackage
    , nonEditable = False
    , public = False
    , tenantUuid = U.nil
    , workspaceUuid = Nothing
    , createdAt = UTCTime (fromJust $ fromGregorianValid 2018 1 21) 0
    }

netherlandsKmPackageEvents :: [KnowledgeModelPackageEvent]
netherlandsKmPackageEvents =
  fmap
    (toPackageEvent netherlandsKmPackage.uuid U.nil)
    [a_km1_ch1]

netherlandsKmPackageV2 :: KnowledgeModelPackage
netherlandsKmPackageV2 =
  KnowledgeModelPackage
    { uuid = u' "1463cde8-ddae-4171-bc5d-31252838026d"
    , name = "Netherlands Knowledge Model"
    , id = "org.nl.core-nl"
    , version = "2.0.0"
    , phase = ReleasedKnowledgeModelPackagePhase
    , metamodelVersion = knowledgeModelMetamodelVersion
    , description = "Second Release"
    , readme = "# Netherlands Knowledge Model"
    , license = "Apache-2.0"
    , language = "en"
    , previousPackageUuid = Just netherlandsKmPackage.uuid
    , forkOfPackageId = Just . createCoordinate $ globalKmPackage
    , mergeCheckpointPackageId = Just . createCoordinate $ globalKmPackage
    , nonEditable = False
    , public = False
    , tenantUuid = U.nil
    , workspaceUuid = Nothing
    , createdAt = UTCTime (fromJust $ fromGregorianValid 2018 1 21) 0
    }

netherlandsKmPackageV2Events :: [KnowledgeModelPackageEvent]
netherlandsKmPackageV2Events =
  fmap
    (toPackageEvent netherlandsKmPackageV2.uuid U.nil)
    [a_km1_ch4]

amsterdamKmPackage :: KnowledgeModelPackage
amsterdamKmPackage =
  KnowledgeModelPackage
    { uuid = u' "e5528009-c172-4db6-afa0-cac1089d0f42"
    , name = "Amsterdam Knowledge Model"
    , id = "org.nl.amsterdam.core-amsterdam"
    , version = "1.0.0"
    , phase = ReleasedKnowledgeModelPackagePhase
    , metamodelVersion = knowledgeModelMetamodelVersion
    , description = "First Release"
    , readme = "# Amsterdam Knowledge Model"
    , license = "Apache-2.0"
    , language = "en"
    , previousPackageUuid = Just netherlandsKmPackage.uuid
    , forkOfPackageId = Just . createCoordinate $ netherlandsKmPackage
    , mergeCheckpointPackageId = Just . createCoordinate $ netherlandsKmPackage
    , nonEditable = False
    , public = False
    , tenantUuid = U.nil
    , workspaceUuid = Nothing
    , createdAt = UTCTime (fromJust $ fromGregorianValid 2018 1 21) 0
    }

germanyKmPackage :: KnowledgeModelPackage
germanyKmPackage =
  KnowledgeModelPackage
    { uuid = u' "8ebf77b3-3e1e-42e3-8523-df8eb473227a"
    , name = "Germany Knowledge Model"
    , id = "org.de.core-de"
    , version = "1.0.0"
    , phase = ReleasedKnowledgeModelPackagePhase
    , metamodelVersion = knowledgeModelMetamodelVersion
    , description = "First Release"
    , readme = "# Germany Knowledge Model"
    , license = "Apache-2.0"
    , language = "en"
    , previousPackageUuid = Just globalKmPackageEmpty.uuid
    , forkOfPackageId = Just . createCoordinate $ globalKmPackageEmpty
    , mergeCheckpointPackageId = Just . createCoordinate $ globalKmPackageEmpty
    , nonEditable = False
    , public = False
    , tenantUuid = U.nil
    , workspaceUuid = Nothing
    , createdAt = UTCTime (fromJust $ fromGregorianValid 2018 1 21) 0
    }

germanyKmPackageEvents :: [KnowledgeModelPackageEvent]
germanyKmPackageEvents =
  fmap
    (toPackageEvent germanyKmPackage.uuid U.nil)
    [ a_km1
    , a_km1_mtrF
    , a_km1_mtrA
    , a_km1_mtrI
    , a_km1_mtrR
    , a_km1_mtrG
    , a_km1_mtrO
    , a_km1_phs1
    , a_km1_phs2
    , a_km1_phs3
    , a_km1_tds
    , a_km1_tbi
    , a_km1_ir
    , a_km1_io
    , a_km1_rc1
    , a_km1_rc1_rp1
    , a_km1_rc1_rp2
    , a_km1_rc2
    , a_km1_rc2_rp1
    , a_km1_ch1
    , a_km1_ch1_q1
    , a_km1_ch1_q2
    , a_km1_ch1_q2_aNo1
    , a_km1_ch1_q2_aYes1
    , a_km1_ch1_ansYes1_fuq1
    , a_km1_ch1_q2_aYes1_fuq1_aNo
    , a_km1_ch1_q2_aYesFu1
    , a_km1_ch1_q2_ansYes_fuq1_ansYes_fuq2
    , a_km1_ch1_q2_aNoFu2
    , a_km1_ch1_q2_aYesFu2
    , a_km1_ch1_q2_eAlbert
    , a_km1_ch1_q2_eNikola
    , a_km1_ch1_q2_rCh1
    , a_km1_ch1_q2_rCh2
    , a_km1_ch2
    , a_km1_ch2_q3
    , a_km1_ch2_q3_aNo2
    , a_km1_ch2_q3_aYes2
    , a_km1_ch2_q4
    , a_km1_ch2_q4_it1_q5
    , a_km1_ch2_q4_it1_q7
    , a_km1_ch2_q4_it1_q8
    , a_km1_ch2_q4_it1_q6
    , a_km1_ch2_q4_it_q6_aNo
    , a_km1_ch2_q4_it_q6_aYes
    , a_km1_ch2_ansYes6_fuq4
    , a_km1_ch2_ansYes6_fuq5
    , a_km1_ch2_q4_it1_q6_fuq4_q1
    , a_km1_ch2_q4_it1_q6_fuq4_q2
    , a_km1_ch2_q6_eAlbert
    , a_km1_ch2_q6_eNikola
    , a_km1_ch2_q6_rCh1
    , a_km1_ch2_q6_rCh2
    , a_km1_ch3
    , a_km1_ch3_q9
    , a_km1_ch3_q10
    , a_km1_ch3_q11
    , a_km1_ch3_q11_cho1
    , a_km1_ch3_q11_cho2
    , a_km1_ch3_q12
    , a_km1_ch3_q13
    , a_km1_ch3_q14
    , a_km1_ch3_q15
    ]

germanyEvents :: [KnowledgeModelEvent]
germanyEvents = fmap toEvent germanyKmPackageEvents

germanyKmPackagePrefillEvents :: [KnowledgeModelPackageEvent]
germanyKmPackagePrefillEvents = fmap (toPackageEvent germanyKmPackage.uuid U.nil) prefillEvents

kmPackagePatternAll :: KnowledgeModelPackagePattern
kmPackagePatternAll =
  KnowledgeModelPackagePattern
    { id = Nothing
    , minVersion = Nothing
    , maxVersion = Nothing
    }

kmPackagePatternAllEdited :: KnowledgeModelPackagePattern
kmPackagePatternAllEdited =
  KnowledgeModelPackagePattern
    { id = Just "global.core"
    , minVersion = Nothing
    , maxVersion = Nothing
    }

kmPackagePatternGlobal :: KnowledgeModelPackagePattern
kmPackagePatternGlobal =
  KnowledgeModelPackagePattern
    { id = Just "global.core"
    , minVersion = Just "1.0.0"
    , maxVersion = Just "1.0.0"
    }

netherlandsWorkspaceKmPackageV3 :: KnowledgeModelPackage
netherlandsWorkspaceKmPackageV3 =
  netherlandsKmPackageV2
    { uuid = u' "e7f8a9b0-1c2d-4e3f-8a4b-5c6d7e8f9a0b"
    , version = "3.0.0"
    , description = "Workspace Release"
    , previousPackageUuid = Nothing
    , workspaceUuid = Just defaultWorkspaceUuid
    }

germanyKmPackageInWorkspace :: KnowledgeModelPackage
germanyKmPackageInWorkspace =
  germanyKmPackage
    { uuid = u' "fd58deef-fee9-463f-a4ba-117d6fd27558"
    , workspaceUuid = Just defaultWorkspaceUuid
    }
