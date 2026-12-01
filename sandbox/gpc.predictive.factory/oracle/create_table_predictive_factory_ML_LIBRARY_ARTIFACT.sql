/*
#' @title Criação da tabela ML_LIBRARY_ARTIFACT e carga dos artefatos essenciais
#'
#' @description
#' Cria o catálogo dos tipos de artefato que o pipeline pode gravar e carrega os artefatos
#' essenciais, cada um com seu contrato JSON em `ARTIFACT_CONTRACT`.
#'
#' @details
#' O nome do artefato (`ARTIFACT_OBJECT`) segue o nome da função que o produz, em
#' maiúsculas e snake_case, seguido da especificação. O contrato segue o schema
#' `urn:predictive-factory:schemas:artifact-contract:compound:v2`. `ARTIFACT_STORAGE`
#' define a coluna de `ML_MODEL_ARTIFACT` que recebe o conteúdo.
#'
#' Etapas:
#'
#' 1. Cria a tabela, com o contrato em BLOB.
#' 1. Cria o índice e as restrições de chave primária, nome único, domínios e JSON.
#' 1. Inclui os dez artefatos essenciais; um bloco PL/SQL converte cada contrato de CLOB
#'     para BLOB em UTF-8 (AL32UTF8).
#'
#' Dependências: nenhuma.
#'
#' Convenções do projeto:
#'
#' - Dados em `BDQ_001_DUUD` e índices em `BDQ_001_IUUB`; `LOGGING` em tabelas e LOBs.
#' - Chave estrangeira para tabela que não é `ML_*`: `RELY DISABLE NOVALIDATE`.
#' - Anotações `TABLE_ORIGIN`, `TABLE_ROLE` e `TABLE_LIFECYCLE` (Oracle 19.28 ou
#'     superior).
#'
#' @references
#' 1. ORACLE. *Oracle Database SQL Language Reference 19c*: CREATE TABLE.
#'     https://docs.oracle.com/en/database/oracle/oracle-database/19/sqlrf/CREATE-TABLE.html
#' 1. ORACLE. *Oracle Database New Features 19c*: Release Update 19.28.
#'     https://docs.oracle.com/en/database/oracle/oracle-database/19/newft/ru-19-28.html
#' 1. ORACLE. *Oracle Database SecureFiles and Large Objects Developer's Guide 19c*.
#'     https://docs.oracle.com/en/database/oracle/oracle-database/19/adlob/
#' 1. ORACLE. *Oracle Database JSON Developer's Guide 19c*.
#'     https://docs.oracle.com/en/database/oracle/oracle-database/19/adjsn/
#' 1. JSON SCHEMA. *JSON Schema Draft 2020-12*. https://json-schema.org/draft/2020-12
#'
#' @md
#'
#' @author
#' {{< include /docs/authors.qmd >}}
*/

-- Criacao da tabela de tipos de artefato
CREATE TABLE ML_LIBRARY_ARTIFACT (
  ID_ML_LIBRARY_ARTIFACT NUMBER(4)         NOT NULL, -- 1
  ARTIFACT_OBJECT        VARCHAR2(60 BYTE) NOT NULL, -- LOG_PIPELINE_ENVIRONMENT
  ARTIFACT_DOMAIN        VARCHAR2(15 BYTE) NOT NULL, -- AUDIT
  ARTIFACT_FORMAT        VARCHAR2(15 BYTE) NOT NULL, -- JSON
  ARTIFACT_TYPE          VARCHAR2(15 BYTE) NOT NULL, -- DOCUMENT
  ARTIFACT_STORAGE       VARCHAR2(15 BYTE) NOT NULL, -- JSON
  ARTIFACT_CONTRACT      BLOB              NOT NULL  -- contrato JSON do tipo de artefato
)
SEGMENT CREATION DEFERRED
ORGANIZATION HEAP
TABLESPACE BDQ_001_DUUD
PCTFREE 0
INITRANS 1
ANNOTATIONS (
  TABLE_ORIGIN    'PREDICTIVE_FACTORY',
  TABLE_ROLE      'LIBRARY',
  TABLE_LIFECYCLE 'ACTIVE'
)
STORAGE (
  BUFFER_POOL DEFAULT
  FLASH_CACHE DEFAULT
  CELL_FLASH_CACHE DEFAULT
)
LOGGING
NOCOMPRESS
NO INMEMORY
LOB (ARTIFACT_CONTRACT) STORE AS SECUREFILE LOB_ML_LIBRARY_ARTIFACT_CONTRACT (
  TABLESPACE BDQ_001_DUUD
  DISABLE STORAGE IN ROW
  RETENTION AUTO
  DEDUPLICATE
  COMPRESS HIGH
  DECRYPT
  NOCACHE
  LOGGING
)
READ WRITE
NOCACHE
RESULT_CACHE (MODE DEFAULT)
NOPARALLEL
NOROWDEPENDENCIES
DISABLE ROW MOVEMENT;

-- Indice da chave primaria
CREATE UNIQUE INDEX PK_ML_LIBRARY_ARTIFACT
ON ML_LIBRARY_ARTIFACT (ID_ML_LIBRARY_ARTIFACT)
TABLESPACE BDQ_001_IUUB
PCTFREE 0
INITRANS 2
STORAGE (BUFFER_POOL DEFAULT)
LOGGING
NOCOMPRESS
NOPARALLEL;

-- Restricoes
ALTER TABLE ML_LIBRARY_ARTIFACT ADD (
  -- PK_ML_LIBRARY_ARTIFACT
  CONSTRAINT PK_ML_LIBRARY_ARTIFACT PRIMARY KEY (ID_ML_LIBRARY_ARTIFACT)
  USING INDEX PK_ML_LIBRARY_ARTIFACT ENABLE VALIDATE,
  -- UK_ML_LIBRARY_ARTIFACT_OBJECT
  CONSTRAINT UK_ML_LIBRARY_ARTIFACT_OBJECT
  UNIQUE (ARTIFACT_OBJECT) ENABLE VALIDATE,
  -- CK_ML_LIBRARY_ARTIFACT_OBJECT
  CONSTRAINT CK_ML_LIBRARY_ARTIFACT_OBJECT CHECK (
    REGEXP_LIKE(
      ARTIFACT_OBJECT, '^[A-Z][A-Z0-9]*(_[A-Z0-9]+)*$', 'c'
    )
  ) ENABLE VALIDATE,
  -- CK_ML_LIBRARY_ARTIFACT_DOMAIN
  CONSTRAINT CK_ML_LIBRARY_ARTIFACT_DOMAIN CHECK (
    ARTIFACT_DOMAIN IN (
      'DATA', 'FEATURE', 'MODEL',
      'EXPLAIN', 'AUDIT', 'DECISION'
    )
  ) ENABLE VALIDATE,
  -- CK_ML_LIBRARY_ARTIFACT_FORMAT
  CONSTRAINT CK_ML_LIBRARY_ARTIFACT_FORMAT CHECK (
    ARTIFACT_FORMAT IN (
      'BINARY', 'HTML', 'JPEG', 'JSON', 'LATEX',
      'MARKDOWN', 'ONNX', 'PARQUET', 'PDF', 'PNG',
      'QS2', 'RDS', 'SQL', 'TEXT', 'TOML', 'YAML', 'ZIP'
    )
  ) ENABLE VALIDATE,
  -- CK_ML_LIBRARY_ARTIFACT_TYPE
  CONSTRAINT CK_ML_LIBRARY_ARTIFACT_TYPE CHECK (
    ARTIFACT_TYPE IN (
      'ARCHIVE', 'MATRIX', 'MODEL', 'MAPPING', 'TABLE',
      'REPORT', 'SCRIPT', 'SCHEMA', 'GRAPH',
      'DOCUMENT', 'LOG'
    )
  ) ENABLE VALIDATE,
  -- CK_ML_LIBRARY_ARTIFACT_STORAGE
  CONSTRAINT CK_ML_LIBRARY_ARTIFACT_STORAGE CHECK (
    ARTIFACT_STORAGE IN ('TEXT', 'JSON', 'RAW', 'RAW_COMPRESS')
  ) ENABLE VALIDATE,
  -- CK_ML_LIBRARY_ARTIFACT_CONTRACT
  CONSTRAINT CK_ML_LIBRARY_ARTIFACT_CONTRACT CHECK (
    ARTIFACT_CONTRACT IS JSON FORMAT JSON STRICT WITH UNIQUE KEYS
  ) ENABLE VALIDATE
);

-- Carga inicial dos artefatos essenciais com seus contratos JSON
DECLARE
  -- Converte o contrato de CLOB para BLOB em UTF-8 (AL32UTF8)
  FUNCTION ParaBlobUtf8(pTexto IN CLOB) RETURN BLOB IS
    lBlob     BLOB;
    lDestino  INTEGER := 1;
    lOrigem   INTEGER := 1;
    lContexto INTEGER := DBMS_LOB.DEFAULT_LANG_CTX;
    lAviso    INTEGER;
    lCsid     NUMBER;
  BEGIN
    SELECT NLS_CHARSET_ID('AL32UTF8') INTO lCsid FROM DUAL;
    DBMS_LOB.CREATETEMPORARY(lBlob, TRUE);
    DBMS_LOB.CONVERTTOBLOB(lBlob, pTexto, DBMS_LOB.LOBMAXSIZE, lDestino, lOrigem,
                           lCsid, lContexto, lAviso);
    RETURN lBlob;
  END ParaBlobUtf8;

  -- Inclui um tipo de artefato
  PROCEDURE Incluir(pId NUMBER, pObjeto VARCHAR2, pDominio VARCHAR2, pFormato VARCHAR2,
                    pTipo VARCHAR2, pArmazenamento VARCHAR2, pContrato CLOB) IS
  BEGIN
    INSERT INTO ML_LIBRARY_ARTIFACT (
      ID_ML_LIBRARY_ARTIFACT, ARTIFACT_OBJECT, ARTIFACT_DOMAIN, ARTIFACT_FORMAT,
      ARTIFACT_TYPE, ARTIFACT_STORAGE, ARTIFACT_CONTRACT
    ) VALUES (
      pId, pObjeto, pDominio, pFormato, pTipo, pArmazenamento, ParaBlobUtf8(pContrato)
    );
  END Incluir;
BEGIN
  -- LOG_PIPELINE_ENVIRONMENT
  Incluir(1, 'LOG_PIPELINE_ENVIRONMENT', 'AUDIT', 'JSON', 'DOCUMENT', 'JSON', q'~{
  "$schema": "urn:predictive-factory:schemas:artifact-contract:compound:v2",
  "$id": "urn:predictive-factory:schemas:artifact-contract:log-pipeline-environment:v1",
  "title": "log_pipeline_environment_contract",
  "description": "Contrato de artefato para o ambiente de execução do pipeline em R, capturado via sessioninfo::session_info() (pacote sessioninfo 1.2.4).",
  "charset_and_language": {
    "encoding": "UTF-8",
    "document_language": "pt_BR",
    "terminology_language": "en_US",
    "rule": "O documento é codificado em UTF-8 e redigido em pt_BR, mantendo os termos técnicos preferenciais e verbetes do vocabulário em en_US conforme a organização do conhecimento do projeto."
  },
  "naming_convention": {
    "own_keys_case": "snake_case",
    "rule": "Todas as chaves próprias do contrato utilizam snake_case; chaves exigidas por padrões externos mantêm sua grafia literal."
  },
  "editorial_style": {
    "tone": [
      "formal",
      "impersonal",
      "technical",
      "didactic"
    ],
    "rule": "A redação textual e descritiva do contrato e de sua documentação associada mantém registro formal, impessoal, técnico e didático."
  },
  "normative_and_scientific_alignment": {
    "alignment_purpose": "international_standards_and_scientific_literature_alignment",
    "standards_and_specifications": [
      {
        "code": "ECMA-424 / CycloneDX 1.6",
        "title": "Bill of Materials (BOM) Standard",
        "issuer": "Ecma International / OWASP",
        "domain_role": "software_and_ml_bom",
        "uri": "https://ecma-international.org/publications-and-standards/standards/ecma-424/"
      }
    ],
    "knowledge_organization_layers": {
      "conceptual_layer": {
        "bfo_entity_category": "continuant_information_artifact",
        "skos_concept_scheme": "urn:predictive-factory:skos:execution-environment",
        "taxonomy_path": [
          "execution_environment",
          "session_info",
          "r_runtime"
        ]
      },
      "terminological_layer": {
        "preferred_term": "session_info",
        "controlled_vocabulary_ref": "urn:predictive-factory:vocab:r-environment",
        "glossary_entry_id": "log_pipeline_environment"
      },
      "implementation_layer": {
        "nomenclature_convention": "snake_case_contract_and_uppercase_sql_identifiers",
        "data_dictionary_ref": "urn:predictive-factory:dd:log-pipeline-environment",
        "data_catalog_ref": "urn:predictive-factory:dc:execution-environment"
      }
    },
    "scientific_references": [
      {
        "citation_key": "landau2021",
        "authors": "Landau, W. M.",
        "year": 2021,
        "title": "The targets R Package: a Dynamic Make-like Function-Oriented Pipeline Toolkit for Reproducibility and High-Performance Computing",
        "venue_or_doi": "https://doi.org/10.21105/joss.02959"
      }
    ]
  },
  "contract_identity": {
    "contract_id": "019ad420-0000-7000-8000-000000000006",
    "contract_version": "1.0.0",
    "artifact_id": "019ad420-0000-7000-8000-000000000106",
    "artifact_version": "1.0.0",
    "artifact_kind": "execution_environment",
    "created_at": "2026-11-30T01:29:00-03:00",
    "dcat_distribution": {
      "media_type": "application/json",
      "storage_format": "JSON",
      "uri_or_table": "urn:predictive-factory:artifacts:log_pipeline_environment"
    }
  },
  "governance_dama": {
    "business_and_semantic_metadata": {
      "domain_name": "predictive_analytics",
      "function_family": "Execution Logging",
      "iso11179_data_element_concept": "r_session_info_snapshot",
      "semantic_description": "Instantâneo da sessão R e dos pacotes carregados/instalados capturado via sessioninfo::session_info()."
    },
    "technical_metadata": {
      "serialization_standard": "JSON Schema Draft 2020-12",
      "encoding": "UTF-8",
      "physical_schema_ref": "urn:predictive-factory:schemas:artifact-contract:log-pipeline-environment:v1",
      "storage_engine": "R / Oracle / DuckDB"
    },
    "operational_metadata": {
      "pipeline_orchestrator": "targets",
      "node_name": "log_pipeline_environment",
      "lifecycle_stage_iso5338": "continuous_monitoring"
    }
  },
  "generating_tool": {
    "tool_name": "sessioninfo",
    "tool_ecosystem": "R",
    "tool_version": "runtime",
    "generation_role": "telemetry_generation",
    "citation_extraction_command": "citation(\"sessioninfo\")",
    "bibtex_json": [
      {
        "entry_type": "Manual",
        "citation_key": "sessioninfo",
        "fields": {
          "title": "sessioninfo: R Session Information",
          "author": "Gábor Csárdi and Hadley Wickham and Winston Chang and Lionel Henry and Thomas Lin Pedersen",
          "year": "2026",
          "url": "https://CRAN.R-project.org/package=sessioninfo"
        }
      }
    ]
  },
  "artifact_payload_contract": {
    "payload_schema": {
      "$schema": "https://json-schema.org/draft/2020-12/schema",
      "type": "object",
      "required": [
        "platform",
        "packages"
      ],
      "additionalProperties": true,
      "properties": {
        "platform": {
          "type": "object"
        },
        "packages": {
          "type": "array",
          "items": {
            "type": "object"
          }
        }
      }
    },
    "payload_location": {
      "mode": "embedded"
    }
  }
}~');

  -- LOG_PIPELINE_MANIFEST
  Incluir(2, 'LOG_PIPELINE_MANIFEST', 'AUDIT', 'JSON', 'TABLE', 'JSON', q'~{
  "$schema": "urn:predictive-factory:schemas:artifact-contract:compound:v2",
  "$id": "urn:predictive-factory:schemas:artifact-contract:log-pipeline-manifest:v1",
  "title": "log_pipeline_manifest_contract",
  "description": "Contrato de artefato para o manifesto do pipeline, com o nome, o comando e o padrão de ramificação de cada node, obtido por targets::tar_manifest() ao final da execução do pipeline.",
  "charset_and_language": {
    "encoding": "UTF-8",
    "document_language": "pt_BR",
    "terminology_language": "en_US",
    "rule": "O documento é codificado em UTF-8 e redigido em pt_BR, mantendo os termos técnicos preferenciais e verbetes do vocabulário em en_US conforme a organização do conhecimento do projeto."
  },
  "naming_convention": {
    "own_keys_case": "snake_case",
    "rule": "Todas as chaves próprias do contrato utilizam snake_case; chaves exigidas por padrões externos mantêm sua grafia literal."
  },
  "editorial_style": {
    "tone": [
      "formal",
      "impersonal",
      "technical",
      "didactic"
    ],
    "rule": "A redação textual e descritiva do contrato e de sua documentação associada mantém registro formal, impessoal, técnico e didático."
  },
  "normative_and_scientific_alignment": {
    "alignment_purpose": "international_standards_and_scientific_literature_alignment",
    "standards_and_specifications": [
      {
        "code": "ISO/IEC 5338:2023",
        "title": "Information technology — Artificial intelligence — AI system life cycle processes",
        "issuer": "ISO/IEC JTC 1/SC 42",
        "domain_role": "ai_and_ml_lifecycle",
        "uri": "https://www.iso.org/standard/81118.html"
      }
    ],
    "knowledge_organization_layers": {
      "conceptual_layer": {
        "bfo_entity_category": "continuant_information_artifact",
        "skos_concept_scheme": "urn:predictive-factory:skos:pipeline-registry",
        "taxonomy_path": [
          "pipeline_registry",
          "targets",
          "pipeline_manifest"
        ]
      },
      "terminological_layer": {
        "preferred_term": "pipeline_manifest",
        "controlled_vocabulary_ref": "urn:predictive-factory:vocab:targets",
        "glossary_entry_id": "log_pipeline_manifest"
      },
      "implementation_layer": {
        "nomenclature_convention": "snake_case_contract_and_uppercase_sql_identifiers",
        "data_dictionary_ref": "urn:predictive-factory:dd:log-pipeline-manifest",
        "data_catalog_ref": "urn:predictive-factory:dc:pipeline-registry"
      }
    },
    "scientific_references": [
      {
        "citation_key": "landau2021",
        "authors": "Landau, W. M.",
        "year": 2021,
        "title": "The targets R Package: a Dynamic Make-like Function-Oriented Pipeline Toolkit for Reproducibility and High-Performance Computing",
        "venue_or_doi": "https://doi.org/10.21105/joss.02959"
      }
    ]
  },
  "contract_identity": {
    "contract_id": "019ad420-0000-7000-8000-000000000007",
    "contract_version": "1.0.0",
    "artifact_id": "019ad420-0000-7000-8000-000000000107",
    "artifact_version": "1.0.0",
    "artifact_kind": "pipeline_registry",
    "created_at": "2026-11-30T01:29:00-03:00",
    "dcat_distribution": {
      "media_type": "application/json",
      "storage_format": "JSON",
      "uri_or_table": "urn:predictive-factory:artifacts:log_pipeline_manifest"
    }
  },
  "governance_dama": {
    "business_and_semantic_metadata": {
      "domain_name": "predictive_analytics",
      "function_family": "Pipeline Orchestration",
      "iso11179_data_element_concept": "targets_pipeline_manifest",
      "semantic_description": "O manifesto do pipeline, com o nome, o comando e o padrão de ramificação de cada node."
    },
    "technical_metadata": {
      "serialization_standard": "JSON Schema Draft 2020-12",
      "encoding": "UTF-8",
      "physical_schema_ref": "urn:predictive-factory:schemas:artifact-contract:log-pipeline-manifest:v1",
      "storage_engine": "R / Oracle / DuckDB"
    },
    "operational_metadata": {
      "pipeline_orchestrator": "targets",
      "node_name": "log_pipeline_manifest",
      "lifecycle_stage_iso5338": "continuous_monitoring"
    }
  },
  "generating_tool": {
    "tool_name": "targets",
    "tool_ecosystem": "R",
    "tool_version": "runtime",
    "generation_role": "pipeline_orchestration",
    "citation_extraction_command": "citation(\"targets\")"
  },
  "artifact_payload_contract": {
    "payload_schema": {
      "$schema": "https://json-schema.org/draft/2020-12/schema",
      "type": "array",
      "items": {
        "type": "object",
        "required": [
          "name"
        ],
        "additionalProperties": true,
        "properties": {
          "name": {
            "type": "string"
          },
          "command": {
            "type": [
              "string",
              "null"
            ]
          },
          "pattern": {
            "type": [
              "string",
              "null"
            ]
          },
          "description": {
            "type": [
              "string",
              "null"
            ]
          }
        }
      }
    },
    "payload_location": {
      "mode": "embedded"
    }
  }
}~');

  -- LOG_PIPELINE_METADATA
  Incluir(3, 'LOG_PIPELINE_METADATA', 'AUDIT', 'JSON', 'TABLE', 'JSON', q'~{
  "$schema": "urn:predictive-factory:schemas:artifact-contract:compound:v2",
  "$id": "urn:predictive-factory:schemas:artifact-contract:log-pipeline-metadata:v1",
  "title": "log_pipeline_metadata_contract",
  "description": "Contrato de artefato para os metadados de cada node executado, com tipo, hashes de dados e de comando, tempo de execução, tamanho, avisos e erros, obtido por targets::tar_meta() ao final da execução do pipeline.",
  "charset_and_language": {
    "encoding": "UTF-8",
    "document_language": "pt_BR",
    "terminology_language": "en_US",
    "rule": "O documento é codificado em UTF-8 e redigido em pt_BR, mantendo os termos técnicos preferenciais e verbetes do vocabulário em en_US conforme a organização do conhecimento do projeto."
  },
  "naming_convention": {
    "own_keys_case": "snake_case",
    "rule": "Todas as chaves próprias do contrato utilizam snake_case; chaves exigidas por padrões externos mantêm sua grafia literal."
  },
  "editorial_style": {
    "tone": [
      "formal",
      "impersonal",
      "technical",
      "didactic"
    ],
    "rule": "A redação textual e descritiva do contrato e de sua documentação associada mantém registro formal, impessoal, técnico e didático."
  },
  "normative_and_scientific_alignment": {
    "alignment_purpose": "international_standards_and_scientific_literature_alignment",
    "standards_and_specifications": [
      {
        "code": "ISO/IEC 5338:2023",
        "title": "Information technology — Artificial intelligence — AI system life cycle processes",
        "issuer": "ISO/IEC JTC 1/SC 42",
        "domain_role": "ai_and_ml_lifecycle",
        "uri": "https://www.iso.org/standard/81118.html"
      }
    ],
    "knowledge_organization_layers": {
      "conceptual_layer": {
        "bfo_entity_category": "continuant_information_artifact",
        "skos_concept_scheme": "urn:predictive-factory:skos:pipeline-registry",
        "taxonomy_path": [
          "pipeline_registry",
          "targets",
          "pipeline_metadata"
        ]
      },
      "terminological_layer": {
        "preferred_term": "pipeline_metadata",
        "controlled_vocabulary_ref": "urn:predictive-factory:vocab:targets",
        "glossary_entry_id": "log_pipeline_metadata"
      },
      "implementation_layer": {
        "nomenclature_convention": "snake_case_contract_and_uppercase_sql_identifiers",
        "data_dictionary_ref": "urn:predictive-factory:dd:log-pipeline-metadata",
        "data_catalog_ref": "urn:predictive-factory:dc:pipeline-registry"
      }
    },
    "scientific_references": [
      {
        "citation_key": "landau2021",
        "authors": "Landau, W. M.",
        "year": 2021,
        "title": "The targets R Package: a Dynamic Make-like Function-Oriented Pipeline Toolkit for Reproducibility and High-Performance Computing",
        "venue_or_doi": "https://doi.org/10.21105/joss.02959"
      }
    ]
  },
  "contract_identity": {
    "contract_id": "019ad420-0000-7000-8000-000000000008",
    "contract_version": "1.0.0",
    "artifact_id": "019ad420-0000-7000-8000-000000000108",
    "artifact_version": "1.0.0",
    "artifact_kind": "pipeline_registry",
    "created_at": "2026-11-30T01:29:00-03:00",
    "dcat_distribution": {
      "media_type": "application/json",
      "storage_format": "JSON",
      "uri_or_table": "urn:predictive-factory:artifacts:log_pipeline_metadata"
    }
  },
  "governance_dama": {
    "business_and_semantic_metadata": {
      "domain_name": "predictive_analytics",
      "function_family": "Pipeline Orchestration",
      "iso11179_data_element_concept": "targets_pipeline_metadata",
      "semantic_description": "Os metadados de cada node executado, com tipo, hashes de dados e de comando, tempo de execução, tamanho, avisos e erros."
    },
    "technical_metadata": {
      "serialization_standard": "JSON Schema Draft 2020-12",
      "encoding": "UTF-8",
      "physical_schema_ref": "urn:predictive-factory:schemas:artifact-contract:log-pipeline-metadata:v1",
      "storage_engine": "R / Oracle / DuckDB"
    },
    "operational_metadata": {
      "pipeline_orchestrator": "targets",
      "node_name": "log_pipeline_metadata",
      "lifecycle_stage_iso5338": "continuous_monitoring"
    }
  },
  "generating_tool": {
    "tool_name": "targets",
    "tool_ecosystem": "R",
    "tool_version": "runtime",
    "generation_role": "pipeline_orchestration",
    "citation_extraction_command": "citation(\"targets\")"
  },
  "artifact_payload_contract": {
    "payload_schema": {
      "$schema": "https://json-schema.org/draft/2020-12/schema",
      "type": "array",
      "items": {
        "type": "object",
        "required": [
          "name"
        ],
        "additionalProperties": true,
        "properties": {
          "name": {
            "type": "string"
          },
          "type": {
            "type": [
              "string",
              "null"
            ]
          },
          "data": {
            "type": [
              "string",
              "null"
            ]
          },
          "command": {
            "type": [
              "string",
              "null"
            ]
          },
          "depend": {
            "type": [
              "string",
              "null"
            ]
          },
          "seed": {
            "type": [
              "number",
              "null"
            ]
          },
          "path": {},
          "time": {
            "type": [
              "string",
              "null"
            ]
          },
          "size": {
            "type": [
              "string",
              "null"
            ]
          },
          "bytes": {
            "type": [
              "number",
              "null"
            ]
          },
          "format": {
            "type": [
              "string",
              "null"
            ]
          },
          "repository": {
            "type": [
              "string",
              "null"
            ]
          },
          "iteration": {
            "type": [
              "string",
              "null"
            ]
          },
          "parent": {
            "type": [
              "string",
              "null"
            ]
          },
          "children": {},
          "seconds": {
            "type": [
              "number",
              "null"
            ]
          },
          "warnings": {
            "type": [
              "string",
              "null"
            ]
          },
          "error": {
            "type": [
              "string",
              "null"
            ]
          }
        }
      }
    },
    "payload_location": {
      "mode": "embedded"
    }
  }
}~');

  -- LOG_PIPELINE_PROGRESS
  Incluir(4, 'LOG_PIPELINE_PROGRESS', 'AUDIT', 'JSON', 'TABLE', 'JSON', q'~{
  "$schema": "urn:predictive-factory:schemas:artifact-contract:compound:v2",
  "$id": "urn:predictive-factory:schemas:artifact-contract:log-pipeline-progress:v1",
  "title": "log_pipeline_progress_contract",
  "description": "Contrato de artefato para a situação de cada node na última execução do pipeline (despachado, concluído, ignorado, com erro ou cancelado), obtido por targets::tar_progress() ao final da execução do pipeline.",
  "charset_and_language": {
    "encoding": "UTF-8",
    "document_language": "pt_BR",
    "terminology_language": "en_US",
    "rule": "O documento é codificado em UTF-8 e redigido em pt_BR, mantendo os termos técnicos preferenciais e verbetes do vocabulário em en_US conforme a organização do conhecimento do projeto."
  },
  "naming_convention": {
    "own_keys_case": "snake_case",
    "rule": "Todas as chaves próprias do contrato utilizam snake_case; chaves exigidas por padrões externos mantêm sua grafia literal."
  },
  "editorial_style": {
    "tone": [
      "formal",
      "impersonal",
      "technical",
      "didactic"
    ],
    "rule": "A redação textual e descritiva do contrato e de sua documentação associada mantém registro formal, impessoal, técnico e didático."
  },
  "normative_and_scientific_alignment": {
    "alignment_purpose": "international_standards_and_scientific_literature_alignment",
    "standards_and_specifications": [
      {
        "code": "ISO/IEC 5338:2023",
        "title": "Information technology — Artificial intelligence — AI system life cycle processes",
        "issuer": "ISO/IEC JTC 1/SC 42",
        "domain_role": "ai_and_ml_lifecycle",
        "uri": "https://www.iso.org/standard/81118.html"
      }
    ],
    "knowledge_organization_layers": {
      "conceptual_layer": {
        "bfo_entity_category": "continuant_information_artifact",
        "skos_concept_scheme": "urn:predictive-factory:skos:pipeline-registry",
        "taxonomy_path": [
          "pipeline_registry",
          "targets",
          "pipeline_progress"
        ]
      },
      "terminological_layer": {
        "preferred_term": "pipeline_progress",
        "controlled_vocabulary_ref": "urn:predictive-factory:vocab:targets",
        "glossary_entry_id": "log_pipeline_progress"
      },
      "implementation_layer": {
        "nomenclature_convention": "snake_case_contract_and_uppercase_sql_identifiers",
        "data_dictionary_ref": "urn:predictive-factory:dd:log-pipeline-progress",
        "data_catalog_ref": "urn:predictive-factory:dc:pipeline-registry"
      }
    },
    "scientific_references": [
      {
        "citation_key": "landau2021",
        "authors": "Landau, W. M.",
        "year": 2021,
        "title": "The targets R Package: a Dynamic Make-like Function-Oriented Pipeline Toolkit for Reproducibility and High-Performance Computing",
        "venue_or_doi": "https://doi.org/10.21105/joss.02959"
      }
    ]
  },
  "contract_identity": {
    "contract_id": "019ad420-0000-7000-8000-000000000009",
    "contract_version": "1.0.0",
    "artifact_id": "019ad420-0000-7000-8000-000000000109",
    "artifact_version": "1.0.0",
    "artifact_kind": "pipeline_registry",
    "created_at": "2026-11-30T01:29:00-03:00",
    "dcat_distribution": {
      "media_type": "application/json",
      "storage_format": "JSON",
      "uri_or_table": "urn:predictive-factory:artifacts:log_pipeline_progress"
    }
  },
  "governance_dama": {
    "business_and_semantic_metadata": {
      "domain_name": "predictive_analytics",
      "function_family": "Pipeline Orchestration",
      "iso11179_data_element_concept": "targets_pipeline_progress",
      "semantic_description": "A situação de cada node na última execução do pipeline (despachado, concluído, ignorado, com erro ou cancelado)."
    },
    "technical_metadata": {
      "serialization_standard": "JSON Schema Draft 2020-12",
      "encoding": "UTF-8",
      "physical_schema_ref": "urn:predictive-factory:schemas:artifact-contract:log-pipeline-progress:v1",
      "storage_engine": "R / Oracle / DuckDB"
    },
    "operational_metadata": {
      "pipeline_orchestrator": "targets",
      "node_name": "log_pipeline_progress",
      "lifecycle_stage_iso5338": "continuous_monitoring"
    }
  },
  "generating_tool": {
    "tool_name": "targets",
    "tool_ecosystem": "R",
    "tool_version": "runtime",
    "generation_role": "pipeline_orchestration",
    "citation_extraction_command": "citation(\"targets\")"
  },
  "artifact_payload_contract": {
    "payload_schema": {
      "$schema": "https://json-schema.org/draft/2020-12/schema",
      "type": "array",
      "items": {
        "type": "object",
        "required": [
          "name"
        ],
        "additionalProperties": true,
        "properties": {
          "name": {
            "type": "string"
          },
          "type": {
            "type": [
              "string",
              "null"
            ]
          },
          "parent": {
            "type": [
              "string",
              "null"
            ]
          },
          "branches": {
            "type": [
              "number",
              "null"
            ]
          },
          "progress": {
            "type": "string",
            "enum": [
              "dispatched",
              "completed",
              "skipped",
              "errored",
              "canceled"
            ]
          }
        }
      }
    },
    "payload_location": {
      "mode": "embedded"
    }
  }
}~');

  -- LOG_NODE_RUN_TELEMETRY
  Incluir(5, 'LOG_NODE_RUN_TELEMETRY', 'AUDIT', 'JSON', 'TABLE', 'JSON', q'~{
  "$schema": "urn:predictive-factory:schemas:artifact-contract:compound:v2",
  "$id": "urn:predictive-factory:schemas:artifact-contract:log-node-run-telemetry:v1",
  "title": "log_node_run_telemetry_contract",
  "description": "Contrato de artefato para a telemetria de hardware da execução de um node, registrada pelo pacote R autometric e iniciada por LogNodeRunTelemetry().",
  "charset_and_language": {
    "encoding": "UTF-8",
    "document_language": "pt_BR",
    "terminology_language": "en_US",
    "rule": "O documento é codificado em UTF-8 e redigido em pt_BR, mantendo os termos técnicos preferenciais e verbetes do vocabulário em en_US conforme a organização do conhecimento do projeto."
  },
  "naming_convention": {
    "own_keys_case": "snake_case",
    "rule": "Todas as chaves próprias do contrato utilizam snake_case; chaves exigidas por padrões externos mantêm sua grafia literal."
  },
  "editorial_style": {
    "tone": [
      "formal",
      "impersonal",
      "technical",
      "didactic"
    ],
    "rule": "A redação textual e descritiva do contrato e de sua documentação associada mantém registro formal, impessoal, técnico e didático."
  },
  "normative_and_scientific_alignment": {
    "alignment_purpose": "international_standards_and_scientific_literature_alignment",
    "standards_and_specifications": [
      {
        "code": "ISO/IEC 21838-2:2021",
        "title": "Information technology — Top-level ontologies (TLO) — Part 2: Basic Formal Ontology (BFO)",
        "issuer": "ISO/IEC JTC 1/SC 32",
        "domain_role": "top_level_ontology",
        "uri": "https://www.iso.org/standard/74572.html"
      }
    ],
    "knowledge_organization_layers": {
      "conceptual_layer": {
        "bfo_entity_category": "continuant_information_artifact",
        "skos_concept_scheme": "urn:predictive-factory:skos:execution-telemetry",
        "taxonomy_path": [
          "execution_environment",
          "telemetry_log",
          "autometric"
        ]
      },
      "terminological_layer": {
        "preferred_term": "execution_telemetry_log",
        "controlled_vocabulary_ref": "urn:predictive-factory:vocab:telemetry",
        "glossary_entry_id": "log_node_run_telemetry"
      },
      "implementation_layer": {
        "nomenclature_convention": "snake_case_contract_and_uppercase_sql_identifiers",
        "data_dictionary_ref": "urn:predictive-factory:dd:log-node-run-telemetry",
        "data_catalog_ref": "urn:predictive-factory:dc:execution-telemetry"
      }
    },
    "scientific_references": [
      {
        "citation_key": "landau2021",
        "authors": "Landau, W. M.",
        "year": 2021,
        "title": "The targets R Package: a Dynamic Make-like Function-Oriented Pipeline Toolkit for Reproducibility and High-Performance Computing",
        "venue_or_doi": "https://doi.org/10.21105/joss.02959"
      }
    ]
  },
  "contract_identity": {
    "contract_id": "019ad420-0000-7000-8000-000000000005",
    "contract_version": "1.0.0",
    "artifact_id": "019ad420-0000-7000-8000-000000000105",
    "artifact_version": "1.0.0",
    "artifact_kind": "execution_environment",
    "created_at": "2026-11-30T01:29:00-03:00",
    "dcat_distribution": {
      "media_type": "application/json",
      "storage_format": "JSON",
      "uri_or_table": "urn:predictive-factory:artifacts:log_node_run_telemetry"
    }
  },
  "governance_dama": {
    "business_and_semantic_metadata": {
      "domain_name": "predictive_analytics",
      "function_family": "Execution Logging",
      "iso11179_data_element_concept": "runtime_telemetry_log_autometric",
      "semantic_description": "Registro estruturado de telemetria de execução produzido pelo pacote R autometric, associado à solicitação da aplicação e à respectiva entrada BibTeX."
    },
    "technical_metadata": {
      "serialization_standard": "JSON Schema Draft 2020-12",
      "encoding": "UTF-8",
      "physical_schema_ref": "urn:predictive-factory:schemas:artifact-contract:log-node-run-telemetry:v1",
      "storage_engine": "R / Oracle / DuckDB"
    },
    "operational_metadata": {
      "pipeline_orchestrator": "targets",
      "node_name": "log_node_run_telemetry",
      "lifecycle_stage_iso5338": "continuous_monitoring"
    }
  },
  "generating_tool": {
    "tool_name": "autometric",
    "tool_ecosystem": "R",
    "tool_version": "runtime",
    "generation_role": "telemetry_generation",
    "citation_extraction_command": "citation(\"autometric\")",
    "bibtex_json": [
      {
        "entry_type": "Manual",
        "citation_key": "autometric",
        "fields": {
          "title": "autometric: Runtime Telemetry for R Workflows",
          "author": "João B. G. de Brito",
          "year": "2026"
        }
      }
    ]
  },
  "artifact_payload_contract": {
    "payload_schema": {
      "$schema": "https://json-schema.org/draft/2020-12/schema",
      "type": "object",
      "required": [
        "timestamp",
        "metrics"
      ],
      "additionalProperties": true,
      "properties": {
        "timestamp": {
          "type": "string",
          "format": "date-time"
        },
        "metrics": {
          "type": "object"
        }
      }
    },
    "payload_location": {
      "mode": "embedded"
    }
  }
}~');

  -- TUNE_MODEL_XGBOOST_BINARY_LOGISTIC
  Incluir(6, 'TUNE_MODEL_XGBOOST_BINARY_LOGISTIC', 'MODEL', 'JSON', 'TABLE', 'JSON', q'~{
  "$schema": "urn:predictive-factory:schemas:artifact-contract:compound:v2",
  "$id": "urn:predictive-factory:schemas:artifact-contract:tune-model-xgboost-binary-logistic:v1",
  "title": "tune_model_xgboost_binary_logistic_contract",
  "description": "Contrato de artefato para os candidatos da otimização bayesiana de hiperparâmetros (rBayesianOptimization 1.2.2) do XGBoost com objetivo binary:logistic, produzidos por TuneModel(), incluindo o nó best com a configuração selecionada.",
  "charset_and_language": {
    "encoding": "UTF-8",
    "document_language": "pt_BR",
    "terminology_language": "en_US",
    "rule": "O documento é codificado em UTF-8 e redigido em pt_BR, mantendo os termos técnicos preferenciais e verbetes do vocabulário em en_US conforme a organização do conhecimento do projeto."
  },
  "naming_convention": {
    "own_keys_case": "snake_case",
    "rule": "Todas as chaves próprias do contrato utilizam snake_case; chaves exigidas por padrões externos mantêm sua grafia literal."
  },
  "editorial_style": {
    "tone": [
      "formal",
      "impersonal",
      "technical",
      "didactic"
    ],
    "rule": "A redação textual e descritiva do contrato e de sua documentação associada mantém registro formal, impessoal, técnico e didático."
  },
  "normative_and_scientific_alignment": {
    "alignment_purpose": "international_standards_and_scientific_literature_alignment",
    "standards_and_specifications": [
      {
        "code": "ISO/IEC 5338:2023",
        "title": "Information technology — Artificial intelligence — AI system life cycle processes",
        "issuer": "ISO/IEC JTC 1/SC 42",
        "domain_role": "ai_and_ml_lifecycle",
        "uri": "https://www.iso.org/standard/81118.html"
      }
    ],
    "knowledge_organization_layers": {
      "conceptual_layer": {
        "bfo_entity_category": "continuant_information_artifact",
        "skos_concept_scheme": "urn:predictive-factory:skos:hyperparameter-tuning",
        "taxonomy_path": [
          "predictive_model",
          "binary_classification",
          "hyperparameter_history"
        ]
      },
      "terminological_layer": {
        "preferred_term": "hyperparameter_tuning_candidate",
        "controlled_vocabulary_ref": "urn:predictive-factory:vocab:xgboost",
        "glossary_entry_id": "tune_model_xgboost_binary_logistic"
      },
      "implementation_layer": {
        "nomenclature_convention": "snake_case_contract_and_uppercase_sql_identifiers",
        "data_dictionary_ref": "urn:predictive-factory:dd:tune-model-xgboost-binary-logistic",
        "data_catalog_ref": "urn:predictive-factory:dc:ml-library-method"
      }
    },
    "scientific_references": [
      {
        "citation_key": "chen2016",
        "authors": "Chen, T.; Guestrin, C.",
        "year": 2016,
        "title": "XGBoost: A Scalable Tree Boosting System",
        "venue_or_doi": "https://doi.org/10.1145/2939672.2939785"
      }
    ]
  },
  "contract_identity": {
    "contract_id": "019ad420-0000-7000-8000-000000000004",
    "contract_version": "1.0.0",
    "artifact_id": "019ad420-0000-7000-8000-000000000104",
    "artifact_version": "1.0.0",
    "artifact_kind": "hyperparameter_history",
    "created_at": "2026-11-30T01:29:00-03:00",
    "dcat_distribution": {
      "media_type": "application/json",
      "storage_format": "JSON",
      "uri_or_table": "urn:predictive-factory:artifacts:tune_model_xgboost_binary_logistic"
    }
  },
  "governance_dama": {
    "business_and_semantic_metadata": {
      "domain_name": "predictive_analytics",
      "function_family": "Hyperparameter Optimization",
      "iso11179_data_element_concept": "xgboost_binary_logistic_hyperparameter_candidates",
      "semantic_description": "Tabela de candidatos avaliados na otimização bayesiana para objective binary:logistic em XGBoost, acompanhada de nó BEST repetindo integralmente a configuração vencedora."
    },
    "technical_metadata": {
      "serialization_standard": "JSON Schema Draft 2020-12",
      "encoding": "UTF-8",
      "physical_schema_ref": "urn:predictive-factory:schemas:artifact-contract:tune-model-xgboost-binary-logistic:v1",
      "storage_engine": "R / Oracle / DuckDB"
    },
    "operational_metadata": {
      "pipeline_orchestrator": "targets",
      "node_name": "tune_model_xgboost_binary_logistic",
      "lifecycle_stage_iso5338": "model_training_and_tuning"
    }
  },
  "generating_tool": {
    "tool_name": "rBayesianOptimization",
    "tool_ecosystem": "R",
    "tool_version": "runtime",
    "generation_role": "model_training",
    "citation_extraction_command": "citation(\"rBayesianOptimization\")",
    "bibtex_json": [
      {
        "entry_type": "Manual",
        "citation_key": "rBayesianOptimization",
        "fields": {
          "title": "rBayesianOptimization: Bayesian Optimization of Hyperparameters",
          "author": "Yachen Yan",
          "year": "2025",
          "url": "https://CRAN.R-project.org/package=rBayesianOptimization"
        }
      }
    ]
  },
  "ml_library_method_references": [
    {
      "id_ml_library_method": 1,
      "method_name": "XGBOOST",
      "method_role": "modeling_algorithm"
    },
    {
      "id_ml_library_method": 7,
      "method_name": "BAYESIAN_OPTIMIZATION",
      "method_role": "optimization_method"
    }
  ],
  "artifact_payload_contract": {
    "payload_schema": {
      "$schema": "https://json-schema.org/draft/2020-12/schema",
      "type": "object",
      "required": [
        "candidates",
        "best"
      ],
      "additionalProperties": false,
      "properties": {
        "candidates": {
          "type": "array",
          "minItems": 1,
          "items": {
            "$ref": "#/$defs/xgboost_binary_logistic_hyperparameters"
          }
        },
        "best": {
          "$ref": "#/$defs/xgboost_binary_logistic_hyperparameters"
        }
      },
      "$defs": {
        "xgboost_binary_logistic_hyperparameters": {
          "type": "object",
          "required": [
            "objective",
            "eta",
            "max_depth",
            "min_child_weight",
            "subsample",
            "colsample_bytree",
            "gamma",
            "lambda",
            "alpha",
            "max_delta_step",
            "scale_pos_weight",
            "nrounds",
            "score"
          ],
          "additionalProperties": false,
          "properties": {
            "candidate_id": {
              "type": "integer",
              "minimum": 1
            },
            "objective": {
              "type": "string",
              "const": "binary:logistic"
            },
            "eta": {
              "type": "number",
              "minimum": 0,
              "maximum": 1
            },
            "max_depth": {
              "type": "integer",
              "minimum": 0
            },
            "min_child_weight": {
              "type": "number",
              "minimum": 0
            },
            "subsample": {
              "type": "number",
              "exclusiveMinimum": 0,
              "maximum": 1
            },
            "colsample_bytree": {
              "type": "number",
              "exclusiveMinimum": 0,
              "maximum": 1
            },
            "colsample_bylevel": {
              "type": "number",
              "exclusiveMinimum": 0,
              "maximum": 1
            },
            "colsample_bynode": {
              "type": "number",
              "exclusiveMinimum": 0,
              "maximum": 1
            },
            "gamma": {
              "type": "number",
              "minimum": 0
            },
            "lambda": {
              "type": "number",
              "minimum": 0
            },
            "alpha": {
              "type": "number",
              "minimum": 0
            },
            "max_delta_step": {
              "type": "number",
              "minimum": 0
            },
            "scale_pos_weight": {
              "type": "number",
              "minimum": 0
            },
            "nrounds": {
              "type": "integer",
              "minimum": 1
            },
            "score": {
              "type": "number"
            }
          }
        }
      }
    },
    "payload_location": {
      "mode": "embedded"
    }
  }
}~');

  -- FIT_MODEL_XGBOOST_BINARY_LOGISTIC
  Incluir(7, 'FIT_MODEL_XGBOOST_BINARY_LOGISTIC', 'MODEL', 'JSON', 'MODEL', 'RAW_COMPRESS', q'~{
  "$schema": "urn:predictive-factory:schemas:artifact-contract:compound:v2",
  "$id": "urn:predictive-factory:schemas:artifact-contract:fit-model-xgboost-binary-logistic:v1",
  "title": "fit_model_xgboost_binary_logistic_contract",
  "description": "Contrato de artefato para o modelo XGBoost ajustado por FitModelXGBoost() e serializado via xgb.save.raw(..., raw_format = \"json\"), gravado em ML_MODEL_ARTIFACT.CONTENT_RAW_COMPRESS (BLOB com compressão SecureFile).",
  "charset_and_language": {
    "encoding": "UTF-8",
    "document_language": "pt_BR",
    "terminology_language": "en_US",
    "rule": "O documento é codificado em UTF-8 e redigido em pt_BR, mantendo os termos técnicos preferenciais e verbetes do vocabulário em en_US conforme a organização do conhecimento do projeto."
  },
  "naming_convention": {
    "own_keys_case": "snake_case",
    "rule": "Todas as chaves próprias do contrato utilizam snake_case; chaves exigidas por padrões externos mantêm sua grafia literal."
  },
  "editorial_style": {
    "tone": [
      "formal",
      "impersonal",
      "technical",
      "didactic"
    ],
    "rule": "A redação textual e descritiva do contrato e de sua documentação associada mantém registro formal, impessoal, técnico e didático."
  },
  "normative_and_scientific_alignment": {
    "alignment_purpose": "international_standards_and_scientific_literature_alignment",
    "standards_and_specifications": [
      {
        "code": "ISO/IEC 23053:2022",
        "title": "Framework for Artificial Intelligence (AI) Systems Using Machine Learning (ML)",
        "issuer": "ISO/IEC JTC 1/SC 42",
        "domain_role": "ai_and_ml_lifecycle",
        "uri": "https://www.iso.org/standard/74438.html"
      }
    ],
    "knowledge_organization_layers": {
      "conceptual_layer": {
        "bfo_entity_category": "continuant_information_artifact",
        "skos_concept_scheme": "urn:predictive-factory:skos:predictive-model",
        "taxonomy_path": [
          "predictive_model",
          "binary_classification",
          "serialized_model_artifact"
        ]
      },
      "terminological_layer": {
        "preferred_term": "predictive_model",
        "controlled_vocabulary_ref": "urn:predictive-factory:vocab:xgboost",
        "glossary_entry_id": "fit_model_xgboost_binary_logistic"
      },
      "implementation_layer": {
        "nomenclature_convention": "snake_case_contract_and_uppercase_sql_identifiers",
        "data_dictionary_ref": "urn:predictive-factory:dd:fit-model-xgboost-binary-logistic",
        "data_catalog_ref": "urn:predictive-factory:dc:ml-library-method"
      }
    },
    "scientific_references": [
      {
        "citation_key": "chen2016",
        "authors": "Chen, T.; Guestrin, C.",
        "year": 2016,
        "title": "XGBoost: A Scalable Tree Boosting System",
        "venue_or_doi": "https://doi.org/10.1145/2939672.2939785"
      }
    ]
  },
  "contract_identity": {
    "contract_id": "019ad420-0000-7000-8000-000000000003",
    "contract_version": "1.0.0",
    "artifact_id": "019ad420-0000-7000-8000-000000000103",
    "artifact_version": "1.0.0",
    "artifact_kind": "predictive_model",
    "created_at": "2026-11-30T01:29:00-03:00",
    "dcat_distribution": {
      "media_type": "application/json",
      "storage_format": "JSON_BLOB",
      "uri_or_table": "ML_MODEL_ARTIFACT.CONTENT_RAW_COMPRESS"
    }
  },
  "governance_dama": {
    "business_and_semantic_metadata": {
      "domain_name": "predictive_analytics",
      "function_family": "Model Publication",
      "iso11179_data_element_concept": "serialized_xgboost_binary_classifier",
      "semantic_description": "Modelo XGBoost treinado, serializado em JSON via xgb.save.raw(..., raw_format = \"json\") e gravado em ML_MODEL_ARTIFACT.CONTENT_RAW_COMPRESS."
    },
    "technical_metadata": {
      "serialization_standard": "XGBoost JSON raw_format",
      "encoding": "UTF-8",
      "physical_schema_ref": "ML_MODEL_ARTIFACT.CONTENT_RAW_COMPRESS",
      "storage_engine": "Oracle Database 19c EE (BLOB)"
    },
    "operational_metadata": {
      "pipeline_orchestrator": "targets",
      "node_name": "fit_model_xgboost_binary_logistic",
      "lifecycle_stage_iso5338": "model_training_and_tuning"
    }
  },
  "generating_tool": {
    "tool_name": "xgboost",
    "tool_ecosystem": "R",
    "tool_version": "runtime",
    "generation_role": "model_training",
    "citation_extraction_command": "citation(\"xgboost\")",
    "bibtex_json": [
      {
        "entry_type": "Manual",
        "citation_key": "xgboost",
        "fields": {
          "title": "xgboost: Extreme Gradient Boosting",
          "author": "Tianqi Chen and Tong He and Michael Benesty and Vadim Khotilovich and Yuan Tang and Hyunsu Cho and Kailong Chen and Rory Mitchell and Ignacio Cano and Tianyi Zhou and Mu Li and Junyuan Xie and Min Lin and Yifeng Geng and Yutian Li and Jiaming Yuan and David Cortes",
          "year": "2026",
          "url": "https://CRAN.R-project.org/package=xgboost"
        }
      }
    ]
  },
  "ml_library_method_references": [
    {
      "id_ml_library_method": 1,
      "method_name": "XGBOOST",
      "method_role": "modeling_algorithm"
    }
  ],
  "artifact_payload_contract": {
    "payload_schema": {
      "$schema": "https://json-schema.org/draft/2020-12/schema",
      "type": "object",
      "required": [
        "table_name",
        "blob_column",
        "raw_format",
        "sha256_raw_bytes"
      ],
      "additionalProperties": false,
      "properties": {
        "table_name": {
          "type": "string",
          "const": "ML_MODEL_ARTIFACT"
        },
        "blob_column": {
          "type": "string",
          "const": "CONTENT_RAW_COMPRESS"
        },
        "blob_data_type": {
          "type": "string",
          "const": "BLOB"
        },
        "raw_format": {
          "type": "string",
          "const": "json"
        },
        "sha256_raw_bytes": {
          "type": "string",
          "pattern": "^[a-f0-9]{64}$"
        },
        "byte_length": {
          "type": "integer",
          "minimum": 1
        }
      }
    },
    "payload_location": {
      "mode": "database_blob",
      "uri_or_column": "ML_MODEL_ARTIFACT.CONTENT_RAW_COMPRESS"
    }
  }
}~');

  -- EVALUATE_MODEL_PERFORMANCE_BINARY
  Incluir(8, 'EVALUATE_MODEL_PERFORMANCE_BINARY', 'MODEL', 'JSON', 'TABLE', 'JSON', q'~{
  "$schema": "urn:predictive-factory:schemas:artifact-contract:compound:v2",
  "$id": "urn:predictive-factory:schemas:artifact-contract:evaluate-model-performance-binary:v1",
  "title": "evaluate_model_performance_binary_contract",
  "description": "Contrato de artefato para as métricas de desempenho em classificação binária (PR_AUC, ROC_AUC, SENSITIVITY, SPECIFICITY e ACCURACY) com limiar 0.5, produzidas por EvaluateModel() com yardstick 1.1.3.",
  "charset_and_language": {
    "encoding": "UTF-8",
    "document_language": "pt_BR",
    "terminology_language": "en_US",
    "rule": "O documento é codificado em UTF-8 e redigido em pt_BR, mantendo os termos técnicos preferenciais e verbetes do vocabulário em en_US conforme a organização do conhecimento do projeto."
  },
  "naming_convention": {
    "own_keys_case": "snake_case",
    "rule": "Todas as chaves próprias do contrato utilizam snake_case; chaves exigidas por padrões externos mantêm sua grafia literal."
  },
  "editorial_style": {
    "tone": [
      "formal",
      "impersonal",
      "technical",
      "didactic"
    ],
    "rule": "A redação textual e descritiva do contrato e de sua documentação associada mantém registro formal, impessoal, técnico e didático."
  },
  "normative_and_scientific_alignment": {
    "alignment_purpose": "international_standards_and_scientific_literature_alignment",
    "standards_and_specifications": [
      {
        "code": "ISO/IEC 11179-3:2023",
        "title": "Information technology — Metadata registries (MDR) — Part 3: Metamodel for registry common facilities",
        "issuer": "ISO/IEC JTC 1/SC 32",
        "domain_role": "metadata_registry_and_naming",
        "uri": "https://www.iso.org/standard/78915.html"
      },
      {
        "code": "ISO/IEC 23053:2022",
        "title": "Framework for Artificial Intelligence (AI) Systems Using Machine Learning (ML)",
        "issuer": "ISO/IEC JTC 1/SC 42",
        "domain_role": "ai_and_ml_lifecycle",
        "uri": "https://www.iso.org/standard/74438.html"
      }
    ],
    "knowledge_organization_layers": {
      "conceptual_layer": {
        "bfo_entity_category": "continuant_information_artifact",
        "skos_concept_scheme": "urn:predictive-factory:skos:model-evaluation",
        "taxonomy_path": [
          "predictive_model",
          "binary_classification",
          "performance_evaluation"
        ]
      },
      "terminological_layer": {
        "preferred_term": "binary_classification_performance_metric",
        "controlled_vocabulary_ref": "urn:predictive-factory:vocab:ml-metrics",
        "glossary_entry_id": "evaluate_model_performance_binary"
      },
      "implementation_layer": {
        "nomenclature_convention": "snake_case_contract_and_uppercase_sql_identifiers",
        "data_dictionary_ref": "urn:predictive-factory:dd:evaluate-model-performance-binary",
        "data_catalog_ref": "urn:predictive-factory:dc:ml-library-method"
      }
    },
    "scientific_references": [
      {
        "citation_key": "brito2024",
        "authors": "Brito, J. B. G. et al.",
        "year": 2024,
        "title": "A Framework to Improve Churn Prediction Performance in Retail Banking",
        "venue_or_doi": "https://doi.org/10.1186/s40854-023-00558-3"
      }
    ]
  },
  "contract_identity": {
    "contract_id": "019ad420-0000-7000-8000-000000000001",
    "contract_version": "1.0.0",
    "artifact_id": "019ad420-0000-7000-8000-000000000101",
    "artifact_version": "1.0.0",
    "artifact_kind": "performance_evaluation",
    "created_at": "2026-11-30T01:29:00-03:00",
    "dcat_distribution": {
      "media_type": "application/json",
      "storage_format": "JSON",
      "uri_or_table": "urn:predictive-factory:artifacts:evaluate_model_performance_binary"
    }
  },
  "governance_dama": {
    "business_and_semantic_metadata": {
      "domain_name": "predictive_analytics",
      "function_family": "Model Evaluation",
      "iso11179_data_element_concept": "binary_classification_evaluation_metric",
      "semantic_description": "Avaliação de desempenho preditivo em classificação binária, produzida por EvaluateModel(), com as métricas PR_AUC, ROC_AUC, SENSITIVITY, SPECIFICITY e ACCURACY registradas em ML_LIBRARY_METHOD (IDs 2 a 6) e limiar de classificação igual a 0.5."
    },
    "technical_metadata": {
      "serialization_standard": "JSON Schema Draft 2020-12",
      "encoding": "UTF-8",
      "physical_schema_ref": "urn:predictive-factory:schemas:artifact-contract:evaluate-model-performance-binary:v1",
      "storage_engine": "R / Oracle / DuckDB"
    },
    "operational_metadata": {
      "pipeline_orchestrator": "targets",
      "node_name": "evaluate_model_performance_binary",
      "lifecycle_stage_iso5338": "model_verification_and_validation"
    }
  },
  "generating_tool": {
    "tool_name": "yardstick",
    "tool_ecosystem": "R",
    "tool_version": "runtime",
    "generation_role": "model_evaluation",
    "citation_extraction_command": "citation(\"yardstick\")",
    "bibtex_json": [
      {
        "entry_type": "Manual",
        "citation_key": "yardstick",
        "fields": {
          "title": "yardstick: Tidy Characterizations of Model Performance",
          "author": "Max Kuhn and Davis Vaughan and Emil Hvitfeldt",
          "url": "https://CRAN.R-project.org/package=yardstick"
        }
      }
    ]
  },
  "ml_library_method_references": [
    {
      "id_ml_library_method": 2,
      "method_name": "PR_AUC",
      "method_role": "performance_metric"
    },
    {
      "id_ml_library_method": 3,
      "method_name": "ROC_AUC",
      "method_role": "performance_metric"
    },
    {
      "id_ml_library_method": 4,
      "method_name": "SENSITIVITY",
      "method_role": "performance_metric"
    },
    {
      "id_ml_library_method": 5,
      "method_name": "SPECIFICITY",
      "method_role": "performance_metric"
    },
    {
      "id_ml_library_method": 6,
      "method_name": "ACCURACY",
      "method_role": "performance_metric"
    }
  ],
  "artifact_payload_contract": {
    "payload_schema": {
      "$schema": "https://json-schema.org/draft/2020-12/schema",
      "type": "object",
      "required": [
        "threshold",
        "metrics"
      ],
      "additionalProperties": false,
      "properties": {
        "threshold": {
          "type": "number",
          "const": 0.5
        },
        "metrics": {
          "type": "array",
          "minItems": 5,
          "maxItems": 5,
          "items": {
            "type": "object",
            "required": [
              "id_ml_library_method",
              "metric_description",
              "metric_value"
            ],
            "additionalProperties": false,
            "properties": {
              "id_ml_library_method": {
                "type": "integer",
                "enum": [
                  2,
                  3,
                  4,
                  5,
                  6
                ]
              },
              "metric_description": {
                "type": "string",
                "enum": [
                  "PR_AUC",
                  "ROC_AUC",
                  "SENSITIVITY",
                  "SPECIFICITY",
                  "ACCURACY"
                ]
              },
              "metric_value": {
                "type": "number",
                "minimum": 0,
                "maximum": 1
              }
            }
          }
        }
      }
    },
    "payload_location": {
      "mode": "embedded"
    }
  }
}~');

  -- EVALUATE_MODEL_FEATURE_IMPORTANCE_XGBOOST
  Incluir(9, 'EVALUATE_MODEL_FEATURE_IMPORTANCE_XGBOOST', 'EXPLAIN', 'JSON', 'TABLE', 'JSON', q'~{
  "$schema": "urn:predictive-factory:schemas:artifact-contract:compound:v2",
  "$id": "urn:predictive-factory:schemas:artifact-contract:evaluate-model-feature-importance-xgboost:v1",
  "title": "evaluate_model_feature_importance_xgboost_contract",
  "description": "Contrato de artefato para a importância das features do modelo XGBoost (gain, cover e frequency), produzida por EvaluateModel() via xgb.importance().",
  "charset_and_language": {
    "encoding": "UTF-8",
    "document_language": "pt_BR",
    "terminology_language": "en_US",
    "rule": "O documento é codificado em UTF-8 e redigido em pt_BR, mantendo os termos técnicos preferenciais e verbetes do vocabulário em en_US conforme a organização do conhecimento do projeto."
  },
  "naming_convention": {
    "own_keys_case": "snake_case",
    "rule": "Todas as chaves próprias do contrato utilizam snake_case; chaves exigidas por padrões externos mantêm sua grafia literal."
  },
  "editorial_style": {
    "tone": [
      "formal",
      "impersonal",
      "technical",
      "didactic"
    ],
    "rule": "A redação textual e descritiva do contrato e de sua documentação associada mantém registro formal, impessoal, técnico e didático."
  },
  "normative_and_scientific_alignment": {
    "alignment_purpose": "international_standards_and_scientific_literature_alignment",
    "standards_and_specifications": [
      {
        "code": "ISO/IEC 22989:2022",
        "title": "Information technology — Artificial intelligence — Concepts and terminology",
        "issuer": "ISO/IEC JTC 1/SC 42",
        "domain_role": "terminology_and_concepts",
        "uri": "https://www.iso.org/standard/74296.html"
      }
    ],
    "knowledge_organization_layers": {
      "conceptual_layer": {
        "bfo_entity_category": "continuant_information_artifact",
        "skos_concept_scheme": "urn:predictive-factory:skos:model-interpretability",
        "taxonomy_path": [
          "predictive_model",
          "model_interpretation",
          "feature_importance"
        ]
      },
      "terminological_layer": {
        "preferred_term": "feature_importance",
        "controlled_vocabulary_ref": "urn:predictive-factory:vocab:xgboost",
        "glossary_entry_id": "evaluate_model_feature_importance_xgboost"
      },
      "implementation_layer": {
        "nomenclature_convention": "snake_case_contract_and_uppercase_sql_identifiers",
        "data_dictionary_ref": "urn:predictive-factory:dd:evaluate-model-feature-importance-xgboost",
        "data_catalog_ref": "urn:predictive-factory:dc:ml-library-method"
      }
    },
    "scientific_references": [
      {
        "citation_key": "chen2016",
        "authors": "Chen, T.; Guestrin, C.",
        "year": 2016,
        "title": "XGBoost: A Scalable Tree Boosting System",
        "venue_or_doi": "https://doi.org/10.1145/2939672.2939785"
      }
    ]
  },
  "contract_identity": {
    "contract_id": "019ad420-0000-7000-8000-000000000002",
    "contract_version": "1.0.0",
    "artifact_id": "019ad420-0000-7000-8000-000000000102",
    "artifact_version": "1.0.0",
    "artifact_kind": "performance_evaluation",
    "created_at": "2026-11-30T01:29:00-03:00",
    "dcat_distribution": {
      "media_type": "application/json",
      "storage_format": "JSON",
      "uri_or_table": "urn:predictive-factory:artifacts:evaluate_model_feature_importance_xgboost"
    }
  },
  "governance_dama": {
    "business_and_semantic_metadata": {
      "domain_name": "predictive_analytics",
      "function_family": "Model Evaluation",
      "iso11179_data_element_concept": "xgboost_feature_importance_metrics",
      "semantic_description": "Importância relativa das features em árvores ajustadas no XGBoost, expressa por gain, frequency e cover."
    },
    "technical_metadata": {
      "serialization_standard": "JSON Schema Draft 2020-12",
      "encoding": "UTF-8",
      "physical_schema_ref": "urn:predictive-factory:schemas:artifact-contract:evaluate-model-feature-importance-xgboost:v1",
      "storage_engine": "R / Oracle / DuckDB"
    },
    "operational_metadata": {
      "pipeline_orchestrator": "targets",
      "node_name": "evaluate_model_feature_importance_xgboost",
      "lifecycle_stage_iso5338": "model_verification_and_validation"
    }
  },
  "generating_tool": {
    "tool_name": "xgboost",
    "tool_ecosystem": "R",
    "tool_version": "runtime",
    "generation_role": "model_evaluation",
    "citation_extraction_command": "citation(\"xgboost\")",
    "bibtex_json": [
      {
        "entry_type": "Manual",
        "citation_key": "xgboost",
        "fields": {
          "title": "xgboost: Extreme Gradient Boosting",
          "author": "Tianqi Chen and Tong He and Michael Benesty and Vadim Khotilovich and Yuan Tang and Hyunsu Cho and Kailong Chen and Rory Mitchell and Ignacio Cano and Tianyi Zhou and Mu Li and Junyuan Xie and Min Lin and Yifeng Geng and Yutian Li and Jiaming Yuan and David Cortes",
          "year": "2026",
          "url": "https://CRAN.R-project.org/package=xgboost"
        }
      }
    ]
  },
  "ml_library_method_references": [
    {
      "id_ml_library_method": 1,
      "method_name": "XGBOOST",
      "method_role": "modeling_algorithm"
    }
  ],
  "artifact_payload_contract": {
    "payload_schema": {
      "$schema": "https://json-schema.org/draft/2020-12/schema",
      "type": "array",
      "items": {
        "type": "object",
        "required": [
          "feature",
          "gain",
          "frequency",
          "cover"
        ],
        "additionalProperties": false,
        "properties": {
          "feature": {
            "type": "string",
            "minLength": 1
          },
          "gain": {
            "type": "number"
          },
          "frequency": {
            "type": "number",
            "minimum": 0
          },
          "cover": {
            "type": "number",
            "minimum": 0
          }
        }
      }
    },
    "payload_location": {
      "mode": "embedded"
    }
  }
}~');

  -- SELECT_FEATURES_FILTER
  Incluir(10, 'SELECT_FEATURES_FILTER', 'MODEL', 'JSON', 'TABLE', 'JSON', q'~{
  "$schema": "urn:predictive-factory:schemas:artifact-contract:compound:v2",
  "$id": "urn:predictive-factory:schemas:artifact-contract:select-features-filter:v1",
  "title": "select_features_filter_contract",
  "description": "Contrato de artefato do resultado da feature selection por filtros: listas de features numéricas e categorias mantidas, limiares dos filtros e SQL de projeção com one-hot encoding, gerado por SelectFeatures() e reaplicado na predição por PrepareDataPredict().",
  "charset_and_language": {
    "encoding": "UTF-8",
    "document_language": "pt_BR",
    "terminology_language": "en_US",
    "rule": "O documento é codificado em UTF-8 e redigido em pt_BR, mantendo os termos técnicos preferenciais e verbetes do vocabulário em en_US conforme a organização do conhecimento do projeto."
  },
  "naming_convention": {
    "own_keys_case": "snake_case",
    "rule": "Todas as chaves próprias do contrato utilizam snake_case; chaves exigidas por padrões externos mantêm sua grafia literal."
  },
  "editorial_style": {
    "tone": [
      "formal",
      "impersonal",
      "technical",
      "didactic"
    ],
    "rule": "A redação textual e descritiva do contrato e de sua documentação associada mantém registro formal, impessoal, técnico e didático."
  },
  "normative_and_scientific_alignment": {
    "alignment_purpose": "international_standards_and_scientific_literature_alignment",
    "standards_and_specifications": [
      {
        "code": "ISO/IEC 11179-3:2023",
        "title": "Information technology — Metadata registries (MDR) — Part 3: Metamodel for registry common facilities",
        "issuer": "ISO/IEC JTC 1/SC 32",
        "domain_role": "metadata_registry_and_naming",
        "uri": "https://www.iso.org/standard/78915.html"
      },
      {
        "code": "ISO/IEC 23053:2022",
        "title": "Framework for Artificial Intelligence (AI) Systems Using Machine Learning (ML)",
        "issuer": "ISO/IEC JTC 1/SC 42",
        "domain_role": "ai_and_ml_lifecycle",
        "uri": "https://www.iso.org/standard/74438.html"
      }
    ],
    "knowledge_organization_layers": {
      "conceptual_layer": {
        "bfo_entity_category": "continuant_information_artifact",
        "skos_concept_scheme": "urn:predictive-factory:skos:feature-selection",
        "taxonomy_path": [
          "predictive_model",
          "binary_classification",
          "feature_selection"
        ]
      },
      "terminological_layer": {
        "preferred_term": "filter_feature_selection",
        "controlled_vocabulary_ref": "urn:predictive-factory:vocab:feature-selection",
        "glossary_entry_id": "select_features_filter"
      },
      "implementation_layer": {
        "nomenclature_convention": "snake_case_contract_and_uppercase_sql_identifiers",
        "data_dictionary_ref": "urn:predictive-factory:dd:select-features-filter",
        "data_catalog_ref": "urn:predictive-factory:dc:ml-library-method"
      }
    },
    "scientific_references": [
      {
        "citation_key": "brito2024",
        "authors": "Brito, J. B. G. et al.",
        "year": 2024,
        "title": "A Framework to Improve Churn Prediction Performance in Retail Banking",
        "venue_or_doi": "https://doi.org/10.1186/s40854-023-00558-3"
      },
      {
        "citation_key": "guyon2003",
        "authors": "Guyon, I.; Elisseeff, A.",
        "year": 2003,
        "title": "An Introduction to Variable and Feature Selection",
        "venue_or_doi": "https://www.jmlr.org/papers/v3/guyon03a.html"
      },
      {
        "citation_key": "kuhn2019",
        "authors": "Kuhn, M.; Johnson, K.",
        "year": 2019,
        "title": "Feature Engineering and Selection: A Practical Approach for Predictive Models",
        "venue_or_doi": "https://www.feat.engineering/"
      }
    ]
  },
  "contract_identity": {
    "contract_id": "019ad420-0000-7000-8000-000000000010",
    "contract_version": "1.0.0",
    "artifact_id": "019ad420-0000-7000-8000-000000000110",
    "artifact_version": "1.0.0",
    "artifact_kind": "feature_selection",
    "created_at": "2026-11-30T01:29:00-03:00",
    "dcat_distribution": {
      "media_type": "application/json",
      "storage_format": "JSON",
      "uri_or_table": "urn:predictive-factory:artifacts:select_features_filter"
    }
  },
  "governance_dama": {
    "business_and_semantic_metadata": {
      "domain_name": "predictive_analytics",
      "function_family": "Feature Selection",
      "iso11179_data_element_concept": "selected_feature_list",
      "semantic_description": "Resultado de SelectFeatures() sobre o treino (SPLIT_ROLE = 'TRAIN') de im.DATA_MODEL: features numéricas e categorias mantidas pelos filtros ZERO_VARIANCE_FILTER e NEAR_ZERO_VARIANCE_FILTER (em SQL no DuckDB) e CORRELATION_FILTER (no R), os limiares usados e o SQL de projeção com o one-hot encoding, reaplicado por PrepareDataPredict() na predição."
    },
    "technical_metadata": {
      "serialization_standard": "JSON Schema Draft 2020-12",
      "encoding": "UTF-8",
      "physical_schema_ref": "urn:predictive-factory:schemas:artifact-contract:select-features-filter:v1",
      "storage_engine": "R / Oracle / DuckDB"
    },
    "operational_metadata": {
      "pipeline_orchestrator": "targets",
      "node_name": "select_features_filter",
      "lifecycle_stage_iso5338": "feature_engineering"
    }
  },
  "generating_tool": {
    "tool_name": "sbyops",
    "tool_ecosystem": "R",
    "tool_version": "runtime",
    "generation_role": "feature_generation",
    "citation_extraction_command": "citation(\"sbyops\")",
    "bibtex_json": [
      {
        "entry_type": "Manual",
        "citation_key": "sbyops",
        "fields": {
          "title": "sbyops: operações numéricas de alto desempenho do projeto",
          "author": "João Batista Gonçalves de Brito"
        }
      }
    ]
  },
  "ml_library_method_references": [
    {
      "id_ml_library_method": 8,
      "method_name": "ZERO_VARIANCE_FILTER",
      "method_role": "feature_selection"
    },
    {
      "id_ml_library_method": 9,
      "method_name": "NEAR_ZERO_VARIANCE_FILTER",
      "method_role": "feature_selection"
    },
    {
      "id_ml_library_method": 10,
      "method_name": "CORRELATION_FILTER",
      "method_role": "feature_selection"
    }
  ],
  "artifact_payload_contract": {
    "payload_schema": {
      "$schema": "https://json-schema.org/draft/2020-12/schema",
      "type": "object",
      "required": [
        "numeric_features",
        "categorical_features",
        "filters",
        "projection_sql",
        "feature_count"
      ],
      "additionalProperties": false,
      "properties": {
        "numeric_features": {
          "description": "Features numéricas e lógicas mantidas, na ordem da matriz do modelo.",
          "type": "array",
          "uniqueItems": true,
          "items": {
            "type": "string"
          }
        },
        "categorical_features": {
          "description": "Features categóricas mantidas e suas categorias, fixadas no treino; cada categoria vira uma coluna 0/1 <FEATURE>_<CATEGORIA>.",
          "type": "object",
          "additionalProperties": {
            "type": "array",
            "minItems": 1,
            "uniqueItems": true,
            "items": {
              "type": "string"
            }
          }
        },
        "filters": {
          "type": "array",
          "minItems": 3,
          "items": {
            "type": "object",
            "required": [
              "id_ml_library_method",
              "method_name",
              "threshold",
              "removed"
            ],
            "additionalProperties": false,
            "properties": {
              "id_ml_library_method": {
                "type": "integer",
                "enum": [
                  8,
                  9,
                  10
                ],
                "description": "Identificador do método em ML_LIBRARY_METHOD."
              },
              "method_name": {
                "type": "string",
                "enum": [
                  "ZERO_VARIANCE_FILTER",
                  "NEAR_ZERO_VARIANCE_FILTER",
                  "CORRELATION_FILTER"
                ]
              },
              "threshold": {
                "type": [
                  "number",
                  "null"
                ],
                "description": "Limiar do filtro (frequência da moda ou correlação absoluta); nulo para variância zero."
              },
              "removed": {
                "type": "array",
                "items": {
                  "type": "string"
                },
                "description": "Features ou categorias removidas pelo filtro."
              }
            }
          }
        },
        "projection_sql": {
          "type": "string",
          "minLength": 1,
          "description": "SELECT aplicado a im.DATA_MODEL ou à base de predição, com imputação, colunas mantidas e one-hot (CASE WHEN por categoria)."
        },
        "feature_count": {
          "type": "integer",
          "minimum": 1,
          "description": "Número de colunas da matriz do modelo após o one-hot."
        }
      }
    },
    "payload_location": {
      "mode": "embedded"
    }
  }
}~');

  -- GENERATE_FEATURE_LINEAGE
  Incluir(11, 'GENERATE_FEATURE_LINEAGE', 'FEATURE', 'JSON', 'DOCUMENT', 'JSON', q'~{
  "$schema": "urn:predictive-factory:schemas:artifact-contract:compound:v2",
  "$id": "urn:predictive-factory:schemas:artifact-contract:generate-feature-lineage:v2",
  "title": "generate_feature_lineage_contract",
  "description": "Contrato de artefato da lineage de features gerada pelas funções GenerateFeatureLineage_*: lista ordenada de etapas (steps), uma por CTAS executado por DbCreateTableMemoryFromQuery(), com a query renderizada, os parâmetros do template PL/SQL, o diagnóstico de execução no Oracle Database (plano, estatísticas do cursor, operações, ambiente do otimizador) e a descrição da tabela criada (atributos, colunas, segmentos e população In-Memory), persistida em ML_FEATURE_LINEAGE.LINEAGE_CONTENT (BLOB JSON).",
  "charset_and_language": {
    "encoding": "UTF-8",
    "document_language": "pt_BR",
    "terminology_language": "en_US",
    "rule": "O documento é codificado em UTF-8 e redigido em pt_BR, mantendo os termos técnicos preferenciais e verbetes do vocabulário em en_US conforme a organização do conhecimento do projeto."
  },
  "naming_convention": {
    "own_keys_case": "snake_case",
    "rule": "Todas as chaves próprias do contrato utilizam snake_case; chaves exigidas por padrões externos mantêm sua grafia literal."
  },
  "editorial_style": {
    "tone": [
      "formal",
      "impersonal",
      "technical",
      "didactic"
    ],
    "rule": "A redação textual e descritiva do contrato e de sua documentação associada mantém registro formal, impessoal, técnico e didático."
  },
  "normative_and_scientific_alignment": {
    "alignment_purpose": "international_standards_and_scientific_literature_alignment",
    "standards_and_specifications": [
      {
        "code": "OpenLineage 2-0-2",
        "title": "OpenLineage Specification",
        "issuer": "LF AI & Data Foundation",
        "domain_role": "runtime_and_column_lineage",
        "uri": "https://openlineage.io/spec/2-0-2/OpenLineage.json"
      },
      {
        "code": "ISO/IEC 5259-1:2024",
        "title": "Artificial intelligence — Data quality for analytics and machine learning (ML) — Part 1: Overview, terminology, and examples",
        "issuer": "ISO/IEC JTC 1/SC 42",
        "domain_role": "data_quality_for_ml",
        "uri": "https://www.iso.org/standard/81088.html"
      }
    ],
    "knowledge_organization_layers": {
      "conceptual_layer": {
        "bfo_entity_category": "continuant_information_artifact",
        "skos_concept_scheme": "urn:predictive-factory:skos:feature-lineage",
        "taxonomy_path": [
          "feature_store",
          "feature_lineage",
          "execution_diagnostic"
        ]
      },
      "terminological_layer": {
        "preferred_term": "feature_lineage",
        "controlled_vocabulary_ref": "urn:predictive-factory:vocab:feature-lineage",
        "glossary_entry_id": "lineage"
      },
      "implementation_layer": {
        "nomenclature_convention": "snake_case_contract_and_uppercase_sql_identifiers",
        "data_dictionary_ref": "urn:predictive-factory:dd:generate-feature-lineage",
        "data_catalog_ref": "urn:predictive-factory:dc:feature-store"
      }
    },
    "scientific_references": [
      {
        "citation_key": "brito2024",
        "authors": "Brito, J. B. G. et al.",
        "year": 2024,
        "title": "A framework to improve churn prediction performance in retail banking",
        "venue_or_doi": "https://doi.org/10.1186/s40854-023-00558-3"
      }
    ]
  },
  "contract_identity": {
    "contract_id": "019ad420-0000-7000-8000-000000000011",
    "contract_version": "1.0.0",
    "artifact_id": "019ad420-0000-7000-8000-000000000111",
    "artifact_version": "1.0.0",
    "artifact_kind": "feature_lineage",
    "created_at": "2026-12-01T07:30:00-03:00",
    "dcat_distribution": {
      "media_type": "application/json",
      "storage_format": "JSON_BLOB",
      "uri_or_table": "ML_FEATURE_LINEAGE.LINEAGE_CONTENT"
    }
  },
  "governance_dama": {
    "business_and_semantic_metadata": {
      "domain_name": "predictive_analytics",
      "function_family": "Feature Engineering",
      "iso11179_data_element_concept": "feature_lineage_execution_record",
      "semantic_description": "Registro da lineage de uma tabela de features do Oracle Database: as etapas de CTAS que a produziram, cada uma com a query geradora, os parâmetros do template e o diagnóstico de execução, obtidos sem Diagnostics Pack ou Tuning Pack."
    },
    "technical_metadata": {
      "serialization_standard": "JSON Schema Draft 2020-12",
      "encoding": "UTF-8",
      "physical_schema_ref": "ML_FEATURE_LINEAGE.LINEAGE_CONTENT",
      "storage_engine": "Oracle Database 19c EE (BLOB) / DuckDB"
    },
    "operational_metadata": {
      "pipeline_orchestrator": "targets",
      "node_name": "generate_feature_lineage",
      "lifecycle_stage_iso5338": "feature_engineering"
    }
  },
  "generating_tool": {
    "tool_name": "Oracle Database",
    "tool_ecosystem": "SQL",
    "tool_version": "runtime",
    "generation_role": "feature_generation"
  },
  "artifact_payload_contract": {
    "payload_schema": {
      "$schema": "https://json-schema.org/draft/2020-12/schema",
      "type": "object",
      "required": [
        "steps"
      ],
      "additionalProperties": false,
      "properties": {
        "steps": {
          "description": "Etapas de CTAS da lineage, na ordem de execução; a última cria a tabela final da lineage.",
          "type": "array",
          "minItems": 1,
          "items": {
            "$ref": "#/$defs/ctas_step"
          }
        }
      },
      "$defs": {
        "node_script": {
          "type": "object",
          "required": [
            "sql_script",
            "sql_sha256"
          ],
          "additionalProperties": false,
          "properties": {
            "sql_script": {
              "description": "Texto SQL executado.",
              "type": "string",
              "minLength": 1
            },
            "sql_sha256": {
              "description": "Resumo SHA-256 de sql_script.",
              "type": "string",
              "pattern": "^[a-f0-9]{64}$"
            }
          }
        },
        "ctas_step": {
          "type": "object",
          "required": [
            "tag_id",
            "collected_at",
            "sql_id",
            "child_number",
            "query",
            "node_scripts",
            "execution_plan",
            "cursor_statistics",
            "plan_operations",
            "optimizer_environment",
            "table_attributes",
            "table_columns",
            "table_segments",
            "inmemory_segments"
          ],
          "additionalProperties": false,
          "properties": {
            "tag_id": {
              "description": "Tag única da execução no hint QB_NAME do CTAS: CTAS_ seguido de 8 caracteres de um UUID.",
              "type": "string",
              "pattern": "^CTAS_[A-Z0-9]{8}$"
            },
            "collected_at": {
              "description": "Instante da coleta do diagnóstico, registrado pelo orquestrador ao final das consultas.",
              "type": "string",
              "format": "date-time"
            },
            "sql_id": {
              "description": "SQL_ID do cursor do CTAS em V$SQL, copiado de cursor_statistics.",
              "type": "string",
              "pattern": "^[0-9a-z]{13}$"
            },
            "child_number": {
              "description": "Número do cursor filho do CTAS em V$SQL, copiado de cursor_statistics.",
              "type": "integer",
              "minimum": 0
            },
            "query": {
              "description": "Query geradora das features e parâmetros usados na renderização do template PL/SQL.",
              "type": "object",
              "required": [
                "query_text",
                "query_sha256",
                "template_parameters"
              ],
              "additionalProperties": false,
              "properties": {
                "query_text": {
                  "description": "SQL renderizado no R (conteúdo de {{tag_query_content}}), idêntico entre meses porque as datas entram como variáveis do bloco PL/SQL.",
                  "type": "string",
                  "minLength": 1
                },
                "query_sha256": {
                  "description": "Resumo SHA-256 de query_text.",
                  "type": "string",
                  "pattern": "^[a-f0-9]{64}$"
                },
                "template_parameters": {
                  "description": "Parâmetros do template PL/SQL: table_name, parallel_degree, partition_clause e bind_variables (declarações das variáveis do bloco).",
                  "type": "object",
                  "required": [
                    "table_name"
                  ],
                  "additionalProperties": {
                    "type": "string"
                  },
                  "properties": {
                    "table_name": {
                      "type": "string",
                      "minLength": 1
                    }
                  }
                }
              }
            },
            "node_scripts": {
              "description": "Script SQL executado para gerar cada nó do diagnóstico, após a substituição dos placeholders, com o respectivo resumo SHA-256.",
              "type": "object",
              "required": [
                "execution_plan",
                "cursor_statistics",
                "plan_operations",
                "optimizer_environment",
                "table_attributes",
                "table_columns",
                "table_segments",
                "inmemory_segments"
              ],
              "additionalProperties": false,
              "properties": {
                "execution_plan": {
                  "$ref": "#/$defs/node_script"
                },
                "cursor_statistics": {
                  "$ref": "#/$defs/node_script"
                },
                "plan_operations": {
                  "$ref": "#/$defs/node_script"
                },
                "optimizer_environment": {
                  "$ref": "#/$defs/node_script"
                },
                "table_attributes": {
                  "$ref": "#/$defs/node_script"
                },
                "table_columns": {
                  "$ref": "#/$defs/node_script"
                },
                "table_segments": {
                  "$ref": "#/$defs/node_script"
                },
                "inmemory_segments": {
                  "$ref": "#/$defs/node_script"
                }
              }
            },
            "execution_plan": {
              "description": "Saída de DBMS_XPLAN.DISPLAY_CURSOR no formato ADVANCED ALLSTATS +ADAPTIVE +HINT_REPORT, uma linha por item.",
              "type": "array",
              "minItems": 1,
              "items": {
                "type": "string"
              }
            },
            "cursor_statistics": {
              "description": "Linha do cursor mais recente com a tag em V$SQL; chaves com os nomes das colunas da view.",
              "type": "object",
              "required": [
                "SQL_ID",
                "ELAPSED_TIME",
                "CPU_TIME",
                "ROWS_PROCESSED"
              ],
              "additionalProperties": true
            },
            "plan_operations": {
              "description": "Linhas de V$SQL_PLAN_STATISTICS_ALL do cursor, ordenadas por ID.",
              "type": "array",
              "minItems": 1,
              "items": {
                "type": "object",
                "required": [
                  "ID",
                  "OPERATION"
                ],
                "additionalProperties": true
              }
            },
            "optimizer_environment": {
              "description": "Parâmetros do otimizador em V$SQL_OPTIMIZER_ENV no momento do parse.",
              "type": "array",
              "items": {
                "type": "object",
                "required": [
                  "NAME",
                  "VALUE",
                  "ISDEFAULT"
                ],
                "additionalProperties": false,
                "properties": {
                  "NAME": {
                    "type": "string"
                  },
                  "VALUE": {
                    "type": [
                      "string",
                      "null"
                    ]
                  },
                  "ISDEFAULT": {
                    "type": "string"
                  }
                }
              }
            },
            "table_attributes": {
              "description": "Linha da tabela criada em USER_TABLES, acrescida de OWNER, CREATED e LAST_DDL_TIME.",
              "type": "object",
              "required": [
                "OWNER",
                "TABLE_NAME"
              ],
              "additionalProperties": true
            },
            "table_columns": {
              "description": "Colunas da tabela criada em USER_TAB_COLUMNS, ordenadas por COLUMN_ID.",
              "type": "array",
              "minItems": 1,
              "items": {
                "type": "object",
                "required": [
                  "COLUMN_ID",
                  "COLUMN_NAME",
                  "DATA_TYPE"
                ],
                "additionalProperties": false,
                "properties": {
                  "COLUMN_ID": {
                    "type": "integer",
                    "minimum": 1
                  },
                  "COLUMN_NAME": {
                    "type": "string"
                  },
                  "DATA_TYPE": {
                    "type": "string"
                  },
                  "DATA_LENGTH": {
                    "type": [
                      "integer",
                      "null"
                    ]
                  },
                  "CHAR_LENGTH": {
                    "type": [
                      "integer",
                      "null"
                    ]
                  },
                  "DATA_PRECISION": {
                    "type": [
                      "integer",
                      "null"
                    ]
                  },
                  "DATA_SCALE": {
                    "type": [
                      "integer",
                      "null"
                    ]
                  },
                  "NULLABLE": {
                    "type": "string",
                    "enum": [
                      "Y",
                      "N"
                    ]
                  }
                }
              }
            },
            "table_segments": {
              "description": "Segmentos da tabela criada em USER_SEGMENTS (um por partição ou subpartição).",
              "type": "array",
              "minItems": 1,
              "items": {
                "type": "object",
                "required": [
                  "SEGMENT_NAME",
                  "BYTES"
                ],
                "additionalProperties": true
              }
            },
            "inmemory_segments": {
              "description": "Segmentos em V$IM_SEGMENTS; nulo quando a população In-Memory ainda não iniciou.",
              "type": [
                "array",
                "null"
              ],
              "items": {
                "type": "object",
                "required": [
                  "SEGMENT_NAME",
                  "POPULATE_STATUS"
                ],
                "additionalProperties": true
              }
            }
          }
        }
      }
    },
    "payload_location": {
      "mode": "database_blob",
      "uri_or_column": "ML_FEATURE_LINEAGE.LINEAGE_CONTENT"
    }
  }
}~');

  -- Efetivacao da carga
  COMMIT;
END;
/

-- Fim
