/*
#' @title Criação da tabela ML_FEATURE_LINEAGE
#'
#' @description
#' Cria o registro das linhagens de features de cada geração: o contrato JSON e o script
#' de geração produzidos por cada função `GenerateFeatureLineage_*`.
#'
#' @details
#' `LINEAGE_NAME` corresponde ao sufixo da função de geração (ex.: `IM_ML_RFM` para
#' `GenerateFeatureLineage_IM_ML_RFM()`).
#'
#' Etapas:
#'
#' 1. Cria a tabela, com contrato e script em BLOB.
#' 1. Cria a chave primária por geração e nome da linhagem.
#' 1. Cria a FK para `ML_FEATURE_GENERATION`, sem exclusão em cascata.
#' 1. Cria as restrições de formato do nome e de JSON em `LINEAGE_CONTRACT` e em
#'     `LINEAGE_CONTENT`, que guarda as etapas (`steps`) de auditoria dos CTAS da lineage.
#'
#' Dependências: `ML_FEATURE_GENERATION`.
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
#'
#' @md
#'
#' @author
#' {{< include /docs/authors.qmd >}}
*/

-- Criacao da tabela de linhagens de features
CREATE TABLE ML_FEATURE_LINEAGE (
  ID_ML_FEATURE_GENERATION      NUMBER(8) NOT NULL,
  LINEAGE_NAME                  VARCHAR2(60 BYTE) NOT NULL,
  DATA_REFERENCIA               DATE NOT NULL,
  LINEAGE_CONTRACT              BLOB NOT NULL,
  LINEAGE_CONTENT               BLOB NOT NULL,
  CONSTRAINT PK_ML_FEATURE_LINEAGE PRIMARY KEY (
    ID_ML_FEATURE_GENERATION, LINEAGE_NAME
  )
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
LOB (LINEAGE_CONTRACT) STORE AS SECUREFILE LOB_ML_FEATURE_LINEAGE_CONTRACT (
  TABLESPACE BDQ_001_DUUD
  DISABLE STORAGE IN ROW
  RETENTION AUTO
  DEDUPLICATE
  COMPRESS HIGH
  DECRYPT
  NOCACHE
  LOGGING
)
LOB (LINEAGE_CONTENT) STORE AS SECUREFILE LOB_ML_FEATURE_LINEAGE_CONTENT (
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

-- FK_ML_FEATURE_LINEAGE_ID_ML_FEATURE_GENERATION
ALTER TABLE ML_FEATURE_LINEAGE ADD CONSTRAINT
FK_ML_FEATURE_LINEAGE_ID_ML_FEATURE_GENERATION FOREIGN KEY (ID_ML_FEATURE_GENERATION)
REFERENCES ML_FEATURE_GENERATION (ID_ML_FEATURE_GENERATION)
ENABLE VALIDATE;

-- CK_ML_FEATURE_LINEAGE_NAME
ALTER TABLE ML_FEATURE_LINEAGE ADD CONSTRAINT
CK_ML_FEATURE_LINEAGE_NAME CHECK (
  REGEXP_LIKE(LINEAGE_NAME, '^[a-zA-Z][a-zA-Z0-9_\.]*([_][a-zA-Z0-9_\.]+)*$')
) ENABLE VALIDATE;

-- CK_ML_FEATURE_LINEAGE_CONTRACT
ALTER TABLE ML_FEATURE_LINEAGE ADD CONSTRAINT
CK_ML_FEATURE_LINEAGE_CONTRACT CHECK (
  LINEAGE_CONTRACT IS JSON FORMAT JSON STRICT WITH UNIQUE KEYS
) ENABLE VALIDATE;

-- CK_ML_FEATURE_LINEAGE_CONTENT
ALTER TABLE ML_FEATURE_LINEAGE ADD CONSTRAINT
CK_ML_FEATURE_LINEAGE_CONTENT CHECK (
  LINEAGE_CONTENT IS JSON FORMAT JSON STRICT WITH UNIQUE KEYS
) ENABLE VALIDATE;

-- Fim
