/*
#' @title Criação da tabela ML_FEATURE_GENERATION
#'
#' @description
#' Cria o registro das gerações de features. Cada geração é identificada pela data de
#' referência, pela janela histórica (`LANDMARK_WINDOW`) e pela janela de sumarização
#' (`SUMMARY_WINDOW`) e reúne várias linhagens de features.
#'
#' @details
#' Um modelo que requer as mesmas data e janelas reutiliza a geração existente. As
#' features de treino de um modelo vêm da geração com data igual a `DATA_REFERENCIA` do
#' modelo menos `PREDICTION_HORIZON` meses; a predição usa a geração da própria data de
#' referência.
#'
#' Etapas:
#'
#' 1. Cria a tabela; o identificador é atribuído pela sequence do DuckDB físico (`dk`) na
#'     consolidação da execução e copiado no deploy.
#' 1. Cria os índices da chave primária e da chave natural.
#' 1. Cria as restrições de chave, de data no primeiro dia do mês, de faixa da janela
#'     histórica, de relação entre as janelas e de JSON em `LINEAGE_CONTRACT`.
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
#' 1. ORACLE. *Oracle Database JSON Developer's Guide 19c*.
#'     https://docs.oracle.com/en/database/oracle/oracle-database/19/adjsn/
#'
#' @md
#'
#' @author
#' {{< include /docs/authors.qmd >}}
*/

-- Criacao da tabela de geracoes de features
CREATE TABLE ML_FEATURE_GENERATION (
  ID_ML_FEATURE_GENERATION NUMBER(8) NOT NULL,
  DATA_REFERENCIA          DATE          NOT NULL,
  LANDMARK_WINDOW          NUMBER(3)     NOT NULL,
  SUMMARY_WINDOW           NUMBER(3)     NOT NULL,
  LINEAGE_CONTRACT         BLOB
)
SEGMENT CREATION DEFERRED
ORGANIZATION HEAP
TABLESPACE BDQ_001_DUUD
PCTFREE 0
INITRANS 1
STORAGE (
  BUFFER_POOL DEFAULT
  FLASH_CACHE DEFAULT
  CELL_FLASH_CACHE DEFAULT
)
LOGGING
ROW STORE COMPRESS ADVANCED
NO INMEMORY
ANNOTATIONS (
  TABLE_ORIGIN    'PREDICTIVE_FACTORY',
  TABLE_ROLE      'ANALYTICS',
  TABLE_LIFECYCLE 'ACTIVE'
)
LOB (LINEAGE_CONTRACT) STORE AS SECUREFILE LOB_ML_FEATURE_GENERATION_LINEAGE_CONTRACT (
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
INDEXING ON
NOCACHE
RESULT_CACHE (MODE DEFAULT)
NOPARALLEL
NOROWDEPENDENCIES
DISABLE ROW MOVEMENT;

-- Indice da chave primaria
CREATE UNIQUE INDEX PK_ML_FEATURE_GENERATION ON ML_FEATURE_GENERATION (ID_ML_FEATURE_GENERATION)
TABLESPACE BDQ_001_IUUB PCTFREE 0 INITRANS 2 LOGGING NOPARALLEL NOCOMPRESS;

-- Indice da chave natural
CREATE UNIQUE INDEX NK_ML_FEATURE_GENERATION
ON ML_FEATURE_GENERATION (DATA_REFERENCIA, LANDMARK_WINDOW, SUMMARY_WINDOW)
TABLESPACE BDQ_001_IUUB PCTFREE 0 INITRANS 2 LOGGING NOPARALLEL COMPRESS ADVANCED HIGH;

-- Restricoes
ALTER TABLE ML_FEATURE_GENERATION ADD (
  -- PK_ML_FEATURE_GENERATION
  CONSTRAINT PK_ML_FEATURE_GENERATION PRIMARY KEY (ID_ML_FEATURE_GENERATION)
  USING INDEX PK_ML_FEATURE_GENERATION ENABLE VALIDATE,
  -- CK_ML_FEATURE_GENERATION_DATA_REFERENCIA
  CONSTRAINT CK_ML_FEATURE_GENERATION_DATA_REFERENCIA CHECK (
    DATA_REFERENCIA = TRUNC(DATA_REFERENCIA, 'MM')
  ) ENABLE VALIDATE,
  -- CK_ML_FEATURE_GENERATION_LANDMARK_WINDOW
  CONSTRAINT CK_ML_FEATURE_GENERATION_LANDMARK_WINDOW CHECK (
    LANDMARK_WINDOW BETWEEN 1 AND 120
  ) ENABLE VALIDATE,
  -- CK_ML_FEATURE_GENERATION_WINDOWS
  CONSTRAINT CK_ML_FEATURE_GENERATION_WINDOWS CHECK (
    SUMMARY_WINDOW <= LANDMARK_WINDOW
  ) ENABLE VALIDATE,
  -- CK_ML_FEATURE_GENERATION_LINEAGE_CONTRACT
  CONSTRAINT CK_ML_FEATURE_GENERATION_LINEAGE_CONTRACT CHECK (
    LINEAGE_CONTRACT IS JSON FORMAT JSON STRICT WITH UNIQUE KEYS
  ) ENABLE VALIDATE
);

-- Fim
