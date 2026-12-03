#' @title Disponibilizar os Resultados da Execução no Oracle Database
#'
#' @usage
#' DeployOracle(origem = "im", modelRegistry = NULL)
#'
#' @description
#' `r lifecycle::badge("homologado")`
#'
#' Copia para o Oracle Database, pelo catálogo `ora_bulk` (extensão `oraduck`, carga em
#' lote), as linhas das tabelas `ML_*` publicadas no banco em memória (`im`) durante a
#' execução, já com os identificadores definitivos.
#'
#' @details
#' Deploy, no projeto, é tornar os resultados disponíveis aos usuários do Oracle. É
#' chamada por `RunPipeline()` depois de `DeployDuckdb()`, com a mesma origem (`im`). As
#' tabelas são copiadas na ordem das chaves estrangeiras; para cada identificador
#' presente em `im` (geração de features ou modelo), a existência é verificada no Oracle
#' pelo catálogo `ora`, com o identificador como bind variable, e a cópia
#' (`INSERT INTO ora_bulk.<TABELA> BY NAME SELECT <projeção> FROM im.<TABELA>`) ocorre
#' apenas quando o Oracle ainda não tem linhas daquele identificador:
#'
#' | Tabela | Identificador verificado |
#' |:---|:---|
#' | `ML_FEATURE_GENERATION`, `ML_FEATURE_LINEAGE`, `ML_FEATURE_STORE` | `ID_ML_FEATURE_GENERATION` |
#' | `ML_MODEL_REGISTRY`, `ML_MODEL_TARGET`, `ML_MODEL_ARTIFACT`, `ML_MODEL_PREDICTION` | `ID_ML_MODEL_REGISTRY` |
#'
#' A verificação por identificador, com o filtro levado ao Oracle, evita varrer as
#' tabelas grandes e torna a cópia idempotente: a retomada após uma falha copia apenas
#' o que faltou.
#'
#' Os tipos refinados do DuckDB, que o Oracle não tem, são convertidos na projeção da
#' cópia: `BOOLEAN` vira 0 ou 1, `ENUM` de códigos numéricos vira inteiro e `ENUM` de
#' textos vira `VARCHAR`. Os inteiros sem sinal são convertidos implicitamente.
#'
#' Na execução normal, a origem é `im` e os identificadores são todos os presentes em
#' `im`. Quando um deploy foi interrompido e `im` já não guarda a execução (banco em
#' memória reiniciado ou ocupado por outra execução), `RunPipeline()` completa o deploy
#' a partir do banco nativo (`origem = "dk"`), restrito ao modelo informado em
#' `modelRegistry` e às suas gerações de features (treino e predição), pois `dk` já
#' recebeu todos os resultados em `DeployDuckdb()`.
#'
#' @section Estrutura da Função:
#' `r flow_embed(flow_view(DeployOracle, prefix = "##", code = FALSE,
#'   narrow = TRUE), "DeployOracle_fluxo")`
#'
#' @section Funções Chamadas:
#' `r flow_embed(flow_view_deps(DeployOracle, max_depth = 2,
#'   show_imports = "packages", lines = FALSE), "DeployOracle_dependencias")`
#'
#' @section Ciclo de Vida:
#' Função introduzida na versão 0.2.0 do projeto, em estágio homologado; substitui
#' `Deploy_ORACLE()`.
#'
#' @section Efeitos Colaterais:
#' - insere linhas nas tabelas `ML_*` do Oracle Database.
#'
#' @param origem Catálogo de origem das linhas: `"im"` (padrão) ou `"dk"`.
#' @param modelRegistry Inteiro com o identificador definitivo do modelo, que restringe
#'   a cópia a esse modelo e às suas gerações de features. Obrigatório quando
#'   `origem = "dk"`; com o padrão `NULL`, copia todos os identificadores da origem.
#'
#' @returns Vetor de caracteres, invisível, com as tabelas que receberam linhas.
#'
#' @family Fluxo de Dados
#'
#' @seealso \code{\link{AssignIdentifiers_ML_IM}}, \code{\link{DeployDuckdb}},
#'   \code{\link{DropTables_ML_IM}}, \code{\link{RunPipeline}}
#'
#' @references
#' DuckDB Foundation. INSERT Statement: INSERT INTO ... BY NAME.
#' \url{https://duckdb.org/docs/sql/statements/insert}
#'
#' Oracle. Oracle Database Administrator's Guide 19c: Loading Tables (direct-path
#' INSERT).
#' \url{https://docs.oracle.com/en/database/oracle/oracle-database/19/admin/managing-tables.html}
#'
#' @examples
#' \dontrun{
#' DeployOracle()
#' DeployOracle(origem = "dk", modelRegistry = 42L)
#' }
#'
#' @importFrom DBI dbExecute dbGetQuery dbQuoteIdentifier
#' @importFrom glue glue
#' @importFrom purrr imap map_lgl
#'
#' @export
DeployOracle <- function(origem = "im", modelRegistry = NULL){
  ## Validacao da origem
  # Somente im ou dk; dk exige o modelo
  origem <- match.arg(origem, c("im", "dk"))
  if(origem == "dk" && is.null(modelRegistry)){
    stop("modelRegistry e obrigatorio quando origem = 'dk'.", call. = FALSE)
  }

  ## Identificadores restritos ao modelo
  # Modelo e geracoes de treino e de predicao, quando informado
  idsModelo <- NULL
  idsGeracao <- NULL
  if(!is.null(modelRegistry)){
    idsModelo <- as.integer(modelRegistry)
    idsGeracao <- DBI::dbGetQuery(
      conn = DuckdbConnection(),
      statement = glue::glue("
        SELECT ID_ML_FEATURE_GENERATION AS ID FROM {origem}.ML_MODEL_REGISTRY WHERE ID_ML_MODEL_REGISTRY = ?
        UNION
        SELECT DISTINCT ID_ML_FEATURE_GENERATION FROM {origem}.ML_MODEL_PREDICTION WHERE ID_ML_MODEL_REGISTRY = ?
      "),
      params = list(idsModelo, idsModelo)
    )$ID
  }

  ## Tabelas e identificadores verificados
  # Ordem das chaves estrangeiras
  tabelas <- c(
    ML_FEATURE_GENERATION = "ID_ML_FEATURE_GENERATION",
    ML_FEATURE_LINEAGE = "ID_ML_FEATURE_GENERATION",
    ML_FEATURE_STORE = "ID_ML_FEATURE_GENERATION",
    ML_MODEL_REGISTRY = "ID_ML_MODEL_REGISTRY",
    ML_MODEL_TARGET = "ID_ML_MODEL_REGISTRY",
    ML_MODEL_ARTIFACT = "ID_ML_MODEL_REGISTRY",
    ML_MODEL_PREDICTION = "ID_ML_MODEL_REGISTRY"
  )

  ## Copia de im para o Oracle
  # Por tabela e por identificador, somente o que o Oracle ainda nao tem
  copiadas <- purrr::imap(
    .x = tabelas,
    .f = function(chave, tabela){
      # Identificadores do modelo informado ou todos os presentes na origem
      ids <- if(!is.null(modelRegistry)){
        if(chave == "ID_ML_MODEL_REGISTRY") idsModelo else idsGeracao
      } else {
        DBI::dbGetQuery(
          conn = DuckdbConnection(),
          statement = glue::glue("SELECT DISTINCT {chave} AS ID FROM {origem}.{tabela}")
        )$ID
      }
      # Projecao compativel com o Oracle: o BOOLEAN vira 0 ou 1, o ENUM de codigos
      # numericos vira inteiro e o ENUM de textos vira VARCHAR
      colunas <- DBI::dbGetQuery(
        conn = DuckdbConnection(),
        statement = "
          SELECT column_name, data_type FROM duckdb_columns()
          WHERE database_name = ? AND table_name = ?
          ORDER BY column_index
        ",
        params = list(origem, tabela)
      )
      colunasSql <- as.character(DBI::dbQuoteIdentifier(DuckdbConnection(), colunas$column_name))
      projecao <- colunasSql
      logico <- colunas$data_type == "BOOLEAN"
      projecao[logico] <- paste0("CAST(", colunasSql[logico], " AS INTEGER) AS ", colunasSql[logico])
      lista <- startsWith(colunas$data_type, "ENUM")
      codigo <- lista & grepl("^ENUM\\(('[0-9]+'(, )?)+\\)$", colunas$data_type)
      projecao[lista] <- paste0(
        ifelse(codigo[lista], "CAST(CAST(", "CAST("), colunasSql[lista],
        ifelse(codigo[lista], " AS VARCHAR) AS BIGINT)", " AS VARCHAR)"), " AS ", colunasSql[lista]
      )
      # Copia cada identificador ausente no Oracle
      copiado <- purrr::map_lgl(
        .x = ids,
        .f = function(id){
          existeOracle <- DBI::dbGetQuery(
            conn = DuckdbConnection(),
            statement = glue::glue("SELECT COUNT(*) > 0 AS EXISTE FROM (SELECT 1 FROM ora.{tabela} WHERE {chave} = ? LIMIT 1)"),
            params = list(as.integer(id))
          )$EXISTE
          if(isTRUE(existeOracle)){
            return(FALSE)
          }
          DBI::dbExecute(
            conn = DuckdbConnection(),
            statement = glue::glue("INSERT INTO ora_bulk.{tabela} BY NAME SELECT {paste(projecao, collapse = ', ')} FROM {origem}.{tabela} WHERE {chave} = ?"),
            params = list(as.integer(id))
          )
          TRUE
        }
      )
      any(copiado)
    }
  )

  ## Retorno
  # Tabelas que receberam linhas
  return(invisible(names(tabelas)[unlist(copiadas)]))
}
####
## Fim
#
