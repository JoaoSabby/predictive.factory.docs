#' @title Publicar a Feature Store da Geração no DuckDB em Memória
#'
#' @usage
#' Publish_ML_FEATURE_STORE(
#'   table_FEATURE_STORE,
#'   featureGeneration,
#'   featureGenerationProcessed
#' )
#'
#' @description
#' `r lifecycle::badge("experimental")`
#'
#' Carrega em `im.ML_FEATURE_STORE` a feature store da geração: a partir da tabela
#' In-Memory do Oracle Database gerada na execução, quando o contexto é novo, ou a
#' partir do DuckDB nativo (`dk`), quando o contexto já foi publicado.
#'
#' @details
#' A feature store é o primeiro dos três estados das features: está no nível do
#' contexto (data de referência, summary window e landmark window) e não contém o
#' TARGET. As etapas seguintes (`ConsolidateHistoricalData()` e
#' `PrepareDataPredict()`) leem as features de `im.ML_FEATURE_STORE`.
#'
#' | `featureGenerationProcessed` | Origem | Identificador gravado |
#' |---|---|---|
#' | `FALSE` | `ora_bulk.IM_ML_FEATURE_STORE_<SUFIXO>` (Oracle, via `oraduck`) | provisório |
#' | `TRUE` | `dk.ML_FEATURE_STORE` | definitivo |
#'
#' No caso de contexto novo, as colunas de `ML_FEATURE_STORE` são associadas por nome
#' às colunas da tabela do Oracle: `ID_ML_FEATURE_GENERATION` recebe o identificador
#' provisório, `DATA_REFERENCIA` é derivada de `DATA_REFERENCIA_FEATURE` e as colunas
#' sem origem recebem `NULL`, com aviso. A tabela `IM_ML_FEATURE_STORE_<SUFIXO>` do
#' Oracle é uma tabela In-Memory (`INMEMORY`) do schema, distinta do catálogo `im` do
#' DuckDB.
#'
#' A leitura usa o catálogo `ora_bulk` (extensão `oraduck`), que transfere o resultado em
#' lotes de Arrow, adequado ao volume da feature store.
#'
#' @section Fluxo Lógico:
#' `r flow_embed(flow_view(Publish_ML_FEATURE_STORE, prefix = "##", code = FALSE,
#'   narrow = TRUE), "Publish_ML_FEATURE_STORE_fluxo")`
#'
#' @section Funções Chamadas:
#' `r flow_embed(flow_view_deps(Publish_ML_FEATURE_STORE, max_depth = 2,
#'   show_imports = "packages", lines = FALSE), "Publish_ML_FEATURE_STORE_dependencias")`
#'
#' @section Ciclo de Vida:
#' Função introduzida na versão 0.1.0 do projeto e revista na versão 0.2.0 (carga em
#' `im` e reaproveitamento do contexto), em estágio experimental.
#'
#' @section Efeitos Colaterais:
#' - substitui em `im.ML_FEATURE_STORE` as linhas da geração.
#'
#' @param table_FEATURE_STORE Nome da tabela In-Memory do Oracle devolvido por
#'   `Generate_IM_ML_FEATURE_STORE()` (ex.: `"IM_ML_FEATURE_STORE_TREINO"`).
#' @param featureGeneration Inteiro com `ID_ML_FEATURE_GENERATION` devolvido por
#'   `Publish_ML_FEATURE_GENERATION()`.
#' @param featureGenerationProcessed Lógico devolvido por
#'   `CheckFeatureGenerationExists()`.
#'
#' @returns Inteiro, invisível, com o número de linhas carregadas.
#'
#' @family Publicação do Modelo
#'
#' @seealso \code{\link{Generate_IM_ML_FEATURE_STORE}},
#'   \code{\link{ConsolidateHistoricalData}}, \code{\link{PrepareDataPredict}}
#'
#' @references
#' DuckDB. Arrow Integration.
#' \url{https://duckdb.org/docs/guides/python/sql_on_arrow}
#'
#' Apache Arrow. Columnar Format Specification.
#' \url{https://arrow.apache.org/docs/format/Columnar.html}
#'
#' @examples
#' \dontrun{
#' Publish_ML_FEATURE_STORE(
#'   table_FEATURE_STORE = "IM_ML_FEATURE_STORE_TREINO",
#'   featureGeneration = -202607L,
#'   featureGenerationProcessed = FALSE
#' )
#' }
#'
#' @importFrom DBI dbGetQuery dbExecute dbQuoteIdentifier
#' @importFrom glue glue
#'
#' @export
Publish_ML_FEATURE_STORE <- function(
    table_FEATURE_STORE,
    featureGeneration,
    featureGenerationProcessed
){
  ## Limpeza da geracao em im
  # Remove linhas anteriores da mesma geracao
  DBI::dbExecute(
    conn = DuckdbConnection(),
    statement = "DELETE FROM im.ML_FEATURE_STORE WHERE ID_ML_FEATURE_GENERATION = ?",
    params = list(as.integer(featureGeneration))
  )

  ## Contexto ja publicado
  # Copia a feature store do DuckDB nativo
  if(isTRUE(featureGenerationProcessed)){
    qtdRegistros <- DBI::dbExecute(
      conn = DuckdbConnection(),
      statement = "
        INSERT INTO im.ML_FEATURE_STORE BY NAME
        SELECT * FROM dk.ML_FEATURE_STORE WHERE ID_ML_FEATURE_GENERATION = ?
      ",
      params = list(as.integer(featureGeneration))
    )
    return(invisible(qtdRegistros))
  }

  ## Colunas de origem e destino
  # Colunas da tabela de destino
  colunasDestino <- DBI::dbGetQuery(
    conn = DuckdbConnection(),
    statement = "
      SELECT column_name FROM duckdb_columns()
      WHERE database_name = 'im' AND table_name = 'ML_FEATURE_STORE'
      ORDER BY column_index
    "
  )$column_name
  # Colunas da feature store In-Memory do Oracle
  colunasOrigem <- colnames(DBI::dbGetQuery(
    conn = DuckdbConnection(),
    statement = glue::glue("SELECT * FROM ora_bulk.{table_FEATURE_STORE} LIMIT 0")
  ))

  ## Lista de selecao
  # Coluna de mesmo nome ou nulo quando nao ha origem
  colunasSql <- as.character(DBI::dbQuoteIdentifier(DuckdbConnection(), colunasDestino))
  selecao <- ifelse(
    test = colunasDestino %in% colunasOrigem,
    yes = colunasSql,
    no = paste0("NULL AS ", colunasSql)
  )
  # Identificador provisorio e data de referencia
  selecao[colunasDestino == "ID_ML_FEATURE_GENERATION"] <- glue::glue(
    "{as.integer(featureGeneration)} AS ID_ML_FEATURE_GENERATION"
  )
  selecao[colunasDestino == "DATA_REFERENCIA"] <-
    "CAST(date_trunc('month', CAST(DATA_REFERENCIA_FEATURE AS DATE)) AS DATE) AS DATA_REFERENCIA"
  # Informa as colunas sem origem
  semOrigem <- setdiff(colunasDestino, c(colunasOrigem, "ID_ML_FEATURE_GENERATION", "DATA_REFERENCIA"))
  if(length(semOrigem) > 0L){
    cli::cli_alert_warning("Colunas de ML_FEATURE_STORE sem origem em {table_FEATURE_STORE}: {.val {semOrigem}}")
  }

  ## Gravacao
  # Carrega a feature store do Oracle em im
  qtdRegistros <- DBI::dbExecute(
    conn = DuckdbConnection(),
    statement = glue::glue("
      INSERT INTO im.ML_FEATURE_STORE ({paste(colunasSql, collapse = ', ')})
      SELECT {paste(selecao, collapse = ', ')}
      FROM ora_bulk.{table_FEATURE_STORE}
    ")
  )

  ## Retorno
  # Retorna o numero de registros
  return(invisible(qtdRegistros))
}
####
## Fim
#
