#' @title Registrar o SQL de uma Lineage de Features
#'
#' @usage
#' Publish_ML_FEATURE_LINEAGE(
#'   lineageName,
#'   lineageScript,
#'   sufixoTabela,
#'   dataFeatures,
#'   summaryWindow,
#'   landmarkWindow
#' )
#'
#' @description
#' `r lifecycle::badge("experimental")`
#'
#' Grava em `ML_FEATURE_LINEAGE` as instruções SQL que geraram as tabelas de uma lineage de
#' features, para que cada feature possa ser reproduzida a partir da sua origem.
#'
#' @details
#' É chamada ao final de cada `GenerateFeatureLineage_IM_ML_*()`. O SQL de cada tabela
#' gerada é o texto devolvido por `DbCreateTableMemoryFromQuery()`; as instruções são
#' gravadas na ordem de execução, separadas por ponto e vírgula, em `LINEAGE_SCRIPT`.
#'
#' A geração é localizada em `ML_FEATURE_GENERATION` pela data de referência e pelas
#' janelas, registrada antes por `Publish_ML_FEATURE_GENERATION()`. Um registro anterior da
#' mesma lineage e da mesma geração é substituído, o que torna a gravação idempotente.
#'
#' As lineages executam em paralelo nos workers do `crew`; cada uma grava pelo serviço
#' Quack (catálogo `Q`), que aceita gravações simultâneas de vários processos no mesmo
#' arquivo DuckDB. `LINEAGE_CONTRACT` registra, no formato do evento de execução do
#' OpenLineage, o nome do job, a tabela de saída e as janelas.
#'
#' @section Fluxo Lógico:
#' `r flow_embed(flow_view(Publish_ML_FEATURE_LINEAGE, prefix = "##", code = FALSE,
#'   narrow = TRUE), "Publish_ML_FEATURE_LINEAGE_fluxo")`
#'
#' @section Funções Chamadas:
#' `r flow_embed(flow_view_deps(Publish_ML_FEATURE_LINEAGE, max_depth = 2,
#'   show_imports = "packages", lines = FALSE), "Publish_ML_FEATURE_LINEAGE_dependencias")`
#'
#' @section Ciclo de Vida:
#' Função introduzida na versão 0.1.0 do projeto, em estágio experimental: a interface
#' pode mudar entre versões 0.x sem garantia de compatibilidade.
#'
#' @section Efeitos Colaterais:
#' - remove e insere o registro da lineage em `ML_FEATURE_LINEAGE` no DuckDB.
#'
#' @param lineageName Nome da lineage, igual ao sufixo da função (por exemplo,
#'   `"IM_ML_RFM"`).
#' @param lineageScript Vetor de caracteres com o SQL de cada tabela gerada, na ordem de
#'   execução.
#' @param sufixoTabela Sufixo das tabelas: `"TREINO"` ou `"PREDICAO"`.
#' @param dataFeatures Data de referência das features.
#' @param summaryWindow Inteiro com a `SUMMARY_WINDOW`, em meses.
#' @param landmarkWindow Inteiro com a `LANDMARK_WINDOW`, em meses.
#'
#' @returns Nome da lineage, invisível.
#'
#' @family Feature Lineage
#'
#' @seealso \code{\link{Publish_ML_FEATURE_GENERATION}},
#'   \code{\link{DbCreateTableMemoryFromQuery}}
#'
#' @references
#' OpenLineage. *OpenLineage Object Model*.
#' \url{https://openlineage.io/docs/spec/object-model}
#'
#' Basel Committee on Banking Supervision (2013). Principles for effective risk data
#' aggregation and risk reporting (BCBS 239).
#' \url{https://www.bis.org/publ/bcbs239.htm}
#'
#' @examples
#' \dontrun{
#' Publish_ML_FEATURE_LINEAGE(
#'   lineageName = "IM_ML_RFM",
#'   lineageScript = sqlLineage,
#'   sufixoTabela = "TREINO",
#'   dataFeatures = "2026-08-31",
#'   summaryWindow = 6L,
#'   landmarkWindow = 36L
#' )
#' }
#'
#' @importFrom DBI dbGetQuery dbExecute
#' @importFrom lubridate floor_date
#' @importFrom jsonlite toJSON
#' @importFrom blob as_blob
#'
#' @export
Publish_ML_FEATURE_LINEAGE <- function(
    lineageName,
    lineageScript,
    sufixoTabela,
    dataFeatures,
    summaryWindow,
    landmarkWindow
){

  ## Localizacao da geracao
  # Busca o identificador da geracao de features
  dataGeracao <- lubridate::floor_date(as.Date(dataFeatures), unit = "month")
  idGeracao <- DBI::dbGetQuery(
    conn = DuckdbConnection(),
    statement = "
      SELECT ID_ML_FEATURE_GENERATION FROM Q.ML_FEATURE_GENERATION
      WHERE DATA_REFERENCIA = ? AND LANDMARK_WINDOW = ? AND SUMMARY_WINDOW = ?
    ",
    params = list(dataGeracao, as.integer(landmarkWindow), as.integer(summaryWindow))
  )$ID_ML_FEATURE_GENERATION
  if(length(idGeracao) == 0L){
    stop(glue::glue("Geracao de features nao registrada para {dataGeracao}"), call. = FALSE)
  }

  ## Conteudo da lineage
  # SQL das tabelas, na ordem de execucao
  scriptLineage <- paste0(paste(lineageScript, collapse = ";\n\n"), ";")

  # Contrato no formato do evento de execucao do OpenLineage
  contratoLineage <- jsonlite::toJSON(
    x = list(
      eventType = "COMPLETE",
      eventTime = format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z"),
      producer = "urn:predictive-factory:producer:r-predictive-factory",
      job = list(namespace = "predictive_factory", name = tolower(lineageName)),
      outputs = list(list(namespace = "oracle", name = paste0(lineageName, "_", sufixoTabela))),
      facets = list(
        data_referencia = as.character(dataGeracao),
        landmark_window = as.integer(landmarkWindow),
        summary_window = as.integer(summaryWindow)
      )
    ),
    auto_unbox = TRUE
  )

  ## Gravacao
  # Substitui o registro anterior da mesma lineage e geracao
  DBI::dbExecute(
    conn = DuckdbConnection(),
    statement = "DELETE FROM Q.ML_FEATURE_LINEAGE WHERE ID_ML_FEATURE_GENERATION = ? AND LINEAGE_NAME = ?",
    params = list(as.integer(idGeracao), lineageName)
  )
  DBI::dbExecute(
    conn = DuckdbConnection(),
    statement = "
      INSERT INTO Q.ML_FEATURE_LINEAGE
        (ID_ML_FEATURE_GENERATION, LINEAGE_NAME, DATA_REFERENCIA, LINEAGE_CONTRACT, LINEAGE_SCRIPT)
      VALUES (?, ?, ?, ?, ?)
    ",
    params = list(
      as.integer(idGeracao), lineageName, dataGeracao, as.character(contratoLineage),
      blob::as_blob(list(charToRaw(enc2utf8(scriptLineage))))
    )
  )

  ## Retorno
  # Retorna o nome da lineage
  return(invisible(lineageName))
}
####
## Fim
#
