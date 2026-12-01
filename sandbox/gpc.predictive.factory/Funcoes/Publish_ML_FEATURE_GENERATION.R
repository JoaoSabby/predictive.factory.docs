#' @title Registrar uma Geração de Features
#'
#' @usage
#' Publish_ML_FEATURE_GENERATION(
#'   dataFeatures,
#'   summaryWindow,
#'   landmarkWindow,
#'   publishTables
#' )
#'
#' @description
#' `r lifecycle::badge("experimental")`
#'
#' Registra em `ML_FEATURE_GENERATION` a geração de features de uma data de referência,
#' com a `LANDMARK_WINDOW` e a `SUMMARY_WINDOW`, e devolve o seu identificador. Se a
#' geração já está registrada, devolve o identificador existente.
#'
#' @details
#' A geração é identificada pela combinação de `DATA_REFERENCIA`, `LANDMARK_WINDOW` e
#' `SUMMARY_WINDOW`, que é a chave única da tabela. A data de referência é gravada no
#' primeiro dia do mês, como exige a restrição da tabela. O identificador é gerado pela
#' sequência criada por `DuckdbCreateTableFromOracle()` a partir da coluna identity do
#' Oracle.
#'
#' A função é executada antes das lineages: cada `GenerateFeatureLineage_IM_ML_*()` usa a
#' geração para gravar o seu SQL em `ML_FEATURE_LINEAGE`. Em `LINEAGE_CONTRACT` fica a
#' lista das lineages descobertas no ambiente.
#'
#' @section Fluxo Lógico:
#' `r flow_embed(flow_view(Publish_ML_FEATURE_GENERATION, prefix = "##", code = FALSE,
#'   narrow = TRUE), "Publish_ML_FEATURE_GENERATION_fluxo")`
#'
#' @section Funções Chamadas:
#' `r flow_embed(flow_view_deps(Publish_ML_FEATURE_GENERATION, max_depth = 2,
#'   show_imports = "packages", lines = FALSE), "Publish_ML_FEATURE_GENERATION_dependencias")`
#'
#' @section Ciclo de Vida:
#' Função introduzida na versão 0.1.0 do projeto, em estágio experimental: a interface
#' pode mudar entre versões 0.x sem garantia de compatibilidade.
#'
#' @section Efeitos Colaterais:
#' - insere um registro em `ML_FEATURE_GENERATION` no DuckDB, quando ainda não existe.
#'
#' @param dataFeatures Data de referência das features (`Date` ou texto `"AAAA-MM-DD"`).
#' @param summaryWindow Inteiro com a `SUMMARY_WINDOW`, em meses.
#' @param landmarkWindow Inteiro com a `LANDMARK_WINDOW`, em meses.
#' @param publishTables Vetor com os nomes das tabelas criadas no DuckDB. Usado apenas como
#'   dependência do pipeline.
#'
#' @returns Inteiro com `ID_ML_FEATURE_GENERATION`.
#'
#' @family Publicação do Modelo
#'
#' @seealso \code{\link{Publish_ML_FEATURE_LINEAGE}}, \code{\link{Publish_ML_FEATURE_STORE}},
#'   \code{\link{BuildPipelinePublication}}
#'
#' @references
#' DuckDB. *INSERT Statement*.
#' \url{https://duckdb.org/docs/sql/statements/insert}
#'
#' @examples
#' \dontrun{
#' Publish_ML_FEATURE_GENERATION(
#'   dataFeatures = "2026-08-31",
#'   summaryWindow = 6L,
#'   landmarkWindow = 36L,
#'   publishTables = publishTables
#' )
#' }
#'
#' @importFrom DBI dbGetQuery dbExecute
#' @importFrom lubridate floor_date
#' @importFrom jsonlite toJSON
#'
#' @export
Publish_ML_FEATURE_GENERATION <- function(
    dataFeatures,
    summaryWindow,
    landmarkWindow,
    publishTables
){

  ## Chave da geracao
  # Data de referencia no primeiro dia do mes
  dataGeracao <- lubridate::floor_date(as.Date(dataFeatures), unit = "month")

  # Consulta a geracao existente
  ConsultarGeracao <- function(){
    DBI::dbGetQuery(
      conn = DuckdbConnection(),
      statement = "
        SELECT ID_ML_FEATURE_GENERATION FROM Q.ML_FEATURE_GENERATION
        WHERE DATA_REFERENCIA = ? AND LANDMARK_WINDOW = ? AND SUMMARY_WINDOW = ?
      ",
      params = list(dataGeracao, as.integer(landmarkWindow), as.integer(summaryWindow))
    )$ID_ML_FEATURE_GENERATION
  }

  ## Registro da geracao
  # Insere somente se ainda nao existe
  idGeracao <- ConsultarGeracao()
  if(length(idGeracao) == 0L){
    contratoGeracao <- jsonlite::toJSON(
      x = list(
        data_referencia = as.character(dataGeracao),
        landmark_window = as.integer(landmarkWindow),
        summary_window = as.integer(summaryWindow),
        lineages = ls(pattern = "^GenerateFeatureLineage_IM_ML_", envir = .GlobalEnv) |>
          sub(pattern = "^GenerateFeatureLineage_", replacement = "")
      ),
      auto_unbox = TRUE
    )
    DBI::dbExecute(
      conn = DuckdbConnection(),
      statement = "
        INSERT INTO Q.ML_FEATURE_GENERATION
          (DATA_REFERENCIA, LANDMARK_WINDOW, SUMMARY_WINDOW, LINEAGE_CONTRACT)
        VALUES (?, ?, ?, ?)
      ",
      params = list(dataGeracao, as.integer(landmarkWindow), as.integer(summaryWindow), as.character(contratoGeracao))
    )
    idGeracao <- ConsultarGeracao()
  }

  ## Retorno
  # Retorna o identificador da geracao
  return(as.integer(idGeracao[1L]))
}
####
## Fim
#
