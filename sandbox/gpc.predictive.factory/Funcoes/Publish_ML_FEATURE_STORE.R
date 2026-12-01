#' @title Publicar a Feature Store no DuckDB
#'
#' @usage
#' Publish_ML_FEATURE_STORE(table_FEATURE_STORE, featureGeneration)
#'
#' @description
#' `r lifecycle::badge("experimental")`
#'
#' Copia a feature store in-memory do Oracle (`IM_ML_FEATURE_STORE_{SUFIXO}`) para a tabela
#' `ML_FEATURE_STORE` do DuckDB, com o identificador da geração de features. É executada
#' logo após a consolidação da feature store, antes do data preprocessing.
#'
#' @details
#' A cópia é feita dentro do DuckDB, do catálogo `O` (Oracle) para o catálogo `Q` (Quack).
#' As colunas são associadas pelo nome; quando a coluna `DATA_REFERENCIA` não existe na
#' origem, é usada `DATA_REFERENCIA_FEATURE`, e a data é gravada no primeiro dia do mês. As
#' colunas de `ML_FEATURE_STORE` ausentes na origem recebem nulo e são informadas no
#' console. Os registros anteriores da mesma geração são substituídos, o que torna a
#' gravação idempotente.
#'
#' As features são publicadas antes do one-hot encoding e da feature selection, para que
#' fiquem disponíveis a outros modelos e análises com os valores originais.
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
#' Função introduzida na versão 0.1.0 do projeto, em estágio experimental: a interface
#' pode mudar entre versões 0.x sem garantia de compatibilidade.
#'
#' @section Efeitos Colaterais:
#' - remove e insere os registros da geração em `ML_FEATURE_STORE` no DuckDB;
#' - escreve no console as colunas ausentes na origem.
#'
#' @param table_FEATURE_STORE Nome da feature store in-memory no Oracle, produzido por
#'   `Generate_IM_ML_FEATURE_STORE()`.
#' @param featureGeneration Inteiro com `ID_ML_FEATURE_GENERATION`, produzido por
#'   `Publish_ML_FEATURE_GENERATION()`.
#'
#' @returns Número de registros gravados, invisível.
#'
#' @family Publicação do Modelo
#'
#' @seealso \code{\link{Generate_IM_ML_FEATURE_STORE}},
#'   \code{\link{Publish_ML_FEATURE_GENERATION}}, \code{\link{BuildPipelinePublication}}
#'
#' @references
#' Hermann, J., & Del Balso, M. (2017). Meet Michelangelo: Uber's Machine Learning Platform.
#' \url{https://www.uber.com/blog/michelangelo-machine-learning-platform/}
#'
#' DuckDB. *INSERT Statement*.
#' \url{https://duckdb.org/docs/sql/statements/insert}
#'
#' @examples
#' \dontrun{
#' Publish_ML_FEATURE_STORE(
#'   table_FEATURE_STORE = "IM_ML_FEATURE_STORE_TREINO",
#'   featureGeneration = featureGenerationTreino
#' )
#' }
#'
#' @importFrom DBI dbGetQuery dbExecute
#' @importFrom glue glue
#'
#' @export
Publish_ML_FEATURE_STORE <- function(table_FEATURE_STORE, featureGeneration){

  ## Colunas de origem e destino
  # Colunas da tabela de destino no DuckDB
  colunasDestino <- DBI::dbGetQuery(
    conn = DuckdbConnection(),
    statement = "SELECT column_name FROM duckdb_columns() WHERE database_name = 'Q' AND table_name = 'ML_FEATURE_STORE' ORDER BY column_index"
  )$column_name

  # Colunas da feature store no Oracle
  colunasOrigem <- DBI::dbGetQuery(
    conn = DuckdbConnection(),
    statement = glue::glue("SELECT * FROM O.{table_FEATURE_STORE} LIMIT 0")
  ) |>
    colnames()

  ## Lista de selecao
  # Associa cada coluna de destino a sua origem
  selecao <- vapply(
    X = colunasDestino,
    FUN = function(coluna){
      if(coluna == "ID_ML_FEATURE_GENERATION") return(glue::glue("{featureGeneration} AS {coluna}"))
      if(coluna == "DATA_REFERENCIA"){
        origem <- if("DATA_REFERENCIA" %in% colunasOrigem) "DATA_REFERENCIA" else "DATA_REFERENCIA_FEATURE"
        return(glue::glue("date_trunc('month', CAST({origem} AS DATE)) AS {coluna}"))
      }
      if(coluna %in% colunasOrigem) return(coluna)
      return(glue::glue("NULL AS {coluna}"))
    },
    FUN.VALUE = character(1L)
  )

  # Informa as colunas sem origem
  semOrigem <- setdiff(colunasDestino, c(colunasOrigem, "ID_ML_FEATURE_GENERATION", "DATA_REFERENCIA"))
  if(length(semOrigem) > 0L){
    cli::cli_alert_warning("Colunas de ML_FEATURE_STORE sem origem em {table_FEATURE_STORE}: {.val {semOrigem}}")
  }

  ## Gravacao
  # Substitui os registros da mesma geracao
  DBI::dbExecute(
    conn = DuckdbConnection(),
    statement = glue::glue("DELETE FROM Q.ML_FEATURE_STORE WHERE ID_ML_FEATURE_GENERATION = {featureGeneration}")
  )
  qtdRegistros <- DBI::dbExecute(
    conn = DuckdbConnection(),
    statement = glue::glue("
      INSERT INTO Q.ML_FEATURE_STORE ({paste(colunasDestino, collapse = ', ')})
      SELECT {paste(selecao, collapse = ', ')}
      FROM O.{table_FEATURE_STORE}
    ")
  )

  ## Retorno
  # Retorna o numero de registros
  return(invisible(qtdRegistros))
}
####
## Fim
#
