#' @title Publicar o Target do Modelo
#'
#' @usage
#' Publish_ML_MODEL_TARGET(
#'   modelRegistry,
#'   featureGeneration,
#'   splitSet,
#'   dataTarget
#' )
#'
#' @description
#' `r lifecycle::badge("experimental")`
#'
#' Grava em `ML_MODEL_TARGET` o target de cada cliente da base histórica e a parte da
#' divisão a que ele pertence: treino (`TRAIN`) ou holdout (`TEST`).
#'
#' @details
#' Os clientes são lidos de `splitSet`, a divisão estratificada produzida em
#' `BuildPipelineModeling()`: `rsample::training()` dá os clientes de treino e
#' `rsample::testing()`, os de holdout. Para cada cliente são gravados:
#'
#' - `TARGET_VALUE`: `1` quando o evento ocorreu (`TARGET` igual a `"Sim"`) e `0` caso
#'   contrário;
#' - `TARGET_CLASS`: a classe, `"Sim"` ou `"Nao"`;
#' - `DATA_REFERENCIA` e `EVENT_DATE`: o primeiro dia do período do target;
#' - `RESAMPLE_WEIGHT`: peso `1`.
#'
#' A gravação depende da divisão treino e holdout, por isso ocorre logo após o `splitSet`.
#' Os registros anteriores do mesmo modelo são substituídos.
#'
#' @section Fluxo Lógico:
#' `r flow_embed(flow_view(Publish_ML_MODEL_TARGET, prefix = "##", code = FALSE,
#'   narrow = TRUE), "Publish_ML_MODEL_TARGET_fluxo")`
#'
#' @section Funções Chamadas:
#' `r flow_embed(flow_view_deps(Publish_ML_MODEL_TARGET, max_depth = 2,
#'   show_imports = "packages", lines = FALSE), "Publish_ML_MODEL_TARGET_dependencias")`
#'
#' @section Ciclo de Vida:
#' Função introduzida na versão 0.1.0 do projeto, em estágio experimental: a interface
#' pode mudar entre versões 0.x sem garantia de compatibilidade.
#'
#' @section Efeitos Colaterais:
#' - remove e insere os registros do modelo em `ML_MODEL_TARGET` no DuckDB.
#'
#' @param modelRegistry Inteiro com `ID_ML_MODEL_REGISTRY`.
#' @param featureGeneration Inteiro com `ID_ML_FEATURE_GENERATION` da geração de treino.
#' @param splitSet Objeto `rsplit` produzido por `rsample::initial_split()`, com
#'   `SEQUENCIA_CLIENTE` e `TARGET`.
#' @param dataTarget Data inicial do período do target (`dataReferencia`).
#'
#' @returns Número de registros gravados, invisível.
#'
#' @family Publicação do Modelo
#'
#' @seealso \code{\link{ConsolidateHistoricalData}}, \code{\link{BuildPipelineModeling}},
#'   \code{\link{BuildPipelinePublication}}
#'
#' @references
#' rsample: General Resampling Infrastructure.
#' \url{https://rsample.tidymodels.org/}
#'
#' @examples
#' \dontrun{
#' Publish_ML_MODEL_TARGET(
#'   modelRegistry = modelRegistry,
#'   featureGeneration = featureGenerationTreino,
#'   splitSet = splitSet,
#'   dataTarget = dataReferencia
#' )
#' }
#'
#' @importFrom DBI dbExecute
#' @importFrom duckdb duckdb_register duckdb_unregister
#' @importFrom rsample training testing
#' @importFrom lubridate floor_date
#'
#' @export
Publish_ML_MODEL_TARGET <- function(
    modelRegistry,
    featureGeneration,
    splitSet,
    dataTarget
){

  ## Montagem dos registros
  # Data do target no primeiro dia do mes
  dataPeriodo <- lubridate::floor_date(as.Date(dataTarget), unit = "month")

  # Clientes de treino e de holdout
  MontarRegistros <- function(dados, parte){
    data.frame(
      ID_ML_MODEL_REGISTRY = as.integer(modelRegistry),
      ID_ML_FEATURE_GENERATION = as.integer(featureGeneration),
      DATA_REFERENCIA = dataPeriodo,
      SEQUENCIA_CLIENTE = dados$SEQUENCIA_CLIENTE,
      EVENT_DATE = dataPeriodo,
      RESAMPLE_SPLIT = parte,
      RESAMPLE_WEIGHT = 1,
      TARGET_VALUE = as.numeric(dados$TARGET == "Sim"),
      TARGET_CLASS = as.character(dados$TARGET)
    )
  }
  registros <- rbind(
    MontarRegistros(rsample::training(splitSet), "TRAIN"),
    MontarRegistros(rsample::testing(splitSet), "TEST")
  )

  ## Gravacao
  # Substitui os registros do modelo
  DBI::dbExecute(
    conn = DuckdbConnection(),
    statement = "DELETE FROM Q.ML_MODEL_TARGET WHERE ID_ML_MODEL_REGISTRY = ?",
    params = list(as.integer(modelRegistry))
  )
  duckdb::duckdb_register(conn = DuckdbConnection(), name = "TMP_ML_MODEL_TARGET", df = registros)
  on.exit(duckdb::duckdb_unregister(conn = DuckdbConnection(), name = "TMP_ML_MODEL_TARGET"), add = TRUE)
  qtdRegistros <- DBI::dbExecute(
    conn = DuckdbConnection(),
    statement = "INSERT INTO Q.ML_MODEL_TARGET BY NAME SELECT * FROM TMP_ML_MODEL_TARGET"
  )

  ## Retorno
  # Retorna o numero de registros
  return(invisible(qtdRegistros))
}
####
## Fim
#
