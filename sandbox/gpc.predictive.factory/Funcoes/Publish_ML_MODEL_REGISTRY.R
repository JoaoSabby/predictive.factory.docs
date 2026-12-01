#' @title Registrar o Modelo Preditivo
#'
#' @usage
#' Publish_ML_MODEL_REGISTRY(
#'   featureGeneration,
#'   targetModel,
#'   dataReferencia,
#'   predictionHorizon
#' )
#'
#' @description
#' `r lifecycle::badge("experimental")`
#'
#' Registra o modelo preditivo em `ML_MODEL_REGISTRY` e devolve o seu identificador, usado
#' na gravação do target, dos artefatos e das predições. Se o modelo já está registrado,
#' devolve o identificador existente.
#'
#' @details
#' O modelo é identificado pela geração de features de treino, pelo horizonte preditivo e
#' pelo target, que formam a chave única da tabela. O registro é feito no início da
#' execução, logo após a geração de features, porque todas as tabelas do modelo dependem do
#' seu identificador. São gravados também o orquestrador (`TARGETS`) e a linguagem de
#' execução (`R`).
#'
#' As versões dos pacotes usados não são gravadas no registro: elas ficam nos metadados de
#' cada artefato, lidas na execução com `packageVersion()` (`Publish_ML_MODEL_ARTIFACT()`).
#'
#' @section Fluxo Lógico:
#' `r flow_embed(flow_view(Publish_ML_MODEL_REGISTRY, prefix = "##", code = FALSE,
#'   narrow = TRUE), "Publish_ML_MODEL_REGISTRY_fluxo")`
#'
#' @section Funções Chamadas:
#' `r flow_embed(flow_view_deps(Publish_ML_MODEL_REGISTRY, max_depth = 2,
#'   show_imports = "packages", lines = FALSE), "Publish_ML_MODEL_REGISTRY_dependencias")`
#'
#' @section Ciclo de Vida:
#' Função introduzida na versão 0.1.0 do projeto, em estágio experimental: a interface
#' pode mudar entre versões 0.x sem garantia de compatibilidade.
#'
#' @section Efeitos Colaterais:
#' - insere um registro em `ML_MODEL_REGISTRY` no DuckDB, quando ainda não existe.
#'
#' @param featureGeneration Inteiro com `ID_ML_FEATURE_GENERATION` da geração de treino.
#' @param targetModel Nome do target, em maiúsculas (por exemplo, `"OF_INFLOW"`).
#' @param dataReferencia Data de referência da execução, informada a `RunPipeline()`.
#' @param predictionHorizon Inteiro com o horizonte preditivo, em meses.
#'
#' @returns Inteiro com `ID_ML_MODEL_REGISTRY`.
#'
#' @family Publicação do Modelo
#'
#' @seealso \code{\link{CheckPredictiveModelExists}}, \code{\link{Publish_ML_MODEL_ARTIFACT}},
#'   \code{\link{BuildPipelinePublication}}
#'
#' @references
#' Board of Governors of the Federal Reserve System et al. (2026). SR 26-2: Guidance on
#' Model Risk Management.
#' \url{https://www.federalreserve.gov/supervisionreg/srletters/SR2602.htm}
#'
#' @examples
#' \dontrun{
#' Publish_ML_MODEL_REGISTRY(
#'   featureGeneration = featureGenerationTreino,
#'   targetModel = "OF_INFLOW",
#'   dataReferencia = as.Date("2026-11-01"),
#'   predictionHorizon = 3L
#' )
#' }
#'
#' @importFrom DBI dbGetQuery dbExecute
#' @importFrom lubridate floor_date
#'
#' @export
Publish_ML_MODEL_REGISTRY <- function(
    featureGeneration,
    targetModel,
    dataReferencia,
    predictionHorizon
){

  ## Consulta do registro
  # Busca o modelo pela chave unica
  ConsultarRegistro <- function(){
    DBI::dbGetQuery(
      conn = DuckdbConnection(),
      statement = "
        SELECT ID_ML_MODEL_REGISTRY FROM Q.ML_MODEL_REGISTRY
        WHERE ID_ML_FEATURE_GENERATION = ? AND PREDICTION_HORIZON = ? AND TARGET_MODEL = ?
      ",
      params = list(as.integer(featureGeneration), as.integer(predictionHorizon), toupper(targetModel))
    )$ID_ML_MODEL_REGISTRY
  }

  ## Registro do modelo
  # Insere somente se ainda nao existe
  idRegistro <- ConsultarRegistro()
  if(length(idRegistro) == 0L){
    DBI::dbExecute(
      conn = DuckdbConnection(),
      statement = "
        INSERT INTO Q.ML_MODEL_REGISTRY
          (DATA_REFERENCIA, ID_ML_FEATURE_GENERATION, PREDICTION_HORIZON, TARGET_MODEL,
           ORCHESTRATOR, RUNTIME_LANGUAGE, CREATED_AT)
        VALUES (?, ?, ?, ?, 'TARGETS', 'R', current_timestamp)
      ",
      params = list(
        lubridate::floor_date(as.Date(dataReferencia), unit = "month"),
        as.integer(featureGeneration), as.integer(predictionHorizon), toupper(targetModel)
      )
    )
    idRegistro <- ConsultarRegistro()
  }

  ## Retorno
  # Retorna o identificador do modelo
  return(as.integer(idRegistro[1L]))
}
####
## Fim
#
