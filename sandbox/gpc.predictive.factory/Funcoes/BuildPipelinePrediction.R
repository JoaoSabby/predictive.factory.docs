#' @title Construir o Pipeline de Inferência das Predições
#'
#' @usage
#' BuildPipelinePrediction()
#'
#' @description
#' `r lifecycle::badge("experimental")`
#'
#' Cria os nodes que preparam a feature store de predição e aplicam o modelo ajustado
#' para gerar as predições do horizonte preditivo.
#'
#' @details
#' A predição é aplicada sobre a feature store de predição consolidada por
#' `BuildPipelinePredictionData()`, com o mesmo data preprocessing usado na modelagem e
#' as mesmas features do modelo (`selectedFeatures`), por meio de
#' `ConsolidatePredictionData()`, e sobre o arquivo do modelo `fileModel` gerado por
#' `BuildPipelineModeling()`.
#'
#' @section Nodes do Pipeline:
#' +---------------------+---------------------------------------------------------------+
#' | Node                | Descrição, comando e dependências                             |
#' +=====================+===============================================================+
#' | `predictionData`    | Data preprocessing dos dados de inferência com as features do |
#' |                     | modelo. Comando: `ConsolidatePredictionData()`. Depende de:   |
#' |                     | `predictionTable_FEATURE_STORE`, `selectedFeatures`.          |
#' +---------------------+---------------------------------------------------------------+
#' | `predictionResults` | Inferência das predições do horizonte. Comando:               |
#' |                     | `PredictModel()`. Depende de: `fileModel`, `predictionData`.  |
#' +---------------------+---------------------------------------------------------------+
#'
#' A descrição de `predictionResults` informa `idModel` e o intervalo de
#' `dataPredictionHorizonStart` a `dataPredictionHorizonLimit`.
#'
#' @section Funções Chamadas:
#' `r flow_embed(flow_view_deps(BuildPipelinePrediction, max_depth = 2,
#'   show_imports = "packages", lines = FALSE), "BuildPipelinePrediction_dependencias")`
#'
#' @section Ciclo de Vida:
#' Função introduzida na versão 0.1.0 do projeto, em estágio experimental: a interface
#' pode mudar entre versões 0.x sem garantia de compatibilidade.
#'
#' @section Efeitos Colaterais:
#' - escreve no console a etapa de progresso do pipeline.
#'
#' @returns Lista invisível com dois objetos `tar_target`.
#'
#' @family Construção do Pipeline
#'
#' @seealso \code{\link{BuildPipeline}}, \code{\link{ConsolidatePredictionData}},
#'   \code{\link{PredictModel}}
#'
#' @references
#' The targets R Package User Manual.
#' \url{https://books.ropensci.org/targets/}
#'
#' @examples
#' \dontrun{
#' listPipelinePredicting <- BuildPipelinePrediction()
#' }
#'
#' @importFrom targets tar_target
#'
#' @export
BuildPipelinePrediction <- function(){
  
  ## Construcao dos nodes de inferencia
  # Constroi pipeline
  listPipelinePredicting <- list(  
    tar_target(
      description = "Data preprocessing dos dados de inferência com as features do modelo (predictionData)",
      name = predictionData,
      command = ConsolidatePredictionData(
        table_FEATURE_STORE = predictionTable_FEATURE_STORE,
        selectedFeatures = selectedFeatures
      )
    ),
    tar_target(
      description = glue("Infere predições do modelo {idModel} de {dataPredictionHorizonStart} até {dataPredictionHorizonLimit}"),
      name = predictionResults,
      command = PredictModel(
        fileModel = fileModel,
        predictionData = predictionData
      )
    )
  )
  
  ## Exibicao da etapa de progresso
  # Processo atual
  pipelineName <- "processamento e geração das predições"  
  cli_progress_step("{cli::style_bold(cli::col_cyan('BuildPipelinePrediction'))}: {cli::col_cyan(pipelineName)}")
  
  ## Retorno da lista de nodes
  # Retorna list pipeline 
  return(invisible(listPipelinePredicting))
}
####
##
# 
