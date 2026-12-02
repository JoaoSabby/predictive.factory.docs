#' @title Construir o Pipeline de Publicação dos Resultados
#'
#' @usage
#' BuildPipelinePublication()
#'
#' @description
#' `r lifecycle::badge("experimental")`
#'
#' Cria os nodes que publicam o registro do modelo, o target, os artefatos e as
#' predições nas tabelas `ML_*` do DuckDB em memória (`im`), com identificadores
#' provisórios.
#'
#' @details
#' A publicação dentro do grafo grava somente em `im`. A atribuição dos identificadores
#' definitivos e a disponibilização no DuckDB nativo (`dk`) e no Oracle Database ocorrem
#' uma única vez, após o término do `tar_make()`, em `RunPipeline()`
#' (`AssignIdentifiers_ML_IM()`, `DeployDuckdb()` e `DeployOracle()`). Essa separação
#' garante que o Oracle
#' receba apenas execuções completas.
#'
#' A geração de features e a feature store são publicadas pelos builders de dados
#' (`BuildPipelineHistoricalData()` e `BuildPipelinePredictionData()`), pois as lineages
#' dependem do registro da geração.
#'
#' @section Nodes do Pipeline:
#' | Node | Comando | Tabela |
#' |---|---|---|
#' | `modelRegistry` | `Publish_ML_MODEL_REGISTRY()` | `im.ML_MODEL_REGISTRY` |
#' | `publishTarget` | `Publish_ML_MODEL_TARGET()` | `im.ML_MODEL_TARGET` |
#' | `publishArtifacts` | `Publish_ML_MODEL_ARTIFACT()` | `im.ML_MODEL_ARTIFACT` |
#' | `publishPrediction` | `Publish_ML_MODEL_PREDICTION()` | `im.ML_MODEL_PREDICTION` |
#'
#' @section Funções Chamadas:
#' `r flow_embed(flow_view_deps(BuildPipelinePublication,
#'   max_depth = 2, show_imports = "packages", lines = FALSE),
#'   "BuildPipelinePublication_dependencias")`
#'
#' @section Ciclo de Vida:
#' Função introduzida na versão 0.1.0 do projeto e revista na versão 0.2.0 (publicação em
#' `im`; remoção de `publishTables` e `publishLibrary`), em estágio experimental.
#'
#' @section Efeitos Colaterais:
#' - escreve no console a etapa de progresso por meio de `ShowPipelineBuildMessage()`.
#'
#' @returns Lista invisível de objetos `tar_target`.
#'
#' @family Construção do Pipeline
#'
#' @seealso \code{\link{Publish_ML_MODEL_REGISTRY}}, \code{\link{Publish_ML_MODEL_TARGET}},
#'   \code{\link{Publish_ML_MODEL_ARTIFACT}}, \code{\link{Publish_ML_MODEL_PREDICTION}},
#'   \code{\link{AssignIdentifiers_ML_IM}}, \code{\link{DeployDuckdb}},
#'   \code{\link{DeployOracle}}
#'
#' @references
#' ISO/IEC 5338:2023. Information technology: Artificial intelligence: AI system life
#' cycle processes.
#' \url{https://www.iso.org/standard/81118.html}
#'
#' @examples
#' \dontrun{
#' listPipelinePublication <- BuildPipelinePublication()
#' }
#'
#' @importFrom targets tar_target
#'
#' @export
BuildPipelinePublication <- function(){

  ## Construcao dos nodes
  # Nodes de publicacao em im
  listPipelinePublication <- list(
    tar_target(
      description = glue("Registra o modelo {idModel} em im.ML_MODEL_REGISTRY"),
      name = modelRegistry,
      command = Publish_ML_MODEL_REGISTRY(
        featureGeneration = featureGenerationTreino,
        targetModel = targetModel,
        dataReferencia = dataReferencia,
        predictionHorizon = predictionHorizon
      )
    ),
    tar_target(
      description = "Grava o target, a data do evento e a divisao da amostra em im.ML_MODEL_TARGET",
      name = publishTarget,
      command = Publish_ML_MODEL_TARGET(
        modelRegistry = modelRegistry,
        featureGeneration = featureGenerationTreino,
        splitSet = splitSet,
        dataReferencia = dataReferencia
      )
    ),
    tar_target(
      description = "Grava os artefatos do modelo em im.ML_MODEL_ARTIFACT",
      name = publishArtifacts,
      command = Publish_ML_MODEL_ARTIFACT(
        modelRegistry = modelRegistry,
        hyperParams = hyperParams,
        fileModel = fileModel,
        performanceMetrics = performanceMetrics,
        selectFeaturesFilter = selectFeaturesFilter
      )
    ),
    tar_target(
      description = "Grava as predicoes e as faixas de risco em im.ML_MODEL_PREDICTION",
      name = publishPrediction,
      command = Publish_ML_MODEL_PREDICTION(
        modelRegistry = modelRegistry,
        featureGeneration = featureGenerationPredicao,
        predictionResults = predictionResults,
        dataPredicao = dataPredictionFeatures
      )
    )
  )

  ## Exibicao da etapa de progresso
  # Mensagem padronizada
  ShowPipelineBuildMessage("publicacao dos resultados nas tabelas ML_* do DuckDB em memoria")

  ## Retorno da lista de nodes
  # Retorna lista do pipeline
  return(invisible(listPipelinePublication))
}
####
## Fim
#
