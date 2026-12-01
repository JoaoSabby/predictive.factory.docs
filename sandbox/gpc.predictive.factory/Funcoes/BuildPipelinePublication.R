#' @title Construir o Pipeline de Publicação dos Resultados
#'
#' @usage
#' BuildPipelinePublication()
#'
#' @description
#' `r lifecycle::badge("experimental")`
#'
#' Cria os nodes que gravam os resultados da execução nas tabelas `ML_*` do DuckDB,
#' espelho das tabelas do Oracle Database: geração de features, lineages, feature store,
#' registro do modelo, target, artefatos e predições.
#'
#' @details
#' Os nodes são executados assim que as suas dependências ficam prontas, e não ao fim da
#' execução. As features são gravadas logo após a consolidação da feature store, antes
#' do data preprocessing; o target, após a divisão treino e holdout; os artefatos, após a
#' avaliação; e as predições, após a inferência. A gravação das lineages é feita pelas
#' próprias funções `GenerateFeatureLineage_IM_ML_*()`, que dependem de
#' `featureGenerationTreino` e `featureGenerationPredicao`.
#'
#' As tabelas são criadas na ordem das chaves estrangeiras. As feature stores usam
#' `tar_skip()`: quando a feature store da data já existe, não há tabela in-memory nova a
#' publicar. Todas as gravações são idempotentes: uma nova execução substitui os
#' registros da mesma geração ou do mesmo modelo.
#'
#' A telemetria consolidada da execução (`LOG_NODE_RUN_TELEMETRY`) não faz parte deste
#' pipeline: é gravada depois do fim do `tar_make()`.
#'
#' @section Nodes do Pipeline:
#' +-------------------------------+-----------------------------------------------------+
#' | Node                          | Descrição, comando e dependências                   |
#' +===============================+=====================================================+
#' | `publishTables`               | Cria no DuckDB as tabelas `ML_*` ausentes. Comando: |
#' |                               | `DuckdbCreateTableFromOracle()`. Depende de:        |
#' |                               | `pipelineBegin`.                                    |
#' +-------------------------------+-----------------------------------------------------+
#' | `publishLibrary`              | Copia as tabelas de biblioteca. Comando:            |
#' |                               | `Publish_ML_LIBRARY()`. Depende de:                 |
#' |                               | `publishTables`.                                    |
#' +-------------------------------+-----------------------------------------------------+
#' | `featureGenerationTreino`     | Registra a geração de features de treino. Comando:  |
#' |                               | `Publish_ML_FEATURE_GENERATION()`. Depende de:      |
#' |                               | `publishTables`.                                    |
#' +-------------------------------+-----------------------------------------------------+
#' | `featureGenerationPredicao`   | Registra a geração de features de predição.         |
#' |                               | Comando: `Publish_ML_FEATURE_GENERATION()`. Depende |
#' |                               | de: `publishTables`.                                |
#' +-------------------------------+-----------------------------------------------------+
#' | `modelRegistry`               | Registra o modelo. Comando:                         |
#' |                               | `Publish_ML_MODEL_REGISTRY()`. Depende de:          |
#' |                               | `featureGenerationTreino`.                          |
#' +-------------------------------+-----------------------------------------------------+
#' | `publishFeatureStoreTreino`   | Grava a feature store de treino. Comando:           |
#' |                               | `Publish_ML_FEATURE_STORE()`. Depende de:           |
#' |                               | `modelingTable_FEATURE_STORE`,                      |
#' |                               | `featureGenerationTreino`.                          |
#' +-------------------------------+-----------------------------------------------------+
#' | `publishFeatureStorePredicao` | Grava a feature store de predição. Comando:         |
#' |                               | `Publish_ML_FEATURE_STORE()`. Depende de:           |
#' |                               | `predictionTable_FEATURE_STORE`,                    |
#' |                               | `featureGenerationPredicao`.                        |
#' +-------------------------------+-----------------------------------------------------+
#' | `publishTarget`               | Grava o target e a divisão treino e holdout.        |
#' |                               | Comando: `Publish_ML_MODEL_TARGET()`. Depende de:   |
#' |                               | `modelRegistry`, `splitSet`.                        |
#' +-------------------------------+-----------------------------------------------------+
#' | `publishArtifacts`            | Grava os artefatos do modelo. Comando:              |
#' |                               | `Publish_ML_MODEL_ARTIFACT()`. Depende de:          |
#' |                               | `modelRegistry`, `hyperParams`, `fileModel`,        |
#' |                               | `performanceMetrics`, `selectedFeatures`,           |
#' |                               | `publishLibrary`.                                   |
#' +-------------------------------+-----------------------------------------------------+
#' | `publishPrediction`           | Grava as predições e as faixas de risco. Comando:   |
#' |                               | `Publish_ML_MODEL_PREDICTION()`. Depende de:        |
#' |                               | `modelRegistry`, `featureGenerationPredicao`,       |
#' |                               | `predictionResults`.                                |
#' +-------------------------------+-----------------------------------------------------+
#'
#' @section Funções Chamadas:
#' `r flow_embed(flow_view_deps(BuildPipelinePublication, max_depth = 2,
#'   show_imports = "packages", lines = FALSE), "BuildPipelinePublication_dependencias")`
#'
#' @section Ciclo de Vida:
#' Função introduzida na versão 0.1.0 do projeto, em estágio experimental: a interface
#' pode mudar entre versões 0.x sem garantia de compatibilidade.
#'
#' @section Efeitos Colaterais:
#' - escreve no console a etapa de progresso do pipeline.
#'
#' @returns Lista com dez objetos `tar_target`.
#'
#' @family Construção do Pipeline
#'
#' @seealso \code{\link{BuildPipeline}}, \code{\link{DuckdbCreateTableFromOracle}},
#'   \code{\link{Publish_ML_FEATURE_GENERATION}}, \code{\link{Publish_ML_MODEL_REGISTRY}},
#'   \code{\link{Publish_ML_MODEL_ARTIFACT}}, \code{\link{Publish_ML_MODEL_PREDICTION}}
#'
#' @references
#' Landau, W. M. (2021). The targets R package: a dynamic Make-like function-oriented
#' pipeline toolkit for reproducibility and high-performance computing. Journal of Open
#' Source Software, 6(57), 2959.
#' \url{https://doi.org/10.21105/joss.02959}
#'
#' @examples
#' \dontrun{
#' # Pre-condicao: configuracao carregada por LoadPredictiveModelRunConfig()
#' listPipelinePublication <- BuildPipelinePublication()
#' }
#'
#' @importFrom targets tar_target
#' @importFrom tarchetypes tar_skip
#'
#' @export
BuildPipelinePublication <- function(){

  ## Construcao dos nodes de publicacao
  # Constroi pipeline
  listPipelinePublication <- list(
    tar_target(
      description = "Cria no DuckDB as tabelas ML_* a partir do Oracle",
      name = publishTables,
      command = {
        pipelineBegin
        # Ordem das chaves estrangeiras
        vapply(
          X = c(
            "ML_LIBRARY_METHOD", "ML_LIBRARY_ARTIFACT", "ML_FEATURE_GENERATION",
            "ML_FEATURE_LINEAGE", "ML_FEATURE_STORE", "ML_MODEL_REGISTRY",
            "ML_MODEL_TARGET", "ML_MODEL_ARTIFACT", "ML_MODEL_PREDICTION"
          ),
          FUN = DuckdbCreateTableFromOracle,
          FUN.VALUE = character(1L)
        )
      }
    ),
    tar_target(
      description = "Copia as tabelas de biblioteca para o DuckDB",
      name = publishLibrary,
      command = Publish_ML_LIBRARY(
        publishTables = publishTables
      )
    ),
    tar_target(
      description = glue("Registra a geração de features de treino {dataModelFeatures}"),
      name = featureGenerationTreino,
      command = Publish_ML_FEATURE_GENERATION(
        dataFeatures = dataModelFeatures,
        summaryWindow = summaryWindow,
        landmarkWindow = landmarkWindow,
        publishTables = publishTables
      )
    ),
    tar_target(
      description = glue("Registra a geração de features de predição {dataPredictionFeatures}"),
      name = featureGenerationPredicao,
      command = Publish_ML_FEATURE_GENERATION(
        dataFeatures = dataPredictionFeatures,
        summaryWindow = summaryWindow,
        landmarkWindow = landmarkWindow,
        publishTables = publishTables
      )
    ),
    tar_target(
      description = glue("Registra o modelo {idModel}"),
      name = modelRegistry,
      command = Publish_ML_MODEL_REGISTRY(
        featureGeneration = featureGenerationTreino,
        targetModel = targetModel,
        dataReferencia = dataReferencia,
        predictionHorizon = predictionHorizon
      )
    ),
    tar_skip(
      skip = featureStoreProcessedTreino,
      description = "Grava a feature store de treino em ML_FEATURE_STORE",
      name = publishFeatureStoreTreino,
      command = Publish_ML_FEATURE_STORE(
        table_FEATURE_STORE = modelingTable_FEATURE_STORE,
        featureGeneration = featureGenerationTreino
      )
    ),
    tar_skip(
      skip = featureStoreProcessedPredicao,
      description = "Grava a feature store de predição em ML_FEATURE_STORE",
      name = publishFeatureStorePredicao,
      command = Publish_ML_FEATURE_STORE(
        table_FEATURE_STORE = predictionTable_FEATURE_STORE,
        featureGeneration = featureGenerationPredicao
      )
    ),
    tar_target(
      description = "Grava o target e a divisão treino e holdout em ML_MODEL_TARGET",
      name = publishTarget,
      command = Publish_ML_MODEL_TARGET(
        modelRegistry = modelRegistry,
        featureGeneration = featureGenerationTreino,
        splitSet = splitSet,
        dataTarget = dataReferencia
      )
    ),
    tar_target(
      description = "Grava os artefatos do modelo em ML_MODEL_ARTIFACT",
      name = publishArtifacts,
      command = Publish_ML_MODEL_ARTIFACT(
        modelRegistry = modelRegistry,
        hyperParams = hyperParams,
        fileModel = fileModel,
        performanceMetrics = performanceMetrics,
        selectedFeatures = selectedFeatures,
        publishLibrary = publishLibrary
      )
    ),
    tar_target(
      description = "Grava as predições e as faixas de risco em ML_MODEL_PREDICTION",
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
  # Processo atual
  ShowPipelineBuildMessage("publicação dos resultados nas tabelas ML_* do DuckDB")

  ## Retorno da lista de nodes
  # Retorna list do pipeline
  return(invisible(listPipelinePublication))
}
####
## Fim
#
