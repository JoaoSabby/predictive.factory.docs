#' @title Construir o Pipeline de Dados Históricos para Modelagem
#'
#' @usage
#' BuildPipelineHistoricalData()
#'
#' @description
#' `r lifecycle::badge("experimental")`
#'
#' Cria os nodes de feature engineering da base de treino: verificação da feature store,
#' definição dos clientes válidos, geração de cada lineage de features, consolidação na
#' feature store de treino, geração do target e consolidação dos dados históricos.
#'
#' @details
#' As lineages são descobertas dinamicamente: `tar_map()` cria um node para cada função do
#' ambiente global cujo nome começa com `GenerateFeatureLineage_IM_ML_`. O nome de cada
#' node é `trainingLineageTable_{X}`, em que `{X}` é o sufixo da função (por exemplo,
#' `RFM`). Assim, uma nova lineage passa a fazer parte do pipeline apenas pela criação da
#' função correspondente em `Funcoes/`.
#'
#' Cada lineage grava a sua consulta SQL em `ML_FEATURE_LINEAGE` por meio de
#' `Publish_ML_FEATURE_LINEAGE()`. Por isso, o comando de cada node referencia
#' `featureGenerationTreino`, node de `BuildPipelinePublication()` que registra a geração
#' de features em `ML_FEATURE_GENERATION` antes das lineages.
#'
#' Os nodes de geração usam `tar_skip()` com `skip = featureStoreProcessedTreino`:
#' quando a feature store de treino já existe, a geração é ignorada. Todos os nodes usam
#' `deployment = "worker"`, e as lineages usam o controlador `crew`
#' `GenerateFeatureLineage`.
#'
#' ::: {.callout-note}
#' <i class="fa-solid fa-link"></i> **Dependência Externa:**
#' `Generate_TARGET()` não pertence ao predictive.factory: é definida por cada projeto
#' preditivo (por exemplo, `gpc.predictive.of_inflow/Funcoes`).
#' :::
#'
#' @section Nodes do Pipeline:
#' +-------------------------------+-----------------------------------------------------+
#' | Node                          | Descrição, comando e dependências                   |
#' +===============================+=====================================================+
#' | `featureStoreProcessedTreino` | Verifica a feature store de treino. Comando:        |
#' |                               | `CheckFeatureStoreExists()`. Depende de:            |
#' |                               | `pipelineBegin`.                                    |
#' +-------------------------------+-----------------------------------------------------+
#' | `tabelaClientesValidosTreino` | Define os clientes válidos de treino. Comando:      |
#' |                               | `DefineValidCustomers()`. Depende de: configuração. |
#' +-------------------------------+-----------------------------------------------------+
#' | `trainingLineageTable_{X}`    | Gera cada lineage de treino e grava o seu SQL em    |
#' |                               | `ML_FEATURE_LINEAGE`. Comando:                      |
#' |                               | `GenerateFeatureLineage_IM_ML_{X}()`. Depende de:   |
#' |                               | `tabelaClientesValidosTreino`,                      |
#' |                               | `featureGenerationTreino`.                          |
#' +-------------------------------+-----------------------------------------------------+
#' | `modelingTable_FEATURE_STORE` | Consolida `IM_ML_FEATURE_STORE_TREINO`. Comando:    |
#' |                               | `Generate_IM_ML_FEATURE_STORE()`. Depende de:       |
#' |                               | lineages de treino.                                 |
#' +-------------------------------+-----------------------------------------------------+
#' | `table_TARGET`                | Gera o target de treino. Comando:                   |
#' |                               | `Generate_TARGET()`. Depende de:                    |
#' |                               | `tabelaClientesValidosTreino`.                      |
#' +-------------------------------+-----------------------------------------------------+
#' | `historicalData`              | Consolida features e target. Comando:               |
#' |                               | `ConsolidateHistoricalData()`. Depende de:          |
#' |                               | `table_TARGET`, `modelingTable_FEATURE_STORE`.      |
#' +-------------------------------+-----------------------------------------------------+
#'
#' Nenhum node informa `format`; vale o padrão `"qs"` de `_targets.R`.
#'
#' @section Funções Chamadas:
#' `r flow_embed(flow_view_deps(BuildPipelineHistoricalData,
#'   max_depth = 2, show_imports = "packages", lines = FALSE),
#'   "BuildPipelineHistoricalData_dependencias")`
#'
#' @section Ciclo de Vida:
#' Função introduzida na versão 0.1.0 do projeto, em estágio experimental: a interface
#' pode mudar entre versões 0.x sem garantia de compatibilidade.
#'
#' @section Efeitos Colaterais:
#' - escreve no console a etapa de progresso por meio de `ShowPipelineBuildMessage()`;
#' - depende dos objetos globais de datas e janelas publicados por `LoadPredictiveModelRunConfig()`
#'   (por exemplo, `dataModelFeatures` e `summaryWindow`).
#'
#' @returns Lista invisível de objetos `tar_target`, incluindo os nodes gerados por
#'   `tar_map()`.
#'
#' @family Construção do Pipeline
#'
#' @seealso \code{\link{BuildPipeline}}, \code{\link{CheckFeatureStoreExists}},
#'   \code{\link{DefineValidCustomers}}, \code{\link{Generate_IM_ML_FEATURE_STORE}},
#'   \code{\link{ConsolidateHistoricalData}}, \code{\link[tarchetypes]{tar_map}},
#'   \code{\link[tarchetypes]{tar_skip}}
#'
#' @references
#' Landau, W. M. (2021). The targets R package: a dynamic Make-like function-oriented
#' pipeline toolkit for reproducibility and high-performance computing. Journal of Open
#' Source Software, 6(57), 2959.
#' \url{https://doi.org/10.21105/joss.02959}
#'
#' tarchetypes: Static branching with tar_map.
#' \url{https://docs.ropensci.org/tarchetypes/reference/tar_map.html}
#'
#' @examples
#' \dontrun{
#' # Pré-condição: funções carregadas e configuração publicada por LoadPredictiveModelRunConfig()
#' listPipelineTrainingData <- BuildPipelineHistoricalData()
#' }
#'
#' @importFrom targets tar_target tar_resources tar_resources_crew
#' @importFrom tarchetypes tar_map tar_skip
#'
#' @export
BuildPipelineHistoricalData <- function(){
  
  ## Construcao dos nodes de dados historicos
  # Constroi pipeline
  listPipelineTrainingData <- list(
    tar_target(
      description = glue("Verifica se possui ML_FEATURE_STORE para treino na referência {dataModelFeatures}"),
      name = featureStoreProcessedTreino,
      command = CheckFeatureStoreExists(
        pipelineBegin = pipelineBegin,
        dataFeatures = dataModelFeatures,
        summaryWindow = summaryWindow,
        landmarkWindow = landmarkWindow
      ),
      deployment = "worker"
    ),
    tar_target(
      description = glue("Definição dos clientes validos para treino na referência {dataModelFeatures}"),
      name = tabelaClientesValidosTreino,
      command = DefineValidCustomers(
        sufixoTabela = "TREINO",
        featureProcessed = FALSE,
        summaryWindow = summaryWindow,
        landmarkWindow = landmarkWindow,
        dataReferencia = dataModelFeatures,
        dataFeaturesSummary = dataModelFeaturesSummary,
        dataFeaturesSnapshot = dataModelFeaturesSnapshot,
        dataFeaturesLandmark = dataModelFeaturesLandmark
      ),
      deployment = "worker"
    ),
    tar_map(
      values = tibble(
        Function = ls(
          pattern = "^GenerateFeatureLineage_IM_ML_",
          sorted = TRUE,
          envir = .GlobalEnv
        )
      ) |>
        mutate(
          Lineage = str_remove(Function, "GenerateFeatureLineage_IM_ML_"),
          Function = syms(Function),
          Description = glue("Geração da lineage {Lineage} na tabela IM_ML_{Lineage}_TREINO")
        ),
      names = Lineage,
      descriptions = Description,
      delimiter = "_",
      tar_skip(
        skip = featureStoreProcessedTreino,
        name = trainingLineageTable,
        # A referencia a featureGenerationTreino garante o registro da geracao antes da lineage
        command = {
          featureGenerationTreino
          Function(
            sufixoTabela          = "TREINO",
            tabelaClientesValidos = tabelaClientesValidosTreino,
            dataFeatures           = dataModelFeatures,
            summaryWindow       = summaryWindow,
            landmarkWindow       = landmarkWindow,
            dataFeaturesSummary  = dataModelFeaturesSummary,
            dataFeaturesSnapshot    = dataModelFeaturesSnapshot,
            dataFeaturesLandmark  = dataModelFeaturesLandmark
          )
        },
        resources = tar_resources(
          crew = tar_resources_crew(
            controller = "GenerateFeatureLineage"
          )
        ),
        deployment = "worker"
      )
    ),
    tar_skip(
      skip = featureStoreProcessedTreino,
      description = "Geração da tabela IM_ML_FEATURE_STORE_TREINO que consolida as lineages para treino do modelo",
      name = modelingTable_FEATURE_STORE,
      command = Generate_IM_ML_FEATURE_STORE(
        sufixoTabela = "TREINO",
        nomesTabelas = list(!!!rlang::syms(
          ls(
            pattern = "^GenerateFeatureLineage_IM_ML_",
            sorted = TRUE,
            envir = .GlobalEnv
          ) |>
            str_remove("GenerateFeatureLineage_IM_ML_") %>%
            str_c("trainingLineageTable_", .)
        )),
        tabelaClientesValidos = tabelaClientesValidosTreino,
        dataFeatures = dataModelFeatures,
        summaryWindow = summaryWindow,
        landmarkWindow = landmarkWindow,
        dataFeaturesSummary = dataModelFeaturesSummary,
        dataFeaturesSnapshot = dataModelFeaturesSnapshot,
        dataFeaturesLandmark = dataModelFeaturesLandmark
      ),
      deployment = "worker"
    ),
    tar_target(
      description = glue("Geração do TARGET {targetModel} referente {dataReferencia}"),
      name = table_TARGET,
      command = Generate_TARGET(
        tabelaClientesValidosTreino = tabelaClientesValidosTreino,
        targetModel = targetModel,
        dataReferencia = dataReferencia,
        dataTargetStart = dataTargetStart,
        dataTargetLimit = dataTargetLimit,
        predictionHorizon = predictionHorizon
      ),
      deployment = "worker"
    ),
    tar_target(
      description = glue("Consolida dados historicos com TARGET {targetModel} no modelo {idModel}"),
      name = historicalData,
      command = ConsolidateHistoricalData(
        table_TARGET = table_TARGET,
        modelingTable_FEATURE_STORE = modelingTable_FEATURE_STORE
      ),
      deployment = "worker"
    )
  )
  
  ## Exibicao da etapa de progresso
  # Processo atual
  ShowPipelineBuildMessage("feature engineering dos dados usados na modelagem")
  
  ## Retorno da lista de nodes
  # Retorna list do pipeline
  return(invisible(listPipelineTrainingData))
}
####
## Fim
#
