#' @title Construir o Pipeline de Dados para Predição
#'
#' @usage
#' BuildPipelinePredictionData()
#'
#' @description
#' `r lifecycle::badge("experimental")`
#'
#' Cria os nodes de feature engineering da base de predição: verificação da feature
#' store, definição dos clientes válidos, geração de cada lineage de features e
#' consolidação na feature store de predição.
#'
#' @details
#' Segue a mesma estrutura de `BuildPipelineHistoricalData()`, com sufixo de tabela
#' `"PREDICAO"` e datas de predição. As lineages são descobertas por `ls(pattern =
#' "^GenerateFeatureLineage_IM_ML_")` e mapeadas por `tar_map()` em nodes
#' `predictionLineageTable_{X}`. O comando de cada node referencia
#' `featureGenerationPredicao`, que registra a geração de features antes das lineages.
#'
#' Diferenças em relação ao pipeline de treino:
#'
#' - a definição dos clientes válidos também usa `tar_skip()` e recebe `featureProcessed =
#'   featureStoreProcessedPredicao`;
#' - as lineages de predição não definem o controlador `crew` dedicado e usam o
#'   controlador padrão de `_targets.R`;
#' - o node de consolidação não define `deployment = "worker"`;
#' - não há geração de target, pois o evento de predição ainda não é observado.
#'
#' @section Nodes do Pipeline:
#' +---------------------------------+---------------------------------------------------+
#' | Node                            | Descrição, comando e dependências                 |
#' +=================================+===================================================+
#' | `featureStoreProcessedPredicao` | Verifica a feature store de predição. Comando:    |
#' |                                 | `CheckFeatureStoreExists()`. Depende de:          |
#' |                                 | `pipelineBegin`.                                  |
#' +---------------------------------+---------------------------------------------------+
#' | `tabelaClientesValidosPredicao` | Define os clientes válidos de predição. Comando:  |
#' |                                 | `DefineValidCustomers()`. Depende de:             |
#' |                                 | `featureStoreProcessedPredicao`.                  |
#' +---------------------------------+---------------------------------------------------+
#' | `predictionLineageTable_{X}`    | Gera cada lineage de predição e grava o seu SQL   |
#' |                                 | em `ML_FEATURE_LINEAGE`. Comando:                 |
#' |                                 | `GenerateFeatureLineage_IM_ML_{X}()`. Depende de: |
#' |                                 | `tabelaClientesValidosPredicao`,                  |
#' |                                 | `featureGenerationPredicao`.                      |
#' +---------------------------------+---------------------------------------------------+
#' | `predictionTable_FEATURE_STORE` | Consolida `IM_ML_FEATURE_STORE_PREDICAO`.         |
#' |                                 | Comando: `Generate_IM_ML_FEATURE_STORE()`.        |
#' |                                 | Depende de: lineages de predição.                 |
#' +---------------------------------+---------------------------------------------------+
#'
#' @section Funções Chamadas:
#' `r flow_embed(flow_view_deps(BuildPipelinePredictionData,
#'   max_depth = 2, show_imports = "packages", lines = FALSE),
#'   "BuildPipelinePredictionData_dependencias")`
#'
#' @section Ciclo de Vida:
#' Função introduzida na versão 0.1.0 do projeto, em estágio experimental: a interface
#' pode mudar entre versões 0.x sem garantia de compatibilidade.
#'
#' @section Efeitos Colaterais:
#' - escreve no console a etapa de progresso do pipeline;
#' - depende dos objetos globais de datas de predição publicados por
#'   `LoadPredictiveModelRunConfig()`.
#'
#' @returns Lista de objetos `tar_target`, incluindo os nodes gerados por `tar_map()`.
#'
#' @family Construção do Pipeline
#'
#' @seealso \code{\link{BuildPipeline}}, \code{\link{BuildPipelineHistoricalData}},
#'   \code{\link{BuildPipelinePrediction}}, \code{\link[tarchetypes]{tar_map}}
#'
#' @references
#' tarchetypes: Static branching with tar_map.
#' \url{https://docs.ropensci.org/tarchetypes/reference/tar_map.html}
#'
#' @examples
#' \dontrun{
#' # Pré-condição: funções carregadas e configuração publicada por LoadPredictiveModelRunConfig()
#' listPipelinePredictingData <- BuildPipelinePredictionData()
#' }
#'
#' @importFrom targets tar_target
#' @importFrom tarchetypes tar_map tar_skip
#'
#' @export
BuildPipelinePredictionData <- function(){
  
  ## Construcao dos nodes de dados para predicao
  # Constroi pipeline
  listPipelinePredictingData <- list(
    tar_target(
      description = glue("Verifica se possui ML_FEATURE_STORE para predição na referência {dataPredictionFeatures}"),
      name = featureStoreProcessedPredicao,
      command = CheckFeatureStoreExists(
        pipelineBegin = pipelineBegin,
        dataFeatures = dataPredictionFeatures,
        summaryWindow = summaryWindow,
        landmarkWindow = landmarkWindow
      ),
      deployment = "worker"
    ), 
    tar_skip(
      skip = featureStoreProcessedPredicao,
      description = glue("Definição dos clientes validos para predição na referência {dataPredictionFeatures}"),
      name = tabelaClientesValidosPredicao,
      command = DefineValidCustomers(
        sufixoTabela = "PREDICAO",
        featureProcessed = featureStoreProcessedPredicao,
        summaryWindow = summaryWindow,
        landmarkWindow = landmarkWindow,
        dataReferencia = dataPredictionFeatures,
        dataFeaturesSummary = dataPredictionFeaturesSummary,
        dataFeaturesSnapshot = dataPredictionFeaturesSnapshot,
        dataFeaturesLandmark = dataPredictionFeaturesLandmark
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
          Function = rlang::syms(Function),
          Description = glue("Geração da lineage {Lineage} na tabela IM_ML_{Lineage}_PREDICAO")
        ),
      names = Lineage,
      descriptions = Description,
      delimiter = "_",
      tar_skip(
        skip = featureStoreProcessedPredicao,
        name = predictionLineageTable,
        # A referencia a featureGenerationPredicao garante o registro da geracao antes da lineage
        command = {
          featureGenerationPredicao
          Function(
            sufixoTabela          = "PREDICAO",
            tabelaClientesValidos = tabelaClientesValidosPredicao,
            dataFeatures           = dataPredictionFeatures,
            summaryWindow       = summaryWindow,
            landmarkWindow       = landmarkWindow,
            dataFeaturesSummary  = dataPredictionFeaturesSummary,
            dataFeaturesSnapshot    = dataPredictionFeaturesSnapshot,
            dataFeaturesLandmark  = dataPredictionFeaturesLandmark
          )
        },
        deployment = "worker"
      )
    ),
    tar_skip(
      skip = featureStoreProcessedPredicao,
      description = "Geração da tabela IM_ML_FEATURE_STORE_PREDICAO que consolida as lineages para predição",
      name = predictionTable_FEATURE_STORE,
      command = Generate_IM_ML_FEATURE_STORE(
        sufixoTabela = "PREDICAO",
        nomesTabelas = list(!!!rlang::syms(
          ls(
            pattern = "^GenerateFeatureLineage_IM_ML_",
            sorted = TRUE,
            envir = .GlobalEnv
          ) |> 
            str_remove("GenerateFeatureLineage_IM_ML_") %>% 
            str_c("predictionLineageTable_", .)
        )),
        tabelaClientesValidos = tabelaClientesValidosPredicao,
        dataFeatures = dataPredictionFeatures,
        summaryWindow = summaryWindow,
        landmarkWindow = landmarkWindow,
        dataFeaturesSummary = dataPredictionFeaturesSummary,
        dataFeaturesSnapshot = dataPredictionFeaturesSnapshot,
        dataFeaturesLandmark = dataPredictionFeaturesLandmark
      )
    )
  )
  
  ## Exibicao da etapa de progresso
  # Processo atual
  pipelineName <- "feature engineering dos dados de predição"
  cli_progress_step(
    msg = "{cli::style_bold(cli::col_cyan('BuildPipelinePredictionData'))}: {cli::col_cyan(pipelineName)}"
  )
  
  ## Retorno da lista de nodes
  # Retorna list pipeline
  return(listPipelinePredictingData)
}
####
## Fim
#
