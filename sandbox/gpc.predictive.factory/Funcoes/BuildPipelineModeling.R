#' @title Construir o Pipeline de Modelagem Preditiva
#'
#' @usage
#' BuildPipelineModeling()
#'
#' @description
#' `r lifecycle::badge("experimental")`
#'
#' Cria os nodes de modelagem: data preprocessing da base histórica, divisão em treino e
#' holdout, feature selection, hyperparameter tuning, ajuste do modelo final e avaliação
#' do desempenho no holdout.
#'
#' @details
#' A divisão treino e holdout usa `rsample::initial_split()` estratificada por `TARGET`,
#' com a proporção de treino definida pela opção `predy_training_set_prop`. A feature
#' selection é calculada somente no treino, e a lista resultante é aplicada ao treino e
#' ao holdout; assim, o holdout não influencia nenhuma decisão do modelo. A descrição do
#' node de tuning informa o motor da opção `predy_engine_model`.
#'
#' @section Nodes do Pipeline:
#' +-----------------------+-------------------------------------------------------------+
#' | Node                  | Descrição, comando e dependências                           |
#' +=======================+=============================================================+
#' | `dataModel`           | Data preprocessing da base histórica. Comando:              |
#' |                       | `PreprocessFeatures()`. Depende de: `historicalData`.       |
#' +-----------------------+-------------------------------------------------------------+
#' | `splitSet`            | Divisão estratificada em treino e holdout. Comando:         |
#' |                       | `initial_split()`. Depende de: `dataModel`.                 |
#' +-----------------------+-------------------------------------------------------------+
#' | `trainingSet`         | Porção de treino. Comando: `training()`. Depende de:        |
#' |                       | `splitSet`.                                                 |
#' +-----------------------+-------------------------------------------------------------+
#' | `holdoutSet`          | Porção de holdout. Comando: `testing()`. Depende de:        |
#' |                       | `splitSet`.                                                 |
#' +-----------------------+-------------------------------------------------------------+
#' | `selectedFeatures`    | Feature selection na base de treino. Comando:               |
#' |                       | `SelectFeatures()`. Depende de: `trainingSet`.              |
#' +-----------------------+-------------------------------------------------------------+
#' | `trainingSetFeatures` | Treino restrito a `TARGET` e às features selecionadas.      |
#' |                       | Depende de: `trainingSet`, `selectedFeatures`.              |
#' +-----------------------+-------------------------------------------------------------+
#' | `holdoutSetFeatures`  | Holdout restrito a `TARGET` e às features selecionadas.     |
#' |                       | Depende de: `holdoutSet`, `selectedFeatures`.               |
#' +-----------------------+-------------------------------------------------------------+
#' | `hyperParams`         | Hyperparameter tuning. Comando: `TuneModel()`. Depende de:  |
#' |                       | `trainingSetFeatures`.                                      |
#' +-----------------------+-------------------------------------------------------------+
#' | `fileModel`           | Ajuste do modelo preditivo. Comando: `FitModel()`. Formato: |
#' |                       | `"file"`. Depende de: `trainingSetFeatures`, `hyperParams`. |
#' +-----------------------+-------------------------------------------------------------+
#' | `performanceMetrics`  | Desempenho no holdout. Comando: `EvaluateModel()`. Depende  |
#' |                       | de: `fileModel`, `holdoutSetFeatures`.                      |
#' +-----------------------+-------------------------------------------------------------+
#'
#' @section Funções Chamadas:
#' `r flow_embed(flow_view_deps(BuildPipelineModeling, max_depth = 2,
#'   show_imports = "packages", lines = FALSE), "BuildPipelineModeling_dependencias")`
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
#' @seealso \code{\link{BuildPipeline}}, \code{\link{PreprocessFeatures}},
#'   \code{\link{SelectFeatures}}, \code{\link{TuneModel}}, \code{\link{FitModel}},
#'   \code{\link{EvaluateModel}}, \code{\link[rsample]{initial_split}}
#'
#' @references
#' Hastie, T., Tibshirani, R., & Friedman, J. (2009). The Elements of Statistical Learning
#' (2a ed.). Springer. Capítulo 7: Model Assessment and Selection.
#' \url{https://hastie.su.domains/ElemStatLearn/}
#'
#' Brito, J. B. G. et al. (2024). A framework to improve churn prediction performance in
#' retail banking. Financial Innovation, 10, 17.
#' \url{https://doi.org/10.1186/s40854-023-00558-3}
#'
#' rsample: General Resampling Infrastructure.
#' \url{https://rsample.tidymodels.org/}
#'
#' @examples
#' \dontrun{
#' # Pre-condicao: opcoes definidas por DefineOptions()
#' listPipelineModeling <- BuildPipelineModeling()
#' }
#'
#' @importFrom targets tar_target
#' @importFrom rsample initial_split training testing
#' @importFrom dplyr select all_of
#'
#' @export
BuildPipelineModeling <- function(){

  ## Construcao dos nodes de modelagem
  # Constroi pipeline
  listPipelineModeling <- list(
    tar_target(
      description = "Data preprocessing dos dados históricos (historicalData) para dados de modelagem (dataModel)",
      name = dataModel,
      command = PreprocessFeatures(
        dataset = historicalData
      )
    ),
    tar_target(
      description = "Split dos dados de modelagem (dataModel) em treino (trainingSet) e holdout (holdoutSet)",
      name = splitSet,
      command = initial_split(
        data = dataModel,
        prop = opt("predy_training_set_prop"),
        strata = "TARGET"
      )
    ),
    tar_target(
      description = "Extrai porção de treino (trainingSet)",
      name = trainingSet,
      command = training(
        x = splitSet
      )
    ),
    tar_target(
      description = "Extrai porção de holdout (holdoutSet)",
      name = holdoutSet,
      command = testing(
        x = splitSet
      )
    ),
    tar_target(
      description = "Feature selection por filtros na base de treino",
      name = selectedFeatures,
      command = SelectFeatures(
        trainingSet = trainingSet
      )
    ),
    tar_target(
      description = "Restringe o treino ao TARGET e às features selecionadas",
      name = trainingSetFeatures,
      command = trainingSet |>
        select(TARGET, all_of(selectedFeatures))
    ),
    tar_target(
      description = "Restringe o holdout ao TARGET e às features selecionadas",
      name = holdoutSetFeatures,
      command = holdoutSet |>
        select(TARGET, all_of(selectedFeatures))
    ),
    tar_target(
      description = glue("Hyperparameter tuning para {opt('predy_engine_model')}"),
      name = hyperParams,
      command = TuneModel(
        trainingSet = trainingSetFeatures
      )
    ),
    tar_target(
      description = "Ajuste do modelo preditivo",
      name = fileModel,
      command = FitModel(
        trainingSet = trainingSetFeatures,
        hyperParams = hyperParams
      ),
      format = "file"
    ),
    tar_target(
      description = "Calcula o desempenho preditivo do modelo no holdout",
      name = performanceMetrics,
      command = EvaluateModel(
        fileModel = fileModel,
        holdoutSet = holdoutSetFeatures
      )
    )
  )

  ## Exibicao da etapa de progresso
  # Processo atual
  pipelineName <- "construção do modelo preditivo"
  cli_progress_step("{cli::style_bold(cli::col_cyan('BuildPipelineModeling'))}: {cli::col_cyan(pipelineName)}")

  ## Retorno da lista de nodes
  # Retorna list do pipeline
  return(listPipelineModeling)
}
####
## Fim
#
