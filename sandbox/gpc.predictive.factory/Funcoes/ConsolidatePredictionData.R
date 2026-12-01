#' @title Consolidar a Feature Store de Predição em Memória
#'
#' @usage
#' ConsolidatePredictionData(table_FEATURE_STORE, selectedFeatures)
#'
#' @description
#' `r lifecycle::badge("experimental")`
#'
#' Lê a feature store de predição do Oracle, seleciona as colunas de contexto e as
#' features em ordem alfabética e aplica o data preprocessing com as mesmas features do
#' modelo.
#'
#' @details
#' É chamada pelo node `predictionData` de `BuildPipelinePrediction()`. As features são
#' todas as colunas da tabela, em ordem alfabética, e as colunas de contexto da opção
#' `predy_columns_key_context` são posicionadas no início. O data preprocessing é feito
#' por `PreprocessFeatures()` com `selectedFeatures`, de modo que a base de predição tenha
#' exatamente as colunas usadas no treino do modelo.
#'
#' @section Fluxo Lógico:
#' `r flow_embed(flow_view(ConsolidatePredictionData, prefix = "##", code = FALSE,
#'   narrow = TRUE), "ConsolidatePredictionData_fluxo")`
#'
#' @section Funções Chamadas:
#' `r flow_embed(flow_view_deps(ConsolidatePredictionData, max_depth = 2,
#'   show_imports = "packages", lines = FALSE), "ConsolidatePredictionData_dependencias")`
#'
#' @section Ciclo de Vida:
#' Função introduzida na versão 0.1.0 do projeto, em estágio experimental: a interface
#' pode mudar entre versões 0.x sem garantia de compatibilidade.
#'
#' @section Efeitos Colaterais:
#' - transfere a feature store do Oracle para a memória do R;
#' - escreve no console as etapas de progresso.
#'
#' @param table_FEATURE_STORE Vetor de caracteres de comprimento 1 com o nome da feature
#'   store de predição (`IM_ML_FEATURE_STORE_PREDICAO`).
#' @param selectedFeatures Vetor de caracteres com as features do modelo, produzido por
#'   `SelectFeatures()` no node `selectedFeatures`.
#'
#' @returns Tibble invisível com os dados preprocessados para predição.
#'
#' @family Feature Store
#'
#' @seealso \code{\link{PreprocessFeatures}}, \code{\link{SelectFeatures}},
#'   \code{\link{BuildPipelinePrediction}}
#'
#' @references
#' dbplyr: A dplyr back end for databases.
#' \url{https://dbplyr.tidyverse.org/}
#'
#' @examples
#' \dontrun{
#' # Requer a lista de features do modelo
#' predictionData <- ConsolidatePredictionData(
#'   table_FEATURE_STORE = "IM_ML_FEATURE_STORE_PREDICAO",
#'   selectedFeatures = selectedFeatures
#' )
#' }
#'
#' @export
ConsolidatePredictionData <- function(
    table_FEATURE_STORE,
    selectedFeatures
){
  
  ## Inicio da etapa de progresso
  idProcess <- cli_progress_step(
    msg = "Preparação dos dados para predição",
    msg_done = "Processo de preparação dos dados para predição concluído",
    msg_failed = "Falha na função {.fn ConsolidatePredictionData}"
  )
  
  ## Definicao das colunas
  # Busca nome das colunas
  features <- sort(colnames(Db(table_FEATURE_STORE, exibirTabela = FALSE)))
  
  ## Coleta e preprocessamento
  # Prepara dados para predicao
  predictionData <- Db(table_FEATURE_STORE, exibirTabela = FALSE) |> 
    collect() |> 
    select(
      any_of(opt("predy_columns_key_context")), !!features
    ) |> 
    PreprocessFeatures(
      selectedFeatures = selectedFeatures
    )
  
  cli_progress_done(idProcess)
  
  ## Retorno dos dados de predicao
  # Retorna os dados para predicao
  return(invisible(predictionData))
}
####
## Fim
# 
