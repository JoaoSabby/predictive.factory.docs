#' @title Selecionar Features por Filtros Não Supervisionados
#'
#' @usage
#' SelectFeatures(trainingSet)
#'
#' @description
#' `r lifecycle::badge("experimental")`
#'
#' Aplica feature selection pelo método filter sobre a base de treino e devolve a lista
#' das features mantidas. Os três filtros são não supervisionados: zero variance,
#' near-zero variance e correlation.
#'
#' @details
#' Os filtros são calculados somente na base de treino (`trainingSet`), para que o
#' holdout não influencie nenhuma decisão do modelo. A lista resultante é aplicada ao
#' treino, ao holdout e à predição. As colunas `TARGET` e de contexto
#' (`predy_columns_key_context`) nunca são avaliadas. As etapas são:
#'
#' #. **zero variance:** remove features constantes, por
#'    `sbyops::sby_select_non_constant()`;
#' #. **near-zero variance:** remove features cuja moda ocorre em proporção igual ou
#'    superior a `predy_features_modal_frequency_threshold` (padrão 0,995), por
#'    `sbyops::sby_select_modal_frequency()`;
#' #. **correlation:** em cada par de features com correlação igual ou superior a
#'    `predy_features_correlation_threshold` (padrão 0,995), mantém apenas uma, por
#'    `sbyops::sby_select_correlation()`.
#'
#' A lista é registrada como o artefato `SELECT_FEATURES_FILTER`, com os limiares usados,
#' e os métodos correspondem aos identificadores 8 (`ZERO_VARIANCE_FILTER`), 9
#' (`NEAR_ZERO_VARIANCE_FILTER`) e 10 (`CORRELATION_FILTER`) de `ML_LIBRARY_METHOD`.
#'
#' @section Fluxo Lógico:
#' `r flow_embed(flow_view(SelectFeatures, prefix = "##", code = FALSE,
#'   narrow = TRUE), "SelectFeatures_fluxo")`
#'
#' @section Funções Chamadas:
#' `r flow_embed(flow_view_deps(SelectFeatures, max_depth = 2,
#'   show_imports = "packages", lines = FALSE), "SelectFeatures_dependencias")`
#'
#' @section Ciclo de Vida:
#' Função introduzida na versão 0.1.0 do projeto, em estágio experimental: a interface
#' pode mudar entre versões 0.x sem garantia de compatibilidade. Substitui a parte de
#' feature selection de `PrepareModelData()`.
#'
#' @section Efeitos Colaterais:
#' - altera a configuração de `sbyops` (limiares de uso de Fortran e BLAS e número de
#'   threads);
#' - escreve no console as etapas de progresso.
#'
#' @param trainingSet Tibble de treino, produzido por `PreprocessFeatures()` e
#'   `rsample::training()`, com `TARGET`, colunas de contexto e features.
#'
#' @returns Vetor de caracteres com os nomes das features mantidas, em ordem alfabética.
#'
#' @family Modelagem Preditiva
#'
#' @seealso \code{\link{PreprocessFeatures}}, \code{\link{BuildPipelineModeling}},
#'   \code{\link{Publish_ML_MODEL_ARTIFACT}}
#'
#' @references
#' Guyon, I., & Elisseeff, A. (2003). An introduction to variable and feature selection.
#' Journal of Machine Learning Research, 3, 1157-1182.
#' \url{https://www.jmlr.org/papers/v3/guyon03a.html}
#'
#' Kuhn, M., & Johnson, K. (2019). Feature Engineering and Selection: A Practical Approach
#' for Predictive Models. Chapman and Hall/CRC. Capítulo 10 (Feature Selection Overview).
#' \url{https://www.feat.engineering/}
#'
#' @examples
#' \dontrun{
#' # Pre-condicao: opcoes definidas por DefineOptions()
#' selectedFeatures <- SelectFeatures(trainingSet = trainingSet)
#' }
#'
#' @importFrom sbyops sby_config sby_select_non_constant sby_select_modal_frequency
#'   sby_select_correlation
#'
#' @export
SelectFeatures <- function(trainingSet){

  ## Configuracao de threads
  # Define o limite de threads do sbyops
  cli_progress_step("Feature selection por filtros na base de treino")
  nThreads <- min(12L, opt("predy_threads_limit"))
  sbyops::sby_config(
    sby_config_start_fortran = 10000L,
    sby_config_start_blas = 100000L,
    sby_config_max_threads = nThreads
  )

  # Colunas que nao sao avaliadas pelos filtros
  colunasContexto <- opt("predy_columns_key_context")

  ## Zero variance
  # Remove features constantes
  cli_progress_step("Zero variance filter")
  dataFeatures <- sbyops::sby_select_non_constant(
    .data = trainingSet,
    -any_of("TARGET"), -any_of(colunasContexto)
  )

  ## Near-zero variance
  # Remove features com moda excessivamente frequente
  thresholdFrequency <- opt("predy_features_modal_frequency_threshold")
  cli_progress_step("Near-zero variance filter: moda em {thresholdFrequency * 100}% ou mais dos registros")
  dataFeatures <- sbyops::sby_select_modal_frequency(
    .data = dataFeatures,
    -any_of("TARGET"), -any_of(colunasContexto),
    threshold = thresholdFrequency
  )

  ## Correlation
  # Remove uma feature de cada par altamente correlacionado
  thresholdCorrelation <- opt("predy_features_correlation_threshold")
  cli_progress_step("Correlation filter: correlação de {thresholdCorrelation * 100}% ou mais")
  dataFeatures <- sbyops::sby_select_correlation(
    .data = dataFeatures,
    -any_of("TARGET"), -any_of(colunasContexto),
    threshold = thresholdCorrelation
  )

  ## Retorno
  # Lista das features mantidas
  selectedFeatures <- sort(setdiff(colnames(dataFeatures), c("TARGET", colunasContexto)))
  cli::cli_alert_info("{length(selectedFeatures)} features mantidas de {ncol(trainingSet) - sum(colnames(trainingSet) %in% c('TARGET', colunasContexto))}")
  cli_progress_done()
  return(selectedFeatures)
}
####
## Fim
#
