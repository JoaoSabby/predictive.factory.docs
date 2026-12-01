#' @title Preprocessar as Features para Modelagem ou Predição
#'
#' @usage
#' PreprocessFeatures(dataset, selectedFeatures = NULL)
#'
#' @description
#' `r lifecycle::badge("experimental")`
#'
#' Aplica o data preprocessing que deixa a base numérica e completa: missing values
#' imputation com zero, one-hot encoding das variáveis de texto e conversão das colunas
#' binárias em lógicas. Na predição, recebe a lista de features do modelo e alinha as
#' colunas a ela.
#'
#' @details
#' O número de threads é \eqn{\min(12, \text{predy\_threads\_limit})} e configura
#' `collapse` e `data.table`. As etapas são:
#'
#' #. colunas inteiras: ausentes substituídos por `0L`;
#' #. colunas `double` que não são datas: ausentes substituídos por `0` e valores
#'    arredondados a seis casas;
#' #. colunas de texto que não são de contexto: convertidas em indicadoras por
#'    `mltools::one_hot()`, com remoção da coluna original;
#' #. colunas cujos valores pertencem a \eqn{\{0, 1\}}: convertidas para lógicas;
#' #. quando `selectedFeatures` é informado, alinhamento das colunas: as features ausentes
#'    na base são criadas com zero (ou `FALSE`), com aviso no console, e as colunas que não
#'    são features do modelo nem de contexto são descartadas.
#'
#' Na maioria das features do projeto, a ausência de valor indica ausência do evento (sem
#' transação, sem saldo), e zero é o valor de domínio correto. A feature selection não é
#' feita aqui, mas em `SelectFeatures()`, somente sobre a base de treino.
#'
#' ::: {.callout-important}
#' <i class="fa-solid fa-circle-exclamation"></i> **Treino e Predição:**
#' O one-hot encoding depende das categorias presentes na base. Por isso, na predição, a
#' função deve receber `selectedFeatures`: o modelo recebe exatamente as colunas com que
#' foi treinado, mesmo que uma categoria não apareça na data de predição.
#' :::
#'
#' @section Fluxo Lógico:
#' `r flow_embed(flow_view(PreprocessFeatures, prefix = "##", code = FALSE,
#'   narrow = TRUE), "PreprocessFeatures_fluxo")`
#'
#' @section Funções Chamadas:
#' `r flow_embed(flow_view_deps(PreprocessFeatures, max_depth = 2,
#'   show_imports = "packages", lines = FALSE), "PreprocessFeatures_dependencias")`
#'
#' @section Ciclo de Vida:
#' Função introduzida na versão 0.1.0 do projeto, em estágio experimental: a interface
#' pode mudar entre versões 0.x sem garantia de compatibilidade. Substitui a parte de
#' data preprocessing de `PrepareModelData()`.
#'
#' @section Efeitos Colaterais:
#' - altera a configuração global de threads de `collapse` e `data.table`;
#' - escreve no console as etapas de progresso e o aviso de features ausentes.
#'
#' @param dataset Data frame ou tibble com a coluna `TARGET` (quando houver), as colunas
#'   de contexto (`predy_columns_key_context`) e as features.
#' @param selectedFeatures Vetor de caracteres com as features do modelo, produzido por
#'   `SelectFeatures()`. `NULL` (padrão) na modelagem; obrigatório na predição.
#'
#' @returns Tibble com `TARGET` (quando houver), as colunas de contexto e as features
#'   preprocessadas.
#'
#' @family Modelagem Preditiva
#'
#' @seealso \code{\link{SelectFeatures}}, \code{\link{ConsolidateHistoricalData}},
#'   \code{\link{ConsolidatePredictionData}}, \code{\link{BuildPipelineModeling}},
#'   \code{\link[mltools]{one_hot}}
#'
#' @references
#' Kuhn, M., & Johnson, K. (2019). Feature Engineering and Selection: A Practical Approach
#' for Predictive Models. Chapman and Hall/CRC. Capítulos 5 (Encoding Categorical
#' Predictors) e 8 (Handling Missing Data).
#' \url{https://www.feat.engineering/}
#'
#' Brito, J. B. G. et al. (2024). A framework to improve churn prediction performance in
#' retail banking. Financial Innovation, 10, 17.
#' \url{https://doi.org/10.1186/s40854-023-00558-3}
#'
#' @examples
#' \dontrun{
#' # Modelagem: preprocessing da base historica
#' dataModel <- PreprocessFeatures(dataset = historicalData)
#'
#' # Predicao: mesmas colunas do modelo
#' predictionData <- PreprocessFeatures(
#'   dataset = dadosPredicao,
#'   selectedFeatures = selectedFeatures
#' )
#' }
#'
#' @importFrom mltools one_hot
#' @importFrom collapse set_collapse fmutate allv fmatch
#' @importFrom data.table as.data.table fcoalesce setDTthreads
#'
#' @export
PreprocessFeatures <- function(dataset, selectedFeatures = NULL){

  ## Configuracao de threads
  # Define o limite de threads das bibliotecas
  cli_progress_step("Data preprocessing das features")
  nThreads <- min(12L, opt("predy_threads_limit"))
  collapse::set_collapse(nthreads = nThreads)
  data.table::setDTthreads(nThreads)

  # Colunas que nao sao features
  colunasContexto <- c("TARGET", opt("predy_columns_key_context"))

  ## Missing values imputation
  # Substitui ausentes numericos por zero
  cli_progress_step("Missing values imputation com zero")
  dataModel <- data.table::as.data.table(dataset) |>
    collapse::fmutate(across(where(is.integer), data.table::fcoalesce, 0L)) |>
    collapse::fmutate(across(
      .cols = where(function(x) (!lubridate::is.Date(x) && is.double(x))),
      .fns = function(x){round(data.table::fcoalesce(x, 0), digits = 6L)}
    ))

  ## One-hot encoding
  # Busca colunas de texto que nao sao de contexto
  colDummies <- setdiff(
    colnames(select(dataModel, where(~ is.character(.x)))),
    colunasContexto
  )

  # Converte as colunas de texto em indicadoras
  if(length(colDummies) > 0L){
    cli_progress_step("One-hot encoding de {length(colDummies)} feature{?s} categórica{?s}")
    dataModel <- mltools::one_hot(
      dt = dataModel,
      cols = colDummies,
      dropCols = TRUE
    )
  }

  ## Features binarias
  # Identifica colunas com valores apenas 0 e 1
  cli_progress_step("Conversão de features binárias em lógicas")
  colunasCandidatas <- setdiff(colnames(dataModel), colunasContexto)
  colsBin <- colunasCandidatas[
    vapply(
      X = dataModel[, colunasCandidatas, with = FALSE],
      FUN = \(x){collapse::allv((collapse::fmatch(x, c(0L, 1L), overid = 2L, nomatch = 0L) > 0L), value = TRUE)},
      FUN.VALUE = logical(1L),
      USE.NAMES = FALSE
    )
  ]

  # Converte as colunas binarias para logical
  if(length(colsBin) > 0L){
    dataModel <- dataModel |>
      collapse::fmutate(across(all_of(colsBin), as.logical))
  }

  ## Alinhamento com as features do modelo
  # Somente na predicao, quando a lista de features e informada
  if(!is.null(selectedFeatures)){

    # Cria com zero as features do modelo ausentes na base
    ausentes <- setdiff(selectedFeatures, colnames(dataModel))
    if(length(ausentes) > 0L){
      cli::cli_alert_warning("Features do modelo ausentes na base, criadas com zero: {.val {ausentes}}")
      for(coluna in ausentes){
        data.table::set(dataModel, j = coluna, value = 0L)
      }
    }

    # Mantem as colunas de contexto e as features do modelo, na ordem do modelo
    dataModel <- dataModel |>
      select(any_of(colunasContexto), all_of(selectedFeatures))
  }

  ## Retorno
  # Converte para tibble e encerra
  dataModel <- tibble::as_tibble(dataModel)
  cli_progress_done()
  return(dataModel)
}
####
## Fim
#
