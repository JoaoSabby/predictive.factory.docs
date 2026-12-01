#' @title Executar a Predição do Modelo sobre a Base de Inferência
#'
#' @usage
#' PredictModel(fileModel, predictionData)
#'
#' @description
#' `r lifecycle::badge("experimental")`
#'
#' Carrega o modelo XGBoost do arquivo `.zip` gerado no ajuste, aplica-o à base de
#' inferência e retorna, para cada cliente, a classe predita e a probabilidade da classe
#' positiva junto com as colunas de contexto.
#'
#' @details
#' #. extrai o JSON do modelo para `tempdir()` e carrega-o com `xgb.load.raw()`;
#' #. constrói a `xgb.DMatrix` apenas com as features de `predictionData`, sem `TARGET` e
#'    sem as colunas de contexto (`predy_columns_key_context`);
#' #. aplica `PredictModelXGBoost()` com ponto de corte `0.5`;
#' #. junta `TARGET_PRED` e `TARGET_PROB` às colunas de contexto e posiciona
#'    `SEQUENCIA_CLIENTE` em primeiro lugar.
#'
#' Como `predictionData` é produzido por `ConsolidatePredictionData()` com as features do
#' modelo, a matriz tem exatamente as colunas usadas no treino.
#'
#' @section Fluxo Lógico:
#' `r flow_embed(flow_view(PredictModel, prefix = "##", code = FALSE,
#'   narrow = TRUE), "PredictModel_fluxo")`
#'
#' @section Funções Chamadas:
#' `r flow_embed(flow_view_deps(PredictModel, max_depth = 2,
#'   show_imports = "packages", lines = FALSE), "PredictModel_dependencias")`
#'
#' @section Ciclo de Vida:
#' Função introduzida na versão 0.1.0 do projeto, em estágio experimental: a interface
#' pode mudar entre versões 0.x sem garantia de compatibilidade.
#'
#' @section Efeitos Colaterais:
#' - extrai o arquivo JSON do modelo em `tempdir()`, sobrescrevendo arquivo existente.
#'
#' @param fileModel Caminho do arquivo `.zip` com o modelo em JSON, retornado por
#'   `FitModelXGBoost()`.
#' @param predictionData Tibble produzida por `ConsolidatePredictionData()`, com as
#'   colunas de contexto e as features do modelo.
#'
#' @returns Tibble com `SEQUENCIA_CLIENTE`, `TARGET_PRED` (fator com níveis `"Sim"` e
#'   `"Nao"`), `TARGET_PROB` (probabilidade de `"Sim"`) e as demais colunas de contexto
#'   de `predictionData`.
#'
#' @family Avaliação do Modelo
#'
#' @seealso \code{\link{PredictModelXGBoost}}, \code{\link{FitModelXGBoost}},
#'   \code{\link{BuildPipelinePrediction}}, \code{\link[xgboost]{xgb.load.raw}}
#'
#' @references
#' XGBoost Documentation: Introduction to Model IO.
#' \url{https://xgboost.readthedocs.io/en/stable/tutorials/saving_model.html}
#'
#' @examples
#' \dontrun{
#' # Pré-condição: modelo ajustado e base de inferência preprocessada
#' predictionResults <- PredictModel(
#'   fileModel = fileModel,
#'   predictionData = predictionData
#' )
#' }
#'
#' @importFrom xgboost xgb.load.raw xgb.DMatrix
#' @importFrom zip unzip
#'
#' @export
PredictModel <- function(
    fileModel,
    predictionData
){
  
  ## Carga do modelo
  # Json file model
  jsonFileModel <- zip::unzip(
    zipfile = fileModel,
    exdir = tempdir(),
    overwrite = TRUE
  )
  
  # busca binario do modelo
  dataRaw <- readBin(
    con = jsonFileModel$path[1L],
    what = "raw",
    n = file.info(jsonFileModel$path[1L])$size
  )
  
  # Carrega modelo
  fittedModel <- xgb.load.raw(
    buffer = dataRaw
  )
  
  ## Construcao da matriz de predicao
  # Gera matrix xgboost predictiion set
  xgbPredictionData <- xgb.DMatrix(
    data = predictionData |>
      select(-any_of(c("TARGET", opt("predy_columns_key_context")))),
    silent = TRUE,
    nthread = opt("predy_threads_limit")
  )
  
  ## Predicao e montagem do resultado
  # Executa predicao
  predictingResults <- PredictModelXGBoost(
    data = xgbPredictionData,
    model = fittedModel,
    positive = "Sim",
    negative = "Nao"
  ) |> 
    transmute(
      TARGET_PRED = .pred_class,
      TARGET_PROB = .pred_positive
    ) |> 
    bind_cols(
      predictionData |>
        select(any_of(opt("predy_columns_key_context")))
    ) |> 
    select(SEQUENCIA_CLIENTE, everything())
  
  ## Retorno das predicoes
  # Retorna predicoes
  return(predictingResults)
}
####
##
# 