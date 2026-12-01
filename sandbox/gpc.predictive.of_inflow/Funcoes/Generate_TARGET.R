#' @title Gerar o Target OF_INFLOW
#'
#' @usage
#' Generate_TARGET(
#'   tabelaClientesValidosTreino,
#'   targetModel,
#'   dataReferencia,
#'   dataTargetStart,
#'   dataTargetLimit,
#'   predictionHorizon
#' )
#'
#' @description
#' `r lifecycle::badge("experimental")`
#'
#' Gera a tabela in-memory `IM_ML_TARGET_{targetModel}` com o target do modelo de entrada
#' de consentimento de Open Finance (`OF_INFLOW`): `TARGET` é verdadeiro para o cliente válido
#' cujo primeiro consentimento de entrada ocorreu no período do target.
#'
#' @details
#' #. atualiza o histórico do primeiro consentimento de entrada até `dataReferencia`, por
#'    meio de `Update_OF_HIST_PRIMEIRO_CONSENT_INFLOW()`;
#' #. une os clientes válidos de treino aos clientes com `PRIMEIRO_CONSENT_INFLOW` entre
#'    `dataTargetStart` e `dataTargetLimit`;
#' #. atribui `TARGET = 1` a esses clientes e `0` aos demais;
#' #. grava `SEQUENCIA_CLIENTE`, `DATA_REFERENCIA_TARGET`, `HORIZONTE_PREDITIVO` e `TARGET`
#'    com `DbCreateTableMemoryFromQuery()`.
#'
#' É chamada pelo node `table_TARGET` de `BuildPipelineHistoricalData()`, no
#' predictive.factory. Cada projeto preditivo define a sua `Generate_TARGET()`; é a única
#' função do pipeline que pertence ao projeto, e não ao motor.
#'
#' @section Fluxo Lógico:
#' `r flow_embed(flow_view(Generate_TARGET, prefix = "##", code = FALSE,
#'   narrow = TRUE), "Generate_TARGET_fluxo")`
#'
#' @section Funções Chamadas:
#' `r flow_embed(flow_view_deps(Generate_TARGET, max_depth = 2,
#'   show_imports = "packages", lines = FALSE), "Generate_TARGET_dependencias")`
#'
#' @section Ciclo de Vida:
#' Função introduzida na versão 0.1.0 do projeto, em estágio experimental: a interface
#' pode mudar entre versões 0.x sem garantia de compatibilidade.
#'
#' @section Efeitos Colaterais:
#' - atualiza a tabela `OF_HIST_PRIMEIRO_CONSENT_INFLOW` no Oracle;
#' - remove, se existir, e recria a tabela `IM_ML_TARGET_{targetModel}` no Oracle.
#'
#' @param tabelaClientesValidosTreino Nome da tabela de clientes válidos de treino,
#'   produzida por `DefineValidCustomers()`.
#' @param targetModel Nome do target, em maiúsculas.
#' @param dataReferencia Data de referência do target de treino.
#' @param dataTargetStart Data inicial do período do target.
#' @param dataTargetLimit Data final do período do target.
#' @param predictionHorizon Inteiro com o horizonte preditivo, em meses.
#'
#' @returns Nome da tabela do target no Oracle, invisível.
#'
#' @family Geração do Target
#'
#' @seealso \code{\link{BuildPipelineHistoricalData}}, \code{\link{Update_OF_HIST_PRIMEIRO_CONSENT_INFLOW}}
#'
#' @references
#' Brito, J. B. G. et al. (2024). A framework to improve churn prediction performance in
#' retail banking. Financial Innovation, 10, 17.
#' \url{https://doi.org/10.1186/s40854-023-00558-3}
#'
#' @examples
#' \dontrun{
#' Generate_TARGET(
#'   tabelaClientesValidosTreino = "IM_ML_CLIENTES_VALIDOS_TREINO",
#'   targetModel = "OF_INFLOW",
#'   dataReferencia = "2026-09-01",
#'   dataTargetStart = "2026-09-01",
#'   dataTargetLimit = "2026-11-30",
#'   predictionHorizon = 3L
#' )
#' }
#'
#' @importFrom dplyr left_join filter distinct transmute coalesce
#' @importFrom stringr str_c
#'
#' @export
Generate_TARGET <- function(
    tabelaClientesValidosTreino,
    targetModel,
    dataReferencia,
    dataTargetStart,
    dataTargetLimit,
    predictionHorizon
){

  # Nome da tabela
  nomeTabela <- str_c("IM_ML_TARGET_", targetModel)

  # Atualiza historico do primeiro consentimento de open finance inflow dos clientes
  Update_OF_HIST_PRIMEIRO_CONSENT_INFLOW(dataReferencia)
  
  # Cria tabela temporaria 
  Db(tabelaClientesValidosTreino) |> 
    left_join(
      Db("OF_HIST_PRIMEIRO_CONSENT_INFLOW") |> 
        filter(
          (PRIMEIRO_CONSENT_INFLOW >= dataTargetStart),
          (PRIMEIRO_CONSENT_INFLOW <= dataTargetLimit)
        ) |> 
        distinct(SEQUENCIA_CLIENTE) |> 
        transmute(
          SEQUENCIA_CLIENTE = !!DbCastTo_SEQUENCIA_CLIENTE(SEQUENCIA_CLIENTE),
          TARGET = !!DbCastToLogical(TRUE)
        ),
      by = "SEQUENCIA_CLIENTE"
    ) |> 
    transmute(
      SEQUENCIA_CLIENTE,
      DATA_REFERENCIA_TARGET = dataReferencia,
      HORIZONTE_PREDITIVO = predictionHorizon,
      TARGET = coalesce(TARGET, as.integer(0L))
    ) |> 
    DbCast(
      SEQUENCIA_CLIENTE = DbCastTo_SEQUENCIA_CLIENTE(),
      DATA_REFERENCIA_TARGET = DbCastToDate(),
      HORIZONTE_PREDITIVO = DbCastToInteger(2L),
      TARGET = DbCastToLogical()
    ) |> 
    DbCreateTableMemoryFromQuery(nomeTabela)
  
  # Retorna sucesso
  return(invisible(nomeTabela))
}
####
## Fim
#
