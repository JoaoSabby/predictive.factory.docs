#' @title Injetar Hint de Estatísticas de Execução em Consultas do dbplyr
#' 
#' @usage DbInjectHint_GATHER_PLAN_STATISTICS(query)
#' 
#' @description Insere a diretiva GATHER_PLAN_STATISTICS na instrução SQL gerada pelo
#' 
#' pacote dbplyr para forçar a coleta de métricas de I/O e CPU.
#' @details Este hint altera o comportamento analítico do ambiente de execução do Oracle. 
#' Em condições normais, o banco de dados armazena apenas o plano estimado na Shared 
#' Pool para minimizar o consumo de memória RAM. Ao injetar esta diretiva, o 
#' banco de dados é instruído a alocar recursos adicionais para rastrear e medir 
#' o processamento real de cada operação da árvore de execução (Execution Plan). 
#' As métricas coletadas incluem a cardinalidade real (Actual Rows), o número de 
#' blocos lógicos lidos da memória (Buffers), as leituras físicas de disco (Reads) 
#' e o tempo de uso da CPU (A-Time). Esses dados são mapeados diretamente para a 
#' visão dinâmica de performance V$SQL_PLAN_STATISTICS_ALL. A presença deste hint 
#' adiciona uma sobrecarga sistêmica (overhead) mensurável ao tempo de execução, 
#' justificando seu uso exclusivo para auditoria, diagnóstico e resolução de 
#' gargalos de performance (troubleshooting), jamais em fluxos de produção contínua.
#' 
#' @param query Objeto do tipo tbl_lazy criado a partir da função dplyr::tbl().
#' 
#' @return Retorna um objeto tbl_lazy referenciando a instrução SQL modificada.
#' 
#' @seealso dplyr::tbl, dbplyr::remote_query
#' 
#' @references Oracle Database SQL Tuning Guide. Oracle Corporation.
#' 
#' @examples
#' #' \dontrun{
#'   baseQuery <- dplyr::tbl(con, "CLIENTE")
#'   statsQuery <- DbInjectHintGatherPlanStatistics(baseQuery)
#'   dplyr::collect(statsQuery)
#' }
#' @export
DbInjectHint_GATHER_PLAN_STATISTICS <- function(query) {
  
  # Definir a string estatica do hint de coleta de metricas
  hintString <- "/*+ GATHER_PLAN_STATISTICS */"
  
  # Invocar a funcao base de injecao para processar a modificacao textual
  finalQuery <- DbInjectHint(query = query, hint = hintString)
  
  # Retornar o novo objeto dbplyr estruturado
  return(finalQuery)
}
####
## Fim
# 