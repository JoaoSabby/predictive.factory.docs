#' @title Injetar Hint de Paralelismo em Consultas do dbplyr
#' 
#' @usage DbInjectHintParallel(query, degree = "AUTO")
#' 
#' @description Modifica a instrução SQL gerada por um objeto tbl_lazy para incluir 
#' a diretiva de processamento paralelo imediatamente apos a clausula SELECT.
#' 
#' @details A execução paralela no Oracle Database otimiza operações de varredura completa 
#' de tabelas (Full Table Scans) e junções de grandes volumes de dados. Ao receber o 
#' hint PARALLEL, o Query Coordinator (QC) particiona os dados de entrada em 
#' unidades menores chamadas grânulos (granules). Cada grânulo é processado por 
#' um Parallel Execution Server (PX Server) distinto. O parâmetro AUTO transfere ao 
#' Oracle a responsabilidade de definir o Grau de Paralelismo (Degree of Parallelism 
#' ou DOP) ideal, considerando a carga atual do servidor e os limites configurados no 
#' Resource Manager. Matematicamente, a estimativa do tempo de resposta paralelo 
#' ideal pode ser expressa pela equação estrutural da lei de Amdahl modificada:
#' $$T_{paralelo} = \frac{T_{serial}}{DOP} + T_{overhead}$$
#' Onde $T_{overhead}$ representa o custo de latência na comunicação entre o QC e os 
#' processos filhos, crescendo exponencialmente caso o limite de hardware seja 
#' superado. A indevida aplicação deste hint em consultas transacionais de curtíssima 
#' duração degradará a performance global do sistema gerenciador.
#' 
#' @param query Objeto do tipo tbl_lazy criado a partir da função dplyr::tbl().
#' @param degree String definindo o grau de paralelismo. Padrão definido como "AUTO".
#' Pode receber valores numéricos como "4" ou "8".
#' 
#' @return Retorna um objeto tbl_lazy referenciando a instrução SQL modificada.
#' 
#' @seealso dplyr::tbl, dbplyr::remote_query
#' 
#' @references Oracle Database VLDB and Partitioning Guide. Oracle Corporation.
#' 
#' @examples
#' \dontrun{
#'   baseQuery <- dplyr::tbl(con, "CLIENTE")
#'   parallelQuery <- DbInjectHintParallel(baseQuery)
#'   dplyr::collect(parallelQuery)
#' }
#' @export
DbInjectHint_PARALLEL <- function(query, degree = "AUTO") {
  
  # Montar a string do hint baseada no grau de paralelismo informado
  hintString <- paste0("/*+ PARALLEL(", degree, ") */")
  
  # Invocar a funcao base de injecao para processar a substituicao na arvore do dbplyr
  finalQuery <- DbInjectHint(query = query, hint = hintString)
  
  # Retornar o novo objeto dbplyr estruturado
  return(finalQuery)
}
####
## Fim
# 
