#' Posiciona data no ultimo dia do mes
#'
#' @param data 
#'
#' @return
#' @export
#'
#' @examples
DataNoUltimoDia <- function(data){
  
  # Ajusta para formato de data
  data <- ymd(data)
  
  # Dia primeiro
  day(data) <- 1L
  
  # Ultimo dia do mes
  day(data) <- days_in_month(data)
  
  # Retorno da funcao
  return(data)
}
####
## Fim
#