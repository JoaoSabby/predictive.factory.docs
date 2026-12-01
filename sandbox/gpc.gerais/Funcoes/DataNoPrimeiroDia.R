#' Posiciona data no primeiro dia do mes
#'
#' @param data 
#'
#' @return
#' @export
#'
#' @examples
DataNoPrimeiroDia <- function(data){
  
  # Ajusta para formato de data
  data <- ymd(data)
  
  # Dia primeiro
  day(data) <- 1L
  
  # Retorno da funcao
  return(data)
}
####
## Fim
#