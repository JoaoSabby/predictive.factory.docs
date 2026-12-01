#' Busca maior data da data de referencia
#'
#' @param tabela 
#'
#' @return
#' @export
#'
#' @examples
DbDataMax <- function(tabela = "HISTORICO_CLIENTE", amostra = FALSE){

  # Se esta processando amostra
  if(amostra){
    FuncaoDb <- Adb
  } else {
    FuncaoDb <- Db
  }

  # Coleta a data maxima da tabela
  dbDataMax <- FuncaoDb(tabela) |> 
    summarise(DbDataMax = max(DATA_REFERENCIA, na.rm = TRUE)) |> 
    collect() |> 
    pull(DbDataMax) |> 
    ymd()
  
  # Retorna data maxima
  return(dbDataMax) 
}
####
## Fim
#
