# Ajuste collect
# collect <- function(x, ...){
# 
#   dados <- x |>
#     dplyr::ungroup() |>
#     dplyr::collect() |>
#     dplyr::mutate_if(lubridate::is.POSIXct, base::as.Date)
# 
#   return(dados)
# }
collect <- function(x, ...){
  
  # Preparar os tipos antes da coleta quando a consulta usa DuckDB.
  if("tbl_duckdb_connection" %in% class(x)){
    x <- DuckdbCollect(x)
  }
  
  # Ajusta datas
  resultado <- x |>
    dplyr::ungroup() |>
    dplyr::collect() |>
    dplyr::mutate(
      across(
        where(is.POSIXct) & !contains(
          c(
            'DATA_HORA_INCLUSAO',
            'DATA_HORA_EXPIRACAO', 
            'DATA_HORA_REVOGACAO', 
            'DATA_HORA_INICIAL_TRANSACAO', 
            'DATA_HORA_FINAL_TRANSACAO', 
            'DATA_HORA_TROCA_SITUACAO'
          )
        ),
        as.Date
      )
    )
  
  return(resultado)
}
####
## Fim
# 