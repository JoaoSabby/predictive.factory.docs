#' Atualiza historico de consentimentos de open finance inflow 
#'
#' @param dataReferencia Data de referencia para ver se ja processou o mes
#'
#' @returns Tabela no Oracle OF_HIST_PRIMEIRO_CONSENT_INFLOW
#' @export
#'
#' @examples
Update_OF_HIST_PRIMEIRO_CONSENT_INFLOW <- function(dataReferencia){
  
  # Verifica se ja possui registros na data referencia
  existeRegistro <- Db("OF_HIST_PRIMEIRO_CONSENT_INFLOW") |> 
    filter(
      (PRIMEIRO_CONSENT_INFLOW >= dataReferencia)
    ) |> 
    DbExists()
  
  # Se tabela ja esta carregada na data de referencia
  if(existeRegistro){
    
    # Retorno invisivel de sucesso
    return(invisible(TRUE))
  }
  
  # SELECT max(DATA_REFERENCIA) FROM RECEPT_CONSENTIMENTO_CLI_BTO;
  # Historico de consentimentos de open finance inflow
  Db("RECEPT_CONSENTIMENTO_CLI_BTO") |> 
    filter(
      (COD_SITUACAO_CONSENTIMENTO == 1L) # AUTHORISED
    ) |> 
    group_by(SEQUENCIA_CLIENTE) |>
    summarise(
      PRIMEIRO_CONSENT_INFLOW = min(DATA_REFERENCIA, na.rm = TRUE)
    ) |> 
    ungroup() |> 
    distinct(SEQUENCIA_CLIENTE, PRIMEIRO_CONSENT_INFLOW) |> 
    DbCast(
      SEQUENCIA_CLIENTE = DbCastTo_SEQUENCIA_CLIENTE(),
      PRIMEIRO_CONSENT_INFLOW = DbCastToDate()
    ) |> 
    DbCreateTableFromQuery("OF_HIST_PRIMEIRO_CONSENT_INFLOW")
  
  # Retorna sucesso
  return(invisible(TRUE))
}
####
## Fim
#
