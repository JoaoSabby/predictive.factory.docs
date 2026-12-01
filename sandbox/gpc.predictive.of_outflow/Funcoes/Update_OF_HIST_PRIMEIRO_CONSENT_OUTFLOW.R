#' Carrega historico de consentimentos de open finance outflow 
#'
#' @returns Tabela no Oracle OF_HIST_PRIMEIRO_CONSENT_OUTFLOW
#' @export
#'
#' @examples
Update_OF_HIST_PRIMEIRO_CONSENT_OUTFLOW <- function(dataReferencia){
  
  # Verifica se ja possui registros na data referencia
  existeRegistro <- Db("OF_HIST_PRIMEIRO_CONSENT_OUTFLOW") |> 
    filter(
      (PRIMEIRO_CONSENT_OUTFLOW >= dataReferencia)
    ) |> 
    DbExists()
  
  # Se tabela ja esta carregada na data de referencia
  if(existeRegistro){
    
    # Retorno invisivel de sucesso
    return(invisible(TRUE))
  }
  
  # Historico de consentimentos de open finance outflow
  Db("TRANSM_CONSENTIMENTO_CLI_BTO") |> 
    filter(
      (SITUACAO_CONSENTIMENTO == "AUTHORISED")
    ) |> 
    group_by(SEQUENCIA_CLIENTE) |>
    summarise(
      PRIMEIRO_CONSENT_OUTFLOW = min(DATA_REFERENCIA)
    ) |> 
    ungroup() |> 
    distinct(SEQUENCIA_CLIENTE, PRIMEIRO_CONSENT_OUTFLOW) |> 
    DbCast(
      SEQUENCIA_CLIENTE = DbCastTo_SEQUENCIA_CLIENTE(),
      PRIMEIRO_CONSENT_OUTFLOW = DbCastToDate()
    ) |> 
    DbCreateTableFromQuery("OF_HIST_PRIMEIRO_CONSENT_OUTFLOW")
  
  # Retorno invisivel de sucesso
  return(invisible(TRUE))
}
####
## Fim
#
