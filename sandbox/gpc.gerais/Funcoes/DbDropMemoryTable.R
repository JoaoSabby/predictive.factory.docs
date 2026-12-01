#' Deletar tabela Oracle INMEMORY
#'
#' @param nomeTabela Nome da tabela INMEMORY para delecao
#'
#' @export
#'
#' @examples
DbDropMemoryTable <- function(nomeTabela) {
  
  # Garante que o nome da tabela esteja em maiusculo para bater com o dicionario do Oracle
  nomeTabela <- toupper(nomeTabela)
  
  # Verifica se a tabela existe INMEMORY
  tabelaExiste <- DBI::dbGetQuery(
    conn = ConexaoDB(),
    statement = glue::glue("
      SELECT COUNT(*) AS TABELA_EXISTE FROM (
        SELECT TABLE_NAME 
        FROM USER_TABLES 
        WHERE TABLE_NAME = UPPER('{nomeTabela}') 
          AND TABLE_NAME NOT LIKE 'BIN$%'
          AND INMEMORY = 'ENABLED'
        UNION
        SELECT TABLE_NAME 
        FROM USER_PART_TABLES 
        WHERE TABLE_NAME = UPPER('{nomeTabela}') 
          AND TABLE_NAME NOT LIKE 'BIN$%'
          AND DEF_INMEMORY = 'ENABLED'
      )
   ")
  )$TABELA_EXISTE |> 
    as.logical()
  
  
  # Se a tabela existe
  if(!tabelaExiste){

    # Retorno da tabela
    return(invisible(FALSE))
  }
  
  # Deleta tabela encapsulando no try para capturar eventuais erros de banco (ex: tabela em lock)
  resultadoDrop <- try(
    expr = DBI::dbExecute(
      conn = ConexaoDB(), 
      statement = glue::glue("DROP TABLE {nomeTabela} PURGE")
    ),
    silent = TRUE
  )
  
  # Se deletou com sucesso
  if(!Erro(resultadoDrop)){
    
    # Mensagem de tabela inexistente
    cli::cli_alert_success(cli::col_black("Tabela {nomeTabela} deletada com sucesso!"))
  }
 
  # Funcao sem retorno visivel
  return(invisible(TRUE))
}
####
## Fim
#