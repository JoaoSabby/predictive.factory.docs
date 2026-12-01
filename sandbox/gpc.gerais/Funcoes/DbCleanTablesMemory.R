#' Função orquestradora para buscar e deletar tabelas INMEMORY por prefixo
#'
#' @param prefixoTabelas Prefixo (string) das tabelas que devem ser deletadas.
#' 
#' @export
#' 
#' @examples
#' DbCleanTablesMemory(
#'   prefixoTabelas = "IM_TMP"
#' )
DbCleanTablesMemory <- function(prefixoTabelas){
  
  # Se nao informou prefixoTabelas
  if(missing(prefixoTabelas)){
    ErroParametroNaoInformado("prefixoTabelas")
  }
  
  # Se precisa adicionar "IM_" para compor o prefixo completo
  if(!stringr::str_detect(prefixoTabelas, "^IM_")){
    prefixoTabelas <- stringr::str_c("IM_", prefixoTabelas)
  } 

  # Busca todas as tabelas INMEMORY que iniciam com o prefixo informado
  tabelas <- DBI::dbGetQuery(
    conn = ConexaoDB(),
    statement = glue::glue("
    SELECT TABLE_NAME 
    FROM USER_TABLES 
    WHERE TABLE_NAME LIKE UPPER('{prefixoTabelas}%') 
      AND TABLE_NAME NOT LIKE 'BIN$%'
      AND INMEMORY = 'ENABLED'
    UNION
    SELECT TABLE_NAME 
    FROM USER_PART_TABLES 
    WHERE TABLE_NAME LIKE UPPER('{prefixoTabelas}%') 
      AND TABLE_NAME NOT LIKE 'BIN$%'
      AND DEF_INMEMORY = 'ENABLED'
  ")
  )$TABLE_NAME
  
  # Verifica se o vetor retornou vazio (nenhuma tabela encontrada)
  if(length(tabelas) == 0){
    
    # Retorno invisivel de sucesso
    return(invisible(TRUE))
  }
  
  # Itera sobre o vetor de tabelas encontradas
  for(tabelaAtual in tabelas) {
    
    # Chama a funcao unitaria de delecao passando o nome da tabela
    # Como a DbDropMemoryTable abre a propria conexao internamente, 
    # enviamos apenas o nomeTabela.
    DbDropMemoryTable(
      nomeTabela = tabelaAtual
    )
  }
  
  # Retorna sucesso invisiveL
  return(invisible(TRUE))
}
####
## Fim
#