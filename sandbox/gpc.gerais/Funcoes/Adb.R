#' Conexao com uma amostra de tabela
#'
#' @param tabela Tabela do banco de dados
#' @param perc Percentual do tamanho da amostra
#'
#' @return
#' @export
#'
#' @examples
Adb <- function(tabela, perc = parSys$AdbPerc){
  
  # # Monta prefixo da amostra
  # prefixoAmostra <- str_c(
  #   "GPC_AMOSTRA_",
  #   perc,
  #   "_"
  # )
  # 
  # # Padroniza nome da tabela
  # tabela <- str_c(
  #   prefixoAmostra,
  #   "BIG",
  #   tabela |> 
  #     toupper() |> 
  #     str_remove_all("BIG") 
  # )
  # 
  # # Conexao com banco de dados
  # conexaoTabela <- try(
  #   expr = {tbl(ConexaoDB(), tabela)},
  #   silent = TRUE
  # )
  # 
  # # Se houve falha na conexao
  # if(class(conexaoTabela) == "try-error"){
  #   rm(conexaoDB, envir = .GlobalEnv)
  #   conexaoTabela <- tbl(ConexaoDB(), tabela)
  # }
  # 
  # # Se houve erro faz conexao com tabela completa
  # if(class(conexaoTabela) == "try-error"){
  #   
  #   # Ajusta nome da tabela para tabela completa
  #   tabela <- str_remove_all(tabela, prefixoAmostra)
  #   
  #   # Cria conexao com a tabela
  #   conexaoTabela <- tbl(ConexaoDB(), tabela) 
  # }
  # 
  # # Grava log
  # if(parSys$DbLog) {
  #   Log("Tabela consultada: ", tabela)
  # }
  
  # # Retorna conexao da tabela
  # return(conexaoTabela)
  
  conexaoTabela <- Db(tabela = tabela, percAmostra = perc)
  
  return(conexaoTabela)
}
####
## Fim
#
