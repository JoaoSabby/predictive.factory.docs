#' Dados da tabela
#'
#' @param tabelas 
#'
#' @return
#' @export
#'
#' @examples
Tabela <- function(tabela){
  
  # tabela <- 'TARIFA_CLIENTE'
  # tabela <- 'veb'
  
  #### Valida parametros ####
  if(missing("tabela")){
    ErroParametroNaoInformado("tabela")
  }
  
  #### Processamento ####
  tabela <- str_c(
    "big",
    tabela |> 
      tolower() |> 
      str_remove_all("big") 
  )

  # Extrai dados da tabela
  dados <- list(
    NomeTabela = metadadosDatabase$NomesTabelas |> 
      filter(Tabela %in% tabela) |> 
      select(Nome) |> 
      pull(),
    Tabela = metadadosDatabase$Tabelas |> 
      filter(Tabela %in% tabela) |> 
      arrange(Tabela),
    Campos = metadadosDatabase$Campos |> 
      filter(Tabela %in% tabela) |> 
      arrange(Tabela)
  ) 
  
  if(identical(dados$NomeTabela, character(0))){
    
    tabela %<>% 
      str_remove("big") |> 
      toupper()
    
    nomeTabela <- metadadosDatabase$NomesTabelas |> 
      filter(Nome %in% tabela) |> 
      select(Tabela) |> 
      pull()
    
    dados <- list(
      NomeTabela = nomeTabela,
      Tabela = metadadosDatabase$Tabelas |> 
        filter(Tabela %in% dados$NomeTabela) |> 
        arrange(Tabela),
      Campos = metadadosDatabase$Campos |> 
        filter(Tabela %in% dados$NomeTabela) |> 
        arrange(Tabela)
    ) 
  }
  
  # Retorno da funcao
  return(dados)
}
####
## Fim
#
