#' Monta nome do arquivo Rdata
#'
#' @param projeto 
#' @param arquivo 
#' @param amostra 
#'
#' @return
#' @export
#'
#' @examples
ArquivoRdata <- function(projeto, arquivo, amostra = FALSE){

  #### Valida parametros ####
  if(missing("projeto")){
    ErroParametroNaoInformado("projeto")
  }
  if(missing("arquivo")){
    ErroParametroNaoInformado("arquivo")
  }
  
  #### Processamento ####
  
  # Monta pasta
  pasta <- file.path(Sys.getenv("DirDados"), projeto, "Cache/")
  
  # Se pasta nao existe cria
  if(!dir.exists(pasta)){
    dir.create(pasta)
  }
  
  # Monta endereco do arquivo 
  arquivoRdata <- str_c(
    pasta, 
    arquivo, 
    ifelse(
      test = amostra,
      yes = "_Amostra",
      no = ""
    ),
    ".Rdata"
  )
  
  # Retorno da funcao
  return(arquivoRdata)
}
####
## Fim
#