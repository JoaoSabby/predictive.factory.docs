#' Faz backup no setup
#'
#' @return
#' @export
#'
#' @examples
BackupSetup <- function(){
  
  # Se nao fez o backup do dia
  if(!file.exists(str_c(parSys$DirDados, "Backup/Backup_", str_remove_all(Sys.Date(), "-"), ".zip"))){
    # Mensagem de inicio do backup
    Msg(blue("Processando backup no setup..."), tipo = "print")
    # Faz backup
    Backup()
  }
  
  # Funcao sem retorno
  invisible()
}
####
## Fim
#