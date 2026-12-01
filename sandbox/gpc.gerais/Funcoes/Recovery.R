#' Recupera backup
#'
#' Recuperacao na pasta /dados/Projetos/Recovery/
#'
#' @param data Data do backup para recuperar
#' @param arquivo Arquivo para recuperar, se nao informado extrai tudo
#'
#' @return
#' @export
#'
#' @examples
Recovery <- function(dataBackup, arquivo = NULL){
  
  #### Valida parametros ####
  if(missing("dataBackup")){
    ErroParametroNaoInformado("dataBackup")
  }
  
  # Data editada
  editDate <- str_remove_all(dataBackup, "-")
  
  # Data do backup alvo
  dataBackup <- ymd(editDate)
  
  # Arquivo de Backup
  arquivoBackup <- glue::glue("{parSys$DirBackupProjetos}Backup_{editDate}.zip")
  
  # Faz backup 
  arquivoBackup <- tibble(
    full_path = list.files(
      path = dirname(arquivoBackup),
      pattern = "^Backup_([0-9]{4}-[0-9]{2}-[0-9]{2}|[0-9]{8}).zip$",
      all.files = TRUE,
      recursive = FALSE,
      full.names = TRUE,
      ignore.case = TRUE,
      include.dirs = TRUE
    )
  ) |> 
    mutate(
      file_name = basename(full_path),
      data = ymd(str_extract(file_name, "[0-9]{8}|[0-9]{4}-[0-9]{2}-[0-9]{2}"))
    ) |> 
    select(data, file_name, full_path) |> 
    arrange(desc(data)) |> 
    filter(
      data <= dataBackup
    ) |> 
    slice_head(n = 1L) %>%
    .$full_path
  
  # Diretorio de recuperacao
  dirRecovery <- str_c(parSys$DirProjetos, "/Recovery/", editDate)
  
  # Cria diretorio com a data
  dir.create(path = dirRecovery, mode = "775", recursive = TRUE, showWarnings = FALSE)
  
  # Descompacta backup
  result <- Unzip(
    zipFile = arquivoBackup,
    exDir = dirRecovery
  )
  
  # Dia da semana
  diaSemana <- lubridate::wday(dataBackup, label = TRUE, abbr = FALSE, locale = "pt_BR.UTF-8")
  
  # Adiciona data
  result <- c(
    list(data = str_c(as.character(dataBackup), " ", diaSemana)), 
    result
  )
  
  # Formata as linhas com alinhamento e cores ANSI via cli
  linhasFormatadas <- paste0(
    cli::col_cyan(cli::style_bold(format(names(result), width = 18))),
    " : ",
    cli::col_white(unlist(result))
  )

  # Exibe o box pronto diretamente no console e segue a execucao
  cli::boxx(
    label = linhasFormatadas,
    header = cli::col_br_cyan(cli::style_bold("Recovery backup")),
    border_style = "round",
    border_col = "cyan",
    padding = c(1L, 2L, 1L, 2L)
  )
  
  # Sai da funcao
  return(invisible())
}
####
## Fim
#