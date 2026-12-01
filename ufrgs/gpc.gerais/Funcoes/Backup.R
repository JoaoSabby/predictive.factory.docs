#' Backup Essencial
#'
#' @return
#' @export
#'
#' @examples
Backup <- function(){
  
  # Arquivos com coringas para busca de arquivos 
  arquivosBackup <- c(
    "^\\.Renviron.*", # Definicoes de variaveis de ambiente para R
    "^\\.Rprofile.*", # Definicoes para inicializacao do R
    "^Makevars.*",    # Definicoes de compilacao em C e Fortran
    ".*\\.R$",       # Scripts R
    ".*\\.c$",       # Codigos em C nativo
    ".*\\.md$",      # Markdown 
    ".*\\.conf$",    # arquivos de configuracao
    ".*\\.ora$",     # configuracoes oracle
    ".*\\.Rmd$",     # R Markdown
    ".*\\.Rd$" ,     # Markdown
    ".*\\.rd$" ,     # Markdown
    ".*\\.md$" ,     # Markdown
    ".*\\.qmd$",     # Quarto
    ".*\\.[Rr][Dd]", # Help (R) 
    ".*\\.cpp$",     # Codigos Rcpp
    ".*\\.(?:[Ff](?:or|[0-9]{2})?)", # Fortram
    ".*\\.Rproj$",   # Projetos RStudio
    ".*\\.pdf$",     # Arquivos pdf
    ".*\\.ini$",     # Arquivos de inicializacao .ini
    ".*\\.doc$",     # Documentos Word
    ".*\\.docx$",    # Documentos Word
    ".*\\.xls$",     # Documentos Excel
    ".*\\.xlsx$",    # Documentos Excel
    ".*\\.sh$",      # Schel Script
    ".*\\.yml$",     # Arquivos yml  
    ".*\\.yaml$",    # Arquivos yaml
    ".*\\.json$",    # Arquivos json
    ".*\\.conf$",    # Arquivos conf
    ".*\\.sql$",     # scripts sql
    "^hpc_intel_linkage.mk$",
    "^DePara.*\\.csv$",  # Configuracao de depara em csv
    "^MetadadosDatabase.RData$", # Metadados do banco de dados
    "^VarPreditivas.RDS$"       # Variaveis preditivas da desercao
  )
  
  # Diretorios para busca de arquivos de backup
  caminhosBackup <- c(
    "/opt/hpc/scripts",
    "/opt/hpc/oracle",
    "/soft/bdq/link/ufrgs"
  )
  
  # Inicializa objeto com a lista de arquivos
  listaArquivos <- list.files(
    path = caminhosBackup,
    pattern = paste0(arquivosBackup, collapse = "|"),
    all.files = TRUE,
    recursive = TRUE,
    ignore.case = TRUE,
    full.names = TRUE,
    include.dirs = TRUE
  ) %>%
    grep(
      x = .,
      pattern = "Recovery|Share|Excluir|\\.Rproj.user|deletar",
      ignore.case = FALSE, 
      invert  = TRUE,
      value   = TRUE
    )
  
  listaArquivos2 <- list.files(
    path = c(
      "/opt/hpc/R",
      "/opt/hpc/R/rstudio",
      "/opt/hpc/R/latest/lib64/R/bin",
      "/soft/bdq/data/ufrgs/gpc.gerais/Cache"
    ),
    pattern = paste0(
      "^Rscript|^R$|^R_exec$|^Makevars.*|^hpc_intel_linkage.mk$",
      "|^\\.Renviron$|^\\.Rprofile$|.*\\.RDS$|^MetadadosDatabase\\.Rdata$"
    ),  
    all.files = TRUE,
    recursive = FALSE,
    ignore.case = TRUE,
    full.names = TRUE,
    include.dirs = TRUE
  )
  
  # Junta listas
  listaArquivos <- unique(sort(c(listaArquivos, listaArquivos2)))
  
  # Monta nome do arquivo de backup
  zipBackup <- paste0(parSys$DirDados, "Backup/Backup_", format(Sys.time(), '%Y%m%d'), ".zip")
  
  # Compacta backup
  result <- Zip(
    zipFile = zipBackup,
    files = listaArquivos
  )
  
  # Faz copia para backup
  file.copy(
    from = zipBackup,
    to = parSys$DirBackupProjetos,
    overwrite = TRUE,
    copy.mode = TRUE
  )
  
  # Exibe mensagem de processo concluido
  Msg(blue("O Backup foi concluido com sucesso!"), tipo = "print")
  
  # Funcao sem retorno
  return(invisible(result))
}
####
## Fim
#