#' Carrega as funcoesde um projeto
#'
#' @param projeto 
#'
#' @return
#' @export
#'
#' @examples
SourceFuncoesProjeto <- function(projeto, compilar = getOption("LoadCompileFunction", FALSE)){
  
  if(missing("projeto")){
    ErroParametroNaoInformado("projeto")
  }
  
  #### Carrega funcoes ####
  purrr::walk(
    .x = list.files(
      path = file.path(Sys.getenv("DirProjetos"), projeto, "Funcoes", fsep ="/"),
      pattern = ".*\\.R$",
      all.files = FALSE,
      full.names = TRUE,
      recursive = FALSE,
      ignore.case = TRUE,
      include.dirs = FALSE
    ),
    .f = \(functionFile){
      
      tryCatch(
        expr = sys.source(
          file = functionFile, 
          envir = .GlobalEnv, 
          chdir = FALSE, 
          keep.source = FALSE, 
          keep.parse.data = FALSE
        ),
        
        error = function(e) stop(glue::glue_col("{red Erro na carga da função do arquivo:\n{bold {functionFile}}}"))
      )
      
      # Se deve compilar as funcoes
      if(compilar){
        
        # Nome da funcao
        functionName <- tools::file_path_sans_ext(basename(functionFile))
        
        # Compila funcao
        assign(
          x     = functionName,
          value = compiler::cmpfun(
            f = get(functionName, envir = .GlobalEnv),
            options = list(
              optimize = 3L,
              suppressAll = TRUE
            )
          ),
          envir = .GlobalEnv
        )
      }
      
      invisible()
    } 
  )
  
  # Mensagem
  textoInterno <- stringr::str_c("Funções do projeto ", cli::style_underline(projeto), " carregadas com sucesso!")
  cli::cli_alert_info("{cli::col_silver(textoInterno)}")
  
  # Funcao sem retorno
  invisible()
}
####
## Fim
#