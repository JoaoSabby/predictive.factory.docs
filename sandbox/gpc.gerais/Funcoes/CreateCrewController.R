#' Criar crew controller 
#'
#' @param name 
#' @param workers 
#' @param backup 
#'
#' @returns Configuracao do controller 
#' @export
#'
#' @examples
CreateCrewController <- function(
    name, 
    workers = 1L, 
    backup = NULL
){
  
  # Cria crew controller 
  crewController <- crew_controller_local(
    name = name,
    workers = workers,
    seconds_timeout = 3600L, 
    seconds_idle = 1200L,
    tasks_timers = 0L,
    garbage_collection = FALSE,
    reset_globals = FALSE,
    reset_options = FALSE,
    reset_packages = FALSE,
    crashes_max = 10L,
    backup = backup
  )
  
  # Retorna configuracao do controller 
  return(crewController)
}
####
## Fim
# 