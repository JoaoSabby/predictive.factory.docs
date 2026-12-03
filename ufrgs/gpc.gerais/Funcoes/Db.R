#' @title Referenciar Tabela do Oracle com Hints do Otimizador
#'
#' @usage
#' Db(
#'   tabela,
#'   useDataMax = FALSE,
#'   percAmostra = 100L,
#'   exibirTabela = TRUE,
#'   exibirHints = TRUE,
#'   hintsON = FALSE,
#'   hintPARALLEL = 2L,
#'   hintUSE_HASH = NA,
#'   hintCACHE = NA,
#'   hintFULL = FALSE,
#'   hintRESULT_CACHE = NA,
#'   hintMONITOR = NA,
#'   hintDYNAMIC_SAMPLING = NA,
#'   hintGATHER_PLAN_STATISTICS = NA,
#'   hintNO_INDEX = FALSE,
#'   hintINDEX_FFS = FALSE,
#'   hintPQ_DISTRIBUTE = FALSE,
#'   hintLEADING = FALSE,
#'   hintsAdditional = FALSE
#' )
#'
#' @description
#' Cria uma referência preguiçosa (`tbl` do \pkg{dbplyr}) para uma tabela do Oracle
#' Database 19c. O nome pode ser informado como prefixo, nome lógico ou nome físico
#' cadastrado em `metadadosDatabase$NomesTabelas`. Quando `hintsON = TRUE`, a tabela
#' é encapsulada em uma subconsulta com o bloco de hints do otimizador (CBO).
#'
#' @details
#' A resolução do nome segue a ordem: prefixo (`Prefixo`), nome lógico (`Tabela`) e
#' nome físico (`Nome`). Um nome não cadastrado é usado como recebido, com prefixo
#' exibido como `???`. Com `percAmostra` diferente de 100, a origem passa a ser a
#' tabela de amostra `AMOSTRA_<percAmostra>_<tabela>`.
#'
#' Os hints só são gerados com `hintsON = TRUE`. Para os hints binários, `TRUE` gera a
#' forma positiva, `FALSE` a forma negativa (`NO_...`) e `NA` não gera hint:
#'
#' | Argumento                    | `TRUE`                 | `FALSE`                   |
#' |------------------------------|------------------------|---------------------------|
#' | `hintGATHER_PLAN_STATISTICS` | GATHER_PLAN_STATISTICS | NO_GATHER_PLAN_STATISTICS |
#' | `hintRESULT_CACHE`           | RESULT_CACHE           | NO_RESULT_CACHE           |
#' | `hintMONITOR`                | MONITOR                | NO_MONITOR                |
#' | `hintCACHE`                  | CACHE                  | NO_CACHE                  |
#' | `hintDYNAMIC_SAMPLING`       | DYNAMIC_SAMPLING(11)   | DYNAMIC_SAMPLING(0)       |
#' | `hintPARALLEL`               | PARALLEL(tabela)       | NO_PARALLEL               |
#' | `hintFULL`                   | FULL(tabela)           | nenhum                    |
#'
#' Os argumentos que recebem vetores de caracteres geram um hint por elemento
#' (`NO_INDEX`, `INDEX_FFS`, `PQ_DISTRIBUTE`) ou um único hint com todos os elementos
#' (`USE_HASH`, `LEADING`). `hintsAdditional` acrescenta hints literais ao bloco.
#'
#' Se a criação da referência falhar, a conexão global `conexaoDB` é descartada e a
#' operação é repetida com uma nova conexão (\code{\link{ConexaoDB}}).
#'
#' @section Fluxo Lógico:
#' 1. Resolve o nome físico e o prefixo da tabela.
#' 1. Monta o vetor de hints conforme os argumentos.
#' 1. Cria a referência `tbl`, com uma nova tentativa em caso de falha de conexão.
#' 1. Exibe o nome e os hints no console e registra a consulta no log, se ativo.
#'
#' @section Funções Chamadas:
#' \code{\link{ConexaoDB}}, \code{\link{Log}}.
#'
#' @param tabela Caractere. Prefixo, nome lógico ou nome físico da tabela.
#' @param useDataMax Lógico. Reservado; o valor não é utilizado pela implementação atual.
#' @param percAmostra Inteiro entre 1 e 100. Percentual da tabela de amostra a ser
#'   referenciada; com 100, usa a tabela completa.
#' @param exibirTabela Lógico. Exibe no console o nome da tabela e o prefixo.
#' @param exibirHints Lógico. Exibe no console o bloco de hints, quando houver.
#' @param hintsON Lógico. Ativa a geração de hints.
#' @param hintPARALLEL Lógico ou inteiro. `TRUE` delega o grau ao Auto DOP; um inteiro
#'   fixa o grau de paralelismo; `FALSE` gera `NO_PARALLEL`.
#' @param hintUSE_HASH Caractere ou lógico. Vetor de tabelas para `USE_HASH`; com
#'   `TRUE`, desativa nested loops, sort merge join e planos adaptativos via `OPT_PARAM`.
#' @param hintCACHE Lógico ou `NA`. Mantém ou não os blocos lidos no buffer cache.
#' @param hintFULL Lógico. Força a leitura completa da tabela (full table scan).
#' @param hintRESULT_CACHE Lógico ou `NA`. Usa ou não o result cache.
#' @param hintMONITOR Lógico ou `NA`. Ativa ou não o Real-Time SQL Monitoring.
#' @param hintDYNAMIC_SAMPLING Lógico, inteiro ou `NA`. Nível de amostragem dinâmica;
#'   `TRUE` equivale a 11 (automático) e `FALSE` a 0.
#' @param hintGATHER_PLAN_STATISTICS Lógico ou `NA`. Coleta estatísticas de execução do
#'   plano, consultáveis com `DBMS_XPLAN.DISPLAY_CURSOR`.
#' @param hintNO_INDEX Caractere. Índices que o otimizador não deve usar.
#' @param hintINDEX_FFS Caractere. Índices a serem lidos por fast full scan.
#' @param hintPQ_DISTRIBUTE Caractere. Especificações completas de `PQ_DISTRIBUTE`
#'   (ex.: `"TABELA NONE BROADCAST"`).
#' @param hintLEADING Caractere. Ordem de junção das tabelas.
#' @param hintsAdditional Caractere. Hints literais adicionais.
#'
#' @returns Objeto `tbl_Oracle` (\pkg{dbplyr}) com a referência preguiçosa à tabela.
#'
#' @seealso \code{\link{ConexaoDB}}, \code{\link[dplyr]{tbl}}
#'
#' @references
#' Oracle Database SQL Language Reference 19c: Comments and Hints.
#' \url{https://docs.oracle.com/en/database/oracle/oracle-database/19/sqlrf/Comments.html}
#'
#' Oracle Database SQL Tuning Guide 19c: Influencing the Optimizer.
#' \url{https://docs.oracle.com/en/database/oracle/oracle-database/19/tgsql/influencing-the-optimizer.html}
#'
#' @examples
#' \dontrun{
#' clientes <- Db("CLIENTE", hintsON = TRUE, hintPARALLEL = 8L, hintFULL = TRUE)
#' }
#'
#' @importFrom cli make_style style_italic style_underline
#' @importFrom dplyr filter pull sql tbl
#' @importFrom glue glue
#' @importFrom stringr str_remove
#' @export
Db <- function(
    tabela,
    useDataMax = FALSE,
    percAmostra = 100L,
    exibirTabela = TRUE,
    exibirHints = TRUE,
    hintsON = FALSE,
    hintPARALLEL = 2L,
    hintUSE_HASH = NA,
    hintCACHE = NA,
    hintFULL = FALSE,
    hintRESULT_CACHE = NA,
    hintMONITOR = NA,
    hintDYNAMIC_SAMPLING = NA,
    hintGATHER_PLAN_STATISTICS = NA,
    hintNO_INDEX = FALSE,
    hintINDEX_FFS = FALSE,
    hintPQ_DISTRIBUTE = FALSE,
    hintLEADING = FALSE,
    hintsAdditional = FALSE
){
  
  # Ajusta padrao
  tabela <- toupper(tabela)
  
  # Filtra e extrai a denominacao oficial da tabela baseada em metadados de prefixo
  if(tolower(tabela) %in% metadadosDatabase$NomesTabelas$Prefixo){
    
    # Guarda o prefixo
    prefixo <- tabela
    
    # Busca o nome
    tabela <- metadadosDatabase$NomesTabelas |>
      dplyr::filter(Prefixo == tolower(tabela)) |>
      dplyr::pull(Nome)
    
    # Filtra a localizacao caso o padrao recebido seja explicitamente o nome da tabela
  } else if(tolower(tabela) %in% metadadosDatabase$NomesTabelas$Tabela){
    
    # Guarda o prefixo
    prefixo <- tolower(str_remove(tabela, "BIG"))
    
    # Busca o nome
    tabela <- metadadosDatabase$NomesTabelas |>
      dplyr::filter(Tabela == tolower(tabela)) |>
      dplyr::pull(Nome)
    
  } else if(tabela %in% metadadosDatabase$NomesTabelas$Nome){

    # Busca o nome
    prefixo <- metadadosDatabase$NomesTabelas |>
      dplyr::filter(Nome == tabela) |>
      dplyr::pull(Prefixo)
  } else {
    prefixo <- "???"
  }   
  
  # Usa a tabela de amostra (AMOSTRA_<perc>_<tabela>) quando o percentual e menor que 100
  if(percAmostra != 100){
    tabela <- glue::glue("AMOSTRA_{percAmostra}_{tabela}")
  }
  
  # Inicializa a lista de hints do otimizador (CBO)
  listaHints <- character(0L)
  
  # Se utiliza hints
  if(hintsON){
    
    # Coleta estatisticas de execucao do plano, consultaveis com DBMS_XPLAN
    if(isTRUE(hintGATHER_PLAN_STATISTICS)){
      listaHints <- c(listaHints, "GATHER_PLAN_STATISTICS")
    } else if(isFALSE(hintGATHER_PLAN_STATISTICS)){
      listaHints <- c(listaHints, "NO_GATHER_PLAN_STATISTICS")      
    } 
     
    # Reutiliza (ou nao) o resultado da consulta armazenado no result cache
    if(isTRUE(hintRESULT_CACHE)){
      listaHints <- c(listaHints, "RESULT_CACHE")
    } else if(isFALSE(hintRESULT_CACHE)){
      listaHints <- c(listaHints, "NO_RESULT_CACHE")
    }
    
    # Ativa (ou desativa) o SQL Monitor para a consulta
    if(isTRUE(hintMONITOR)){
      listaHints <- c(listaHints, "MONITOR")
    } else if(isFALSE(hintMONITOR)){
      listaHints <- c(listaHints, "NO_MONITOR")
    }
    
    # Define o nivel de amostragem dinamica na compilacao (11 = automatico, 0 = desativado)
    if(isTRUE(hintDYNAMIC_SAMPLING)){
      listaHints <- c(listaHints, "DYNAMIC_SAMPLING(11)")
    } else if(isFALSE(hintDYNAMIC_SAMPLING)){
      listaHints <- c(listaHints, glue::glue("DYNAMIC_SAMPLING(0)"))      
    } else if(is.numeric(hintDYNAMIC_SAMPLING)){
      listaHints <- c(listaHints, glue::glue("DYNAMIC_SAMPLING({hintDYNAMIC_SAMPLING})"))
    } 
    
    # Define o paralelismo: grau automatico (TRUE), grau fixo (numero) ou NO_PARALLEL (FALSE)
    if(!isFALSE(hintPARALLEL)){
      if(isTRUE(hintPARALLEL)){
        listaHints <- c(listaHints, glue::glue("PARALLEL({tabela})"))
      } else if(is.numeric(hintPARALLEL)){
        listaHints <- c(listaHints, glue::glue("PARALLEL({tabela}, {as.integer(hintPARALLEL)})"))
      }
    } else if(isFALSE(hintPARALLEL)){
      listaHints <- c(listaHints, "NO_PARALLEL")
    }
    
    # Forca a leitura completa da tabela (full table scan)
    if(isTRUE(hintFULL)){
      listaHints <- c(listaHints, glue::glue("FULL({tabela})"))
    }
    
    # Impede o uso dos indices informados (um hint NO_INDEX por indice)
    if(!isFALSE(hintNO_INDEX) && is.character(hintNO_INDEX)){
      listaHints <- c(listaHints, glue::glue("NO_INDEX({tabela} {hintNO_INDEX})"))
    }
    
    # Mantem (CACHE) ou nao (NO_CACHE) os blocos lidos no buffer cache
    if(isTRUE(hintCACHE)){
      listaHints <- c(listaHints, "CACHE")
    } else if(isFALSE(hintCACHE)){
      listaHints <- c(listaHints, "NO_CACHE")
    }
    
    # Forca a varredura rapida completa (fast full scan) dos indices informados
    if(!isFALSE(hintINDEX_FFS) && is.character(hintINDEX_FFS)){
      listaHints <- c(listaHints, glue::glue("INDEX_FFS({tabela} {hintINDEX_FFS})"))
    }
    
    # Solicita hash join para as tabelas informadas; com TRUE, desativa nested loops,
    # sort merge join e planos adaptativos por meio de OPT_PARAM
    if(!isFALSE(hintUSE_HASH)){
      if(is.character(hintUSE_HASH)){
        listaHints <- c(listaHints, glue::glue("USE_HASH({paste0(hintUSE_HASH, collapse = ",")})"))
      } else if(isTRUE(hintUSE_HASH)){
        listaHints <- c(listaHints, glue::glue("OPT_PARAM('_optimizer_use_nested_loops' 'false')"))
        listaHints <- c(listaHints, glue::glue("OPT_PARAM('_optimizer_sortmerge_join_enabled' 'false')"))
        listaHints <- c(listaHints, glue::glue("OPT_PARAM('optimizer_adaptive_plans' 'false')"))
      }
    }
    
    # Define a distribuicao das linhas entre os processos paralelos (um hint por valor)
    if(!isFALSE(hintPQ_DISTRIBUTE) && is.character(hintPQ_DISTRIBUTE)){
      listaHints <- c(listaHints, glue::glue("PQ_DISTRIBUTE({hintPQ_DISTRIBUTE})"))
    }
    
    # Define a ordem de juncao das tabelas (LEADING)
    if(!isFALSE(hintLEADING) && is.character(hintLEADING)){
      tabelasLeading <- paste(hintLEADING, collapse = " ")
      listaHints <- c(listaHints, glue::glue("LEADING({tabelasLeading})"))
    }
  } 
  
  # Hints adicionais
  if(!isFALSE(hintsAdditional) && is.character(hintsAdditional)){
    listaHints <- c(listaHints, hintsAdditional)
  }
  
  # Encapsula a tabela em subconsulta com o bloco de hints, quando houver hints
  if(length(listaHints) > 0){
    blocoHints <- paste(listaHints, collapse = " ")
    comandoOrigem <- dplyr::sql(as.character(glue::glue("(SELECT /*+ {blocoHints} */ * FROM {tabela})")))
  } else {
    blocoHints <- ""
    comandoOrigem <- tabela
  }
  
  # Cria a referencia preguicosa (dbplyr) para a origem no Oracle
  conexaoTabela <- try(
    expr = tbl(ConexaoDB(), comandoOrigem),
    silent = TRUE
  )
  
  # Em falha, descarta a conexao global e tenta novamente com uma nova conexao
  if(inherits(conexaoTabela, "try-error")){
    suppressWarnings(rm(conexaoDB, envir = .GlobalEnv))
    conexaoTabela <- dplyr::tbl(ConexaoDB(), comandoOrigem)
  }

  # Exibe no console o nome da tabela, o prefixo e os hints, quando solicitado
  if(exibirTabela){
    
    corTabela <- make_style("#3ba1f5")
    corSeta   <- make_style("#66a2d4")
    corHints  <- make_style("#66a2d4")
    iconeTabela <- "╰─"
    
    # Exibe o nome da tabela
    cat(corTabela(glue("  {iconeTabela} {style_underline(tabela)} [{prefixo}]")), "\n", sep = "")
    
    # Exibe os hints
    if(isTRUE(exibirHints) && isTRUE(hintsON)){
      cat("     ", corSeta("╰─"), " ", corHints(style_italic(blocoHints)), "\n", sep = "")
    }
  }
  
  # Registra no log a tabela consultada, quando o log estiver ativo
  if(parSys$DbLog){
    Log("Tabela consultada: ", tabela)
  }
  
  # Retorna query 
  return(conexaoTabela)
}
####
## Fim
#
