#' @title Conexao e Abstracao Analitica de Tabelas com Injecao Dinamica de Diretivas Oracle
#'
#' @usage Db(
#'   tabela,
#'   useDataMax = FALSE,
#'   percAmostra = 100,
#'   exibir = "hints",
#'   hintRESULT_CACHE = TRUE,
#'   hintPARALLEL = FALSE,
#'   hintFULL = FALSE,
#'   hintNO_INDEX = FALSE,
#'   hintMONITOR = FALSE,
#'   hintDYNAMIC_SAMPLING = TRUE,
#'   hintINDEX_FFS = FALSE,
#'   hintGATHER_PLAN_STATISTICS = FALSE,
#'   hintUSE_HASH = FALSE,
#'   hintPQ_DISTRIBUTE = FALSE,
#'   hintLEADING = FALSE
#' )
#'
#' @description Abstrai a construcao de cursores virtuais remotos do pacote \pkg{dbplyr}
#' conectados ao Oracle Database 19c. A funcao identifica metadados por padrao de prefixos,
#' orquestra resiliencia de conexoes e viabiliza arquiteturas analiticas ao compilar
#' instrucoes fisicas de otimizacao (\emph{hints}) diretamente no motor da arvore de
#' execucao (Cost-Based Optimizer - CBO) via injecao de \emph{inline views}.
#'
#' @param tabela Caractere. Nome fisico do segmento no banco de dados ou a string
#' correspondente ao prefixo referencial cadastrado nos metadados da aplicacao.
#' 
#' @param useDataMax Logico. Filtra os recortes analiticos garantindo que os limites
#' estatisticos recaiam estritamente sobre a particao de cronologia mais recente.
#' 
#' @param percAmostra Numerico. Traciona a parcela volumetrica percentual destinada para
#' operacoes sistematicas de amostragem de dados, variando de 1 a 100.
#' 
#' @param exibir Controla a geracao de logs em terminal, permitindo a
#' impressao visível do esquema e identificador qualificado do segmento lido.
#' 
#' @param hintsON Logico. Ativa o uso de hints. 
#' 
#' @param hintPARALLEL Logico ou Inteiro. Aloca multiplos processos escravos (Query Slaves)
#' para leitura concorrente de particoes ou varredura de tabelas. Quando configurado como
#' TRUE, delega ao Auto DOP (Automatic Degree of Parallelism) a definicao de threads. Se um
#' inteiro for fornecido, fixa o grau de paralelismo. Acelera drasticamente a extracao de
#' dados massivos contornando o gargalo monothread, mas pode saturar o barramento de I/O e
#' exaurir os processos paralelos globais da instancia se configurado sem criterio.
#' 
#' @param hintFULL Logico. Instrui o Otimizador Baseado em Custos a ignorar a seletividade
#' de indices e realizar varredura sequencial direta (Direct Path Read) em todos os blocos
#' fisicos formatados da tabela. Reduz o trafego logico em buffer cache (SGA) e o I/O
#' randomico de disco durante leituras analiticas massivas. Apresenta severa degradacao de
#' tempo de resposta se aplicado em consultas onde a volumetria extraida for infima.
#' 
#' @param hintNO_INDEX Caractere. Recebe um vetor de identificadores de indices para
#' ofuscamento fisico. Inibe agressivamente o motor de utilizar caminhos B-Tree, forcando a
#' varredura completa ou a selecao rotas secundarias. Ferramenta de alta precisao para 
#' quebrar falhas estruturais em tabelas fato, onde a tracao de um indice atrai o plano
#' para lacos infinitos (Nested Loops). Anula completamente a eficiencia de estatisticas
#' fisicas caso seja aplicado acidentalmente sobre chaves primarias de altissima cardinalidade.
#' 
#' @param hintINDEX_FFS Caractere. Determina o acesso por Fast Full Scan a um ou mais
#' indices alocados em vetor. O banco executa a leitura multibloco isolada das folhas de 
#' indice (Index Leaf Blocks) suprimindo inteiramente o custo mecanico de visitar a tabela 
#' base por ponteiros de bloco. Garante maxima eficiencia de CPU ao mitigar compressoes 
#' de nivel de linha, sendo porem estritamente restrito e ignorado pelo banco caso as 
#' colunas selecionadas escapem da estrutura original de formacao do proprio indice invocado.
#' 
#' @param hintGATHER_PLAN_STATISTICS Logico. Ativa o rastreamento em tempo real do plano 
#' de execucao pelo kernel do banco, mensurando o volume cirurgico de linhas processadas,
#' transbordo temporario (TEMP) e pressao de RAM (PGA). Essencial para viabilizar auditorias 
#' profundas via pacote DBMS_XPLAN. Adiciona latencia obrigatoria ao acoplar observabilidade 
#' ao tempo de maquina original, sendo contraindicado em operacoes normais de producao.
#' 
#' @param hintRESULT_CACHE Logico. Quando FALSE, bloqueia a retencao e o consumo artificial 
#' de blocos resultantes armazenados na Result Cache da Shared Pool. Forca a engine a recalcular 
#' fisicamente os joins a cada ciclo, protegendo a arquitetura contra obsolescencia material.
#' Evita estourar fragmentos de cache no Oracle SGA diante de extracoes sem repetibilidade.
#' 
#' @param hintMONITOR Lógico. Quando FALSE suprime a telemetria interna e o monitoramento de
#' execução em tempo real (Real-Time SQL Monitoring) do banco de dados Oracle. Impede
#' a gravação de métricas operacionais e da árvore de acesso na visão V$SQL_MONITOR.
#' A desativação mitiga o consumo adicional de recursos de processamento (CPU e I/O)
#' gerado pelo rastreamento sistêmico de paralelismo. É estritamente recomendado para
#' estabilizar o desempenho relacional durante extrações analíticas massivas.
#' 
#' @param hintDYNAMIC_SAMPLING Lógico. Aciona o recurso de amostragem dinâmica
#' automática na fase de compilação (Hard Parse). Autoriza o Otimizador Baseado em
#' Custos (CBO) a suspender o uso exclusivo de métricas estáticas do dicionário e
#' realizar varreduras recursivas diretamente nos blocos físicos em disco ou na RAM.
#' Forja a árvore de execução amparado na volumetria exata dos dados no milissegundo
#' da extração. Previne falhas catastróficas de roteamento em cruzamentos massivos,
#' impondo apenas latência computacional inicial ínfima antes do processamento.
#' 
#' @param hintUSE_HASH Caractere ou logical. Vetor de alias de tabelas que instrui a execucao por meio 
#' de tabela Hash alocada em memoria (Parallel Hash Join) em detrimento de metodos como
#' Nested Loops ou Sort Merge. O motor constroi um mapa Hash (Build Table) com o menor 
#' conjunto e investiga correspondencias cruzando a segunda estrutura (Probe Table). Otimiza
#' drasticamente juncoes em massa sobre modelos de volumetrias assimetricas, contudo exige
#' dimensionamento rigoroso da memoria de sessao, pois limitacoes de area PGA induzem o
#' transbordo das operacoes de roteamento para o espaco temporario, exaurindo a tablespace.
#' 
#' @param hintPQ_DISTRIBUTE Caractere. Recebe instrucoes pre-formatadas sobre o metodo de
#' distribuicao de processos inter-nos durante juncoes (exemplo: "TABELA NONE BROADCAST").
#' Governa intrinsecamente o trafego de rede no cluster (IPC), forcando o espelhamento de
#' dimensoes pequenas para todos os computadores (Broadcast) ou o particionamento matricial
#' distribuido (Hash). Trata-se do recurso vital para liquidar a geracao de logs paralelos 
#' em Temp Space, embora sua sintaxe mal calibrada e desproporcional paralise o cluster RAC.
#' 
#' @param hintLEADING Caractere. Vetor estruturado de identificadores de tabelas que dita
#' de forma deterministica a ordem sequencial de juncao (Join Order) assumida pela instancia.
#' A arvore de roteamento logico passa a respeitar rigorosamente a cadencia horizontal
#' estipulada do vetor. Anula distorcoes comportamentais de acesso geradas por tabelas com
#' Stale Stats ou fragmentacao critica de blocos. Em contrapartida, subjulga a autonomia
#' telemetrica do banco em eleger rotas algoritmicas superiores ao longo da evolucao do tempo.
#'
#' @return Objeto estrutural de interatividade abstrata classificado como \code{tbl_Oracle}.
#'
#' @references
#' \url{https://docs.oracle.com/en/database/oracle/oracle-database/19/sqlrf/Comments.html}
#' 
#' \url{https://docs.oracle.com/en/database/oracle/oracle-database/19/tgsql/influencing-the-optimizer.html}
#'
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
  
  # Configura nomenclatura do objeto fisico focado na parcela de amostragem volumetrica
  if(percAmostra != 100){
    tabela <- glue::glue("AMOSTRA_{percAmostra}_{tabela}")
  }
  
  # Inicializa lista primaria alocando memoria para formatacao de injecao do CBO
  listaHints <- character(0L)
  
  # Se utiliza hints
  if(hintsON){
    
    # Injeta a diretiva de monitoria de execucao voltada a diagnosticos com DBMS_XPLAN
    if(isTRUE(hintGATHER_PLAN_STATISTICS)){
      listaHints <- c(listaHints, "GATHER_PLAN_STATISTICS")
    } else if(isFALSE(hintGATHER_PLAN_STATISTICS)){
      listaHints <- c(listaHints, "NO_GATHER_PLAN_STATISTICS")      
    } 
     
    # Ativa a busca por blocos pre-formatados de memoria
    if(isTRUE(hintRESULT_CACHE)){
      listaHints <- c(listaHints, "RESULT_CACHE")
    } else if(isFALSE(hintRESULT_CACHE)){
      listaHints <- c(listaHints, "NO_RESULT_CACHE")
    }
    
    # Ativa a gravacao de monitoramento e geracao de estatisticas de uso para ganho de desempenho
    if(isTRUE(hintMONITOR)){
      listaHints <- c(listaHints, "MONITOR")
    } else if(isFALSE(hintMONITOR)){
      listaHints <- c(listaHints, "NO_MONITOR")
    }
    
    # Aciona o recurso de amostragem dinamica automatica na fase de compilacao (Hard Parse)
    if(isTRUE(hintDYNAMIC_SAMPLING)){
      listaHints <- c(listaHints, "DYNAMIC_SAMPLING(11)")
    } else if(isFALSE(hintDYNAMIC_SAMPLING)){
      listaHints <- c(listaHints, glue::glue("DYNAMIC_SAMPLING(0)"))      
    } else if(is.numeric(hintDYNAMIC_SAMPLING)){
      listaHints <- c(listaHints, glue::glue("DYNAMIC_SAMPLING({hintDYNAMIC_SAMPLING})"))
    } 
    
    # Avalia ativacao multi-thread para alocacao passiva (AUTO) ou restritiva numerica
    if(!isFALSE(hintPARALLEL)){
      if(isTRUE(hintPARALLEL)){
        listaHints <- c(listaHints, glue::glue("PARALLEL({tabela})"))
      } else if(is.numeric(hintPARALLEL)){
        listaHints <- c(listaHints, glue::glue("PARALLEL({tabela}, {as.integer(hintPARALLEL)})"))
      }
    } else if(isFALSE(hintPARALLEL)){
      listaHints <- c(listaHints, "NO_PARALLEL")
    }
    
    # Estabelece varredura direta via Full Table Scan inutilizando blocos B-Tree nativos
    if(isTRUE(hintFULL)){
      listaHints <- c(listaHints, glue::glue("FULL({tabela})"))
    }
    
    # Aplica vetorizacao de mascaramento em chaves propensas a loop mecanico aleatorio
    if(!isFALSE(hintNO_INDEX) && is.character(hintNO_INDEX)){
      for(indiceAtual in hintNO_INDEX){
        listaHints <- c(listaHints, glue::glue("NO_INDEX({tabela} {indiceAtual})"))
      }
    }
    
    # Forca o escaneamento exclusivo sobre arborescencia colunar do bloco de indicacao
    if(isTRUE(hintCACHE)){
      listaHints <- c(listaHints, "CACHE")
    } else if(isFALSE(hintCACHE)){
      listaHints <- c(listaHints, "NO_CACHE")
    }
    
    # Forca o escaneamento exclusivo sobre arborescencia colunar do bloco de indicacao
    if(!isFALSE(hintINDEX_FFS) && is.character(hintINDEX_FFS)){
      for(indiceFfsAtual in hintINDEX_FFS){
        listaHints <- c(listaHints, glue::glue("INDEX_FFS({tabela} {indiceFfsAtual})"))
      }
    }
    
    # Traciona as tabelas alvo vinculadas no vetor para operacao fisica de paralelismo hash
    if(!isFALSE(hintUSE_HASH)){
      if(is.character(hintUSE_HASH)){
        listaHints <- c(listaHints, glue::glue("USE_HASH({paste0(hintUSE_HASH, collapse = ",")})"))
      } else if(isTRUE(hintUSE_HASH)){
        listaHints <- c(listaHints, glue::glue("OPT_PARAM('_optimizer_use_nested_loops' 'false')"))
        listaHints <- c(listaHints, glue::glue("OPT_PARAM('_optimizer_sortmerge_join_enabled' 'false')"))
        listaHints <- c(listaHints, glue::glue("OPT_PARAM('optimizer_adaptive_plans' 'false')"))
      }
    }
    
    # Submete iteracao de rotas logicas para interconectividade de arquitetura de cluster
    if(!isFALSE(hintPQ_DISTRIBUTE) && is.character(hintPQ_DISTRIBUTE)){
      for(distribuicaoAtual in hintPQ_DISTRIBUTE){
        listaHints <- c(listaHints, glue::glue("PQ_DISTRIBUTE({distribuicaoAtual})"))
      }
    }
    
    # Anula metodos telemetricos do banco de dados e determina forca direcional de joins
    if(!isFALSE(hintLEADING) && is.character(hintLEADING)){
      tabelasLeading <- paste(hintLEADING, collapse = " ")
      listaHints <- c(listaHints, glue::glue("LEADING({tabelasLeading})"))
    }
  } 
  
  # Hints adicionais
  if(!isFALSE(hintsAdditional) && is.character(hintsAdditional)){
    listaHints <- c(listaHints, hintsAdditional)
  }
  
  # Executa aglutinacao e validacao das diretivas alocando sub-view para motor dbplyr
  if(length(listaHints) > 0){
    blocoHints <- paste(listaHints, collapse = " ")
    comandoOrigem <- dplyr::sql(as.character(glue::glue("(SELECT /*+ {blocoHints} */ * FROM {tabela})")))
  } else {
    blocoHints <- ""
    comandoOrigem <- tabela
  }
  
  # Compila estrutura do pipe abstrato e lanca cursor de captura remota contra Oracle 
  conexaoTabela <- try(
    expr = tbl(ConexaoDB(), comandoOrigem),
    silent = TRUE
  )
  
  # Redireciona instabilidade da conexao primario via descarregamento de global env
  if(inherits(conexaoTabela, "try-error")){
    suppressWarnings(rm(conexaoDB, envir = .GlobalEnv))
    conexaoTabela <- dplyr::tbl(ConexaoDB(), comandoOrigem)
  }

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
  
  # Trilha logs pre-configurados voltados para auditoria de acessos aos segmentos
  if(parSys$DbLog){
    Log("Tabela consultada: ", tabela)
  }
  
  # Retorna query 
  return(conexaoTabela)
}
####
## Fim
#