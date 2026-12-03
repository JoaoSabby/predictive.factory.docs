#' @title Compactação Massiva em ZIP com Barra de Progresso via progress
#'
#' @description
#' Executa compactação multi-thread em formato ZIP via binário 7zz com suporte
#' AVX-512, monitoramento de progresso assíncrono via \pkg{progress} e retorno
#' estruturado de metadados estendidos de \code{file.info}.
#'
#' @usage
#' Zip(zipFile, files)
#'
#' @details
#' Para máxima compatibilidade e taxa de compressão no padrão PKWARE ZIP via
#' Deflate, são mantidos \code{-mx=9}, \code{-mfb=258}, \code{-mpass=15} e
#' escalonamento pleno de threads com \code{-mmt=on}. Parâmetros de memória
#' exclusivos do algoritmo LZMA/7z foram expurgados para evitar a exceção
#' \code{E_INVALIDARG}. A preservação de subárvores é garantida com \code{-spf2}.
#'
#' @section Flow Chart
#' `r flow_embed(flow_view(Zip, code = FALSE), "Zip")`
#'
#' @param zipFile Vetor de caracteres com o caminho absoluto ou relativo do .zip de saída.
#' @param files Vetor de caracteres contendo os caminhos de arquivos e diretórios a
#'   incluir.
#'
#' @return Retorna um \code{data.frame} baseado em \code{file.info} com os campos
#'   adicionais:
#' \code{full_path}, \code{size_mb} e \code{files_count}.
#'
#' @seealso \code{\link[progress]{progress_bar}}, \code{\link[processx]{process}}
#'
#' @references
#' Pavlov, I. (2024). 7-Zip Command Line Version User's Guide.
#' Disponível em: <https://www.7-zip.org/>.
#'
#' @examples
#' \dontrun{
#' infoZip <- Zip("/tmp/modelo.zip", c("/dados/features.parquet", "/dados/modelos"))
#' print(infoZip)
#' }
#'
#' @importFrom glue glue
#' @importFrom pacman p_load
#' @importFrom processx process
#' @importFrom progress progress_bar
#'
#' @export
Zip <- function(zipFile, files){
  
  pacman::p_load(progress)
  
  # Validacao da existencia do binario 7-Zip otimizado
  bin7z <- "/opt/hpc/devtools/7z/latest/7zz"
  if(!file.exists(bin7z)){
    # Interrupcao imediata se o binario nao estiver acessivel
    stop(glue::glue("Executavel 7zz nao encontrado no caminho: {bin7z}"))
  }
  
  # Normalizacao canonica do caminho de destino
  outArchive <- normalizePath(zipFile, mustWork = FALSE)
  
  # Filtragem vetorizada de caminhos validos no sistema de arquivos
  validFiles <- files[file.exists(files)]
  if(length(validFiles) == 0){
    # Interrupcao caso o vetor de arquivos seja nulo ou inacessivel
    stop("Nenhum dos arquivos ou diretorios fornecidos foi encontrado.")
  }
  
  # Criacao de manifesto temporario de arquivos para execucao no 7zz
  listFile <- tempfile(pattern = "7z_progress_list_", fileext = ".txt")
  # Gravacao vetorial direta sem loops no sistema de arquivos
  writeLines(validFiles, con = listFile, useBytes = TRUE)
  
  # Quantidade de threads
  nThreads <- getOption("threads_limit", default = 4L)
  
  # Argumentos compativeis com container PKWARE ZIP:
  # -mx=9: nivel maximo de compressao Deflate
  # -mfb=258: maximo de correspondencia de bytes no algoritmo Deflate
  # -mpass=15: esforco de compressao maximo
  # -mmt=on: saturacao de threads de CPU
  # -spf2: preservacao de diretorios relativos
  cmdArgs <- c(
    "a",
    "-tzip",
    "-mx=9",
    "-mfb=258",
    "-mpass=15",
    "-mmt=on",
    "-spf2",
    "-y",
    "-bsp1",
    "-bse2",
    outArchive,
    glue::glue("@{listFile}")
  )
  
  # Instanciacao da barra de progresso via progress
  pb <- progress::progress_bar$new(
    format = "Compactando [:bar] :percent | ETA: :eta",
    total = 100,
    clear = FALSE,
    width = 80
  )
  
  # Inicializacao do processo filho assincrono via processx
  proc <- processx::process$new(
    command = bin7z,
    args = cmdArgs,
    stdout = "|",
    stderr = "|"
  )
  
  # Rastreamento dinamico da porcentagem atual do 7zz
  currentPct <- 0L
  
  # Laco assincrono nao bloqueante de polling do processo em execucao
  while(proc$is_alive()){ 
    # Leitura nao bloqueante do fluxo stdout gerado pela flag -bsp1
    stdChunk <- proc$read_output(n = 2048)
    if(nzchar(stdChunk)){
      # Extracao de padroes percentuais gerados pelo 7zz (ex: ' 45%')
      pctMatches <- regmatches(stdChunk, gregexpr("[0-9]{1,3}(?=%)", stdChunk, perl = TRUE))[[1]]
      if(length(pctMatches) > 0){
        # Captura do valor percentual mais recente emitido no buffer
        lastPct <- as.integer(pctMatches[length(pctMatches)])
        if(lastPct > currentPct && lastPct <= 100L){
          # Incremento diferencial na barra do progress
          pb$tick(lastPct - currentPct)
          currentPct <- lastPct
        }
      }
    }
    # Pausa de ciclo para desonerar uso desnecessario de ciclo de CPU na thread do R
    Sys.sleep(0.05)
  }
  
  # Aguarda sincronizacao final e captura do status de saida do processo
  proc$wait()
  execStatus <- proc$get_exit_status()
  stdErrors <- proc$read_error()
  
  # Conclusao forcada da barra de progresso caso ainda falte atualizar
  if(currentPct < 100L && execStatus == 0L){
    pb$tick(100L - currentPct)
  }
  
  # Remocao do arquivo de controle temporario
  unlink(listFile)
  
  # Validacao de encerramento sem falhas
  if(execStatus != 0L){
    # Notificacao de erro com captura da saida de erro gerada
    stop(glue::glue("Falha na compactacao via 7zz (status {execStatus}):\n{stdErrors}"))
  }
  
  # Contagem estruturada de arquivos compactados via 7zz (listagem tecnica)
  listArgs <- c("l", "-slt", "-ba", outArchive)
  listRes <- system2(
    command = bin7z,
    args = listArgs,
    stdout = TRUE,
    stderr = FALSE
  )
  
  # Filtragem vetorizada das entradas que representam arquivos (excluindo pastas)
  attrLines <- listRes[grepl("^Attributes = ", listRes)]
  filesCount <- sum(!grepl("^Attributes = [A-Za-z0-9_]*D", attrLines))
  
  # Coleta de metadados padrao via file.info
  fileMetadata <- file.info(outArchive)
  
  # Ajusta o retorno
  result <- list(
    # Enriquecimento com caminho canonico completo
    full_path = outArchive,
    
    # Conversao da dimensao em bytes para Megabytes
    size_mb = fileMetadata$size / (1024L^2L),
    
    # Atribuicao da contagem de arquivos compactados
    zipped_files = as.integer(filesCount)
  )
  
  # Retorno do data.frame estendido
  return(result)
}
####
## Fim
# 
