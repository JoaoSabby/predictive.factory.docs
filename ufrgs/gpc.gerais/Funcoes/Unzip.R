#' @title Descompactação Massiva de Arquivos ZIP com Barra de Progresso via progress
#'
#' @description
#' Executa descompactação multi-thread em formato ZIP via binário 7zz com suporte
#' AVX-512, sobrescrita forçada incondicional, monitoramento de progresso assíncrono
#' via \pkg{progress} e retorno estruturado de metadados dos artefatos extraídos.
#'
#' @usage
#' Unzip(zipFile, exDir, files = NULL)
#'
#' @details
#' A extração exige explicitamente o diretório de destino (\code{exDir}) e utiliza
#' o comando \code{x} do 7-Zip para preservar integralmente a hierarquia de
#' subdiretórios armazenada no pacote, atuando como operação inversa à flag
#' \code{-spf2} da compactação[cite: 2]. O escalonamento pleno de núcleos de CPU é
#' garantido por \code{-mmt=on}, enquanto a sobrescrita incondicional e silenciosa
#' de arquivos existentes é imposta explicitamente por \code{-aoa} combinada com
#' \code{-y}[cite: 2]. Caso o parâmetro \code{files} seja informado, um manifesto
#' temporário
#' em disco (\code{@listFile}) restringe a descompactação exclusivamente aos caminhos
#' solicitados[cite: 3, 4].
#'
#' @section Flow Chart:
#' `r flow_embed(flow_view(Unzip, code = FALSE), "Unzip")`
#'
#' @param zipFile Vetor de caracteres com o caminho absoluto ou relativo do arquivo
#'   \code{.zip} de origem.
#' @param exDir Vetor de caracteres obrigatório indicando o diretório de destino para
#'   extração. Será criado recursivamente caso não exista.
#' @param files Vetor de caracteres opcional contendo os caminhos internos específicos
#'   a extrair. Se \code{NULL} (padrão), extrai todo o conteúdo do arquivo.
#'
#' @return Retorna uma \code{list} contendo os metadados da operação de extração:
#'   \code{full_path} (caminho canônico do arquivo compactado),
#'   \code{extract_dir} (caminho canônico do diretório de destino),
#'   \code{size_mb} (tamanho do pacote original em Megabytes) e
#'   \code{extracted_files} (contagem inteira de arquivos processados).
#'
#' @seealso \code{\link[progress]{progress_bar}}, \code{\link[processx]{process}}[cite: 2]
#'
#' @references
#' Pavlov, I. (2024). 7-Zip Command Line Version User's Guide.[cite: 2]
#' Disponível em: \url{https://www.7-zip.org/}.[cite: 2]
#'
#' @examples
#' \dontrun{
#' infoUnzip <- Unzip("/tmp/modelo.zip", "/dados/extraidos")
#' print(infoUnzip)
#' }
#'
#' @importFrom glue glue
#' @importFrom pacman p_load
#' @importFrom processx process
#' @importFrom progress progress_bar
#'
#' @export
Unzip <- function(zipFile, exDir, files = NULL){
  
  pacman::p_load(progress)
  
  # Validacao obrigatoria da passagem do diretorio de destino
  if(missing(exDir) || is.null(exDir) || !nzchar(trimws(exDir))){
    # Interrupcao imediata caso o diretorio de destino nao seja informado
    stop("O parametro 'exDir' (diretorio de destino) e obrigatorio.")
  }
  
  # Validacao da existencia do binario 7-Zip otimizado
  bin7z <- "/opt/hpc/devtools/7z/latest/7zz"
  if(!file.exists(bin7z)){
    # Interrupcao imediata se o binario nao estiver acessivel
    stop(glue::glue("Executavel 7zz nao encontrado no caminho: {bin7z}"))
  }
  
  # Validacao da existencia do arquivo compactado de origem
  if(!file.exists(zipFile)){
    # Interrupcao caso o arquivo ZIP informado nao exista
    stop(glue::glue("Arquivo compactado nao encontrado: {zipFile}"))
  }
  
  # Normalizacao canonica dos caminhos de origem e destino
  inArchive <- normalizePath(zipFile, mustWork = TRUE)
  if(!dir.exists(exDir)){
    # Criacao recursiva do diretorio de destino caso nao exista
    dir.create(exDir, recursive = TRUE, showWarnings = FALSE)
  }
  outDir <- normalizePath(exDir, mustWork = TRUE)
  
  # Montagem base dos argumentos para extracao completa com sobrescrita forcada
  cmdArgs <- c(
    "x",
    "-aoa",
    "-mmt=on",
    "-y",
    "-bsp1",
    "-bse2",
    glue::glue("-o{outDir}"),
    inArchive
  )
  
  # Controle de manifesto temporario caso haja filtragem de arquivos especificos
  useManifest <- !is.null(files) && length(files) > 0L
  listFile <- NULL
  if(useManifest){
    # Criacao de manifesto temporario para extracao seletiva no 7zz
    listFile <- tempfile(pattern = "7z_unzip_list_", fileext = ".txt")
    # Gravacao vetorial direta sem loops no sistema de arquivos
    writeLines(files, con = listFile, useBytes = TRUE)
    # Anexacao da referencia de lista ao vetor de argumentos
    cmdArgs <- c(cmdArgs, glue::glue("@{listFile}"))
  }
  
  # Instanciacao da barra de progresso via progress
  pb <- progress::progress_bar$new(
    format = "Descompactando [:bar] :percent | ETA: :eta",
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
          # Incremento diferencial na barra de progresso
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
  
  # Remocao do arquivo de controle temporario caso tenha sido criado
  if(useManifest && file.exists(listFile)){
    unlink(listFile)
  }
  
  # Validacao de encerramento sem falhas
  if(execStatus != 0L){
    # Notificacao de erro com captura da saida de erro gerada
    stop(glue::glue("Falha na descompactacao via 7zz (status {execStatus}):\n{stdErrors}"))
  }
  
  # Contagem estruturada de arquivos processados via 7zz (listagem tecnica)
  listArgs <- c("l", "-slt", "-ba", inArchive)
  if(useManifest){
    # Contagem restrita aos alvos extraidos caso seja extracao seletiva
    listArgs <- c(listArgs, files)
  }
  listRes <- system2(
    command = bin7z,
    args = listArgs,
    stdout = TRUE,
    stderr = FALSE
  )
  
  # Filtragem vetorizada das entradas que representam arquivos (excluindo pastas)
  attrLines <- listRes[grepl("^Attributes = ", listRes)]
  filesCount <- sum(!grepl("^Attributes = [A-Za-z0-9_]*D", attrLines))
  
  # Coleta de metadados padrao via file.info do pacote original
  fileMetadata <- file.info(inArchive)
  
  # Ajusta o retorno
  result <- list(
     
    # Enriquecimento com caminho canonico completo do arquivo
    full_path = inArchive,
    
    # Enriquecimento com caminho canonico completo do diretorio de extracao
    extract_dir = outDir,
    
    # Conversao da dimensao em bytes para Megabytes
    size_mb = fileMetadata$size / (1024L^2L),
    
    # Atribuicao da contagem de arquivos extraidos
    extracted_files = as.integer(filesCount)
  )
  
  # Retorno da lista de metadados
  return(result)
}
####
## Fim
# 
