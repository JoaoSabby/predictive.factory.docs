#' @title Publicar os Artefatos do Modelo com Metadados de Instância
#'
#' @usage
#' Publish_ML_MODEL_ARTIFACT(
#'   modelRegistry,
#'   hyperParams,
#'   fileModel,
#'   performanceMetrics,
#'   selectedFeatures,
#'   publishLibrary
#' )
#'
#' @description
#' `r lifecycle::badge("experimental")`
#'
#' Grava em `ML_MODEL_ARTIFACT` os artefatos produzidos pela modelagem, cada um com o hash
#' SHA-256 do conteúdo e os metadados de instância exigidos pelo esquema
#' `urn:predictive-factory:schemas:artifact-instance-metadata:v1`.
#'
#' @details
#' Os artefatos publicados são:
#'
#' | Artefato | Node de origem | Coluna de conteúdo |
#' |:---|:---|:---|
#' | `TUNE_MODEL_XGBOOST_BINARY_LOGISTIC` | `hyperParams` | `CONTENT_JSON` |
#' | `FIT_MODEL_XGBOOST_BINARY_LOGISTIC` | `fileModel` | `CONTENT_RAW_COMPRESS` |
#' | `EVALUATE_MODEL_PERFORMANCE_BINARY` | `performanceMetrics` | `CONTENT_JSON` |
#' | `SELECT_FEATURES_FILTER` | `selectedFeatures` | `CONTENT_JSON` |
#'
#' As métricas são gravadas no formato do contrato `EVALUATE_MODEL_PERFORMANCE_BINARY`:
#' limiar de classificação e, para cada métrica, o identificador em `ML_LIBRARY_METHOD`,
#' o nome e o valor. O tuning é gravado com os melhores hiperparâmetros (`best`) e o
#' histórico da Bayesian optimization (`history`).
#'
#' O identificador e a versão do contrato de cada tipo são lidos do contrato gravado em
#' `ML_LIBRARY_ARTIFACT.ARTIFACT_CONTRACT`. Os metadados de instância registram o hash e o
#' tamanho do conteúdo, o node de origem, a duração do node (lida dos metadados do
#' `targets`), o evento de execução do OpenLineage, a proveniência SLSA e o inventário de
#' componentes CycloneDX.
#'
#' As versões dos pacotes não são fixas: são lidas na execução com `packageVersion()` e
#' gravadas no inventário CycloneDX de cada artefato. Assim, cada artefato registra
#' exatamente as versões com que foi produzido. Os registros anteriores do mesmo modelo
#' são substituídos.
#'
#' @section Fluxo Lógico:
#' `r flow_embed(flow_view(Publish_ML_MODEL_ARTIFACT, prefix = "##", code = FALSE,
#'   narrow = TRUE), "Publish_ML_MODEL_ARTIFACT_fluxo")`
#'
#' @section Funções Chamadas:
#' `r flow_embed(flow_view_deps(Publish_ML_MODEL_ARTIFACT, max_depth = 2,
#'   show_imports = "packages", lines = FALSE), "Publish_ML_MODEL_ARTIFACT_dependencias")`
#'
#' @section Ciclo de Vida:
#' Função introduzida na versão 0.1.0 do projeto, em estágio experimental: a interface
#' pode mudar entre versões 0.x sem garantia de compatibilidade.
#'
#' @section Efeitos Colaterais:
#' - remove e insere os registros do modelo em `ML_MODEL_ARTIFACT` no DuckDB.
#'
#' @param modelRegistry Inteiro com `ID_ML_MODEL_REGISTRY`.
#' @param hyperParams Resultado do hyperparameter tuning, produzido por `TuneModel()`.
#' @param fileModel Caminho do arquivo `.zip` com o modelo ajustado, produzido por
#'   `FitModel()`.
#' @param performanceMetrics Tibble com as métricas no holdout, produzida por
#'   `EvaluateModel()`.
#' @param selectedFeatures Vetor com as features mantidas por `SelectFeatures()`.
#' @param publishLibrary Nomes das tabelas de biblioteca copiadas por
#'   `Publish_ML_LIBRARY()`. Usado apenas como dependência do pipeline.
#'
#' @returns Vetor com os nomes dos artefatos gravados, invisível.
#'
#' @family Publicação do Modelo
#'
#' @seealso \code{\link{Publish_ML_MODEL_REGISTRY}}, \code{\link{Publish_ML_LIBRARY}},
#'   \code{\link{BuildPipelinePublication}}
#'
#' @references
#' OpenLineage. *OpenLineage Object Model*.
#' \url{https://openlineage.io/docs/spec/object-model}
#'
#' SLSA. *Provenance v1*.
#' \url{https://slsa.dev/provenance/v1}
#'
#' Ecma International (2025). ECMA-424: CycloneDX Bill of Materials Specification.
#' \url{https://ecma-international.org/publications-and-standards/standards/ecma-424/}
#'
#' Davis, K. et al. (2024). RFC 9562: Universally Unique IDentifiers (UUIDs).
#' \url{https://www.rfc-editor.org/rfc/rfc9562}
#'
#' @examples
#' \dontrun{
#' Publish_ML_MODEL_ARTIFACT(
#'   modelRegistry = modelRegistry,
#'   hyperParams = hyperParams,
#'   fileModel = fileModel,
#'   performanceMetrics = performanceMetrics,
#'   selectedFeatures = selectedFeatures,
#'   publishLibrary = publishLibrary
#' )
#' }
#'
#' @importFrom DBI dbGetQuery dbExecute
#' @importFrom jsonlite toJSON fromJSON
#' @importFrom digest digest
#' @importFrom blob as_blob
#' @importFrom targets tar_meta
#'
#' @export
Publish_ML_MODEL_ARTIFACT <- function(
    modelRegistry,
    hyperParams,
    fileModel,
    performanceMetrics,
    selectedFeatures,
    publishLibrary
){

  ## Funcoes auxiliares
  # Gera um identificador UUIDv7 (RFC 9562)
  GerarUUIDv7 <- function(){
    ms <- floor(as.numeric(Sys.time()) * 1000)
    tempo <- sprintf("%06x%06x", floor(ms / 2^24), ms %% 2^24)
    aleatorio <- paste(sample(c(0:9, letters[1:6]), 18L, replace = TRUE), collapse = "")
    variante <- sample(c("8", "9", "a", "b"), 1L)
    paste0(
      substr(tempo, 1L, 8L), "-", substr(tempo, 9L, 12L), "-7", substr(aleatorio, 1L, 3L), "-",
      variante, substr(aleatorio, 4L, 6L), "-", substr(aleatorio, 7L, 18L)
    )
  }

  # Data e hora no formato RFC 3339
  AgoraRFC3339 <- function(){
    sub("(\\d{2})(\\d{2})$", "\\1:\\2", format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z"))
  }

  # Componentes CycloneDX com as versoes lidas na execucao
  Componentes <- function(pacotes){
    lapply(pacotes, function(pacote){
      versao <- as.character(utils::packageVersion(pacote))
      list(type = "library", name = pacote, version = versao, purl = paste0("pkg:cran/", pacote, "@", versao))
    })
  }

  # Duracao do node nos metadados do targets
  DuracaoNode <- function(node){
    duracao <- tryCatch(
      expr = targets::tar_meta(names = tidyselect::all_of(node), fields = "seconds")$seconds,
      error = function(erro) NA_real_
    )
    if(length(duracao) == 0L || is.na(duracao[1L])) 0 else as.numeric(duracao[1L])
  }

  ## Conteudo dos artefatos
  # Metricas no formato do contrato, com os identificadores de ML_LIBRARY_METHOD
  mapaMetricas <- c(pr_auc = 2L, roc_auc = 3L, sens = 4L, spec = 5L, accuracy = 6L)
  nomesMetricas <- c(pr_auc = "PR_AUC", roc_auc = "ROC_AUC", sens = "SENSITIVITY", spec = "SPECIFICITY", accuracy = "ACCURACY")
  metricasContrato <- performanceMetrics[performanceMetrics$METRIC %in% names(mapaMetricas), ]
  conteudoDesempenho <- list(
    threshold = opt("predy_positive_class_threshold"),
    metrics = lapply(seq_len(nrow(metricasContrato)), function(i){
      metrica <- metricasContrato$METRIC[i]
      list(
        id_ml_library_method = mapaMetricas[[metrica]],
        metric_description = nomesMetricas[[metrica]],
        metric_value = as.numeric(metricasContrato$ESTIMATE[i])
      )
    })
  )

  # Historico da Bayesian optimization e melhores hiperparametros
  conteudoTuning <- list(
    best = hyperParams$results,
    history = hyperParams$History
  )

  # Limiares usados na feature selection
  conteudoSelecao <- list(
    selected_features = selectedFeatures,
    feature_count = length(selectedFeatures),
    filters = list(
      list(id_ml_library_method = 8L, method_name = "ZERO_VARIANCE_FILTER"),
      list(id_ml_library_method = 9L, method_name = "NEAR_ZERO_VARIANCE_FILTER",
           threshold = opt("predy_features_modal_frequency_threshold")),
      list(id_ml_library_method = 10L, method_name = "CORRELATION_FILTER",
           threshold = opt("predy_features_correlation_threshold"))
    )
  )

  # Definicao de cada artefato
  artefatos <- list(
    list(objeto = "TUNE_MODEL_XGBOOST_BINARY_LOGISTIC", node = "hyperParams",
         json = jsonlite::toJSON(conteudoTuning, auto_unbox = TRUE, digits = NA, dataframe = "rows"),
         pacotes = c("rBayesianOptimization", "xgboost", "rsample")),
    list(objeto = "FIT_MODEL_XGBOOST_BINARY_LOGISTIC", node = "fileModel",
         raw = readBin(fileModel, what = "raw", n = file.info(fileModel)$size),
         pacotes = c("xgboost")),
    list(objeto = "EVALUATE_MODEL_PERFORMANCE_BINARY", node = "performanceMetrics",
         json = jsonlite::toJSON(conteudoDesempenho, auto_unbox = TRUE, digits = NA),
         pacotes = c("yardstick", "xgboost")),
    list(objeto = "SELECT_FEATURES_FILTER", node = "selectedFeatures",
         json = jsonlite::toJSON(conteudoSelecao, auto_unbox = TRUE, digits = NA),
         pacotes = c("sbyops"))
  )

  ## Contratos de tipo
  # Identificador e contrato de cada tipo de artefato
  biblioteca <- DBI::dbGetQuery(
    conn = DuckdbConnection(),
    statement = "SELECT ID_ML_LIBRARY_ARTIFACT, ARTIFACT_OBJECT, CAST(ARTIFACT_CONTRACT AS VARCHAR) AS ARTIFACT_CONTRACT FROM Q.ML_LIBRARY_ARTIFACT"
  )

  ## Gravacao
  # Substitui os artefatos do modelo
  DBI::dbExecute(
    conn = DuckdbConnection(),
    statement = "DELETE FROM Q.ML_MODEL_ARTIFACT WHERE ID_ML_MODEL_REGISTRY = ?",
    params = list(as.integer(modelRegistry))
  )

  # Grava cada artefato com os metadados de instancia
  for(artefato in artefatos){
    tipo <- biblioteca[biblioteca$ARTIFACT_OBJECT == artefato$objeto, ]
    if(nrow(tipo) == 0L){
      stop(glue::glue("Artefato {artefato$objeto} nao cadastrado em ML_LIBRARY_ARTIFACT"), call. = FALSE)
    }
    contrato <- jsonlite::fromJSON(tipo$ARTIFACT_CONTRACT[1L], simplifyVector = FALSE)

    # Conteudo em bytes e hash
    bytes <- if(!is.null(artefato$raw)) artefato$raw else charToRaw(enc2utf8(as.character(artefato$json)))
    hash <- digest::digest(bytes, algo = "sha256", serialize = FALSE)
    agora <- AgoraRFC3339()
    nodeName <- gsub("([a-z0-9])([A-Z])", "\\1_\\2", artefato$node) |> tolower()

    # Metadados de instancia
    metadados <- list(
      contract_ref = list(
        artifact_object = artefato$objeto,
        contract_id = contrato$contract_identity$contract_id,
        contract_version = contrato$contract_identity$contract_version
      ),
      content_sha256 = hash,
      byte_length = length(bytes),
      created_at = agora,
      node_name = nodeName,
      execution_metrics = list(duration_seconds = DuracaoNode(artefato$node), memory_mb = 0, status = "COMPLETED"),
      lineage_openlineage = list(
        eventType = "COMPLETE",
        eventTime = agora,
        producer = "urn:predictive-factory:producer:r-predictive-factory",
        schemaURL = "https://openlineage.io/spec/2-0-2/OpenLineage.json#/$defs/RunEvent",
        run = list(runId = GerarUUIDv7()),
        job = list(namespace = "predictive_factory", name = nodeName),
        inputs = list(),
        outputs = list(list(namespace = "duckdb", name = "ML_MODEL_ARTIFACT"))
      ),
      provenance_and_bom = list(
        slsa_provenance = list(
          `_type` = "https://in-toto.io/Statement/v1",
          predicateType = "https://slsa.dev/provenance/v1",
          subject = list(list(name = artefato$objeto, digest = list(sha256 = hash))),
          predicate = list(
            buildDefinition = list(
              buildType = "urn:predictive-factory:build:targets",
              externalParameters = list(id_ml_model_registry = as.integer(modelRegistry), node = artefato$node)
            ),
            runDetails = list(
              builder = list(id = "urn:predictive-factory:builder:r"),
              metadata = list(invocationId = GerarUUIDv7(), startedOn = agora)
            )
          )
        ),
        cyclonedx_bom = list(
          bomFormat = "CycloneDX",
          specVersion = "1.6",
          serialNumber = paste0("urn:uuid:", GerarUUIDv7()),
          version = 1L,
          metadata = list(
            timestamp = agora,
            component = list(type = "data", name = artefato$objeto,
                             version = contrato$contract_identity$artifact_version)
          ),
          components = Componentes(unique(c("targets", artefato$pacotes)))
        )
      )
    )

    # Insere o registro com o conteudo na coluna do seu formato
    DBI::dbExecute(
      conn = DuckdbConnection(),
      statement = "
        INSERT INTO Q.ML_MODEL_ARTIFACT
          (ID_ML_MODEL_REGISTRY, ID_ML_LIBRARY_ARTIFACT, CONTENT_HASH256, CONTENT_METADATA,
           CONTENT_JSON, CONTENT_RAW_COMPRESS)
        VALUES (?, ?, ?, ?, ?, ?)
      ",
      params = list(
        as.integer(modelRegistry),
        as.integer(tipo$ID_ML_LIBRARY_ARTIFACT[1L]),
        hash,
        as.character(jsonlite::toJSON(metadados, auto_unbox = TRUE, digits = NA, null = "null")),
        if(is.null(artefato$raw)) as.character(artefato$json) else NA_character_,
        blob::as_blob(list(if(is.null(artefato$raw)) NULL else artefato$raw))
      )
    )
  }

  ## Retorno
  # Retorna os nomes dos artefatos
  return(invisible(vapply(artefatos, `[[`, character(1L), "objeto")))
}
####
## Fim
#
