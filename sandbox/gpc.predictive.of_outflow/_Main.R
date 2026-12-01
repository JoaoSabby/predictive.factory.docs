####
## Predicao do consentimento de Open Finance inflow (Banrisul ==> Concorrentes)
#

#### Setup ####
setwd(paste0(Sys.getenv("DirProjetos"), "/gpc.predictive.of_outflow/"))
library(targets)
options(basicPackages = TRUE)
source("../gpc.predictive.factory/_Setup.R")

# Funcoes da fabrica de modelos preditivos
SourceFuncoesProjeto("gpc.predictive.factory")

# Executa pipeline de predicao
RunPipeline(
  targetModel = "OF_OUTFLOW",   # Nome do alvo do modelo
  dataReferencia = "2026-09-01",
  predictionHorizon = 3L,      # Quantidade de meses do horizonte de predicao
  summaryWindow = 6L,         # Quantidade de meses passados para agregacoes
  landmarkWindow = 36L         # Quantidade de meses passados para busca do historico
)

####
## Fim
#