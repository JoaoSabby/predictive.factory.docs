# Pendências

Ajustes decididos pelo responsável pelo projeto e o que ainda depende de decisão.
Atualizado em 01/12/2026.

## Aplicado

- **Catálogos de `DuckdbConnection()`:** `ora` (extensão `oracle`), `ora_bulk`
  (extensão `oraduck`), `dk` e `im` como clientes do Quack (`QUACK_SERVER_ADDRESS_DK`,
  porta 9494, e `QUACK_SERVER_ADDRESS_IM`, porta 9496; token em `QUACK_SERVER_TOKEN`) e
  `arrow`. Prefixos aplicados no código e no guia.
- **Execução exclusiva:** `RunPipeline()` cria `predictive_factory.lock` na pasta
  `gpc.predictive.factory` e o remove ao final; uma segunda learning task é interrompida
  enquanto o arquivo existir.
- **Data de referência:** `RunPipeline()` leva `dataReferencia` ao primeiro dia do mês
  (`lubridate::floor_date()`) antes de qualquer consulta.
- **Fluxo das tabelas `ML_*`:** sem cópia de histórico do Oracle para o DuckDB.
  `InitializeTables_ML()` foi substituída por `CreateMemoryTables()`, que executa
  `duckdb/duckdb_predictive_factory_create_tables_dk_im.sql` e cria cada `im.ML_*` a
  partir de `dk.ML_*` (`WHERE 0 = 1`).
- **DDL:** `oracle/oracle_predictive_factory_create_tables_ML.sql` (Oracle 19.32 EE) e
  `duckdb/duckdb_predictive_factory_create_tables_ML.sql` (DuckDB 2.0.1), em script
  único cada; os arquivos por tabela e os templates `ddl_duckdb_*` foram removidos.
- **Tuning:** a grade inicial herdada do mês anterior não leva mais os escores; os
  candidatos são reavaliados nos folds do mês corrente.
- **`_Setup.R`:** vírgula ausente em `assign()` corrigida; chamadas a `DefineOptions()`
  e `LoadPredictiveModelRunConfig()`.
- **PDF:** tabelas em corpo menor, com quebra de linha permitida também na primeira
  palavra de cada célula.

## Em aberto

- **Catálogo `arrow`:** manter ou remover o `ATTACH ':memory:' AS arrow`; os objetos do
  pacote `arrow` são registrados na conexão sem `ATTACH`.
- **Origem do deploy:** `Deploy_ORACLE()` lê de `dk`, onde estão os identificadores
  definitivos; em `im` os identificadores são provisórios. Confirmar se fica assim.
- **`_Setup.R`:** dois textos truncados com `...` na cópia recebida (caminho de
  `ResolveFunctionNameConfl...` e mensagem de erro `{bo...`); chamada solta a
  `tidyverse::tidyverse_packages()` no laço de carga; `DuckdbConnection()` comentada.
- **`BayesianOptimization()`:** não há função própria com esse nome; é a função do pacote
  `rBayesianOptimization`, chamada por `TuneModel()`, e o pacote segue em `_targets.R`.
- **Funções sem chamadas no código:** `DeleteModelRun()`, `LoadArtifact()`,
  `PersistArtifact()` e `RenderRoxygenToQuarto()` (as `GenerateFeatureLineage_*` são
  chamadas pelo `tar_map`). Decidir se permanecem.
- **DDL Oracle:** tipos revisados sem alteração; `PREDICTION_CLASS VARCHAR2(30)` e
  `PREDICTION_DETAILS VARCHAR2(4000)` em `ML_MODEL_PREDICTION` não declaram `BYTE`, ao
  contrário das demais colunas `VARCHAR2`.
- **Documentação das opções:** `@eval options::as_roxygen_docs()` em `DefineOptions()`
  gera também título e descrição, que duplicam os da função.
