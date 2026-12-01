# Pendências registradas em 01/12/2026

Decisões do responsável pelo projeto sobre os apontamentos da revisão do PR #10 e outros
ajustes, para execução posterior.

## Catálogos de `DuckdbConnection()` (gpc.gerais)

Aplicado em 01/12/2026: `ora`, `ora_bulk`, `arrow`, e `dk` e `im` como clientes do
Quack (endereços em `QUACK_SERVER_ADDRESS_DK`, porta 9494, e `QUACK_SERVER_ADDRESS_IM`,
porta 9496; token em `QUACK_SERVER_TOKEN`). Em aberto: se o catálogo `arrow` deve ser
mantido, pois os objetos do pacote `arrow` são registrados na conexão sem `ATTACH`.

- `ora.<tabela>`: conexão local; o DuckDB usa a extensão `oracle`.
- `ora_bulk.<tabela>`: conexão local; o DuckDB usa a extensão `oraduck`.
- `im.<tabela>`: conexão local em memória (`':memory:'`).
- `dk.<tabela>`: conexão aberta do Quack com o banco nativo do DuckDB.
- `arrow.<tabela>`: conexão aberta do Quack com o Arrow.
- O token do cliente Quack vem da variável de ambiente `QUACK_SERVER_TOKEN`, disponível
  em execução; remover o token escrito no código.

## Tuning

- `BayesianOptimization()` não deve existir: excluir. O fluxo de tuning é o chamado pelo
  `targets`, com funções de prefixo `TuneModel*`.
- Verificar funções sem chamadas. Atenção: `GenerateFeatureLineage*` são chamadas pelo
  factory `tar_map` do `targets`, assim como `Generate_TARGET()`.

## Data de referência

- `dataReferencia` é sempre o dia 01 do mês: `Date` no R (`as.Date()` ou
  `lubridate::ymd()`), `DATE` no Oracle e no DuckDB, `date32` no Arrow; hora `00:00:00`
  onde houver hora.
- Normalizar no R com `lubridate::floor_date(dataReferencia, "month")`.

## Fluxo das tabelas ML_* (substitui a carga de histórico Oracle → DuckDB)

- Não há cópia do histórico do Oracle para o DuckDB. As tabelas nascem no Oracle (DDL das
  `ML_*`) e já existem no DuckDB nativo (`dk`).
- No `BuildPipelineBegin`, um `tar_target` chama `CreateMemoryTables()`, que executa
  `duckdb_predictive_factory_create_tables_dk_im.sql`: um laço sobre as tabelas
  `dk.ML_*` cria cada `im.ML_*` com `CREATE TABLE im.<T> AS SELECT * FROM dk.<T> WHERE 0 = 1`
  (exemplo confirmado: `im.ML_FEATURE_STORE`).
- O Oracle só recebe os dados depois do DuckDB nativo: `im.ML_*` → `ora_bulk.ML_*`.
- Gerar `oracle_predictive_factory_create_tables_ML.sql` (Oracle 19.32 EE, a partir das
  definições atuais das `ML_*`, com otimização de tipos) e a versão
  `duckdb_predictive_factory_create_tables_ML.sql` (DuckDB 2.0.1).

## Outros

- `_Setup.R` e `_targets.R` recebidos e documentados (roxy2). Pontos a decidir no
  `_Setup.R`: vírgula ausente antes de `envir = .GlobalEnv` em `assign()` (erro de
  sintaxe); dois textos truncados com `...` na cópia recebida (caminho de
  `ResolveFunctionNameConfl...` e mensagem de erro `{bo...`); função anônima em
  `purrr::walk()`; chamada solta a `tidyverse::tidyverse_packages()` no laço;
  `DuckdbConnection()` comentada; chamadas a `DefineOptionsSetup()` e
  `LoadModelRunConfig()`, cujas implementações em `ufrgs/` são `DefineOptions()` e
  `LoadPredictiveModelRunConfig()` (apontado na revisão do PR #11).
- `_targets.R` declara o pacote `rBayesianOptimization`, a revisar com a exclusão de
  `BayesianOptimization()`.
- PDF: tabelas com conteúdo estourando as colunas; reduzir o corpo da fonte nas tabelas e
  permitir quebra de linha.

## Regras do código R

- Converter os laços `for` para a família `apply` ou `purrr`/`furrr` (`map`): 45 arquivos
  em `ufrgs/` (`gpc.gerais` e `gpc.predictive.factory`).
