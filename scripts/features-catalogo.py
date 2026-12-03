#' @title Gerar o Catálogo de Features por Lineage
#'
#' @description
#' Gera `implementacao/_features-catalogo.qmd`, incluído no capítulo Features, com uma
#' tabela por lineage: nome da feature, domínio matemático, descrição e nome adotado no
#' estudo de referência.
#'
#' @details
#' Fontes:
#'
#' - cabeçalho roxygen de cada `GenerateFeatureLineage_IM_ML_*.R`: título, features e
#'     descrições (tabelas com a feature entre crases na primeira coluna);
#' - corpo de cada lineage: datas usadas em `DbBindVariables()`, que indicam as
#'     aggregation windows;
#' - DDL Oracle de `ML_FEATURE_STORE`: tipo de cada coluna e restrições `CHECK`, que
#'     definem o domínio;
#' - `dados/features-estudo.csv`: correspondência entre o nome no código e o nome no
#'     estudo de Brito et al. (2026), extraída da planilha de análise descritiva.
#'
#' Features sem descrição recebem `[DESCRICAO PENDENTE]`. Uso, na raiz do projeto:
#'
#' ```bash
#' python3 scripts/features-catalogo.py
#' ```
#'
#' @references
#' Brito, J. B. G. et al. (2026). Predicting and Explaining Customer Data Sharing in the
#' Open Banking. CCIS 2561, 93-105.
#' https://doi.org/10.1007/978-3-032-25314-9_8
#'
#' @md
#'
#' @author
#' {{< include /docs/authors.qmd >}}

import csv
import glob
import os
import re

# Caminhos das fontes e do resultado
FUNCOES = "ufrgs/gpc.predictive.factory/Funcoes"
DDL = "ufrgs/gpc.predictive.factory/Sources/oracle_predictive_factory_create_tables_ML.sql"
ESTUDO = "dados/features-estudo.csv"
SAIDA = "implementacao/_features-catalogo.qmd"
DDL_DUCKDB = "ufrgs/gpc.predictive.factory/Sources/duckdb_predictive_factory_create_tables_ML.sql"
REGRAS = "ufrgs/gpc.predictive.factory/Sources/feature_store_rules.yaml"

# Rotulos das aggregation windows pelas datas usadas
JANELAS = {
    "dataFeatures": "snapshot",
    "dataFeaturesSnapshot": "snapshot",
    "dataFeaturesSummary": "summary window",
    "dataFeaturesLandmark": "landmark window",
}


def ler_tipos_e_checks(caminho):
    """Le os tipos das colunas e as condicoes CHECK do DDL Oracle."""
    texto = open(caminho, encoding="utf-8").read()
    # Secao da tabela ML_FEATURE_STORE no script unico das tabelas ML_*
    texto = texto.split("-- ML_FEATURE_STORE\n", 1)[1].split("-- ML_MODEL_REGISTRY\n", 1)[0]
    tipos = dict(re.findall(r'^\s+"(\w+)"\s+(\w+(?:\(\s*\d+(?:\s*,\s*\d+)?\s*(?:BYTE|CHAR)?\))?)', texto, flags=re.M))
    checks = {}
    for corpo in re.findall(r"CHECK \((.*?)\)\s*ENABLE", texto, flags=re.S):
        coluna = re.search(r'"(\w+)"', corpo)
        if coluna:
            checks[coluna.group(1)] = " ".join(corpo.split())
    return tipos, checks


def dominio(coluna, tipos, checks):
    """Converte o tipo e o CHECK da coluna em notacao de conjunto."""
    tipo = tipos.get(coluna, "")
    inteiro = tipo.startswith("NUMBER") and not re.search(r"NUMBER\(\s*\d+\s*,\s*[1-9]", tipo)
    base = r"\mathbb{Z}" if inteiro else r"\mathbb{R}"
    condicao = checks.get(coluna, "")
    lista = re.search(r"IN \((.*)\)", condicao)
    if lista:
        itens = [i.strip() for i in lista.group(1).split(",")]
        # Listas longas viram codigos separados por virgula e espaco, que quebram a linha
        # naturalmente; um conjunto em notacao matematica nao quebra e estoura a tabela
        if len(itens) > 4:
            codigos = ", ".join("`" + i.strip("'") + "`" for i in itens)
            return f"{len(itens)} categorias: {codigos}"
        itens = [r"\texttt{" + i.strip("'").replace("_", r"\_") + "}" if i.startswith("'") else i for i in itens]
        return "$\\{" + ", ".join(itens) + "\\}$"
    faixa = re.search(r"BETWEEN (-?[\d.]+) AND (-?[\d.]+)", condicao)
    if faixa:
        return f"$\\{{{faixa.group(1)}, \\ldots, {faixa.group(2)}\\}}$"
    if ">= 0" in condicao:
        return f"${base}_{{\\ge 0}}$"
    if tipo.startswith("VARCHAR"):
        return "categorias de texto"
    return f"${base}$"


def converter_eqn(texto):
    """Converte \\eqn{...} do roxygen em matematica inline do Markdown."""
    saida, i = "", 0
    while True:
        j = texto.find("\\eqn{", i)
        if j < 0:
            return saida + texto[i:]
        k, nivel = j + 5, 1
        while k < len(texto) and nivel > 0:
            nivel += {"{": 1, "}": -1}.get(texto[k], 0)
            k += 1
        saida += texto[i:j] + "$" + texto[j + 5:k - 1] + "$"
        i = k


def ler_lineage(caminho):
    """Extrai titulo, features, descricoes e datas de uma lineage."""
    linhas = open(caminho, encoding="utf-8").read().split("\n")
    roxy = [l[3:] if l.startswith("#' ") else l[2:] for l in linhas if l.startswith("#'")]
    codigo = "\n".join(l for l in linhas if not l.startswith("#'"))
    titulo = re.search(r"@title (.*)", "\n".join(roxy)).group(1)
    features, atual = [], None
    for linha in roxy:
        inicio = re.match(r"\|\s*`([A-Za-z]\w*)`\s*\|\s*(.*?)\s*\|?\s*$", linha)
        continua = re.match(r"\|\s+\|\s*(.*?)\s*\|?\s*$", linha)
        if inicio:
            atual = [inicio.group(1), inicio.group(2)]
            features.append(atual)
        elif continua and atual is not None:
            atual[1] = (atual[1] + " " + continua.group(1)).strip()
        elif not linha.startswith("|"):
            atual = None
    datas = sorted(set(re.findall(r'DbBindVariables\("(\w+)"\)', codigo)))
    return titulo, features, datas


def gerar_regras(lineagePorFeature, descricaoPorFeature):
    """Gera o arquivo de regras da feature store para os relatorios do pointblank.

    Le o DDL DuckDB de ML_FEATURE_STORE (tipo, NOT NULL e CHECK de cada coluna) e
    associa cada coluna a sua lineage e descricao, a partir dos cabecalhos roxygen.
    """
    import yaml
    texto = open(DDL_DUCKDB, encoding="utf-8").read()
    texto = texto.split("CREATE TABLE IF NOT EXISTS dk.ML_FEATURE_STORE (", 1)[1].split("\n);", 1)[0]
    colunas = re.findall(r'^\s+"?([A-Za-z]\w*)"?\s+(INTEGER|DECIMAL\(\d+,\d+\)|VARCHAR|DATE)\s*(NOT NULL)?', texto, flags=re.M)
    checks = {}
    for corpo in re.findall(r"CHECK \( (.*?) \),?$", texto, flags=re.M):
        coluna = re.match(r'"(\w+)"', corpo)
        if coluna:
            checks[coluna.group(1)] = corpo
    # Colunas de chave, que nao pertencem a nenhuma lineage
    descricaoPorFeature.update({
        "ID_ML_FEATURE_GENERATION": "Identificador da geração de features (`ML_FEATURE_GENERATION`)",
        "DATA_REFERENCIA": "Data de referência da geração, sempre no dia 01 do mês",
        "SEQUENCIA_CLIENTE": "Identificador do cliente",
    })
    regras = []
    for nome, tipo, notNull in colunas:
        # Colunas desdobradas por grupo (ex.: Montante_BAN_CARTAO) herdam a lineage da
        # feature de mesma raiz documentada no cabecalho
        if nome not in lineagePorFeature and nome not in ("ID_ML_FEATURE_GENERATION", "DATA_REFERENCIA", "SEQUENCIA_CLIENTE"):
            raiz = [f for f in lineagePorFeature if f.split("_")[0] == nome.split("_")[0]]
            if raiz:
                lineagePorFeature[nome] = lineagePorFeature[raiz[0]]
                descricaoPorFeature[nome] = f"Desdobramento por grupo de produto de `{raiz[0]}`"
        regra = {"column": nome, "lineage": lineagePorFeature.get(nome, "CHAVE"),
                 "data_type": tipo, "not_null": bool(notNull),
                 "description": descricaoPorFeature.get(nome, "")}
        condicao = checks.get(nome)
        if condicao:
            regra["check_sql"] = condicao
            # Regras simples somente quando representam o predicado inteiro; predicados
            # compostos (ex.: faixa OR valor especial) seguem como expressao SQL completa
            lista = re.fullmatch(r'"\w+" IN \((.*)\)', condicao)
            faixa = re.fullmatch(r'"\w+" BETWEEN (-?[\d.]+) AND (-?[\d.]+)', condicao)
            minimo = re.fullmatch(r'"\w+" (>=|>) (-?[\d.]+)', condicao)
            if lista:
                itens = [i.strip() for i in lista.group(1).split(",")]
                regra["rule"] = {"type": "in_set",
                                 "set": [i.strip("'") if i.startswith("'") else float(i) if "." in i else int(i) for i in itens]}
            elif faixa:
                regra["rule"] = {"type": "between", "left": float(faixa.group(1)), "right": float(faixa.group(2))}
            elif minimo:
                regra["rule"] = {"type": "gte" if minimo.group(1) == ">=" else "gt", "value": float(minimo.group(2))}
            else:
                # O CHECK aceita NULL; a expressao repete essa semantica nas colunas opcionais
                sqlRegra = condicao.replace('"', "")
                if not notNull:
                    sqlRegra = f"{nome} IS NULL OR ({sqlRegra})"
                regra["rule"] = {"type": "expr", "sql": sqlRegra}
        regras.append(regra)
    cabecalho = ("# Gerado por scripts/features-catalogo.py a partir do DDL DuckDB de ML_FEATURE_STORE e\n"
                 "# dos cabecalhos roxygen das lineages. Nao editar a mao.\n"
                 "# Usado por PublishPointblankAgent() e PublishPointblankInformant().\n")
    open(REGRAS, "w", encoding="utf-8").write(cabecalho + yaml.safe_dump(regras, allow_unicode=True, sort_keys=False, width=1000))
    return len(regras)


def main():
    """Monta o arquivo incluido no capitulo Features."""
    tipos, checks = ler_tipos_e_checks(DDL)
    estudo = {}
    with open(ESTUDO, encoding="utf-8") as arquivo:
        for linha in csv.DictReader(arquivo):
            estudo.setdefault(linha["variavel"], linha["feature_estudo"])
    saida = ["<!-- Gerado por scripts/features-catalogo.py. Nao editar a mao. -->", ""]
    resumo = ["| Lineage | Aggregation windows | Features |", "|:---|:---|:---:|"]
    blocos = []
    total, mapeadas = 0, 0
    lineagePorFeature, descricaoPorFeature = {}, {}
    for caminho in sorted(glob.glob(os.path.join(FUNCOES, "GenerateFeatureLineage_IM_ML_*.R"))):
        nome = os.path.basename(caminho)[len("GenerateFeatureLineage_IM_ML_"):-2]
        titulo, features, datas = ler_lineage(caminho)
        janelas = ", ".join(dict.fromkeys(JANELAS[d] for d in datas if d in JANELAS)) or "snapshot"
        resumo.append(f"| [`{nome}`](#sec-lineage-{nome.lower().replace('_', '-')}) | {janelas} | {len(features)} |")
        blocos += ["", f"### {nome} {{#sec-lineage-{nome.lower().replace('_', '-')} .unnumbered}}", "",
                   f"*{titulo}.* Aggregation windows: {janelas}.", "",
                   "| Feature | Domínio | Descrição | Nome no estudo |", "|:---|:---|:---|:---|"]
        features = [f for f in features if f[0] not in ("SEQUENCIA_CLIENTE", "DATA_REFERENCIA")]
        resumo[-1] = f"| [`{nome}`](#sec-lineage-{nome.lower().replace('_', '-')}) | {janelas} | {len(features)} |"
        for feature, descricao in features:
            lineagePorFeature[feature] = nome
            descricaoPorFeature[feature] = converter_eqn(descricao) if descricao else ""
            nomeEstudo = estudo.get(feature)
            if nomeEstudo is None:
                prefixos = [v for k, v in estudo.items() if k.startswith(feature + "_")]
                nomeEstudo = prefixos[0].split("_")[0] if prefixos else None
            total += 1
            mapeadas += nomeEstudo is not None
            texto = converter_eqn(descricao).replace("|", "\\|") if descricao else "[DESCRICAO PENDENTE]"
            blocos.append(f"| `{feature}` | {dominio(feature, tipos, checks)} | {texto} | "
                          f"{'`' + nomeEstudo + '`' if nomeEstudo else '—'} |")
    saida += [f": Lineages, aggregation windows e número de features ({total} features; "
              f"{mapeadas} com nome no estudo) {{#tbl-lineages-resumo tbl-colwidths=\"[34,50,16]\"}}", ""]
    saida += resumo + blocos
    os.makedirs(os.path.dirname(SAIDA), exist_ok=True)
    open(SAIDA, "w", encoding="utf-8").write("\n".join(saida) + "\n")
    print(f"{total} features, {mapeadas} com nome no estudo")
    print(f"{gerar_regras(lineagePorFeature, descricaoPorFeature)} colunas em {REGRAS}")


if __name__ == "__main__":
    main()
