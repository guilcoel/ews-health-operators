# ==============================================================================
# 02_clean_diops.R — Leitura, limpeza e construção de features financeiras
# Projeto: EWS Operadoras de Saúde Suplementar
#
# INPUT:  data/raw/diops/*.csv  (28 trimestres, ~1.76 GB)
# OUTPUT: data/processed/diops_panel.parquet
#         data/processed/diops_features.parquet
#
# Mapeamento de contas (calibrado em 18/02/2026):
#   1   = Ativo Total          |  311 = Contraprestações
#   12  = Ativo Circulante     |  33  = Outras Receitas Oper.
#   2   = Passivo + PL         |  35  = Receitas Financeiras
#   21  = Passivo Circulante   |  411 = Eventos/Sinistros
#   23  = Passivo Não Circ.    |  43  = Desp. Comercialização
#   25  = Patrimônio Líquido   |  45  = Desp. Financeiras
#                               |  46  = Desp. Administrativas
# ==============================================================================

source("00_setup.R")

library(arrow)

# ==============================================================================
# PASSO 1 — Ler todos os CSVs do DIOPS
# ==============================================================================

cli_h1("Passo 1: Leitura dos CSVs DIOPS")

diops_dir <- fs::path(PATHS$raw, "diops")
csv_files <- fs::dir_ls(diops_dir, glob = "*.csv") |> sort()
cli_alert_info("Encontrados: {length(csv_files)} CSVs")

tic("Leitura total")

diops_raw <- rbindlist(
  lapply(csv_files, function(f) {
    cli_alert("  Lendo: {fs::path_file(f)}")
    dt <- fread(
      f,
      sep = ";",
      dec = ",",
      encoding = "Latin-1",
      colClasses = list(character = c("REG_ANS", "CD_CONTA_CONTABIL")),
      na.strings = c("", "NA", "NULL")
    )
    fname <- toupper(fs::path_ext_remove(fs::path_file(f)))
    dt[, arquivo := fname]
    dt
  }),
  fill = TRUE
)
toc()

cli_alert_success("Linhas totais: {scales::comma(nrow(diops_raw))}")
cli_alert_success("Operadoras unicas: {uniqueN(diops_raw$REG_ANS)}")

# ==============================================================================
# PASSO 2 — Extrair ano/tri do nome do arquivo
# ==============================================================================

cli_h1("Passo 2: Extrair ano/trimestre do nome do arquivo")

diops_raw[, `:=`(
  tri = as.integer(sub("^([0-9])T.*", "\\1", arquivo)),
  ano = as.integer(sub("^[0-9]T(\\d{4})$", "\\1", arquivo)),
  ano_tri = paste0(sub("^[0-9]T", "", arquivo), "Q", sub("T.*", "", arquivo))
)]

n_na <- sum(is.na(diops_raw$ano) | is.na(diops_raw$tri))
if (n_na > 0) {
  cli_alert_warning("{scales::comma(n_na)} linhas sem ano/tri!")
} else {
  cli_alert_success("Todas as linhas com ano/tri validos")
}

cobertura <- diops_raw[, .(n_ops = uniqueN(REG_ANS), n_linhas = .N),
                       by = ano_tri][order(ano_tri)]
cli_alert_info("Cobertura temporal: {nrow(cobertura)} trimestres")
print(cobertura)

# ==============================================================================
# PASSO 3 — Filtrar contas-chave (mapeamento hardcoded)
# ==============================================================================

cli_h1("Passo 3: Filtrar contas-chave")

# Mapeamento confirmado pelo diagnóstico do Passo 3 da rodada anterior
contas_alvo <- data.table(
  cd   = c("1",   "12",  "2",   "21",  "23",  "25",
           "311", "33",  "35",  "411", "43",  "45",  "46"),
  nome = c("ativo_total", "ativo_circulante", "passivo_pl_total",
           "passivo_circulante", "passivo_nao_circulante", "patrimonio_liquido",
           "contraprestacoes", "outras_receitas_oper", "receitas_financeiras",
           "eventos_sinistros", "desp_comercializacao", "desp_financeiras",
           "desp_administrativas")
)

# Verificar quais existem
contas_presentes <- contas_alvo[cd %in% unique(diops_raw$CD_CONTA_CONTABIL)]
cli_alert_info("Contas encontradas: {nrow(contas_presentes)} de {nrow(contas_alvo)}")
print(contas_presentes)

# Filtrar
diops_contas <- diops_raw[CD_CONTA_CONTABIL %in% contas_presentes$cd]
diops_contas[, conta_nome := contas_presentes$nome[match(CD_CONTA_CONTABIL, contas_presentes$cd)]]

cli_alert_success("Linhas filtradas: {scales::comma(nrow(diops_contas))}")

# Resumo
contas_check <- diops_contas[, .(
  n = .N, n_ops = uniqueN(REG_ANS), desc = first(DESCRICAO)
), by = .(cd = CD_CONTA_CONTABIL, conta_nome)][order(cd)]
print(contas_check)

# ==============================================================================
# PASSO 4 — Pivotar: operadora × trimestre
# ==============================================================================

cli_h1("Passo 4: Pivotar para painel")

panel <- dcast(
  diops_contas,
  REG_ANS + ano + tri + ano_tri ~ conta_nome,
  value.var = "VL_SALDO_FINAL",
  fun.aggregate = sum,
  fill = 0
)

cli_alert_success("Painel: {scales::comma(nrow(panel))} linhas x {ncol(panel)} colunas")
cli_alert_success("Operadoras: {uniqueN(panel$REG_ANS)} | Trimestres: {uniqueN(panel$ano_tri)}")
cli_alert_info("Colunas: {paste(names(panel), collapse = ', ')}")

# ==============================================================================
# PASSO 5 — Features financeiras
# ==============================================================================

cli_h1("Passo 5: Features financeiras")

safe_ratio <- function(num, den) {
  ifelse(den == 0 | is.na(den), NA_real_, num / den)
}

has <- function(...) all(c(...) %in% names(panel))

# --- Ratios ---

if (has("eventos_sinistros", "contraprestacoes")) {
  panel[, sinistralidade := safe_ratio(eventos_sinistros, contraprestacoes)]
  cli_alert_success("sinistralidade")
}

if (has("eventos_sinistros", "desp_administrativas", "contraprestacoes")) {
  dc <- if (has("desp_comercializacao")) panel$desp_comercializacao else 0
  panel[, indice_combinado := safe_ratio(
    eventos_sinistros + desp_administrativas + dc, contraprestacoes
  )]
  cli_alert_success("indice_combinado")
  
  df <- if (has("desp_financeiras")) panel$desp_financeiras else 0
  panel[, indice_combinado_ampliado := safe_ratio(
    eventos_sinistros + desp_administrativas + dc + df, contraprestacoes
  )]
  cli_alert_success("indice_combinado_ampliado")
  
  panel[, margem_operacional := safe_ratio(
    contraprestacoes - eventos_sinistros - desp_administrativas - dc, contraprestacoes
  )]
  cli_alert_success("margem_operacional")
}

if (has("ativo_circulante", "passivo_circulante")) {
  panel[, liquidez_corrente := safe_ratio(ativo_circulante, passivo_circulante)]
  cli_alert_success("liquidez_corrente")
}

if (has("passivo_pl_total", "patrimonio_liquido")) {
  panel[, alavancagem := safe_ratio(
    passivo_pl_total - patrimonio_liquido, patrimonio_liquido
  )]
  cli_alert_success("alavancagem")
}

if (has("patrimonio_liquido", "contraprestacoes")) {
  panel[, pl_sobre_receita := safe_ratio(patrimonio_liquido, contraprestacoes)]
  cli_alert_success("pl_sobre_receita")
}

if (has("desp_administrativas", "contraprestacoes")) {
  panel[, taxa_admin := safe_ratio(desp_administrativas, contraprestacoes)]
  cli_alert_success("taxa_admin")
}

if (has("receitas_financeiras", "contraprestacoes")) {
  panel[, receita_fin_sobre_contraprest := safe_ratio(receitas_financeiras, contraprestacoes)]
  cli_alert_success("receita_fin_sobre_contraprest")
}

# --- Deltas trimestrais ---
cli_h2("Deltas trimestrais")

setorder(panel, REG_ANS, ano, tri)

vars_delta <- intersect(
  c("sinistralidade", "indice_combinado", "contraprestacoes",
    "eventos_sinistros", "patrimonio_liquido", "liquidez_corrente",
    "margem_operacional", "alavancagem"),
  names(panel)
)

for (v in vars_delta) {
  panel[, paste0("d_", v, "_1q") := get(v) - shift(get(v), 1), by = REG_ANS]
  panel[, paste0("d_", v, "_4q") := get(v) - shift(get(v), 4), by = REG_ANS]
  panel[, paste0("pct_", v, "_4q") := safe_ratio(
    get(v) - shift(get(v), 4), abs(shift(get(v), 4))
  ), by = REG_ANS]
  cli_alert_success("  deltas {v}")
}

# Variação de receita (proxy perda de vidas)
if (has("contraprestacoes")) {
  panel[, var_receita_4q := safe_ratio(
    contraprestacoes - shift(contraprestacoes, 4),
    abs(shift(contraprestacoes, 4))
  ), by = REG_ANS]
}

# Tendência: sinistralidade crescente 3 tri seguidos
if (all(c("sinistralidade", "d_sinistralidade_1q") %in% names(panel))) {
  panel[, sinistralidade_crescente_3tri := {
    d1 <- d_sinistralidade_1q
    d2 <- shift(d_sinistralidade_1q, 1)
    d3 <- shift(d_sinistralidade_1q, 2)
    fifelse(!is.na(d1) & !is.na(d2) & !is.na(d3) &
              d1 > 0 & d2 > 0 & d3 > 0, 1L, 0L)
  }, by = REG_ANS]
  cli_alert_success("sinistralidade_crescente_3tri")
}

# ==============================================================================
# PASSO 6 — Diagnóstico e salvamento
# ==============================================================================

cli_h1("Passo 6: Diagnostico e salvamento")

# Distribuição de sinistralidade
if (has("sinistralidade")) {
  cli_alert_info("Sinistralidade 2024+ (0 < x < 5):")
  print(panel[ano >= 2024 & !is.na(sinistralidade) &
                sinistralidade > 0 & sinistralidade < 5,
              .(p10 = round(quantile(sinistralidade, .10), 3),
                p25 = round(quantile(sinistralidade, .25), 3),
                p50 = round(quantile(sinistralidade, .50), 3),
                p75 = round(quantile(sinistralidade, .75), 3),
                p90 = round(quantile(sinistralidade, .90), 3),
                media = round(mean(sinistralidade), 3))])
}

# Hapvida check
cli_h2("Hapvida check")
hapvida <- panel[REG_ANS == "368253"]
if (nrow(hapvida) > 0) {
  cols_show <- intersect(
    c("ano_tri", "contraprestacoes", "eventos_sinistros",
      "sinistralidade", "indice_combinado", "margem_operacional",
      "liquidez_corrente", "alavancagem", "patrimonio_liquido"),
    names(panel)
  )
  cli_alert_info("Hapvida ({nrow(hapvida)} trimestres):")
  print(hapvida[, ..cols_show])
} else {
  cli_alert_warning("Hapvida (368253) nao encontrada no painel!")
  # Verificar no CADOP
  cadop_file <- fs::path(PATHS$raw, "cadop", "Relatorio_cadop.csv")
  if (fs::file_exists(cadop_file)) {
    cadop <- fread(cadop_file, sep = ";", encoding = "Latin-1")
    cols_cadop <- intersect(c("REGISTRO_OPERADORA", "Razao_Social", "Nome_Fantasia", "Modalidade"),
                            names(cadop))
    hapv <- cadop[grepl("HAPVIDA|NDSP|NDI", Razao_Social, ignore.case = TRUE)]
    if (nrow(hapv) > 0) {
      cli_alert_info("Matches no CADOP:")
      print(hapv[, ..cols_cadop])
    }
  }
}

# Salvar
fs::dir_create(PATHS$processed)

arrow::write_parquet(panel, fs::path(PATHS$processed, "diops_panel.parquet"))
cli_alert_success("Salvo: diops_panel.parquet ({scales::comma(nrow(panel))} linhas)")

feature_cols <- unique(c(
  "REG_ANS", "ano", "tri", "ano_tri",
  intersect(c("contraprestacoes", "eventos_sinistros", "patrimonio_liquido",
              "ativo_total", "ativo_circulante", "passivo_circulante"),
            names(panel)),
  intersect(c("sinistralidade", "indice_combinado", "indice_combinado_ampliado",
              "margem_operacional", "alavancagem", "liquidez_corrente",
              "pl_sobre_receita", "taxa_admin", "receita_fin_sobre_contraprest"),
            names(panel)),
  grep("^d_|^pct_|^var_|crescente", names(panel), value = TRUE)
))

features <- panel[, ..feature_cols]
arrow::write_parquet(features, fs::path(PATHS$processed, "diops_features.parquet"))
cli_alert_success("Salvo: diops_features.parquet ({length(feature_cols)} colunas)")

cat("\n")
cli_h2("Resumo Final")
cli_alert_success("Painel:   {scales::comma(nrow(panel))} obs | {uniqueN(panel$REG_ANS)} operadoras | {uniqueN(panel$ano_tri)} trimestres")
cli_alert_success("Features: {length(feature_cols)} colunas")
cli_alert_info("Proximo: Rscript R/03_build_target.R")