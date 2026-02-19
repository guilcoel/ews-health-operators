# ==============================================================================
# 02b_deaccumulate.R — Desacumular contas de DRE e recalcular features
# Projeto: EWS Operadoras de Saúde Suplementar
#
# PROBLEMA: No DIOPS, contas de DRE (receitas/despesas) são ACUMULADAS no ano.
#   Ex: "contraprestacoes" em Q3 = Jan+Fev+Mar+Abr+Mai+Jun+Jul+Ago+Set
#   Para features trimestrais, precisamos isolar cada trimestre:
#     Q1_isolado = Q1_acum
#     Q2_isolado = Q2_acum - Q1_acum
#     Q3_isolado = Q3_acum - Q2_acum
#     Q4_isolado = Q4_acum - Q3_acum
#
# NÃO se aplica a contas de BALANÇO (ativo, passivo, PL) = saldo de ponto.
#
# INPUT:  data/processed/diops_panel.parquet (do 02_clean_diops.R)
# OUTPUT: data/processed/diops_panel.parquet     (sobrescreve com valores corrigidos)
#         data/processed/diops_features.parquet   (sobrescreve)
#
# EXECUÇÃO:
#   cd "/Users/guilherme/Documentos/Projeto Saúde das Operadoras"
#   Rscript R/02b_deaccumulate.R
# ==============================================================================

source("R/00_setup.R")

library(arrow)
shift <- data.table::shift  # evitar conflito com arrow::shift

cli_h1("02b — Desacumular DRE")

# ==============================================================================
# PASSO 1 — Carregar painel
# ==============================================================================

panel <- as.data.table(arrow::read_parquet(
  fs::path(PATHS$processed, "diops_panel.parquet")
))

cli_alert_success("Carregado: {scales::comma(nrow(panel))} linhas, {uniqueN(panel$REG_ANS)} operadoras")

# ==============================================================================
# PASSO 2 — Identificar contas de DRE (acumuladas) vs Balanço (saldo)
# ==============================================================================

# Contas de DRE (classe 3 = receitas, classe 4 = despesas)
cols_dre <- c("contraprestacoes", "outras_receitas_oper", "receitas_financeiras",
              "eventos_sinistros", "desp_comercializacao", "desp_financeiras",
              "desp_administrativas")

# Contas de Balanço (classe 1 = ativo, classe 2 = passivo/PL)
cols_balanco <- c("ativo_total", "ativo_circulante", "passivo_pl_total",
                  "passivo_circulante", "passivo_nao_circulante", "patrimonio_liquido")

# Verificar quais existem no painel
cols_dre_exist <- intersect(cols_dre, names(panel))
cols_bal_exist <- intersect(cols_balanco, names(panel))

cli_alert_info("Colunas DRE (a desacumular): {paste(cols_dre_exist, collapse=', ')}")
cli_alert_info("Colunas Balanco (saldo, manter): {paste(cols_bal_exist, collapse=', ')}")

# ==============================================================================
# PASSO 3 — Guardar versão acumulada (para conferência) e desacumular
# ==============================================================================

cli_h2("Desacumulacao")

# Backup das colunas acumuladas
for (col in cols_dre_exist) {
  panel[, paste0(col, "_acum") := get(col)]
}

# Ordenar para garantir sequência correta
setorder(panel, REG_ANS, ano, tri)

# Desacumular: para cada operadora, dentro do mesmo ano,
# Q1 = Q1_acum, Qn = Qn_acum - Q(n-1)_acum
for (col in cols_dre_exist) {
  panel[, (col) := {
    val_acum <- get(paste0(col, "_acum"))
    prev <- shift(val_acum, 1, type = "lag")
    prev_ano <- shift(ano, 1, type = "lag")

    # Se é Q1 ou se o trimestre anterior é de outro ano -> valor já é o isolado
    # Se é Q2/Q3/Q4 do mesmo ano -> subtrair acumulado anterior
    ifelse(tri == 1 | is.na(prev) | prev_ano != ano,
           val_acum,
           val_acum - prev)
  }, by = REG_ANS]

  cli_alert_success("  {col} desacumulado")
}

# ==============================================================================
# PASSO 4 — Verificação: Hapvida antes/depois
# ==============================================================================

cli_h2("Verificacao Hapvida (antes vs depois)")

hapv <- panel[REG_ANS == "368253" & ano >= 2024,
              .(ano_tri, tri,
                contraprest_acum = contraprestacoes_acum,
                contraprest_tri  = contraprestacoes,
                sinistros_acum   = eventos_sinistros_acum,
                sinistros_tri    = eventos_sinistros)]

if (nrow(hapv) > 0) {
  print(hapv)

  # Sanity check: soma dos trimestres isolados deve ≈ valor acumulado do último tri do ano
  for (a in unique(hapv$ano_tri)) {
    yr <- as.integer(substr(a, 1, 4))
    last_q <- hapv[grepl(paste0("^", yr), ano_tri)]
    if (nrow(last_q) > 1) {
      soma_tri <- sum(last_q$contraprest_tri)
      max_acum <- max(last_q$contraprest_acum)
      cli_alert_info("  {yr}: soma tri = {scales::comma(soma_tri)} | acum = {scales::comma(max_acum)} | diff = {scales::comma(soma_tri - max_acum)}")
    }
  }
}

# ==============================================================================
# PASSO 5 — Recalcular TODAS as features com valores trimestrais
# ==============================================================================

cli_h1("Recalcular features com valores trimestrais")

safe_ratio <- function(num, den) {
  ifelse(den == 0 | is.na(den), NA_real_, num / den)
}

has <- function(...) all(c(...) %in% names(panel))

# --- Remover features antigas (serão recalculadas) ---
old_features <- c("sinistralidade", "indice_combinado", "indice_combinado_ampliado",
                   "margem_operacional", "taxa_admin", "receita_fin_sobre_contraprest",
                   # liquidez, alavancagem e pl_sobre_receita usam balanço/misto
                   grep("^d_|^pct_|^var_|crescente", names(panel), value = TRUE))
old_features <- intersect(old_features, names(panel))
if (length(old_features) > 0) {
  panel[, (old_features) := NULL]
}

# --- Ratios trimestrais ---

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

if (has("desp_administrativas", "contraprestacoes")) {
  panel[, taxa_admin := safe_ratio(desp_administrativas, contraprestacoes)]
  cli_alert_success("taxa_admin")
}

if (has("receitas_financeiras", "contraprestacoes")) {
  panel[, receita_fin_sobre_contraprest := safe_ratio(receitas_financeiras, contraprestacoes)]
  cli_alert_success("receita_fin_sobre_contraprest")
}

# liquidez_corrente e alavancagem usam saldos de balanço -> NÃO mudam
# pl_sobre_receita mistura balanço (PL) com DRE (contraprestações) -> recalcular
if (has("patrimonio_liquido", "contraprestacoes")) {
  panel[, pl_sobre_receita := safe_ratio(patrimonio_liquido, contraprestacoes)]
  cli_alert_success("pl_sobre_receita (PL/receita trimestral)")
}

# --- Deltas trimestrais ---
cli_h2("Deltas trimestrais (valores desacumulados)")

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

# Variação de receita trimestral (proxy perda de vidas)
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

cli_h1("Diagnostico pos-desacumulacao")

# Sinistralidade trimestral pura
if (has("sinistralidade")) {
  cli_alert_info("Sinistralidade trimestral 2024+ (0 < x < 5):")
  print(panel[ano >= 2024 & !is.na(sinistralidade) &
                sinistralidade > 0 & sinistralidade < 5,
              .(p10 = round(quantile(sinistralidade, .10), 3),
                p25 = round(quantile(sinistralidade, .25), 3),
                p50 = round(quantile(sinistralidade, .50), 3),
                p75 = round(quantile(sinistralidade, .75), 3),
                p90 = round(quantile(sinistralidade, .90), 3),
                media = round(mean(sinistralidade), 3))])
}

# Hapvida trimestral
cli_h2("Hapvida — valores trimestrais puros")
hapvida <- panel[REG_ANS == "368253" & ano >= 2022]
if (nrow(hapvida) > 0) {
  cols_show <- intersect(
    c("ano_tri", "contraprestacoes", "eventos_sinistros",
      "sinistralidade", "indice_combinado", "margem_operacional",
      "liquidez_corrente", "alavancagem"),
    names(panel)
  )
  print(hapvida[, ..cols_show])
}

# Salvar (sobrescrever)
arrow::write_parquet(panel, fs::path(PATHS$processed, "diops_panel.parquet"))
cli_alert_success("Salvo: diops_panel.parquet ({scales::comma(nrow(panel))} linhas)")

# Features para modelagem
feature_cols <- unique(c(
  "REG_ANS", "ano", "tri", "ano_tri",
  intersect(c("contraprestacoes", "eventos_sinistros", "patrimonio_liquido",
              "ativo_total", "ativo_circulante", "passivo_circulante"), names(panel)),
  intersect(c("sinistralidade", "indice_combinado", "indice_combinado_ampliado",
              "margem_operacional", "alavancagem", "liquidez_corrente",
              "pl_sobre_receita", "taxa_admin", "receita_fin_sobre_contraprest"), names(panel)),
  grep("^d_|^pct_|^var_|crescente", names(panel), value = TRUE)
))

features <- panel[, ..feature_cols]
arrow::write_parquet(features, fs::path(PATHS$processed, "diops_features.parquet"))
cli_alert_success("Salvo: diops_features.parquet ({length(feature_cols)} colunas)")

cat("\n")
cli_h2("Resumo Final")
cli_alert_success("Painel desacumulado: {scales::comma(nrow(panel))} obs | {uniqueN(panel$REG_ANS)} ops | {uniqueN(panel$ano_tri)} tri")
cli_alert_info("Proximo: Rscript R/03_build_target.R")
