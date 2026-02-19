# ==============================================================================
# 02c_clean_sib.R — Beneficiários por operadora (microdados DBC)
# Projeto: EWS Operadoras de Saúde Suplementar
#
# FONTE: Microdados DBC - Beneficiários por operadora (pré-agregados)
#   FTP: https://dadosabertos.ans.gov.br/FTP/Base_de_dados/Microdados/dados_dbc/beneficiarios/operadoras/
#   Formato: tb_cc_YYYY-MM.dbc (~1MB cada, trimestral desde 2011)
#   Vantagem: 32 arquivos × 1MB = ~32MB total (vs 28 ZIPs/mês do consolidado)
#
# FEATURES GERADAS (por REG_ANS × trimestre):
#   benef_total, log_benef
#   benef_delta_pct_qoq, benef_delta_pct_yoy
#   benef_ma4, benef_slope4, benef_vol4, benef_slope4_pct, benef_vol4_pct
#   pct_odonto, pct_individual, pct_coletivo_emp, pct_coletivo_adesao
#   pct_59plus, delta_pct_59plus_yoy
#   hhi_uf, n_ufs
#
# INPUT:  FTP ANS (download automático)
# OUTPUT: data/processed/sib_features_quarterly.parquet
#
# EXECUÇÃO:
#   cd "/Users/guilherme/Documentos/Projeto Saúde das Operadoras"
#   Rscript R/02c_clean_sib.R
#   # Ou: Rscript R/02c_clean_sib.R --skip-download
# ==============================================================================

source("00_setup.R")

library(arrow)
shift <- data.table::shift

cli_h1("02c — Beneficiarios por Operadora (microdados DBC)")

# ==============================================================================
# CONFIGURAÇÃO
# ==============================================================================

DBC_BASE_URL <- "https://dadosabertos.ans.gov.br/FTP/Base_de_dados/Microdados/dados_dbc/beneficiarios/operadoras"
DBC_RAW_DIR  <- fs::path(PATHS$raw, "sib_dbc")
fs::dir_create(DBC_RAW_DIR)

args <- commandArgs(trailingOnly = TRUE)
SKIP_DOWNLOAD <- "--skip-download" %in% args

# Competências trimestrais: último mês de cada tri
# Formato no FTP: tb_cc_YYYY-MM.dbc
comps <- expand.grid(
  ano = 2018:2025,
  mes = c("03", "06", "09", "12"),
  stringsAsFactors = FALSE
) |>
  dplyr::mutate(yyyymm = paste0(ano, "-", mes)) |>
  dplyr::arrange(yyyymm)

cli_alert_info("Competencias alvo: {nrow(comps)} trimestres (2018-03 a 2025-12)")

# ==============================================================================
# PASSO 1 — Instalar read.dbc se necessário
# ==============================================================================

cli_h1("Passo 1: Verificar pacote read.dbc")

if (!requireNamespace("read.dbc", quietly = TRUE)) {
  cli_alert("Instalando read.dbc...")
  install.packages("read.dbc", repos = "https://cran.r-project.org", quiet = TRUE)
}
library(read.dbc)
cli_alert_success("read.dbc OK")

# ==============================================================================
# PASSO 2 — Download dos DBC
# ==============================================================================

if (!SKIP_DOWNLOAD) {
  cli_h1("Passo 2: Download DBC")
  
  download_ok <- 0
  skip_ok <- 0
  fail <- 0
  
  for (i in seq_len(nrow(comps))) {
    ym <- comps$yyyymm[i]
    filename <- paste0("tb_cc_", ym, ".dbc")
    dest <- fs::path(DBC_RAW_DIR, filename)
    
    if (fs::file_exists(dest) && fs::file_size(dest) > 1000) {
      skip_ok <- skip_ok + 1
      next
    }
    
    url <- paste0(DBC_BASE_URL, "/", filename)
    
    tryCatch({
      resp <- curl::curl_fetch_disk(url, dest)
      if (resp$status_code == 200 && fs::file_size(dest) > 1000) {
        download_ok <- download_ok + 1
        cli_alert_success("  {filename}: OK ({fs::file_size(dest) |> fs::fs_bytes()})")
      } else {
        if (fs::file_exists(dest)) fs::file_delete(dest)
        fail <- fail + 1
        if (fail <= 5) cli_alert_warning("  {filename}: HTTP {resp$status_code}")
      }
    }, error = function(e) {
      fail <<- fail + 1
      if (fail <= 5) cli_alert_warning("  {filename}: {e$message}")
    })
  }
  
  cli_alert_success("Download: {download_ok} novos | {skip_ok} ja existiam | {fail} falharam")
}

# ==============================================================================
# PASSO 3 — Ler DBC e consolidar
# ==============================================================================

cli_h1("Passo 3: Ler arquivos DBC")

dbc_files <- fs::dir_ls(DBC_RAW_DIR, glob = "*.dbc")
cli_alert_info("Arquivos DBC encontrados: {length(dbc_files)}")

if (length(dbc_files) == 0) {
  cli_alert_danger("Nenhum DBC em {DBC_RAW_DIR}. Rode sem --skip-download")
  quit(save = "no", status = 1)
}

# Ler primeiro para inspecionar
sample_dt <- as.data.table(read.dbc::read.dbc(dbc_files[1]))
cli_h2("Colunas do primeiro DBC")
cat(paste(names(sample_dt), collapse = "\n"), "\n\n")
cli_h2("Primeiras 3 linhas")
print(head(sample_dt, 3))
cli_h2("Dimensoes: {nrow(sample_dt)} linhas x {ncol(sample_dt)} colunas")

# ── Mapeamento de colunas (DBC tb_cc) ──────────────────────────────────────────
# Estrutura fixa dos microdados DBC beneficiários/operadoras:
#   CD_OPERADO  = registro ANS (6 dígitos, factor)
#   ID_CMPT     = competência YYYYMM (factor)
#   SG_UF       = UF do beneficiário
#   SG_UF_O     = UF sede da operadora
#   NR_BENEF_M  = beneficiários com cobertura médica
#   NR_BENEF_O  = beneficiários com cobertura odontológica
#   NR_BENEF_T  = total de beneficiários (M + O, pode haver dupla contagem)
#   CD_CONTR    = tipo de contratação (1=individual, 2=coletivo emp, 3=coletivo adesão, etc)
#   MODALIDADE  = modalidade da operadora
#   PORTE       = porte da operadora
#   Não há faixa etária neste dataset.

col_ops     <- "CD_OPERADO"
col_uf      <- "SG_UF"      # UF do beneficiário (não da sede)
col_contrat <- "CD_CONTR"
col_faixa   <- NA_character_ # não disponível

# Cobertura é pré-separada: NR_BENEF_M (médico), NR_BENEF_O (odonto), NR_BENEF_T (total)
# Não precisa de col_cobertura — vamos usar direto
col_cobertura <- NA_character_
HAS_SPLIT_BENEF <- all(c("NR_BENEF_M", "NR_BENEF_O", "NR_BENEF_T") %in% names(sample_dt))

col_benef <- "NR_BENEF_T"

cli_h2("Mapeamento de colunas (DBC tb_cc)")
mapping <- data.table(
  campo = c("operadora", "uf", "contratacao", "benef_total", "benef_medico", "benef_odonto", "faixa_etaria"),
  coluna = c(col_ops, col_uf, col_contrat, "NR_BENEF_T", "NR_BENEF_M", "NR_BENEF_O", "—")
)
print(mapping)

# Validar que as colunas existem
stopifnot(
  col_ops %in% names(sample_dt),
  col_benef %in% names(sample_dt)
)

# Ler todos os DBC
tic("Leitura DBC")
all_list <- lapply(dbc_files, function(f) {
  tryCatch({
    dt <- as.data.table(read.dbc::read.dbc(f))
    
    # Extrair ano-mes do nome do arquivo: tb_cc_YYYY-MM.dbc
    ym <- gsub("tb_cc_|\\.dbc$", "", basename(f))
    parts <- strsplit(ym, "-")[[1]]
    dt[, .ano := as.integer(parts[1])]
    dt[, .mes := as.integer(parts[2])]
    dt[, .tri := fcase(
      .mes %in% 1:3,   1L,
      .mes %in% 4:6,   2L,
      .mes %in% 7:9,   3L,
      .mes %in% 10:12, 4L
    )]
    dt[, .ano_tri := paste0(.ano, "Q", .tri)]
    
    dt
  }, error = function(e) {
    cli_alert_warning("Erro lendo {basename(f)}: {e$message}")
    NULL
  })
})

sib <- rbindlist(all_list, fill = TRUE)
toc()

cli_alert_success("Total: {scales::comma(nrow(sib))} linhas de {length(dbc_files)} arquivos")
cli_alert_info("Trimestres: {uniqueN(sib$.ano_tri)} ({min(sib$.ano_tri)} a {max(sib$.ano_tri)})")

# Padronizar REG_ANS (factor → character, pad to 6 digits)
sib[, REG_ANS := trimws(as.character(get(col_ops)))]

# Beneficiários: factor → numeric (DBC lê tudo como factor)
for (bcol in c("NR_BENEF_T", "NR_BENEF_M", "NR_BENEF_O")) {
  if (bcol %in% names(sib)) {
    sib[, (bcol) := as.numeric(as.character(get(bcol)))]
  }
}
sib[, benef := NR_BENEF_T]

# CD_CONTR também é factor
if (col_contrat %in% names(sib)) {
  sib[, (col_contrat) := as.character(get(col_contrat))]
}

cli_alert_success("Colunas convertidas de factor para numerico/character")

# ==============================================================================
# PASSO 4 — Agregar features trimestrais
# ==============================================================================

cli_h1("Passo 4: Features trimestrais")

# --- 4a. Total beneficiários -------------------------------------------------
benef_total <- sib[, .(benef_total = sum(benef, na.rm = TRUE)),
                   by = .(REG_ANS, ano = .ano, tri = .tri, ano_tri = .ano_tri)]

cli_alert_success("Beneficiarios totais: {scales::comma(nrow(benef_total))} obs x {uniqueN(benef_total$REG_ANS)} operadoras")

# --- 4b. Cobertura (médico vs odontológico) — pré-separada no DBC ------------
if (HAS_SPLIT_BENEF) {
  cob_agg <- sib[, .(
    benef_medico = sum(NR_BENEF_M, na.rm = TRUE),
    benef_odonto = sum(NR_BENEF_O, na.rm = TRUE)
  ), by = .(REG_ANS, ano_tri = .ano_tri)]
  
  cob_agg[, pct_odonto := fifelse(benef_medico + benef_odonto > 0,
                                  benef_odonto / (benef_medico + benef_odonto), 0)]
  # Manter benef_medico e benef_odonto como features
  cli_alert_success("Cobertura: {scales::comma(nrow(cob_agg))} obs (med/odonto pre-separados)")
} else {
  cob_agg <- NULL
}

# --- 4c. Mix de contratação (CD_CONTR = código numérico) ----------------------
if (!is.na(col_contrat)) {
  cont <- sib[, .(n = sum(benef, na.rm = TRUE)),
              by = .(REG_ANS, ano_tri = .ano_tri, ct = as.character(get(col_contrat)))]
  
  cont_labels <- sort(unique(cont$ct))
  cli_alert_info("Labels CD_CONTR: {paste(cont_labels, collapse = ', ')}")
  
  # Códigos ANS típicos:
  # 1 = Individual ou Familiar
  # 2 = Coletivo Empresarial
  # 3 = Coletivo por Adesão
  # 4 = Não identificado
  cont[, tipo := fcase(
    ct == "1", "individual",
    ct == "2", "coletivo_emp",
    ct == "3", "coletivo_adesao",
    default = "outro"
  )]
  
  cont_agg <- dcast(cont[, .(n = sum(n)), by = .(REG_ANS, ano_tri, tipo)],
                    REG_ANS + ano_tri ~ tipo, value.var = "n", fill = 0)
  
  cont_cols <- intersect(c("individual", "coletivo_emp", "coletivo_adesao", "outro"),
                         names(cont_agg))
  cont_agg[, total := rowSums(.SD, na.rm = TRUE), .SDcols = cont_cols]
  
  for (cc in cont_cols) {
    if (cc != "outro") {
      cont_agg[, paste0("pct_", cc) := get(cc) / fifelse(total > 0, total, 1)]
    }
  }
  cont_agg[, c(cont_cols, "total") := NULL]
  cli_alert_success("Contratacao: {scales::comma(nrow(cont_agg))} obs")
} else {
  cont_agg <- NULL
}

# --- 4d. Perfil etário — NÃO DISPONÍVEL no DBC tb_cc -------------------------
cli_alert_info("Faixa etaria: nao disponivel neste dataset (pct_59plus sera NA)")
fx_agg <- NULL

# --- 4e. Concentração geográfica (HHI por UF do beneficiário) -----------------
if (col_uf %in% names(sib)) {
  uf_data <- sib[, .(n = sum(benef, na.rm = TRUE)),
                 by = .(REG_ANS, ano_tri = .ano_tri, uf = as.character(get(col_uf)))]
  
  hhi_dt <- uf_data[n > 0, {
    total <- sum(n)
    shares <- n / total
    .(hhi_uf = sum(shares^2), n_ufs = .N)
  }, by = .(REG_ANS, ano_tri)]
  
  cli_alert_success("HHI UF: {scales::comma(nrow(hhi_dt))} obs")
} else {
  hhi_dt <- NULL
}

# ==============================================================================
# PASSO 5 — Consolidar + features temporais
# ==============================================================================

cli_h1("Passo 5: Merge e features temporais")

sib_features <- copy(benef_total)

if (!is.null(cob_agg))  sib_features <- merge(sib_features, cob_agg, by = c("REG_ANS", "ano_tri"), all.x = TRUE)
if (!is.null(cont_agg)) sib_features <- merge(sib_features, cont_agg, by = c("REG_ANS", "ano_tri"), all.x = TRUE)
if (!is.null(fx_agg))   sib_features <- merge(sib_features, fx_agg, by = c("REG_ANS", "ano_tri"), all.x = TRUE)
if (!is.null(hhi_dt))   sib_features <- merge(sib_features, hhi_dt, by = c("REG_ANS", "ano_tri"), all.x = TRUE)

setorder(sib_features, REG_ANS, ano, tri)

# Variações temporais
sib_features[, `:=`(
  benef_delta_pct_qoq = (benef_total / shift(benef_total, 1L) - 1) * 100,
  benef_delta_pct_yoy = (benef_total / shift(benef_total, 4L) - 1) * 100
), by = REG_ANS]

# Rolling features
roll_mean <- function(x, w = 4L) {
  n <- length(x); out <- rep(NA_real_, n)
  if (n < w) return(out)
  for (i in w:n) {
    vals <- x[(i - w + 1):i]
    if (sum(!is.na(vals)) >= 2) out[i] <- mean(vals, na.rm = TRUE)
  }; out
}
roll_sd <- function(x, w = 4L) {
  n <- length(x); out <- rep(NA_real_, n)
  if (n < w) return(out)
  for (i in w:n) {
    vals <- x[(i - w + 1):i]
    if (sum(!is.na(vals)) >= 3) out[i] <- sd(vals, na.rm = TRUE)
  }; out
}
roll_slope <- function(x, w = 4L) {
  n <- length(x); out <- rep(NA_real_, n)
  if (n < w) return(out)
  t_seq <- seq_len(w); t_mean <- mean(t_seq); t_ss <- sum((t_seq - t_mean)^2)
  for (i in w:n) {
    vals <- x[(i - w + 1):i]; valid <- !is.na(vals)
    if (sum(valid) >= 3) {
      out[i] <- sum((t_seq[valid] - t_mean) * (vals[valid] - mean(vals[valid]))) / t_ss
    }
  }; out
}

cli_alert("Rolling features (W=4)...")
sib_features[, benef_ma4    := roll_mean(benef_total, 4L), by = REG_ANS]
sib_features[, benef_slope4 := roll_slope(benef_total, 4L), by = REG_ANS]
sib_features[, benef_vol4   := roll_sd(benef_total, 4L), by = REG_ANS]

sib_features[, `:=`(
  benef_slope4_pct = fifelse(benef_ma4 > 0, benef_slope4 / benef_ma4 * 100, NA_real_),
  benef_vol4_pct   = fifelse(benef_ma4 > 0, benef_vol4 / benef_ma4 * 100, NA_real_)
)]

if ("pct_59plus" %in% names(sib_features)) {
  sib_features[, delta_pct_59plus_yoy := pct_59plus - shift(pct_59plus, 4L), by = REG_ANS]
}

sib_features[, log_benef := log1p(benef_total)]

# ==============================================================================
# PASSO 6 — Diagnóstico
# ==============================================================================

cli_h1("Passo 6: Diagnostico")

sib_cols <- setdiff(names(sib_features), c("REG_ANS", "ano", "tri", "ano_tri"))
cli_alert_success("{scales::comma(nrow(sib_features))} obs | {uniqueN(sib_features$REG_ANS)} operadoras | {uniqueN(sib_features$ano_tri)} tri")

cli_h2("Features")
for (col in sib_cols) {
  n_na <- sum(is.na(sib_features[[col]]))
  pct_na <- round(n_na / nrow(sib_features) * 100, 1)
  med_val <- if (is.numeric(sib_features[[col]])) {
    format(round(median(sib_features[[col]], na.rm = TRUE), 2), big.mark = ",")
  } else "—"
  cat(sprintf("  %-25s  NA: %5.1f%%  mediana: %s\n", col, pct_na, med_val))
}

# Hapvida
cli_h2("Hapvida (368253)")
hapv <- sib_features[REG_ANS == "368253" & ano >= 2023]
if (nrow(hapv) > 0) {
  cols_show <- intersect(
    c("ano_tri", "benef_total", "benef_delta_pct_qoq", "benef_delta_pct_yoy",
      "pct_individual", "pct_coletivo_emp", "pct_59plus", "hhi_uf"),
    names(hapv))
  print(hapv[, ..cols_show])
} else {
  cli_alert_warning("Hapvida nao encontrada")
}

# Top perdas
cli_h2("Operadoras com maior perda de beneficiarios (ultimo tri)")
ultimo <- max(sib_features$ano_tri, na.rm = TRUE)
latest <- sib_features[ano_tri == ultimo & benef_total > 1000]
if (nrow(latest) > 0) {
  setorder(latest, benef_delta_pct_yoy)
  cat("Maior perda YoY:\n")
  print(head(latest[, .(REG_ANS, benef_total, benef_delta_pct_yoy)], 10))
}

# ==============================================================================
# PASSO 7 — Salvar
# ==============================================================================

cli_h1("Passo 7: Salvar")

out_file <- fs::path(PATHS$processed, "sib_features_quarterly.parquet")
arrow::write_parquet(sib_features, out_file)
cli_alert_success("Salvo: {out_file}")
cli_alert_success("{scales::comma(nrow(sib_features))} obs | {length(sib_cols)} features")

cat("\nProximo: Rscript R/09_model_lasso_v2.R\n")
cat("  (merge DIOPS + SIB + re-treino LASSO com Platt corrigido)\n\n")