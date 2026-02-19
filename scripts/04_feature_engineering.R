# ==============================================================================
# 04_feature_engineering.R — Features temporais (rolling windows)
# Projeto: EWS Operadoras de Saúde Suplementar
#
# NOVAS FEATURES:
#   Para cada variável-base V e janela W=4 trimestres:
#     - V_ma4:     média móvel (suaviza ruído sazonal)
#     - V_sd4:     volatilidade (desvio-padrão rolling)
#     - V_max4:    pior trimestre na janela (captura spikes)
#     - V_slope4:  velocidade de deterioração (slope linear 4 tri)
#
#   Variáveis-base: sinistralidade, indice_combinado, margem_operacional,
#                   liquidez_corrente, alavancagem, taxa_admin
#
# IMPORTANTE: features rolling usam apenas dados passados (lag),
#   nunca dados futuros → sem data leakage.
#
# INPUT:  data/processed/ews_dataset_tv.parquet
# OUTPUT: data/processed/ews_dataset_fe.parquet
#
# EXECUÇÃO:
#   cd "/Users/guilherme/Documentos/Projeto Saúde das Operadoras"
#   Rscript scripts/04_feature_engineering.R
# ==============================================================================

source("00_setup.R")

library(arrow)
shift <- data.table::shift

cli_h1("04b — Feature Engineering Temporal")

# ==============================================================================
# PASSO 1 — Carregar dados
# ==============================================================================

cli_h1("Passo 1: Carregar dados")

ews <- as.data.table(arrow::read_parquet(
  fs::path(PATHS$processed, "ews_dataset_tv.parquet")
))

cli_alert_success("Dataset: {scales::comma(nrow(ews))} obs, {uniqueN(ews$REG_ANS)} ops")
setorder(ews, REG_ANS, ano, tri)

# ==============================================================================
# PASSO 2 — Funções rolling (sem dependências externas)
# ==============================================================================

cli_h1("Passo 2: Definir funcoes rolling")

# Rolling mean (janela W, alinhado à direita = usa dados passados)
roll_mean <- function(x, w = 4L) {
  n <- length(x)
  out <- rep(NA_real_, n)
  for (i in w:n) {
    vals <- x[(i - w + 1):i]
    if (sum(!is.na(vals)) >= 2) {  # mínimo 2 obs válidas
      out[i] <- mean(vals, na.rm = TRUE)
    }
  }
  out
}

# Rolling sd
roll_sd <- function(x, w = 4L) {
  n <- length(x)
  out <- rep(NA_real_, n)
  for (i in w:n) {
    vals <- x[(i - w + 1):i]
    if (sum(!is.na(vals)) >= 3) {  # mínimo 3 para sd
      out[i] <- sd(vals, na.rm = TRUE)
    }
  }
  out
}

# Rolling max
roll_max <- function(x, w = 4L) {
  n <- length(x)
  out <- rep(NA_real_, n)
  for (i in w:n) {
    vals <- x[(i - w + 1):i]
    if (sum(!is.na(vals)) >= 2) {
      out[i] <- max(vals, na.rm = TRUE)
    }
  }
  out
}

# Rolling min
roll_min <- function(x, w = 4L) {
  n <- length(x)
  out <- rep(NA_real_, n)
  for (i in w:n) {
    vals <- x[(i - w + 1):i]
    if (sum(!is.na(vals)) >= 2) {
      out[i] <- min(vals, na.rm = TRUE)
    }
  }
  out
}

# Rolling slope (regressão linear simples: y ~ t)
# Positivo = variável subindo, negativo = caindo
roll_slope <- function(x, w = 4L) {
  n <- length(x)
  out <- rep(NA_real_, n)
  t_seq <- seq_len(w)  # 1, 2, 3, 4
  t_mean <- mean(t_seq)
  t_ss <- sum((t_seq - t_mean)^2)
  
  for (i in w:n) {
    vals <- x[(i - w + 1):i]
    if (sum(!is.na(vals)) >= 3) {
      v_mean <- mean(vals, na.rm = TRUE)
      # Slope = sum((t - t_mean)(v - v_mean)) / sum((t - t_mean)^2)
      # Usar posições com dados válidos
      valid <- !is.na(vals)
      if (sum(valid) >= 3) {
        out[i] <- sum((t_seq[valid] - t_mean) * (vals[valid] - v_mean)) / t_ss
      }
    }
  }
  out
}

cli_alert_success("Funcoes rolling definidas (mean, sd, max, min, slope)")

# ==============================================================================
# PASSO 3 — Calcular features rolling
# ==============================================================================

cli_h1("Passo 3: Calcular features rolling (W=4)")

W <- 4L  # Janela de 4 trimestres = 1 ano

# Variáveis-base para rolling
vars_rolling <- c(
  "sinistralidade", "indice_combinado", "margem_operacional",
  "liquidez_corrente", "alavancagem", "taxa_admin"
)

# Verificar existência
vars_rolling <- intersect(vars_rolling, names(ews))
cli_alert_info("Variaveis-base: {paste(vars_rolling, collapse = ', ')}")

tic("Features rolling")

for (v in vars_rolling) {
  cli_alert("  Processando: {v}")
  
  # Média móvel
  ews[, paste0(v, "_ma4") := roll_mean(get(v), W), by = REG_ANS]
  
  # Volatilidade (desvio-padrão)
  ews[, paste0(v, "_sd4") := roll_sd(get(v), W), by = REG_ANS]
  
  # Máximo (pior trimestre)
  ews[, paste0(v, "_max4") := roll_max(get(v), W), by = REG_ANS]
  
  # Mínimo (melhor trimestre) — útil para liquidez (mínimo = mais arriscado)
  ews[, paste0(v, "_min4") := roll_min(get(v), W), by = REG_ANS]
  
  # Slope (velocidade de deterioração)
  ews[, paste0(v, "_slope4") := roll_slope(get(v), W), by = REG_ANS]
  
  cli_alert_success("  {v}: +5 features")
}

toc()

# ==============================================================================
# PASSO 4 — Features derivadas adicionais
# ==============================================================================

cli_h1("Passo 4: Features derivadas")

# Range (max - min): amplitude de oscilação
for (v in vars_rolling) {
  col_max <- paste0(v, "_max4")
  col_min <- paste0(v, "_min4")
  if (all(c(col_max, col_min) %in% names(ews))) {
    ews[, paste0(v, "_range4") := get(col_max) - get(col_min)]
  }
}
cli_alert_success("Range (max-min) para {length(vars_rolling)} variaveis")

# Desvio do ponto atual vs média móvel: quanto o tri atual está acima/abaixo da tendência
for (v in vars_rolling) {
  col_ma <- paste0(v, "_ma4")
  if (col_ma %in% names(ews)) {
    ews[, paste0(v, "_dev_ma4") := get(v) - get(col_ma)]
  }
}
cli_alert_success("Desvio da media movel para {length(vars_rolling)} variaveis")

# ==============================================================================
# PASSO 5 — Diagnóstico
# ==============================================================================

cli_h1("Passo 5: Diagnostico")

# Contar novas features
new_cols <- grep("_(ma4|sd4|max4|min4|slope4|range4|dev_ma4)$", names(ews), value = TRUE)
cli_alert_success("Novas features criadas: {length(new_cols)}")

# Missings (primeiros trimestres de cada operadora terão NA)
miss_pct <- ews[, lapply(.SD, function(x) round(mean(is.na(x)) * 100, 1)),
                .SDcols = new_cols]
miss_summary <- data.table(feature = names(miss_pct), pct_na = unlist(miss_pct))
cli_alert_info("Missings nas features rolling:")
print(miss_summary[, .(
  min_pct = min(pct_na),
  median_pct = median(pct_na),
  max_pct = max(pct_na)
)])

# Comparação Y=0 vs Y=1 nas novas features
cli_h2("Discriminacao Y=0 vs Y=1 (novas features)")

# Selecionar features mais relevantes conceitualmente
features_check <- c(
  "sinistralidade_ma4", "sinistralidade_sd4", "sinistralidade_max4",
  "sinistralidade_slope4", "sinistralidade_dev_ma4",
  "margem_operacional_ma4", "margem_operacional_slope4",
  "liquidez_corrente_min4", "liquidez_corrente_slope4",
  "taxa_admin_ma4", "taxa_admin_slope4",
  "alavancagem_slope4"
)
features_check <- intersect(features_check, names(ews))

cat(sprintf("\n  %-30s  %-10s  %-10s  %-10s\n",
            "Feature", "Y=0 (med)", "Y=1 (med)", "Ratio"))
cat(sprintf("  %-30s  %-10s  %-10s  %-10s\n",
            "-------", "---------", "---------", "-----"))

for (feat in features_check) {
  comp <- ews[!is.na(get(feat)) & abs(get(feat)) < 100,
              .(med = median(get(feat), na.rm = TRUE)),
              by = y_stress]
  v0 <- comp[y_stress == 0, med]
  v1 <- comp[y_stress == 1, med]
  if (length(v0) > 0 & length(v1) > 0 & v0 != 0) {
    ratio <- round(v1 / v0, 2)
    cat(sprintf("  %-30s  %-10.4f  %-10.4f  %-10s\n",
                feat, v0, v1, ratio))
  }
}

# Hapvida com features rolling
cli_h2("Hapvida — features rolling (2025)")
hapv_cols <- c("ano_tri", "sinistralidade", "sinistralidade_ma4",
               "sinistralidade_max4", "sinistralidade_sd4",
               "sinistralidade_slope4", "sinistralidade_dev_ma4",
               "margem_operacional_slope4", "liquidez_corrente_min4")
hapv_cols <- intersect(hapv_cols, names(ews))

hapv <- ews[REG_ANS == "368253" & ano >= 2024, ..hapv_cols]
if (nrow(hapv) > 0) print(hapv)

# ==============================================================================
# PASSO 6 — Salvar
# ==============================================================================

cli_h1("Passo 6: Salvar")

arrow::write_parquet(ews, fs::path(PATHS$processed, "ews_dataset_fe.parquet"))
cli_alert_success("Salvo: ews_dataset_fe.parquet ({scales::comma(nrow(ews))} linhas, {ncol(ews)} colunas)")

cat("\n")
cli_h2("Resumo Final")
cli_alert_success("Features originais: {ncol(ews) - length(new_cols)} | Novas rolling: {length(new_cols)} | Total: {ncol(ews)}")
cli_alert_info("Proximo: Rscript R/05_model_lasso.R")