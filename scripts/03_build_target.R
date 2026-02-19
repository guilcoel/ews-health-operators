# ==============================================================================
# 03_build_target.R — Target revisado: S4 prudencial + Y time-varying
# ==============================================================================
# Correções sobre o 03 original:
#   1. Prudencial: trocar "E" por "S4" (e opcionalmente S3+S4)
#   2. Y time-varying: Y=1 apenas nos K trimestres ANTES do evento de estresse
#      (não em toda a série da operadora)
#   3. Gera ews_dataset_v2.parquet pronto para modelagem
# ==============================================================================

cat("\n", strrep("=", 70), "\n")
cat("03b — TARGET v2: S4 + TIME-VARYING Y\n")
cat("Executado em:", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), "\n")
cat(strrep("=", 70), "\n\n")

suppressPackageStartupMessages({
  library(data.table)
  library(arrow)
  library(fs)
  library(cli)
  library(stringr)
  library(lubridate)
})

# ==============================================================================
# CONFIG
# ==============================================================================

# Janela de alerta: quantos trimestres ANTES do evento marcar Y=1
# Testaremos 4 (1 ano) como default; depois sensibilidade com 2 e 6
JANELA_ALERTA <- 4L

PATHS <- list(
  raw_cadop       = "data/raw/cadop",
  raw_regimes     = "data/raw/regimes_especiais",
  raw_prudencial  = "data/raw/prudencial",
  processed       = "data/processed"
)

# ==============================================================================
# PASSO 1 — Carregar painel de features (saída do 02b)
# ==============================================================================

cli_h1("Passo 1: Carregar painel de features")

features_file <- fs::path(PATHS$processed, "diops_features.parquet")
if (!file.exists(features_file)) {
  cli_abort("Arquivo {features_file} nao encontrado. Rode 02b primeiro.")
}

panel <- as.data.table(arrow::read_parquet(features_file))
cli_alert_success("Carregado: {scales::comma(nrow(panel))} obs, {uniqueN(panel$REG_ANS)} operadoras")

# Garantir coluna de data do trimestre como Date
if (!"data_trimestre" %in% names(panel)) {
  # Criar a partir de ANO e TRIMESTRE
  panel[, data_trimestre := as.Date(paste0(ANO, "-", 
                                           ifelse(TRIMESTRE == 1, "03-31",
                                                  ifelse(TRIMESTRE == 2, "06-30",
                                                         ifelse(TRIMESTRE == 3, "09-30", "12-31")))))]
}

cli_alert_info("Periodo: {min(panel$data_trimestre)} a {max(panel$data_trimestre)}")

# ==============================================================================
# PASSO 2 — Critério A: Operadoras canceladas (com data do evento)
# ==============================================================================

cli_h1("Passo 2: Operadoras canceladas")

cadop_files <- fs::dir_ls(PATHS$raw_cadop, glob = "*.csv", recurse = TRUE)
if (length(cadop_files) == 0) {
  cli_alert_warning("Nenhum arquivo CADOP encontrado. Pulando criterio A.")
  canceladas_dt <- data.table(REG_ANS = character(0), data_evento = as.Date(character(0)), tipo_evento = character(0))
} else {
  cadop <- rbindlist(lapply(cadop_files, function(f) {
    tryCatch(fread(f, encoding = "Latin-1"), error = function(e) NULL)
  }), fill = TRUE)
  
  # Identificar coluna de situação e data de cancelamento
  cols_lower <- tolower(names(cadop))
  
  # Coluna de situação
  col_situacao <- names(cadop)[which(cols_lower %in% c("situacao", "situacao_operadora", "cd_situacao"))[1]]
  # Coluna de data cancelamento
  col_data_cancel <- names(cadop)[which(cols_lower %in% c("data_cancelamento", "dt_cancelamento", "data_cancel"))[1]]
  # Coluna de registro
  col_reg <- names(cadop)[which(cols_lower %in% c("reg_ans", "registro_ans", "cd_operadora", "registro"))[1]]
  
  if (!is.na(col_situacao) && !is.na(col_reg)) {
    # Filtrar canceladas/liquidadas
    cadop[, situacao_clean := toupper(trimws(get(col_situacao)))]
    canceladas <- cadop[situacao_clean %in% c("CANCELADA", "LIQUIDADA", "LIQUIDAÇÃO EXTRAJUDICIAL")]
    
    # Extrair data do evento
    if (!is.na(col_data_cancel)) {
      canceladas[, data_evento := as.Date(get(col_data_cancel), tryFormats = c("%Y-%m-%d", "%d/%m/%Y", "%Y%m%d"))]
    } else {
      canceladas[, data_evento := NA_Date_]
    }
    
    canceladas[, REG_ANS := str_pad(as.character(get(col_reg)), 6, pad = "0")]
    canceladas[, tipo_evento := "cancelada"]
    
    canceladas_dt <- canceladas[, .(REG_ANS, data_evento, tipo_evento)]
    canceladas_dt <- unique(canceladas_dt, by = "REG_ANS")
    
    cli_alert_success("Canceladas/liquidadas: {nrow(canceladas_dt)}")
    cli_alert_info("  Com data de evento: {sum(!is.na(canceladas_dt$data_evento))}")
    cli_alert_info("  Sem data (imputar ultimo tri): {sum(is.na(canceladas_dt$data_evento))}")
  } else {
    cli_alert_warning("Colunas nao identificadas no CADOP")
    canceladas_dt <- data.table(REG_ANS = character(0), data_evento = as.Date(character(0)), tipo_evento = character(0))
  }
}

# ==============================================================================
# PASSO 3 — Critério B: Regimes especiais (com data do evento)
# ==============================================================================

cli_h1("Passo 3: Regimes especiais")

regimes_files <- fs::dir_ls(PATHS$raw_regimes, glob = "*.csv", recurse = TRUE)
if (length(regimes_files) == 0) {
  cli_alert_warning("Nenhum arquivo de regimes especiais. Pulando criterio B.")
  regimes_dt <- data.table(REG_ANS = character(0), data_evento = as.Date(character(0)), tipo_evento = character(0))
} else {
  regimes_raw <- rbindlist(lapply(regimes_files, function(f) {
    tryCatch(fread(f, encoding = "Latin-1"), error = function(e) NULL)
  }), fill = TRUE)
  
  cols_lower <- tolower(names(regimes_raw))
  col_reg <- names(regimes_raw)[which(cols_lower %in% c("reg_ans", "registro_ans", "cd_operadora", "registro"))[1]]
  col_data_inicio <- names(regimes_raw)[which(cols_lower %in% c("data_inicio", "dt_inicio", "data_instauracao", "dt_instauracao"))[1]]
  
  if (!is.na(col_reg)) {
    regimes_raw[, REG_ANS := str_pad(as.character(get(col_reg)), 6, pad = "0")]
    
    if (!is.na(col_data_inicio)) {
      regimes_raw[, data_evento := as.Date(get(col_data_inicio), tryFormats = c("%Y-%m-%d", "%d/%m/%Y", "%Y%m%d"))]
    } else {
      regimes_raw[, data_evento := NA_Date_]
    }
    
    regimes_raw[, tipo_evento := "regime_especial"]
    
    # Pegar a PRIMEIRA ocorrência por operadora (primeiro regime)
    regimes_dt <- regimes_raw[, .SD[which.min(data_evento)], by = REG_ANS][, .(REG_ANS, data_evento, tipo_evento)]
    regimes_dt <- unique(regimes_dt, by = "REG_ANS")
    
    cli_alert_success("Operadoras em regime especial: {nrow(regimes_dt)}")
    cli_alert_info("  Com data de evento: {sum(!is.na(regimes_dt$data_evento))}")
  } else {
    cli_alert_warning("Coluna REG_ANS nao identificada em regimes especiais")
    regimes_dt <- data.table(REG_ANS = character(0), data_evento = as.Date(character(0)), tipo_evento = character(0))
  }
}

# ==============================================================================
# PASSO 4 — Critério C: Prudencial S4 (CORRIGIDO — era "E", agora "S4")
# ==============================================================================

cli_h1("Passo 4: Prudencial S4 (corrigido)")

prud_files <- fs::dir_ls(PATHS$raw_prudencial, glob = "*.csv", recurse = TRUE)
if (length(prud_files) == 0) {
  cli_alert_warning("Nenhum arquivo prudencial. Pulando criterio C.")
  prud_dt <- data.table(REG_ANS = character(0), data_evento = as.Date(character(0)), tipo_evento = character(0))
} else {
  prud_raw <- rbindlist(lapply(prud_files, function(f) {
    tryCatch(fread(f, encoding = "Latin-1"), error = function(e) NULL)
  }), fill = TRUE)
  
  cols_lower <- tolower(names(prud_raw))
  
  cli_alert_info("Colunas encontradas: {paste(names(prud_raw), collapse = ', ')}")
  
  # Identificar coluna de classificação
  col_class <- names(prud_raw)[which(cols_lower %in% c(
    "classificacao", "classificacao_prudencial", "classe", 
    "situacao_prudencial", "resultado", "cd_classificacao"
  ))[1]]
  
  col_reg <- names(prud_raw)[which(cols_lower %in% c("reg_ans", "registro_ans", "cd_operadora", "registro"))[1]]
  col_data <- names(prud_raw)[which(cols_lower %in% c("data_base", "dt_base", "data_referencia", "competencia", "ano_trimestre"))[1]]
  
  if (!is.na(col_class) && !is.na(col_reg)) {
    prud_raw[, class_clean := toupper(trimws(as.character(get(col_class))))]
    prud_raw[, REG_ANS := str_pad(as.character(get(col_reg)), 6, pad = "0")]
    
    # Mostrar distribuição das classificações
    cli_alert_info("Distribuicao de classificacoes:")
    print(prud_raw[, .N, by = class_clean][order(-N)])
    
    # ========================
    # CORRECAO: usar S4 (pior) em vez de "E"
    # Opcionalmente: S3+S4 para capturar "em deterioração"
    # ========================
    
    # Critério conservador: apenas S4
    prud_s4 <- prud_raw[class_clean == "S4"]
    cli_alert_info("Registros S4: {nrow(prud_s4)}")
    
    # Critério ampliado: S3 + S4
    prud_s3s4 <- prud_raw[class_clean %in% c("S3", "S4")]
    cli_alert_info("Registros S3+S4: {nrow(prud_s3s4)}")
    
    # Usar S4 por 2+ períodos como critério (consistente com versão anterior)
    prud_s4_count <- prud_s4[, .(n_trimestres_s4 = .N), by = REG_ANS]
    prud_s4_2plus <- prud_s4_count[n_trimestres_s4 >= 2]
    
    cli_alert_info("Operadoras com S4 em 2+ periodos: {nrow(prud_s4_2plus)}")
    
    # Data do evento = primeira classificação S4
    if (!is.na(col_data)) {
      prud_s4[, data_ref := tryCatch(
        as.Date(get(col_data), tryFormats = c("%Y-%m-%d", "%d/%m/%Y", "%Y%m%d")),
        error = function(e) NA_Date_
      )]
      
      prud_first_s4 <- prud_s4[REG_ANS %in% prud_s4_2plus$REG_ANS, 
                               .SD[which.min(data_ref)], by = REG_ANS]
      prud_first_s4[, data_evento := data_ref]
    } else {
      prud_first_s4 <- prud_s4_2plus[, .(REG_ANS)]
      prud_first_s4[, data_evento := NA_Date_]
    }
    
    prud_first_s4[, tipo_evento := "prudencial_s4"]
    prud_dt <- prud_first_s4[, .(REG_ANS, data_evento, tipo_evento)]
    
    cli_alert_success("Operadoras com S4 persistente: {nrow(prud_dt)}")
  } else {
    cli_alert_warning("Colunas de classificacao nao identificadas")
    prud_dt <- data.table(REG_ANS = character(0), data_evento = as.Date(character(0)), tipo_evento = character(0))
  }
}

# ==============================================================================
# PASSO 5 — Consolidar eventos e construir Y time-varying
# ==============================================================================

cli_h1("Passo 5: Consolidar eventos + Y time-varying")

# Empilhar todos os eventos
eventos <- rbindlist(list(canceladas_dt, regimes_dt, prud_dt), fill = TRUE)
cli_alert_info("Total de eventos brutos: {nrow(eventos)}")

# Para operadoras com múltiplos eventos, pegar o PRIMEIRO (mais antigo)
eventos_first <- eventos[!is.na(data_evento), .SD[which.min(data_evento)], by = REG_ANS]

# Operadoras com evento mas sem data: imputar com último trimestre disponível no painel
eventos_sem_data <- eventos[is.na(data_evento) & !REG_ANS %in% eventos_first$REG_ANS]
if (nrow(eventos_sem_data) > 0) {
  # Para essas, usar o último trimestre em que aparecem no DIOPS como proxy
  last_tri <- panel[REG_ANS %in% eventos_sem_data$REG_ANS, 
                    .(data_evento = max(data_trimestre)), by = REG_ANS]
  last_tri[, tipo_evento := "sem_data_imputada"]
  eventos_first <- rbindlist(list(eventos_first, last_tri), fill = TRUE)
  cli_alert_info("Imputadas {nrow(last_tri)} operadoras sem data de evento")
}

eventos_first <- unique(eventos_first, by = "REG_ANS")
cli_alert_success("Operadoras com evento de estresse: {nrow(eventos_first)}")

# Interseção com operadoras no painel DIOPS
eventos_no_painel <- eventos_first[REG_ANS %in% panel$REG_ANS]
cli_alert_info("Com dados no painel DIOPS: {nrow(eventos_no_painel)}")

# ========================
# Y TIME-VARYING
# ========================
# Y=1 nos K trimestres ANTES do evento (janela de alerta)
# Y=0 nos trimestres fora da janela (inclusive para operadoras que terão evento futuro)
# Y=0 sempre para operadoras sem evento

cli_h2("Construindo Y time-varying (janela = {JANELA_ALERTA} trimestres)")

# Merge evento no painel
panel[, stress_v2 := 0L]
panel[, distancia_evento := NA_integer_]

for (i in seq_len(nrow(eventos_no_painel))) {
  op <- eventos_no_painel$REG_ANS[i]
  dt_evento <- eventos_no_painel$data_evento[i]
  
  # Calcular distância em trimestres entre cada obs e o evento
  idx <- panel$REG_ANS == op
  diffs <- as.numeric(difftime(dt_evento, panel$data_trimestre[idx], units = "days")) / 91.25
  
  panel[idx, distancia_evento := round(diffs)]
  
  # Y=1 se estiver dentro da janela de alerta (0 a JANELA_ALERTA trimestres antes)
  # distancia > 0 significa "antes do evento", <= JANELA_ALERTA é a janela
  panel[idx & distancia_evento >= 0 & distancia_evento <= JANELA_ALERTA, stress_v2 := 1L]
}

# Diagnóstico
n_y1 <- sum(panel$stress_v2 == 1)
n_total <- nrow(panel)
prev_v2 <- mean(panel$stress_v2)

cli_alert_success("Y time-varying construido:")
cli_alert("  Y=1: {scales::comma(n_y1)} obs ({round(prev_v2 * 100, 1)}%)")
cli_alert("  Y=0: {scales::comma(n_total - n_y1)} obs")
cli_alert("  Operadoras com pelo menos 1 Y=1: {uniqueN(panel[stress_v2 == 1, REG_ANS])}")

# Comparar com versão anterior (estática)
panel[, stress_static := fifelse(REG_ANS %in% eventos_no_painel$REG_ANS, 1L, 0L)]
cli_h2("Comparacao: estatico vs time-varying")
cli_alert("  Y estatico: {scales::comma(sum(panel$stress_static))} obs ({round(mean(panel$stress_static)*100,1)}%)")
cli_alert("  Y time-varying: {scales::comma(n_y1)} obs ({round(prev_v2*100,1)}%)")
cli_alert("  Reducao: {round((1 - n_y1/sum(panel$stress_static))*100,1)}% menos Y=1")

# ==============================================================================
# PASSO 6 — Comparar features: stress_v2 vs não-stress
# ==============================================================================

cli_h1("Passo 6: Comparacao features (Y time-varying)")

features_compare <- intersect(
  c("sinistralidade", "indice_combinado", "margem_operacional",
    "liquidez_corrente", "alavancagem", "taxa_admin"),
  names(panel)
)

cat("\n")
cat(sprintf("  %-25s  %12s  %12s  %s\n", "Feature", "Y=0 (med)", "Y=1 (med)", "Sinal"))
cat(sprintf("  %-25s  %12s  %12s  %s\n", strrep("-", 25), strrep("-", 12), strrep("-", 12), strrep("-", 5)))

for (feat in features_compare) {
  comp <- panel[!is.na(get(feat)) & get(feat) > -10 & get(feat) < 10,
                .(mediana = round(median(get(feat), na.rm = TRUE), 3)),
                by = stress_v2]
  
  med0 <- comp[stress_v2 == 0, mediana]
  med1 <- comp[stress_v2 == 1, mediana]
  
  if (length(med0) > 0 && length(med1) > 0) {
    cat(sprintf("  %-25s  %12.3f  %12.3f  %s\n",
                feat, med0, med1,
                ifelse(feat %in% c("sinistralidade", "indice_combinado", "taxa_admin", "alavancagem"),
                       ifelse(med1 > med0, "✓", "✗"),
                       ifelse(med1 < med0, "✓", "✗"))))
  }
}

# ==============================================================================
# PASSO 7 — Check Hapvida
# ==============================================================================

cli_h1("Passo 7: Check Hapvida")

hapv <- panel[REG_ANS == "368253"]
if (nrow(hapv) > 0) {
  cli_alert_info("Hapvida — {nrow(hapv)} trimestres no painel")
  cli_alert_info("  stress_static = {hapv[, first(stress_static)]}")
  cli_alert_info("  stress_v2 (time-varying): {sum(hapv$stress_v2)} trimestres com Y=1")
  cli_alert_info("  Nota: Hapvida NAO esta nos eventos formais (esperado)")
  cli_alert_info("  O EWS deve aprender a PREDIZER casos como este")
} else {
  cli_alert_warning("Hapvida (368253) nao encontrada no painel")
}

# ==============================================================================
# PASSO 8 — Salvar dataset v2
# ==============================================================================

cli_h1("Passo 8: Salvar")

# Eventos
arrow::write_parquet(
  eventos_first,
  fs::path(PATHS$processed, "target_events_v2.parquet")
)
cli_alert_success("Salvo: target_events_v2.parquet ({nrow(eventos_first)} eventos)")

# Dataset completo v2
cols_to_keep <- c(
  "REG_ANS", "ANO", "TRIMESTRE", "data_trimestre",
  features_compare,
  "stress_v2", "stress_static", "distancia_evento"
)
cols_to_keep <- intersect(cols_to_keep, names(panel))

ews_v2 <- panel[, ..cols_to_keep]

arrow::write_parquet(ews_v2, fs::path(PATHS$processed, "ews_dataset_v2.parquet"))

cli_alert_success("Salvo: ews_dataset_v2.parquet ({scales::comma(nrow(ews_v2))} linhas, {ncol(ews_v2)} colunas)")

cat("\n")
cli_h2("Resumo Final")
cli_alert_success("Dataset:    {scales::comma(nrow(ews_v2))} obs | {uniqueN(ews_v2$REG_ANS)} operadoras")
cli_alert_success("Target v2:  {scales::comma(n_y1)} obs com Y=1 ({round(prev_v2*100,1)}%)")
cli_alert_success("Eventos:    {nrow(eventos_first)} operadoras com evento de estresse")
cli_alert_success("Janela:     {JANELA_ALERTA} trimestres antes do evento")
cli_alert_info("Proximo:    Rscript R/04_model.R")