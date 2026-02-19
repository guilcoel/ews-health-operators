# ==============================================================================
# 01_download_ans.R — Download automatizado dos dados abertos da ANS
# Projeto: EWS Operadoras de Saúde Suplementar
#
# FONTE: https://dadosabertos.ans.gov.br/FTP/PDA/
#
# USO:
#   cd "/Users/guilherme/Documentos/Projeto Saúde das Operadoras"
#   Rscript R/01_download_ans.R                 # Baixa tudo
#   Rscript R/01_download_ans.R --only diops    # Só demonstrações contábeis
#   Rscript R/01_download_ans.R --only cadop    # Só cadastro de operadoras
#   Rscript R/01_download_ans.R --dry-run       # Lista URLs sem baixar
#
# URLs VERIFICADAS em 17/02/2026 diretamente no FTP ANS.
# ==============================================================================

# --- Setup ---------------------------------------------------------------------

# Tentar carregar 00_setup.R (que define PATHS, carrega pacotes etc.)
setup_file <- file.path(
  "/Users/guilherme/Documentos/Projeto Saúde das Operadoras", "R", "00_setup.R"
)
if (file.exists(setup_file)) {
  source(setup_file)
} else if (file.exists("R/00_setup.R")) {
  source("R/00_setup.R")
}

# Safety net: garantir pacotes carregados
suppressPackageStartupMessages({
  library(tidyverse)
  library(glue)
  library(fs)
  library(cli)
  library(curl)
  library(tictoc)
})

# Garantir path correto (HARDCODED — não depende de here::here())
PROJECT_ROOT <- "/Users/guilherme/Documentos/Projeto Saúde das Operadoras"

if (!exists("PATHS") || PATHS$raw != fs::path(PROJECT_ROOT, "data", "raw")) {
  PATHS <- list(
    raw  = fs::path(PROJECT_ROOT, "data", "raw"),
    dict = fs::path(PROJECT_ROOT, "data", "dictionaries")
  )
}

if (!exists("FTP_BASE"))      FTP_BASE      <- "https://dadosabertos.ans.gov.br/FTP/PDA"
if (!exists("ANOS_DOWNLOAD")) ANOS_DOWNLOAD <- 2018:2025

options(timeout = 600)

# --- Args CLI ------------------------------------------------------------------

args <- commandArgs(trailingOnly = TRUE)
ONLY <- if ("--only" %in% args) args[which(args == "--only") + 1] else NULL
DRY  <- "--dry-run" %in% args

if ("--years" %in% args) {
  ANOS_DOWNLOAD <- eval(parse(text = args[which(args == "--years") + 1]))
}

if (!is.null(ONLY)) cli_alert_info("Filtro ativo: --only {ONLY}")
if (DRY) cli_alert_warning("Modo DRY-RUN: sem download")

# ==============================================================================
# Funções auxiliares
# ==============================================================================

download_safe <- function(url, destfile, retries = 3) {
  if (fs::file_exists(destfile)) {
    sz <- fs::file_size(destfile)
    cli_alert_success("  Existe: {fs::path_file(destfile)} ({sz})")
    return(list(status = "skip", file = destfile))
  }

  fs::dir_create(fs::path_dir(destfile))

  for (i in seq_len(retries)) {
    tryCatch({
      cli_alert("  Baixando: {fs::path_file(destfile)} (tentativa {i}/{retries})")
      curl::curl_download(url, destfile, quiet = FALSE,
        handle = curl::new_handle(connecttimeout = 30, timeout = 600,
                                   followlocation = TRUE))
      sz <- fs::file_size(destfile)
      cli_alert_success("  OK: {fs::path_file(destfile)} ({sz})")
      return(list(status = "ok", file = destfile))
    }, error = function(e) {
      cli_alert_danger("  Erro: {conditionMessage(e)}")
      if (i < retries) Sys.sleep(2 * i)
    })
  }
  cli_alert_danger("  FALHOU apos {retries} tentativas: {fs::path_file(url)}")
  return(list(status = "fail", file = destfile))
}

unzip_safe <- function(zip_path) {
  exdir <- fs::path_dir(zip_path)
  tryCatch({
    utils::unzip(zip_path, exdir = exdir, overwrite = TRUE)
    csvs <- fs::dir_ls(exdir, glob = "*.csv")
    cli_alert_success("  Extraido: {length(csvs)} CSV(s)")
    return(TRUE)
  }, error = function(e) {
    cli_alert_danger("  Erro unzip: {conditionMessage(e)}")
    return(FALSE)
  })
}

# ==============================================================================
# Registro de datasets — URLs VERIFICADAS no FTP em 17/02/2026
# ==============================================================================

UFS <- c("AC","AL","AM","AP","BA","CE","DF","ES","GO","MA","MG","MS","MT",
         "PA","PB","PE","PI","PR","RJ","RN","RO","RR","RS","SC","SE","SP","TO")

datasets <- list(

  # ── 1. DIOPS: Demonstrações Contábeis (trimestral, por ano) ────────────────
  # URL VERIFICADA: {FTP}/demonstracoes_contabeis/{ano}/{tri}{ano}.zip
  list(
    id = "diops", label = "Demonstracoes Contabeis (DIOPS)",
    dest = fs::path(PATHS$raw, "diops"),
    urls = {
      expand_grid(tri = c("1T","2T","3T","4T"), ano = ANOS_DOWNLOAD) |>
        mutate(url = glue("{FTP_BASE}/demonstracoes_contabeis/{ano}/{tri}{ano}.zip")) |>
        pull(url)
    }
  ),
  # Dicionário DIOPS — VERIFICADO
  list(
    id = "diops", label = "Dicionario DIOPS",
    dest = PATHS$dict,
    urls = glue("{FTP_BASE}/demonstracoes_contabeis/dicionario_demonstracoes_contabeis.ods")
  ),

  # ── 2. SIB: Beneficiários por UF (sib_ativo_{UF}.zip) ─────────────────────
  # VERIFICADO: agora é por UF, não mais arquivo único
  # Cada ZIP ~1-100 MB. Total ~750 MB.
  # Para MVP, baixar apenas SP (grande) e um estado pequeno
  list(
    id = "sib", label = "Beneficiarios Ativos SIB (por UF)",
    dest = fs::path(PATHS$raw, "sib"),
    urls = glue("{FTP_BASE}/dados_de_beneficiarios_por_operadora/sib_ativo_{UFS}.zip")
  ),
  # Dicionário SIB — VERIFICADO
  list(
    id = "sib", label = "Dicionario SIB",
    dest = PATHS$dict,
    urls = glue("{FTP_BASE}/dados_de_beneficiarios_por_operadora/dicionario_de_dados_sib.ods")
  ),

  # ── 3. CADOP: Cadastro de Operadoras ────────────────────────────────────────
  # VERIFICADO: URLs funcionaram na primeira rodada
  list(
    id = "cadop", label = "Operadoras Ativas",
    dest = fs::path(PATHS$raw, "cadop"),
    urls = glue("{FTP_BASE}/operadoras_de_plano_de_saude_ativas/Relatorio_cadop.csv")
  ),
  list(
    id = "cadop", label = "Operadoras Canceladas",
    dest = fs::path(PATHS$raw, "cadop"),
    urls = glue("{FTP_BASE}/operadoras_de_plano_de_saude_canceladas/Relatorio_cadop_canceladas.csv")
  ),

  # ── 4. Classificação Prudencial ────────────────────────────────────────────
  # VERIFICADO: nome correto = pda-056-classificacao_prudencial.csv
  list(
    id = "prudencial", label = "Classificacao Prudencial",
    dest = fs::path(PATHS$raw, "prudencial"),
    urls = glue("{FTP_BASE}/classificacao_prudencial-056/pda-056-classificacao_prudencial.csv")
  ),

  # ── 5. Regimes Especiais ───────────────────────────────────────────────────
  # VERIFICADO: nome correto = Regimes_especiais_direcao_tecnica.csv (R maiúsculo)
  list(
    id = "regimes", label = "Regimes Especiais (Dir. Fiscal/Tecnica)",
    dest = fs::path(PATHS$raw, "regimes_especiais"),
    urls = glue("{FTP_BASE}/regimes_especiais_direcao_tecnica/Regimes_especiais_direcao_tecnica.csv")
  ),

  # ── 6. IGR — Índice Geral de Reclamações ───────────────────────────────────
  # VERIFICADO: versão atual está em IGR_versao_2023/IGR.csv (18 MB, atualizado fev/2026)
  list(
    id = "igr", label = "IGR (versao 2023+)",
    dest = fs::path(PATHS$raw, "igr"),
    urls = glue("{FTP_BASE}/IGR/IGR_versao_2023/IGR.csv")
  ),

  # ── 7. NIP — por ano ───────────────────────────────────────────────────────
  # VERIFICADO: split por ano: pda-013-demandas_dos_consumidores_nip-{YYYY}.csv
  list(
    id = "nip", label = "Demandas NIP (por ano)",
    dest = fs::path(PATHS$raw, "nip"),
    urls = glue("{FTP_BASE}/demandas_dos_consumidores_nip/pda-013-demandas_dos_consumidores_nip-{ANOS_DOWNLOAD}.csv")
  ),

  # ── 8. Reclamações de Beneficiários ─────────────────────────────────────────
  # PARCIALMENTE VERIFICADO: provável split por ano como NIP
  # Tentar nome direto e com prefixo pda
  list(
    id = "reclamacoes", label = "Reclamacoes de Beneficiarios (por ano)",
    dest = fs::path(PATHS$raw, "reclamacoes"),
    urls = glue("{FTP_BASE}/demandas_dos_consumidores_reclamacao_beneficiarios/pda-014-reclamacao_beneficiarios-{ANOS_DOWNLOAD}.csv")
  ),

  # ── 9. Glosas ──────────────────────────────────────────────────────────────
  # VERIFICADO: arquivos estão em subpasta dados/
  # Tenta o padrão pda-057
  list(
    id = "glosas", label = "Painel de Glosas",
    dest = fs::path(PATHS$raw, "glosas"),
    urls = glue("{FTP_BASE}/painel_de_glosas-057/dados/pda-057-indicadores_de_glosa.csv")
  ),

  # ── 10. IDSS ───────────────────────────────────────────────────────────────
  # Padrão provável: pda-020-historico_idss.csv
  list(
    id = "idss", label = "IDSS (Indice de Desempenho)",
    dest = fs::path(PATHS$raw, "idss"),
    urls = glue("{FTP_BASE}/historico_idss-020/pda-020-historico_idss.csv")
  ),

  # ── 11. Monitoramento Garantia Atendimento ─────────────────────────────────
  # Testar com e sem prefixo pda
  list(
    id = "monitoramento", label = "Monitoramento Garantia Atendimento",
    dest = fs::path(PATHS$raw, "monitoramento"),
    urls = c(
      glue("{FTP_BASE}/monitoramento_garantia_atendimento/pda-monitoramento_garantia_atendimento.csv"),
      glue("{FTP_BASE}/monitoramento_garantia_atendimento/Monitoramento_Garantia_Atendimento.csv")
    )
  ),

  # ── 12. Precificação ──────────────────────────────────────────────────────
  # Padrão provável: pda-053-painel_precificacao.csv
  list(
    id = "precificacao", label = "Painel de Precificacao",
    dest = fs::path(PATHS$raw, "precificacao"),
    urls = glue("{FTP_BASE}/painel_precificacao-053/pda-053-painel_precificacao.csv")
  ),

  # ── 13. Reajustes ─────────────────────────────────────────────────────────
  # VERIFICADO: pda-055-Percentuais_de_Reajuste_de_Agrupamento.csv
  list(
    id = "reajustes", label = "Reajustes de Agrupamento",
    dest = fs::path(PATHS$raw, "reajustes"),
    urls = glue("{FTP_BASE}/percentuais_de_reajuste_de_agrupamento-055/pda-055-Percentuais_de_Reajuste_de_Agrupamento.csv")
  ),

  # ── 14. Penalidades ────────────────────────────────────────────────────────
  # VERIFICADO: funcionou na primeira rodada (39 MB)
  list(
    id = "penalidades", label = "Penalidades Aplicadas",
    dest = fs::path(PATHS$raw, "cadop"),
    urls = glue("{FTP_BASE}/penalidades_aplicadas_a_operadoras/penalidades_aplicadas_a_operadoras.csv")
  ),

  # ── 15. Ressarcimento ao SUS ───────────────────────────────────────────────
  # VERIFICADO: split por competência: {YYYYMM}_Indice_de_Efetivo_Pagamento.csv
  # Baixar último disponível (jan/2026, dez/2025, ...)
  list(
    id = "ressarcimento", label = "Ressarcimento SUS (ultimas competencias)",
    dest = fs::path(PATHS$raw, "cadop"),
    urls = {
      # Últimas 12 competências
      datas <- format(seq(as.Date("2025-01-01"), as.Date("2026-01-01"), by = "month"), "%Y%m")
      glue("{FTP_BASE}/ressarcimento_ao_SUS_indice_efetivo_pagamento/{datas}_Indice_de_Efetivo_Pagamento.csv")
    }
  ),

  # ── 16. Taxa de Resolutividade ─────────────────────────────────────────────
  # VERIFICADO: pda-048-taxa_de_resolutividade.csv
  list(
    id = "resolutividade", label = "Taxa de Resolutividade",
    dest = fs::path(PATHS$raw, "reclamacoes"),
    urls = glue("{FTP_BASE}/taxa_de_resolutividade/pda-048-taxa_de_resolutividade.csv")
  )
)

# ==============================================================================
# Execução
# ==============================================================================

cli_h1("Download ANS — Dados Abertos")
cli_alert_info("Base: {FTP_BASE}")
cli_alert_info("Destino: {PATHS$raw}")
cli_alert_info("DIOPS anos: {min(ANOS_DOWNLOAD)}-{max(ANOS_DOWNLOAD)}")

# Verificação de segurança: mostrar path e confirmar
if (grepl("CONEXA", PATHS$raw, ignore.case = TRUE)) {
  cli_alert_danger("ERRO: Destino aponta para Projeto CONEXA! Corrija o PROJECT_ROOT.")
  quit(status = 1)
}

# Filtrar por --only
if (!is.null(ONLY)) {
  datasets <- purrr::keep(datasets, ~ .x$id == ONLY)
  if (length(datasets) == 0) {
    cli_alert_danger("ID '{ONLY}' nao encontrado.")
    cli_alert_info("IDs validos: diops, sib, cadop, prudencial, regimes, igr, nip, reclamacoes, glosas, idss, monitoramento, precificacao, reajustes, penalidades, ressarcimento, resolutividade")
    quit(status = 1)
  }
}

# Contadores
n_ok <- n_fail <- n_skip <- 0
tictoc::tic("Download total")

for (ds in datasets) {

  cat("\n")
  cli_h2("{ds$label}")

  for (url in ds$urls) {
    filename <- fs::path_file(url)
    destfile <- fs::path(ds$dest, filename)

    if (DRY) {
      cli_alert_info("  [DRY] {url}")
      n_skip <- n_skip + 1
      next
    }

    result <- download_safe(url, destfile)

    if (result$status == "ok") {
      n_ok <- n_ok + 1
      if (fs::path_ext(destfile) == "zip") unzip_safe(destfile)
    } else if (result$status == "skip") {
      n_skip <- n_skip + 1
    } else {
      n_fail <- n_fail + 1
    }
  }
}

elapsed <- tictoc::toc(quiet = TRUE)

# --- Resumo --------------------------------------------------------------------

cat("\n")
cli_h1("Resumo")
cli_alert_success("Baixados:  {n_ok}")
cli_alert_info("Existiam:  {n_skip}")
if (n_fail > 0) {
  cli_alert_danger("Falharam:  {n_fail}")
  cli_alert_warning("Verifique URLs com 404 — nomes de arquivo podem ter mudado.")
  cli_alert_info("Consulte: https://dadosabertos.ans.gov.br/FTP/PDA/")
}
cli_alert_info("Tempo: {round(elapsed$toc - elapsed$tic, 1)}s")

# --- Inventário ----------------------------------------------------------------

cat("\n")
cli_h2("Inventario")

dirs_check <- c(
  "diops", "sib", "cadop", "igr", "glosas", "prudencial",
  "regimes_especiais", "idss", "nip", "reclamacoes",
  "monitoramento", "precificacao", "reajustes"
)

for (d in dirs_check) {
  dp <- fs::path(PATHS$raw, d)
  if (fs::dir_exists(dp)) {
    arqs <- fs::dir_ls(dp)
    csvs <- sum(fs::path_ext(arqs) == "csv")
    zips <- sum(fs::path_ext(arqs) == "zip")
    sz   <- sum(fs::file_size(arqs))
    cli_alert_success("  {sprintf('%-20s', d)} {csvs} CSV, {zips} ZIP ({sz})")
  } else {
    cli_alert_warning("  {sprintf('%-20s', d)} vazio")
  }
}

if (fs::dir_exists(PATHS$dict)) {
  n_dict <- length(fs::dir_ls(PATHS$dict, glob = "*.ods"))
  cli_alert_success("  {sprintf('%-20s', 'dictionaries')} {n_dict} arquivo(s)")
}

cat("\n")
cli_alert_success("Dados prontos em: {PATHS$raw}")
cli_alert_info("Proximo passo: Rscript R/02_clean_diops.R\n")
