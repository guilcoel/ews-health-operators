# ==============================================================================
# 00_setup.R — Pacotes e configuração global
# Projeto: EWS Operadoras de Saúde Suplementar
# ==============================================================================

cat("=== EWS Operadoras — Setup ===\n\n")

# --- Pacotes -------------------------------------------------------------------

pkgs_core <- c(
  "tidyverse", "data.table", "arrow", "janitor",
  "httr2", "curl",
  "glue", "fs", "cli", "here", "tictoc"
)

pkgs_viz <- c("scales", "patchwork", "gt", "ggrepel")

pkgs_model <- c(
  "tidymodels", "ranger", "xgboost", "probably", "vip", "pROC"
)

install_if_missing <- function(pkgs, label = "core") {
  missing <- pkgs[!pkgs %in% installed.packages()[, "Package"]]
  if (length(missing) > 0) {
    cat(paste0("  Instalando ", length(missing), " pacotes (", label, ")...\n"))
    install.packages(missing, repos = "https://cran.r-project.org", quiet = TRUE)
  } else {
    cat(paste0("  OK: todos os pacotes ", label, " instalados.\n"))
  }
}

install_if_missing(pkgs_core, "core")
install_if_missing(pkgs_viz, "viz")
cat("  Modelagem (fase 2): install_if_missing(pkgs_model, 'modelo')\n\n")

# --- Carregar pacotes core -----------------------------------------------------

suppressPackageStartupMessages({
  library(tidyverse)
  library(data.table)
  library(janitor)
  library(glue)
  library(fs)
  library(cli)
  library(curl)
  library(here)
  library(tictoc)
})

# --- Configuração global -------------------------------------------------------

options(
  scipen = 999, timeout = 600, digits = 4,
  dplyr.summarise.inform = FALSE
)

# --- Paths ---------------------------------------------------------------------
# HARDCODED: não depende de here::here() para evitar conflito com outros projetos

PROJECT_ROOT <- "/Users/guilherme/Documentos/Projeto Saúde das Operadoras"

PATHS <- list(
  root      = PROJECT_ROOT,
  raw       = fs::path(PROJECT_ROOT, "data", "raw"),
  processed = fs::path(PROJECT_ROOT, "data", "processed"),
  dict      = fs::path(PROJECT_ROOT, "data", "dictionaries"),
  figures   = fs::path(PROJECT_ROOT, "outputs", "figures"),
  reports   = fs::path(PROJECT_ROOT, "outputs", "reports")
)

purrr::walk(PATHS, fs::dir_create)

# --- Constantes ----------------------------------------------------------------

FTP_BASE      <- "https://dadosabertos.ans.gov.br/FTP/PDA"
ANOS_DOWNLOAD <- 2018:2025

cat(glue("OK. Raiz: {PROJECT_ROOT}"), "\n")
cat("Proximo: Rscript R/01_download_ans.R\n\n")
