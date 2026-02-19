# ==============================================================================
# 05_model_comparison.R — Comparação LASSO vs RF vs XGBoost + SHAP + Backtest
# Projeto: EWS Operadoras de Saúde Suplementar
#
# OBJETIVO: Gerar todos os resultados para manuscrito RAE
#   1. Treinar 3 modelos com mesmo split temporal
#   2. Tabela comparativa (AUC, F1, sensibilidade, especificidade)
#   3. SHAP values para o melhor modelo
#   4. Backtest temporal Hapvida (score ao longo do tempo)
#   5. Gráficos publication-quality (300 dpi)
#
# INPUT:  data/processed/ews_dataset_fe.parquet
# OUTPUT: outputs/manuscript_*
#
# EXECUÇÃO:
#   cd "/Users/guilherme/Documentos/Projeto Saúde das Operadoras"
#   Rscript scripts/05_model_comparison.R
# ==============================================================================

source("00_setup.R")

library(arrow)
library(glmnet)
shift <- data.table::shift

cli_h1("10 — Comparacao LASSO vs RF vs XGBoost + SHAP + Backtest")

# ==============================================================================
# PASSO 0 — Instalar pacotes adicionais
# ==============================================================================

cli_h1("Passo 0: Pacotes")

pkgs_needed <- c("ranger", "xgboost", "shapviz", "pROC")
for (pkg in pkgs_needed) {
  if (!requireNamespace(pkg, quietly = TRUE)) {
    cli_alert("Instalando {pkg}...")
    install.packages(pkg, repos = "https://cran.r-project.org", quiet = TRUE)
  }
}
library(ranger)
library(xgboost)
library(shapviz)
library(pROC)
cli_alert_success("Pacotes OK: ranger, xgboost, shapviz, pROC")

# ==============================================================================
# PASSO 1 — Dados (idêntico ao 08/09)
# ==============================================================================

cli_h1("Passo 1: Preparar dados")

ews <- as.data.table(arrow::read_parquet(
  fs::path(PATHS$processed, "ews_dataset_fe.parquet")
))

cols_id <- c("REG_ANS", "ano", "tri", "ano_tri", "y_stress", "dist_evento")
cols_exclude <- c(cols_id,
                  "contraprestacoes", "outras_receitas_oper", "receitas_financeiras",
                  "eventos_sinistros", "desp_comercializacao", "desp_financeiras",
                  "desp_administrativas", "ativo_total", "ativo_circulante",
                  "passivo_pl_total", "passivo_circulante", "passivo_nao_circulante",
                  "patrimonio_liquido")

# Features: só DIOPS (SIB não melhora — confirmado no script 09)
all_features <- setdiff(names(ews), cols_exclude)
all_features <- all_features[sapply(ews[, ..all_features], is.numeric)]
all_features <- all_features[!grepl("prud", all_features)]

# Também excluir features de Nome/Modalidade se presentes
all_features <- all_features[!grepl("Nome|Modalidade|nome|modal", all_features)]

ews_model <- ews[!is.na(y_stress)]
core_features <- intersect(
  c("sinistralidade", "indice_combinado", "liquidez_corrente",
    "alavancagem", "taxa_admin"),
  all_features
)
ews_model <- ews_model[complete.cases(ews_model[, ..core_features])]

# Winsorizar
for (f in all_features) {
  if (f %in% names(ews_model) && is.numeric(ews_model[[f]])) {
    vals <- ews_model[[f]][!is.na(ews_model[[f]])]
    if (length(vals) > 100) {
      q01 <- quantile(vals, 0.01, na.rm = TRUE)
      q99 <- quantile(vals, 0.99, na.rm = TRUE)
      ews_model[, (f) := fifelse(get(f) < q01, q01,
                                 fifelse(get(f) > q99, q99, get(f)))]
    }
  }
}

# Imputar NAs
for (f in all_features) {
  if (f %in% names(ews_model)) {
    n_na <- sum(is.na(ews_model[[f]]))
    if (n_na > 0) ews_model[is.na(get(f)), (f) := 0]
  }
}

# Split temporal
cutoff <- "2023Q3"
train <- ews_model[ano_tri <= cutoff]
test  <- ews_model[ano_tri > cutoff]

y_train <- train$y_stress
y_test  <- test$y_stress

n_feat <- length(all_features)
prev_train <- round(mean(y_train) * 100, 1)
prev_test  <- round(mean(y_test) * 100, 1)

cli_alert_success("Treino: {scales::comma(nrow(train))} | Y=1: {sum(y_train)} ({prev_train}%)")
cli_alert_success("Teste:  {scales::comma(nrow(test))}  | Y=1: {sum(y_test)} ({prev_test}%)")
cli_alert_info("Features: {n_feat}")

X_train <- as.matrix(train[, ..all_features])
X_test  <- as.matrix(test[, ..all_features])

# Peso para desbalanceamento
w_pos <- (nrow(train) - sum(y_train)) / sum(y_train)
cli_alert_info("Class weight (pos): {round(w_pos, 1)}")

# ==============================================================================
# PASSO 2 — Modelo 1: LASSO
# ==============================================================================

cli_h1("Passo 2: LASSO")

set.seed(42)
fit_lasso <- cv.glmnet(X_train, y_train, family = "binomial",
                       alpha = 1, nfolds = 10, type.measure = "deviance")

p_lasso_train <- as.numeric(predict(fit_lasso, X_train, s = "lambda.1se", type = "response"))
p_lasso_test  <- as.numeric(predict(fit_lasso, X_test,  s = "lambda.1se", type = "response"))

coefs_mat <- as.matrix(coef(fit_lasso, s = "lambda.1se"))
n_sel_lasso <- sum(coefs_mat[-1, ] != 0)

cli_alert_success("LASSO: {n_sel_lasso} features selecionadas")

# ==============================================================================
# PASSO 3 — Modelo 2: Random Forest (ranger)
# ==============================================================================

cli_h1("Passo 3: Random Forest")

# Hiperparâmetros conservadores para evitar overfitting
set.seed(42)
fit_rf <- ranger(
  x = X_train,
  y = factor(y_train, levels = c(0, 1)),
  num.trees = 1000,
  mtry = floor(sqrt(n_feat)),       # sqrt(p) default
  min.node.size = 20,               # conservador para n pequeno de Y=1
  max.depth = 8,                    # limitar profundidade
  class.weights = c("0" = 1, "1" = w_pos),
  probability = TRUE,
  importance = "impurity",
  seed = 42
)

p_rf_train <- predict(fit_rf, X_train)$predictions[, "1"]
p_rf_test  <- predict(fit_rf, X_test)$predictions[, "1"]

cli_alert_success("RF: {fit_rf$num.trees} arvores | mtry={fit_rf$mtry} | max.depth=8")

# ==============================================================================
# PASSO 4 — Modelo 3: XGBoost
# ==============================================================================

cli_h1("Passo 4: XGBoost")

dtrain <- xgb.DMatrix(data = X_train, label = y_train)
dtest  <- xgb.DMatrix(data = X_test,  label = y_test)

# Hiperparâmetros conservadores (XGB overfitou antes com defaults)
xgb_params <- list(
  objective = "binary:logistic",
  eval_metric = "auc",
  eta = 0.05,                # learning rate baixo
  max_depth = 4,             # raso
  min_child_weight = 20,     # conservador
  subsample = 0.8,
  colsample_bytree = 0.7,
  scale_pos_weight = w_pos,
  lambda = 1,                # L2 regularization
  alpha = 0.1                # L1 regularization
)

# Operador null-coalescing (caso não disponível)
`%||%` <- function(a, b) if (!is.null(a) && length(a) > 0 && !is.na(a[1])) a else b

set.seed(42)
xgb_cv <- xgb.cv(
  params = xgb_params,
  data = dtrain,
  nrounds = 2000,
  nfold = 5,
  early_stopping_rounds = 50,
  verbose = 0
)

# Compatibilidade com diferentes versões do xgboost
best_nrounds <- xgb_cv$best_iteration %||%
  xgb_cv$best_iter %||%
  xgb_cv$best_ntreelimit %||%
  which.max(xgb_cv$evaluation_log$test_auc_mean)

if (is.null(best_nrounds) || length(best_nrounds) == 0 || is.na(best_nrounds)) {
  # Fallback: usar evaluation_log
  eval_log <- xgb_cv$evaluation_log
  if (!is.null(eval_log) && "test_auc_mean" %in% names(eval_log)) {
    best_nrounds <- which.max(eval_log$test_auc_mean)
  } else {
    best_nrounds <- 200L  # fallback conservador
    cli_alert_warning("Nao foi possivel extrair best_iteration — usando {best_nrounds} rounds")
  }
}

cli_alert_info("XGBoost CV: best_nrounds = {best_nrounds}")

set.seed(42)
fit_xgb <- xgb.train(
  params = xgb_params,
  data = dtrain,
  nrounds = best_nrounds,
  evals = list(train = dtrain, test = dtest),
  verbose = 0
)

p_xgb_train <- predict(fit_xgb, dtrain)
p_xgb_test  <- predict(fit_xgb, dtest)

cli_alert_success("XGBoost: {best_nrounds} rounds | max_depth=4 | eta=0.05")

# ==============================================================================
# PASSO 5 — Comparação dos 3 modelos
# ==============================================================================

cli_h1("Passo 5: Comparacao")

calc_metrics <- function(y_true, p_pred, model_name) {
  # AUC
  roc_obj <- pROC::roc(y_true, p_pred, quiet = TRUE)
  auc_val <- as.numeric(pROC::auc(roc_obj))
  
  # AUC CI (DeLong)
  ci_obj <- tryCatch(pROC::ci.auc(roc_obj, method = "delong"),
                     error = function(e) c(NA, auc_val, NA))
  
  # Optimal threshold (Youden)
  coords <- pROC::coords(roc_obj, "best", ret = c("threshold", "sensitivity",
                                                  "specificity", "precision",
                                                  "recall"),
                         best.method = "youden")
  
  # F1 no threshold ótimo
  if (is.data.frame(coords)) coords <- as.list(coords[1, ])
  thr <- coords$threshold
  pred_bin <- as.integer(p_pred >= thr)
  tp <- sum(pred_bin == 1 & y_true == 1)
  fp <- sum(pred_bin == 1 & y_true == 0)
  fn <- sum(pred_bin == 0 & y_true == 1)
  prec <- ifelse(tp + fp > 0, tp / (tp + fp), 0)
  rec  <- ifelse(tp + fn > 0, tp / (tp + fn), 0)
  f1   <- ifelse(prec + rec > 0, 2 * prec * rec / (prec + rec), 0)
  spec <- coords$specificity
  
  # Brier score
  brier <- mean((p_pred - y_true)^2)
  
  data.table(
    model = model_name,
    auc = round(auc_val, 3),
    auc_ci_low = round(as.numeric(ci_obj[1]), 3),
    auc_ci_high = round(as.numeric(ci_obj[3]), 3),
    threshold = round(thr, 4),
    sensitivity = round(rec, 3),
    specificity = round(spec, 3),
    precision = round(prec, 3),
    f1 = round(f1, 3),
    brier = round(brier, 5)
  )
}

# Métricas no teste
m_lasso <- calc_metrics(y_test, p_lasso_test, "LASSO")
m_rf    <- calc_metrics(y_test, p_rf_test,    "Random Forest")
m_xgb   <- calc_metrics(y_test, p_xgb_test,  "XGBoost")

# Métricas no treino (para gap)
auc_lasso_train <- as.numeric(pROC::auc(pROC::roc(y_train, p_lasso_train, quiet = TRUE)))
auc_rf_train    <- as.numeric(pROC::auc(pROC::roc(y_train, p_rf_train, quiet = TRUE)))
auc_xgb_train   <- as.numeric(pROC::auc(pROC::roc(y_train, p_xgb_train, quiet = TRUE)))

comparison <- rbindlist(list(m_lasso, m_rf, m_xgb))
comparison[, auc_train := round(c(auc_lasso_train, auc_rf_train, auc_xgb_train), 3)]
comparison[, gap := round(auc_train - auc, 3)]
comparison[, n_features := c(n_sel_lasso, n_feat, n_feat)]

cli_h2("Comparacao — Teste")
print(comparison[, .(model, auc, auc_ci_low, auc_ci_high, auc_train, gap,
                     sensitivity, specificity, precision, f1, brier)])

# Melhor modelo (maior AUC no teste com gap < 0.10)
valid_models <- comparison[gap < 0.10]
if (nrow(valid_models) > 0) {
  best_model_name <- valid_models[which.max(auc), model]
} else {
  best_model_name <- "LASSO"  # fallback conservador
}
cli_alert_success("Melhor modelo: {best_model_name}")

# ==============================================================================
# PASSO 6 — SHAP Values
# ==============================================================================

cli_h1("Passo 6: SHAP Values")

# SHAP para XGBoost (nativo) — sempre calcular para o manuscrito
cli_alert("Calculando SHAP values (XGBoost)...")

# Usar amostra do teste para SHAP (mais rápido)
shap_sample_idx <- sample(nrow(X_test), min(nrow(X_test), 2000))
X_shap <- X_test[shap_sample_idx, ]

sv <- shapviz(fit_xgb, X_pred = X_shap, X = X_shap)

cli_alert_success("SHAP calculado para {nrow(X_shap)} obs")

# Top 15 features por SHAP importance
shap_imp <- data.table(
  feature = colnames(sv$S),
  mean_abs_shap = colMeans(abs(sv$S))
)
setorder(shap_imp, -mean_abs_shap)
shap_imp[, rank := .I]

cli_h2("Top 15 features (SHAP)")
print(head(shap_imp, 15))

# SHAP para RF (via ranger's impurity importance como proxy)
rf_imp <- data.table(
  feature = names(fit_rf$variable.importance),
  importance = fit_rf$variable.importance
)
setorder(rf_imp, -importance)
rf_imp[, rank := .I]

# LASSO coeficientes como "importance"
coefs_dt <- data.table(
  feature = rownames(coefs_mat)[-1],
  coef = as.numeric(coefs_mat[-1, ])
)
coefs_dt[, importance := abs(coef)]
setorder(coefs_dt, -importance)
coefs_dt <- coefs_dt[coef != 0]
coefs_dt[, rank := .I]

# Tabela unificada de feature importance
fi_merged <- merge(
  shap_imp[, .(feature, shap_rank = rank, shap_value = round(mean_abs_shap, 5))],
  rf_imp[, .(feature, rf_rank = rank, rf_importance = round(importance, 2))],
  by = "feature", all = TRUE
)
fi_merged <- merge(
  fi_merged,
  coefs_dt[, .(feature, lasso_rank = rank, lasso_coef = round(coef, 6))],
  by = "feature", all = TRUE
)
fi_merged[, best_rank := pmin(shap_rank, rf_rank, lasso_rank, na.rm = TRUE)]
setorder(fi_merged, best_rank)

cli_h2("Feature Importance (Top 20 — todos os modelos)")
print(head(fi_merged, 20))

# ==============================================================================
# PASSO 7 — Backtest Hapvida (score temporal)
# ==============================================================================

cli_h1("Passo 7: Backtest Hapvida")

hapvida_reg <- "368253"
hapv_data <- ews_model[REG_ANS == hapvida_reg]

if (nrow(hapv_data) == 0) {
  cli_alert_warning("Hapvida nao encontrada no dataset")
} else {
  hapv_tris <- sort(unique(hapv_data$ano_tri))
  cli_alert_info("Hapvida: {length(hapv_tris)} trimestres disponiveis ({min(hapv_tris)} a {max(hapv_tris)})")
  
  # Para cada trimestre, treinar modelo com dados anteriores e predizer Hapvida
  backtest_results <- list()
  train_tris_all <- sort(unique(ews_model$ano_tri))
  
  min_train_tris <- 8L  # mínimo 2 anos de treino
  
  for (i in (min_train_tris + 1):length(train_tris_all)) {
    current_tri <- train_tris_all[i]
    
    # Hapvida tem dados neste trimestre?
    hapv_row <- hapv_data[ano_tri == current_tri]
    if (nrow(hapv_row) == 0) next
    
    # Treinar com tudo antes deste trimestre
    bt_train <- ews_model[ano_tri < current_tri]
    if (sum(bt_train$y_stress) < 10) next
    
    X_bt <- as.matrix(bt_train[, ..all_features])
    y_bt <- bt_train$y_stress
    X_hapv <- as.matrix(hapv_row[, ..all_features])
    
    tryCatch({
      # LASSO
      fit_bt_lasso <- cv.glmnet(X_bt, y_bt, family = "binomial",
                                alpha = 1, nfolds = 5, type.measure = "deviance")
      p_lasso <- as.numeric(predict(fit_bt_lasso, X_hapv, s = "lambda.1se", type = "response"))
      
      # XGBoost (rápido, poucos rounds)
      dbt <- xgb.DMatrix(data = X_bt, label = y_bt)
      w_bt <- (nrow(bt_train) - sum(y_bt)) / sum(y_bt)
      xgb_p <- xgb_params
      xgb_p$scale_pos_weight <- w_bt
      
      fit_bt_xgb <- xgb.train(params = xgb_p, data = dbt,
                              nrounds = min(best_nrounds, 200), verbose = 0)
      p_xgb <- predict(fit_bt_xgb, xgb.DMatrix(data = X_hapv))
      
      # Percentil relativo (entre todas as operadoras do trimestre)
      all_tri <- ews_model[ano_tri == current_tri]
      X_all <- as.matrix(all_tri[, ..all_features])
      p_all_lasso <- as.numeric(predict(fit_bt_lasso, X_all, s = "lambda.1se", type = "response"))
      pct_rank <- round(mean(p_all_lasso <= p_lasso) * 100, 1)
      
      backtest_results[[length(backtest_results) + 1]] <- data.table(
        ano_tri = current_tri,
        p_lasso = round(p_lasso, 5),
        p_xgb = round(p_xgb, 5),
        percentil = pct_rank,
        n_operadoras = nrow(all_tri),
        sinistralidade = round(hapv_row$sinistralidade, 4),
        indice_combinado = round(hapv_row$indice_combinado, 4),
        margem_operacional = round(hapv_row$margem_operacional, 4),
        y_stress = hapv_row$y_stress
      )
      
      cli_alert("  {current_tri}: LASSO={round(p_lasso,4)} | XGB={round(p_xgb,4)} | percentil={pct_rank}%")
      
    }, error = function(e) {
      cli_alert_warning("  {current_tri}: erro — {e$message}")
    })
  }
  
  backtest_dt <- rbindlist(backtest_results)
  cli_h2("Backtest Hapvida")
  print(backtest_dt)
}

# ==============================================================================
# PASSO 8 — ROC Curves comparativas
# ==============================================================================

cli_h1("Passo 8: ROC Curves")

roc_lasso <- pROC::roc(y_test, p_lasso_test, quiet = TRUE)
roc_rf    <- pROC::roc(y_test, p_rf_test, quiet = TRUE)
roc_xgb   <- pROC::roc(y_test, p_xgb_test, quiet = TRUE)

# DeLong test: LASSO vs XGBoost
delong_lasso_xgb <- tryCatch(
  pROC::roc.test(roc_lasso, roc_xgb, method = "delong"),
  error = function(e) list(p.value = NA)
)
cli_alert_info("DeLong LASSO vs XGB: p={round(delong_lasso_xgb$p.value, 4)}")

# DeLong test: LASSO vs RF
delong_lasso_rf <- tryCatch(
  pROC::roc.test(roc_lasso, roc_rf, method = "delong"),
  error = function(e) list(p.value = NA)
)
cli_alert_info("DeLong LASSO vs RF: p={round(delong_lasso_rf$p.value, 4)}")

# ==============================================================================
# PASSO 9 — Salvar outputs para manuscrito
# ==============================================================================

cli_h1("Passo 9: Salvar outputs")

out_dir <- fs::path(PROJECT_ROOT, "outputs")
fs::dir_create(out_dir)

# 9a. Tabela comparativa
fwrite(comparison, fs::path(out_dir, "manuscript_model_comparison.csv"))
cli_alert_success("Salvo: manuscript_model_comparison.csv")

# 9b. Feature importance
fwrite(fi_merged, fs::path(out_dir, "manuscript_feature_importance.csv"))
cli_alert_success("Salvo: manuscript_feature_importance.csv")

# 9c. SHAP top features
fwrite(shap_imp, fs::path(out_dir, "manuscript_shap_importance.csv"))
cli_alert_success("Salvo: manuscript_shap_importance.csv")

# 9d. Backtest Hapvida
if (exists("backtest_dt")) {
  fwrite(backtest_dt, fs::path(out_dir, "manuscript_hapvida_backtest.csv"))
  cli_alert_success("Salvo: manuscript_hapvida_backtest.csv")
}

# 9e. LASSO coeficientes
coefs_export <- data.table(
  feature = rownames(coefs_mat),
  coefficient = as.numeric(coefs_mat),
  OR = round(exp(as.numeric(coefs_mat)), 4)
)[coefficient != 0][order(-abs(coefficient))]
fwrite(coefs_export, fs::path(out_dir, "manuscript_lasso_coefs.csv"))
cli_alert_success("Salvo: manuscript_lasso_coefs.csv")

# 9f. DeLong tests
delong_dt <- data.table(
  comparison = c("LASSO vs XGBoost", "LASSO vs RF"),
  p_value = round(c(delong_lasso_xgb$p.value, delong_lasso_rf$p.value), 4)
)
fwrite(delong_dt, fs::path(out_dir, "manuscript_delong_tests.csv"))
cli_alert_success("Salvo: manuscript_delong_tests.csv")

# ==============================================================================
# PASSO 10 — Gráficos publication-quality (300 dpi)
# ==============================================================================

cli_h1("Passo 10: Graficos (300 dpi)")

# ----- FIGURA 1: ROC Curves comparativas -------------------------------------
tryCatch({
  png(fs::path(out_dir, "manuscript_fig1_roc.png"),
      width = 2400, height = 2000, res = 300)
  
  par(mar = c(4.5, 4.5, 2, 1), family = "sans")
  
  plot(1 - roc_lasso$specificities, roc_lasso$sensitivities,
       type = "l", lwd = 2.5, col = "#2166AC",
       xlab = "1 - Specificity (False Positive Rate)",
       ylab = "Sensitivity (True Positive Rate)",
       main = "",
       cex.lab = 1.1, cex.axis = 0.9)
  
  lines(1 - roc_rf$specificities, roc_rf$sensitivities,
        lwd = 2.5, col = "#B2182B", lty = 2)
  lines(1 - roc_xgb$specificities, roc_xgb$sensitivities,
        lwd = 2.5, col = "#1B7837", lty = 3)
  
  abline(0, 1, lty = 1, col = "gray60", lwd = 0.8)
  
  legend("bottomright",
         legend = c(
           sprintf("LASSO (AUC = %.3f)", m_lasso$auc),
           sprintf("Random Forest (AUC = %.3f)", m_rf$auc),
           sprintf("XGBoost (AUC = %.3f)", m_xgb$auc)
         ),
         col = c("#2166AC", "#B2182B", "#1B7837"),
         lty = c(1, 2, 3), lwd = 2.5, cex = 0.85,
         bg = "white", box.lwd = 0.5)
  
  dev.off()
  cli_alert_success("Salvo: manuscript_fig1_roc.png")
}, error = function(e) cli_alert_warning("Erro fig1: {e$message}"))

# ----- FIGURA 2: SHAP Beeswarm (top 15) --------------------------------------
tryCatch({
  png(fs::path(out_dir, "manuscript_fig2_shap.png"),
      width = 2800, height = 2200, res = 300)
  
  sv_plot <- sv_importance(sv, kind = "beeswarm", max_display = 15L,
                           show_numbers = TRUE)
  print(sv_plot)
  
  dev.off()
  cli_alert_success("Salvo: manuscript_fig2_shap.png")
}, error = function(e) {
  cli_alert_warning("Erro fig2 beeswarm: {e$message}. Tentando barplot...")
  tryCatch({
    png(fs::path(out_dir, "manuscript_fig2_shap.png"),
        width = 2800, height = 2200, res = 300)
    
    sv_plot <- sv_importance(sv, kind = "bar", max_display = 15L,
                             show_numbers = TRUE)
    print(sv_plot)
    
    dev.off()
    cli_alert_success("Salvo: manuscript_fig2_shap.png (barplot)")
  }, error = function(e2) cli_alert_warning("Erro fig2: {e2$message}"))
})

# ----- FIGURA 3: Backtest Hapvida temporal ------------------------------------
if (exists("backtest_dt") && nrow(backtest_dt) > 0) {
  tryCatch({
    png(fs::path(out_dir, "manuscript_fig3_hapvida.png"),
        width = 3000, height = 1800, res = 300)
    
    par(mar = c(5, 4.5, 2, 4.5), family = "sans")
    
    # Eixo Y1: risk score
    x_idx <- seq_len(nrow(backtest_dt))
    ylim1 <- c(0, max(c(backtest_dt$p_lasso, backtest_dt$p_xgb), na.rm = TRUE) * 1.3)
    
    plot(x_idx, backtest_dt$p_lasso,
         type = "b", pch = 19, cex = 0.9, lwd = 2, col = "#2166AC",
         xlab = "", ylab = "Risk Score (P[distress])",
         xaxt = "n", ylim = ylim1,
         cex.lab = 1.0, cex.axis = 0.85)
    
    lines(x_idx, backtest_dt$p_xgb,
          type = "b", pch = 17, cex = 0.9, lwd = 2, col = "#1B7837", lty = 2)
    
    # Eixo X
    axis(1, at = x_idx, labels = backtest_dt$ano_tri,
         las = 2, cex.axis = 0.7)
    
    # Eixo Y2: sinistralidade
    par(new = TRUE)
    plot(x_idx, backtest_dt$sinistralidade,
         type = "l", lwd = 1.5, col = "#B2182B", lty = 3,
         axes = FALSE, xlab = "", ylab = "",
         ylim = c(0, max(backtest_dt$sinistralidade, na.rm = TRUE) * 1.2))
    axis(4, col = "#B2182B", col.axis = "#B2182B", cex.axis = 0.85)
    mtext("Loss Ratio (Sinistralidade)", side = 4, line = 3, col = "#B2182B", cex = 0.9)
    
    # Marcar evento Hapvida (nov/2025 → Q4/2025)
    hapv_event_idx <- which(backtest_dt$ano_tri == "2025Q4")
    if (length(hapv_event_idx) > 0) {
      abline(v = hapv_event_idx, lty = 2, col = "gray40", lwd = 1.5)
      text(hapv_event_idx, ylim1[2] * 0.95, "Market\nEvent", cex = 0.7, col = "gray40")
    }
    
    legend("topleft",
           legend = c("LASSO Score", "XGBoost Score", "Loss Ratio"),
           col = c("#2166AC", "#1B7837", "#B2182B"),
           lty = c(1, 2, 3), pch = c(19, 17, NA), lwd = 2,
           cex = 0.75, bg = "white")
    
    dev.off()
    cli_alert_success("Salvo: manuscript_fig3_hapvida.png")
  }, error = function(e) cli_alert_warning("Erro fig3: {e$message}"))
}

# ----- FIGURA 4: Feature Importance (3 modelos lado a lado) -------------------
tryCatch({
  png(fs::path(out_dir, "manuscript_fig4_importance.png"),
      width = 3200, height = 2000, res = 300)
  
  # Top 15 features pelo SHAP rank
  top15 <- head(shap_imp, 15)$feature
  
  par(mfrow = c(1, 3), mar = c(4, 12, 3, 1), family = "sans")
  
  # LASSO (coeficientes absolutos)
  lasso_top <- coefs_dt[feature %in% top15][order(importance)]
  if (nrow(lasso_top) > 0) {
    barplot(lasso_top$importance, names.arg = lasso_top$feature,
            horiz = TRUE, las = 1, col = "#2166AC",
            main = "LASSO\n(|coefficient|)", cex.names = 0.7, cex.main = 0.9)
  } else {
    plot.new(); title("LASSO: no features in top 15")
  }
  
  # RF (impurity importance)
  rf_top <- rf_imp[feature %in% top15][order(importance)]
  barplot(rf_top$importance, names.arg = rf_top$feature,
          horiz = TRUE, las = 1, col = "#B2182B",
          main = "Random Forest\n(Impurity)", cex.names = 0.7, cex.main = 0.9)
  
  # XGBoost (SHAP)
  shap_top <- shap_imp[feature %in% top15][order(mean_abs_shap)]
  barplot(shap_top$mean_abs_shap, names.arg = shap_top$feature,
          horiz = TRUE, las = 1, col = "#1B7837",
          main = "XGBoost\n(mean |SHAP|)", cex.names = 0.7, cex.main = 0.9)
  
  dev.off()
  cli_alert_success("Salvo: manuscript_fig4_importance.png")
}, error = function(e) cli_alert_warning("Erro fig4: {e$message}"))

# ==============================================================================
# RESUMO FINAL
# ==============================================================================

cat("\n")
cat("  ══════════════════════════════════════════════════════════════════\n")
cat("  MANUSCRITO RAE — Resultados Completos\n")
cat("  ══════════════════════════════════════════════════════════════════\n")
cat("\n")
cat("  COMPARACAO DE MODELOS (teste temporal 2024Q1+):\n")
for (i in seq_len(nrow(comparison))) {
  cat(sprintf("    %-15s  AUC=%.3f [%.3f-%.3f]  gap=%.3f  F1=%.3f  Sens=%.3f  Spec=%.3f\n",
              comparison$model[i], comparison$auc[i],
              comparison$auc_ci_low[i], comparison$auc_ci_high[i],
              comparison$gap[i], comparison$f1[i],
              comparison$sensitivity[i], comparison$specificity[i]))
}
cat(sprintf("\n  DeLong: LASSO vs XGB p=%.4f | LASSO vs RF p=%.4f\n",
            delong_lasso_xgb$p.value, delong_lasso_rf$p.value))
cat(sprintf("  Melhor modelo: %s\n", best_model_name))

cat("\n  TOP 10 FEATURES (SHAP):\n")
for (i in 1:min(10, nrow(shap_imp))) {
  cat(sprintf("    %2d. %-35s  SHAP=%.5f\n",
              i, shap_imp$feature[i], shap_imp$mean_abs_shap[i]))
}

if (exists("backtest_dt")) {
  cat("\n  HAPVIDA BACKTEST:\n")
  cat(sprintf("    Score range (LASSO): %.4f — %.4f\n",
              min(backtest_dt$p_lasso), max(backtest_dt$p_lasso)))
  cat(sprintf("    Percentil range:     %.1f%% — %.1f%%\n",
              min(backtest_dt$percentil), max(backtest_dt$percentil)))
  last_hapv <- backtest_dt[.N]
  cat(sprintf("    Ultimo tri (%s):     score=%.4f | percentil=%.1f%%\n",
              last_hapv$ano_tri, last_hapv$p_lasso, last_hapv$percentil))
}

cat("\n  ARQUIVOS GERADOS:\n")
outputs_list <- c("manuscript_model_comparison.csv",
                  "manuscript_feature_importance.csv",
                  "manuscript_shap_importance.csv",
                  "manuscript_hapvida_backtest.csv",
                  "manuscript_lasso_coefs.csv",
                  "manuscript_delong_tests.csv",
                  "manuscript_fig1_roc.png",
                  "manuscript_fig2_shap.png",
                  "manuscript_fig3_hapvida.png",
                  "manuscript_fig4_importance.png")
for (f in outputs_list) {
  exists_flag <- ifelse(fs::file_exists(fs::path(out_dir, f)), "OK", "—")
  cat(sprintf("    [%s] %s\n", exists_flag, f))
}

cat("  ══════════════════════════════════════════════════════════════════\n\n")