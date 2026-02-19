# ==============================================================================
# 06_manuscript_figures.R — Publication-quality figures for RAE manuscript
# Project: EWS for Brazilian Health Plan Operators
#
# RAE (FGV) FIGURE NORMS:
#   - Placed AFTER References (body text: "Insert Figure N here")
#   - Label: "Figure N." + descriptive title
#   - Mandatory: "Source:" line below each figure
#   - Count toward 8,000-word limit
#   - Font: Times New Roman (serif)
#   - Types accepted: graphs, diagrams, maps
#   - Must be readable in grayscale
#
# PREREQS: Run 05_model_comparison.R first (generates manuscript_*.csv)
# INPUT:   data/processed/ews_dataset_fe.parquet + outputs/manuscript_*.csv
# OUTPUT:  outputs/figures/fig1_roc.{tiff,png} ... fig5_coefs.{tiff,png}
#
# EXECUTION:
#   cd "/Users/guilherme/Documentos/Projeto Saúde das Operadoras"
#   Rscript scripts/06_manuscript_figures.R
# ==============================================================================

source("00_setup.R")

library(arrow)
library(data.table)
library(ggplot2)
library(glmnet)
library(ranger)
library(xgboost)
library(pROC)
library(scales)

cli_h1("11 — Publication figures for RAE manuscript")

# ==============================================================================
# GLOBAL STYLE SETTINGS
# ==============================================================================

fig_dir <- fs::path(PROJECT_ROOT, "outputs", "figures")
fs::dir_create(fig_dir)

FIG_DPI <- 300

# RAE theme: Times New Roman (serif), clean, grayscale-safe
theme_rae <- theme_bw(base_size = 11, base_family = "serif") +
  theme(
    plot.title       = element_blank(),
    plot.subtitle    = element_blank(),
    plot.caption     = element_text(size = 8, hjust = 0, face = "italic",
                                    margin = margin(t = 10)),
    axis.title       = element_text(size = 10),
    axis.text        = element_text(size = 9),
    legend.title     = element_text(size = 9, face = "bold"),
    legend.text      = element_text(size = 8.5),
    legend.position  = "bottom",
    legend.background = element_rect(fill = "white", color = "gray70",
                                     linewidth = 0.3),
    legend.key.width  = unit(1.2, "cm"),
    panel.grid.minor  = element_blank(),
    panel.border      = element_rect(color = "black", linewidth = 0.5),
    strip.background  = element_rect(fill = "gray92"),
    strip.text        = element_text(size = 9, face = "bold")
  )

# Feature name dictionary: technical -> readable English
feat_label <- c(
  liquidez_corrente            = "Current ratio",
  receita_fin_sobre_contraprest = "Financial revenue / premiums",
  d_patrimonio_liquido_4q      = "Equity change (4Q)",
  pl_sobre_receita             = "Equity / revenue",
  d_contraprestacoes_1q        = "Premium change (QoQ)",
  indice_combinado_ampliado    = "Extended combined ratio",
  liquidez_corrente_min4       = "Current ratio (4Q min)",
  sinistralidade_min4          = "Loss ratio (4Q min)",
  pct_patrimonio_liquido_4q    = "Equity pct. change (4Q)",
  taxa_admin                   = "Administrative expense ratio",
  d_patrimonio_liquido_1q      = "Equity change (QoQ)",
  d_eventos_sinistros_1q       = "Claims change (QoQ)",
  alavancagem_max4             = "Leverage (4Q max)",
  alavancagem_sd4              = "Leverage volatility (4Q SD)",
  sinistralidade_max4          = "Loss ratio (4Q max)",
  alavancagem                  = "Leverage",
  sinistralidade               = "Loss ratio",
  indice_combinado             = "Combined ratio",
  margem_operacional           = "Operating margin",
  pl_sobre_receita_min4        = "Equity / revenue (4Q min)",
  d_desp_administrativas_1q    = "Admin. expense change (QoQ)",
  d_receitas_financeiras_1q    = "Financial revenue change (QoQ)",
  taxa_admin_max4              = "Admin. expense ratio (4Q max)",
  desp_fin_sobre_receita       = "Financial expense / revenue",
  margem_operacional_min4      = "Operating margin (4Q min)",
  indice_combinado_max4        = "Combined ratio (4Q max)",
  indice_combinado_sd4         = "Combined ratio volatility (4Q SD)",
  sinistralidade_sd4           = "Loss ratio volatility (4Q SD)",
  d_ativo_total_1q             = "Total assets change (QoQ)",
  d_passivo_circulante_1q      = "Current liabilities change (QoQ)",
  indice_combinado_slope4      = "Combined ratio trend (4Q slope)",
  pct_indice_combinado_4q      = "Combined ratio pct. change (4Q)",
  d_indice_combinado_1q        = "Combined ratio change (QoQ)",
  alavancagem_min4             = "Leverage (4Q min)",
  alavancagem_range4           = "Leverage range (4Q)",
  d_margem_operacional_1q      = "Operating margin change (QoQ)",
  margem_operacional_slope4    = "Operating margin trend (4Q slope)",
  d_sinistralidade_1q          = "Loss ratio change (QoQ)",
  pct_sinistralidade_4q        = "Loss ratio pct. change (4Q)",
  sinistralidade_slope4        = "Loss ratio trend (4Q slope)",
  liquidez_corrente_max4       = "Current ratio (4Q max)",
  liquidez_corrente_sd4        = "Current ratio volatility (4Q SD)",
  pl_sobre_receita_max4        = "Equity / revenue (4Q max)",
  pl_sobre_receita_sd4         = "Equity / revenue volatility (4Q SD)",
  margem_operacional_max4      = "Operating margin (4Q max)",
  margem_operacional_sd4       = "Operating margin volatility (4Q SD)",
  d_alavancagem_1q             = "Leverage change (QoQ)",
  pct_alavancagem_4q           = "Leverage pct. change (4Q)",
  alavancagem_slope4           = "Leverage trend (4Q slope)"
)

label_feature <- function(x) {
  ifelse(x %in% names(feat_label), feat_label[x], gsub("_", " ", x))
}

# Save helper: TIFF (journal) + PNG (preview/Word)
save_fig <- function(p, name, w = 17, h = 12) {
  ggsave(fs::path(fig_dir, paste0(name, ".tiff")), plot = p,
         width = w, height = h, units = "cm", dpi = FIG_DPI,
         compression = "lzw", bg = "white")
  ggsave(fs::path(fig_dir, paste0(name, ".png")), plot = p,
         width = w, height = h, units = "cm", dpi = FIG_DPI,
         bg = "white")
  cli_alert_success("{name}: TIFF + PNG saved ({w} x {h} cm, {FIG_DPI} dpi)")
}

# ==============================================================================
# LOAD DATA
# ==============================================================================

cli_h1("Load data")

out_dir <- fs::path(PROJECT_ROOT, "outputs")

comparison  <- fread(fs::path(out_dir, "manuscript_model_comparison.csv"))
shap_imp    <- fread(fs::path(out_dir, "manuscript_shap_importance.csv"))
fi_merged   <- fread(fs::path(out_dir, "manuscript_feature_importance.csv"))
backtest    <- fread(fs::path(out_dir, "manuscript_hapvida_backtest.csv"))
lasso_coefs <- fread(fs::path(out_dir, "manuscript_lasso_coefs.csv"))

cli_alert_success("CSVs loaded OK")

# Dataset for ROC curves
ews <- as.data.table(arrow::read_parquet(
  fs::path(PATHS$processed, "ews_dataset_fe.parquet")
))
cli_alert_success("Dataset: {scales::comma(nrow(ews))} obs")

# ==============================================================================
# REBUILD MODELS (needed only for ROC curves — same code as script 10)
# ==============================================================================

cli_h1("Rebuild models for ROC")

cols_id <- c("REG_ANS", "ano", "tri", "ano_tri", "y_stress", "dist_evento")
cols_exclude <- c(cols_id,
                  "contraprestacoes", "outras_receitas_oper", "receitas_financeiras",
                  "eventos_sinistros", "desp_comercializacao", "desp_financeiras",
                  "desp_administrativas", "ativo_total", "ativo_circulante",
                  "passivo_pl_total", "passivo_circulante", "passivo_nao_circulante",
                  "patrimonio_liquido")

all_features <- setdiff(names(ews), cols_exclude)
all_features <- all_features[sapply(ews[, ..all_features], is.numeric)]
all_features <- all_features[!grepl("prud|Nome|Modalidade|nome|modal", all_features)]

ews_model <- ews[!is.na(y_stress)]
core_features <- intersect(
  c("sinistralidade", "indice_combinado", "liquidez_corrente",
    "alavancagem", "taxa_admin"),
  all_features
)
ews_model <- ews_model[complete.cases(ews_model[, ..core_features])]

# Winsorize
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

# Impute NAs
for (f in all_features) {
  if (f %in% names(ews_model)) {
    n_na <- sum(is.na(ews_model[[f]]))
    if (n_na > 0) ews_model[is.na(get(f)), (f) := 0]
  }
}

# Temporal split (identical to script 10)
cutoff  <- "2023Q3"
train   <- ews_model[ano_tri <= cutoff]
test    <- ews_model[ano_tri >  cutoff]
y_train <- train$y_stress
y_test  <- test$y_stress
X_train <- as.matrix(train[, ..all_features])
X_test  <- as.matrix(test[, ..all_features])
w_pos   <- (nrow(train) - sum(y_train)) / sum(y_train)

cli_alert_info("Train: {scales::comma(nrow(train))} | Test: {scales::comma(nrow(test))}")
cli_alert_info("Features: {length(all_features)} | Class weight: {round(w_pos, 1)}")

# --- LASSO ---
set.seed(42)
fit_lasso <- cv.glmnet(X_train, y_train, family = "binomial",
                       alpha = 1, nfolds = 10, type.measure = "deviance")
p_lasso   <- as.numeric(predict(fit_lasso, X_test, s = "lambda.1se",
                                type = "response"))
cli_alert_success("LASSO fitted")

# --- Random Forest ---
set.seed(42)
fit_rf <- ranger(x = X_train,
                 y = factor(y_train, levels = c(0, 1)),
                 num.trees = 1000, mtry = floor(sqrt(length(all_features))),
                 min.node.size = 20, max.depth = 8,
                 class.weights = c("0" = 1, "1" = w_pos),
                 probability = TRUE, seed = 42)
p_rf   <- predict(fit_rf, X_test)$predictions[, "1"]
cli_alert_success("Random Forest fitted")

# --- XGBoost ---
dtrain <- xgb.DMatrix(data = X_train, label = y_train)
dtest  <- xgb.DMatrix(data = X_test,  label = y_test)
xgb_params <- list(objective = "binary:logistic", eval_metric = "auc",
                   eta = 0.05, max_depth = 4, min_child_weight = 20,
                   subsample = 0.8, colsample_bytree = 0.7,
                   scale_pos_weight = w_pos, lambda = 1, alpha = 0.1)

`%||%` <- function(a, b) if (!is.null(a) && length(a) > 0 && !is.na(a[1])) a else b

set.seed(42)
xgb_cv <- xgb.cv(params = xgb_params, data = dtrain, nrounds = 2000,
                 nfold = 5, early_stopping_rounds = 50, verbose = 0)
best_nrounds <- xgb_cv$best_iteration %||%
  which.max(xgb_cv$evaluation_log$test_auc_mean) %||% 200L

set.seed(42)
fit_xgb <- xgb.train(params = xgb_params, data = dtrain,
                     nrounds = best_nrounds, verbose = 0)
p_xgb   <- predict(fit_xgb, dtest)
cli_alert_success("XGBoost fitted ({best_nrounds} rounds)")

# ROC objects
roc_lasso <- pROC::roc(y_test, p_lasso, quiet = TRUE)
roc_rf    <- pROC::roc(y_test, p_rf,    quiet = TRUE)
roc_xgb   <- pROC::roc(y_test, p_xgb,   quiet = TRUE)

auc_l <- round(as.numeric(pROC::auc(roc_lasso)), 3)
auc_r <- round(as.numeric(pROC::auc(roc_rf)),    3)
auc_x <- round(as.numeric(pROC::auc(roc_xgb)),   3)

cli_alert_success("AUC -- LASSO: {auc_l} | RF: {auc_r} | XGB: {auc_x}")


# ============================================================================
# FIGURE 1 — ROC Curves (3 models, temporal test set)
# ============================================================================

cli_h1("Figure 1: ROC Curves")

roc_dt <- rbind(
  data.table(fpr = 1 - roc_lasso$specificities,
             tpr = roc_lasso$sensitivities,
             Model = sprintf("LASSO (AUC = %0.3f)", auc_l)),
  data.table(fpr = 1 - roc_rf$specificities,
             tpr = roc_rf$sensitivities,
             Model = sprintf("Random Forest (AUC = %0.3f)", auc_r)),
  data.table(fpr = 1 - roc_xgb$specificities,
             tpr = roc_xgb$sensitivities,
             Model = sprintf("XGBoost (AUC = %0.3f)", auc_x))
)
roc_dt[, Model := factor(Model, levels = unique(Model))]

fig1 <- ggplot(roc_dt, aes(x = fpr, y = tpr, linetype = Model)) +
  geom_abline(slope = 1, intercept = 0, color = "gray70", linewidth = 0.4) +
  geom_line(linewidth = 0.9) +
  scale_linetype_manual(values = c("solid", "longdash", "dotted")) +
  scale_x_continuous(breaks = seq(0, 1, 0.2), labels = label_number()) +
  scale_y_continuous(breaks = seq(0, 1, 0.2), labels = label_number()) +
  labs(
    x        = "1 \u2013 Specificity (False Positive Rate)",
    y        = "Sensitivity (True Positive Rate)",
    linetype = NULL,
    caption  = paste0(
      "Source: Elaborated by the authors based on ANS/DIOPS data (2018\u20132025).\n",
      "Temporal validation: training \u2264 2023Q3; test \u2265 2024Q1 ",
      "(n = ", scales::comma(nrow(test)), ")."
    )
  ) +
  coord_equal(xlim = c(0, 1), ylim = c(0, 1)) +
  theme_rae +
  theme(
    legend.position   = c(0.65, 0.18),
    legend.key.width  = unit(1.8, "cm"),
    legend.background = element_rect(fill = alpha("white", 0.95),
                                     color = "gray60", linewidth = 0.3)
  )

save_fig(fig1, "fig1_roc", w = 14, h = 14)


# ============================================================================
# FIGURE 2 — SHAP Feature Importance (horizontal bar, top 15)
# ============================================================================

cli_h1("Figure 2: SHAP Importance")

shap15 <- head(copy(shap_imp), 15)
shap15[, label := label_feature(feature)]
shap15[, label := factor(label, levels = rev(label))]

fig2 <- ggplot(shap15, aes(x = mean_abs_shap, y = label)) +
  geom_col(fill = "gray30", width = 0.65) +
  geom_text(aes(label = sprintf("%.3f", mean_abs_shap)),
            hjust = -0.15, size = 2.8, family = "serif") +
  scale_x_continuous(expand = expansion(mult = c(0, 0.22)),
                     name = "Mean |SHAP value|") +
  labs(
    y       = NULL,
    caption = paste0(
      "Source: Elaborated by the authors. SHAP values computed from the XGBoost\n",
      "model on the temporal test set (n = ",
      scales::comma(min(nrow(X_test), 2000)), " observations)."
    )
  ) +
  theme_rae +
  theme(
    panel.grid.major.y = element_blank(),
    axis.text.y        = element_text(size = 8.5)
  )

save_fig(fig2, "fig2_shap", w = 17, h = 13)


# ============================================================================
# FIGURE 3 — Feature Importance Comparison (3 models, dot/bubble plot)
# ============================================================================

cli_h1("Figure 3: Feature Importance Comparison")

fi_top <- head(fi_merged[order(best_rank)], 15)
fi_top[, label := label_feature(feature)]

fi_long <- melt(
  fi_top,
  id.vars       = c("feature", "label"),
  measure.vars  = c("lasso_rank", "rf_rank", "shap_rank"),
  variable.name = "model_var",
  value.name    = "rank"
)

fi_long[, Model := fcase(
  model_var == "lasso_rank", "LASSO",
  model_var == "rf_rank",    "Random Forest",
  model_var == "shap_rank",  "XGBoost (SHAP)"
)]

fi_long[, label := factor(label, levels = rev(fi_top$label))]
fi_long[, Model := factor(Model, levels = c("LASSO", "Random Forest",
                                            "XGBoost (SHAP)"))]

# Bubble size inversely proportional to rank; NA = not selected
fi_long[, bubble := fifelse(is.na(rank), NA_real_, 1 / rank)]
fi_long[, rank_label := fifelse(is.na(rank), "\u2013", as.character(rank))]

fig3 <- ggplot(fi_long, aes(x = Model, y = label)) +
  geom_point(aes(size = bubble), shape = 21, fill = "gray50",
             color = "black", na.rm = TRUE, stroke = 0.4) +
  geom_text(aes(label = rank_label), size = 2.6, family = "serif",
            fontface = "bold") +
  scale_size_continuous(range = c(3, 12), guide = "none") +
  labs(
    x = NULL, y = NULL,
    caption = paste0(
      "Source: Elaborated by the authors. Numbers indicate feature rank ",
      "within each model.\n",
      "\"\u2013\" = feature not selected (LASSO sparsity). ",
      "Bubble size is inversely proportional to rank."
    )
  ) +
  theme_rae +
  theme(
    panel.grid.major = element_line(color = "gray92"),
    axis.text.y      = element_text(size = 8.5),
    axis.text.x      = element_text(size = 9.5, face = "bold"),
    legend.position  = "none"
  )

save_fig(fig3, "fig3_importance", w = 15, h = 15)


# ============================================================================
# FIGURE 4 — Hapvida Temporal Backtest (dual axis: score + loss ratio)
# ============================================================================

cli_h1("Figure 4: Hapvida Backtest")

bt <- copy(backtest)
bt[, idx := .I]

# Identify stress quarters (combined ratio > 0.95)
stress_idx <- bt[indice_combinado > 0.95, idx]

# Reshape scores to long
bt_scores <- melt(
  bt, id.vars = c("ano_tri", "idx"),
  measure.vars = c("p_lasso", "p_xgb"),
  variable.name = "model_var", value.name = "score"
)
bt_scores[, Model := fifelse(model_var == "p_lasso", "LASSO", "XGBoost")]

# Secondary axis transformation
score_max  <- max(c(bt$p_lasso, bt$p_xgb), na.rm = TRUE) * 1.1
sinist_max <- max(bt$sinistralidade, na.rm = TRUE) * 1.05
ratio      <- score_max / sinist_max

# Add loss ratio as a "model" so it enters the legend
bt_loss <- data.table(
  ano_tri = bt$ano_tri, idx = bt$idx,
  score   = bt$sinistralidade * ratio,
  Model   = "Loss ratio"
)
bt_all <- rbind(bt_scores, bt_loss)
bt_all[, Model := factor(Model, levels = c("LASSO", "XGBoost", "Loss ratio"))]

fig4 <- ggplot() +
  # Stress shading (if any)
  {
    if (length(stress_idx) > 0) {
      annotate("rect",
               xmin = min(stress_idx) - 0.4,
               xmax = max(stress_idx) + 0.4,
               ymin = -Inf, ymax = Inf,
               fill = "gray88", alpha = 0.6)
    }
  } +
  # All lines via aes (so legend picks them up)
  geom_line(data = bt_all,
            aes(x = idx, y = score, linetype = Model, color = Model),
            linewidth = 0.7) +
  geom_point(data = bt_scores,
             aes(x = idx, y = score, shape = Model),
             size = 1.8) +
  # Scales
  scale_linetype_manual(values = c("LASSO"      = "solid",
                                   "XGBoost"    = "longdash",
                                   "Loss ratio" = "dotted")) +
  scale_color_manual(values = c("LASSO"      = "black",
                                "XGBoost"    = "black",
                                "Loss ratio" = "gray45")) +
  scale_shape_manual(values = c("LASSO" = 16, "XGBoost" = 17)) +
  guides(color = "none",
         linetype = guide_legend(order = 1),
         shape    = guide_legend(order = 2)) +
  scale_x_continuous(breaks = bt$idx, labels = bt$ano_tri) +
  scale_y_continuous(
    name   = "Risk score P(distress)",
    labels = label_number(accuracy = 0.01),
    limits = c(0, score_max),
    sec.axis = sec_axis(
      ~ . / ratio,
      name   = "Loss ratio",
      labels = label_percent(accuracy = 1)
    )
  ) +
  labs(
    x = "Quarter", linetype = NULL, shape = NULL,
    caption = paste0(
      "Source: Elaborated by the authors. Shaded area: quarters with ",
      "combined ratio > 0.95.\n",
      "Models retrained at each quarter using only prior data ",
      "(expanding window). Loss ratio on right axis."
    )
  ) +
  theme_rae +
  theme(
    axis.text.x        = element_text(angle = 50, hjust = 1, size = 7),
    axis.title.y.right = element_text(color = "gray45"),
    axis.text.y.right  = element_text(color = "gray45"),
    legend.position    = c(0.15, 0.85),
    legend.background  = element_rect(fill = alpha("white", 0.9),
                                      color = "gray60", linewidth = 0.3)
  )

save_fig(fig4, "fig4_hapvida", w = 17, h = 11)


# ============================================================================
# FIGURE 5 — LASSO Coefficients (forest plot, Odds Ratios)
# ============================================================================

cli_h1("Figure 5: LASSO Coefficients")

coefs <- copy(lasso_coefs)
coefs <- coefs[feature != "(Intercept)"]

# Filter features with meaningful effect (|coef| > 0.005, i.e. OR outside ~0.995-1.005)
coefs <- coefs[abs(coefficient) > 0.005]

coefs[, label := label_feature(feature)]

if (!"OR" %in% names(coefs)) coefs[, OR := exp(coefficient)]

coefs[, direction := fifelse(
  coefficient > 0, "Risk factor (+)", "Protective factor (\u2013)"
)]

# Order by |coefficient| (smallest at bottom, largest at top)
coefs[, abs_coef := abs(coefficient)]
setorder(coefs, abs_coef)
coefs[, label := factor(label, levels = label)]

fig5 <- ggplot(coefs, aes(x = OR, y = label)) +
  geom_vline(xintercept = 1, linetype = "dashed", color = "gray60",
             linewidth = 0.4) +
  geom_segment(aes(x = 1, xend = OR, yend = label),
               linewidth = 0.5, color = "gray30") +
  geom_point(aes(shape = direction), size = 3, fill = "gray30") +
  geom_text(aes(label = sprintf("%.2f", OR)),
            hjust = ifelse(coefs$OR >= 1, -0.3, 1.3),
            size = 2.8, family = "serif") +
  scale_shape_manual(values = c("Risk factor (+)" = 16,
                                "Protective factor (\u2013)" = 1)) +
  scale_x_log10(labels = label_number(accuracy = 0.01),
                expand = expansion(mult = c(0.08, 0.12))) +
  labs(
    x     = "Odds Ratio (log scale)",
    y     = NULL,
    shape = NULL,
    caption = paste0(
      "Source: Elaborated by the authors. ",
      "LASSO logistic regression (\u03bb at 1 SE rule).\n",
      "OR > 1 increases distress probability; OR < 1 is protective.\n",
      nrow(coefs), " features with |coefficient| > 0.005 shown ",
      "(selected from ", length(all_features), " candidates)."
    )
  ) +
  theme_rae +
  theme(
    panel.grid.major.y = element_blank(),
    axis.text.y        = element_text(size = 8.5),
    legend.position    = c(0.82, 0.15),
    legend.background  = element_rect(fill = alpha("white", 0.9),
                                      color = "gray60", linewidth = 0.3)
  )

save_fig(fig5, "fig5_coefs", w = 17, h = 12)


# ==============================================================================
# SUMMARY
# ==============================================================================

cat("\n")
cli_rule()
cat("  RAE MANUSCRIPT FIGURES -- Summary\n")
cli_rule()
cat("\n")

figs <- c("fig1_roc", "fig2_shap", "fig3_importance",
          "fig4_hapvida", "fig5_coefs")

fig_titles <- c(
  "ROC curves: LASSO vs Random Forest vs XGBoost",
  "SHAP feature importance (XGBoost, top 15)",
  "Feature importance comparison across three models",
  "Hapvida temporal backtest (expanding window)",
  "LASSO coefficients forest plot (Odds Ratios)"
)

for (i in seq_along(figs)) {
  tiff_ok <- fs::file_exists(fs::path(fig_dir, paste0(figs[i], ".tiff")))
  png_ok  <- fs::file_exists(fs::path(fig_dir, paste0(figs[i], ".png")))
  status  <- ifelse(tiff_ok & png_ok, "OK", "FAIL")
  cat(sprintf("  [%s] Figure %d. %s\n", status, i, fig_titles[i]))
  if (tiff_ok) {
    sz <- round(fs::file_size(fs::path(fig_dir, paste0(figs[i], ".tiff"))) / 1e6, 1)
    cat(sprintf("         %s.tiff (%.1f MB) + .png\n", figs[i], sz))
  }
}

cat("\n  Norms applied:\n")
cat("    - Font: serif (Times New Roman)\n")
cat("    - Resolution: 300 dpi\n")
cat("    - Format: TIFF (LZW) + PNG\n")
cat("    - Grayscale-safe: linetypes + shapes, no color dependency\n")
cat("    - Language: English\n")
cat("    - Source line: present in all figures\n")
cat(sprintf("    - Output: %s\n", fig_dir))
cli_rule()
cat("\n")