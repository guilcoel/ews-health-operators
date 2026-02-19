# ==============================================================================
# 07_fix_fig5_labels.R — Regenera APENAS a Figure 5 com labels em inglês
#
# Problema: alguns feature names no CSV não batem com o dicionário feat_label,
#           causando fallback para gsub("_", " ", x) → português.
#
# Solução:  dicionário expandido + fallback inteligente.
#
# USO:
#   cd "/Users/guilherme/Documentos/Projeto Saúde das Operadoras"
#   Rscript scripts/07_fix_fig5_labels.R
# ==============================================================================

source("00_setup.R")

library(data.table)
library(ggplot2)
library(scales)

cli_h1("Fix Figure 5: LASSO Coefficients (English labels)")

# --- Paths ---
fig_dir <- fs::path(PROJECT_ROOT, "outputs", "figures")
out_dir <- fs::path(PROJECT_ROOT, "outputs")
fs::dir_create(fig_dir)

# --- Load LASSO coefficients ---
coefs <- fread(fs::path(out_dir, "manuscript_lasso_coefs.csv"))
coefs <- coefs[feature != "(Intercept)"]
coefs <- coefs[abs(coefficient) > 0.005]

if (!"OR" %in% names(coefs)) coefs[, OR := exp(coefficient)]

# --- Print raw feature names for diagnosis ---
cli_h2("Feature names in CSV:")
cat(paste0("  '", coefs$feature, "'", collapse = "\n"), "\n\n")

# --- EXPANDED dictionary (covers all known variants) ---
feat_label_full <- c(
  # Base indicators
  sinistralidade                = "Loss ratio",
  indice_combinado              = "Combined ratio",
  indice_combinado_ampliado     = "Extended combined ratio",
  liquidez_corrente             = "Current ratio",
  alavancagem                   = "Leverage",
  taxa_admin                    = "Administrative expense ratio",
  margem_operacional            = "Operating margin",
  pl_sobre_receita              = "Equity / revenue",
  receita_fin_sobre_contraprest = "Financial revenue / premiums",
  desp_fin_sobre_receita        = "Financial expense / revenue",
  
  # Temporal dynamics — combined ratio
  indice_combinado_slope4       = "Combined ratio trend (4Q slope)",
  pct_indice_combinado_4q       = "Combined ratio pct. change (4Q)",
  d_indice_combinado_1q         = "Combined ratio change (QoQ)",
  indice_combinado_max4         = "Combined ratio (4Q max)",
  indice_combinado_min4         = "Combined ratio (4Q min)",
  indice_combinado_sd4          = "Combined ratio volatility (4Q SD)",
  indice_combinado_range4       = "Combined ratio range (4Q)",
  
  # Temporal dynamics — leverage
  alavancagem_min4              = "Leverage (4Q min)",
  alavancagem_max4              = "Leverage (4Q max)",
  alavancagem_range4            = "Leverage range (4Q)",
  alavancagem_sd4               = "Leverage volatility (4Q SD)",
  alavancagem_slope4            = "Leverage trend (4Q slope)",
  d_alavancagem_1q              = "Leverage change (QoQ)",
  pct_alavancagem_4q            = "Leverage pct. change (4Q)",
  
  # Temporal dynamics — operating margin
  d_margem_operacional_1q       = "Operating margin change (QoQ)",
  margem_operacional_slope4     = "Operating margin trend (4Q slope)",
  margem_operacional_max4       = "Operating margin (4Q max)",
  margem_operacional_min4       = "Operating margin (4Q min)",
  margem_operacional_sd4        = "Operating margin volatility (4Q SD)",
  
  # Temporal dynamics — loss ratio
  sinistralidade_max4           = "Loss ratio (4Q max)",
  sinistralidade_min4           = "Loss ratio (4Q min)",
  sinistralidade_sd4            = "Loss ratio volatility (4Q SD)",
  sinistralidade_slope4         = "Loss ratio trend (4Q slope)",
  d_sinistralidade_1q           = "Loss ratio change (QoQ)",
  pct_sinistralidade_4q         = "Loss ratio pct. change (4Q)",
  
  # Temporal dynamics — admin
  taxa_admin_max4               = "Admin. expense ratio (4Q max)",
  taxa_admin_min4               = "Admin. expense ratio (4Q min)",
  d_desp_administrativas_1q     = "Admin. expense change (QoQ)",
  
  # Temporal dynamics — equity
  d_patrimonio_liquido_1q       = "Equity change (QoQ)",
  d_patrimonio_liquido_4q       = "Equity change (4Q)",
  pct_patrimonio_liquido_4q     = "Equity pct. change (4Q)",
  pl_sobre_receita_min4         = "Equity / revenue (4Q min)",
  pl_sobre_receita_max4         = "Equity / revenue (4Q max)",
  
  # Temporal dynamics — liquidity
  liquidez_corrente_min4        = "Current ratio (4Q min)",
  liquidez_corrente_max4        = "Current ratio (4Q max)",
  liquidez_corrente_sd4         = "Current ratio volatility (4Q SD)",
  
  # Other
  d_contraprestacoes_1q         = "Premium change (QoQ)",
  d_eventos_sinistros_1q        = "Claims change (QoQ)",
  d_receitas_financeiras_1q     = "Financial revenue change (QoQ)",
  d_ativo_total_1q              = "Total assets change (QoQ)",
  d_passivo_circulante_1q       = "Current liabilities change (QoQ)",
  flag_sinist_3q_up             = "Loss ratio rising 3Q flag"
)

label_feature <- function(x) {
  out <- character(length(x))
  for (i in seq_along(x)) {
    if (x[i] %in% names(feat_label_full)) {
      out[i] <- feat_label_full[x[i]]
    } else {
      # Fallback: capitalize and clean
      clean <- gsub("_", " ", x[i])
      clean <- gsub("\\b(\\w)", "\\U\\1", clean, perl = TRUE)
      out[i] <- clean
      cli_alert_warning("No translation for: '{x[i]}' -> using '{clean}'")
    }
  }
  out
}

# --- Apply labels ---
coefs[, label := label_feature(feature)]

coefs[, direction := fifelse(
  coefficient > 0, "Risk factor (+)", "Protective factor (\u2013)"
)]

coefs[, abs_coef := abs(coefficient)]
setorder(coefs, abs_coef)
coefs[, label := factor(label, levels = label)]

# --- Print label mapping ---
cli_h2("Label mapping:")
for (i in seq_len(nrow(coefs))) {
  cat(sprintf("  %-35s -> %s\n", coefs$feature[i], as.character(coefs$label[i])))
}

# --- RAE theme ---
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
    panel.border      = element_rect(color = "black", linewidth = 0.5)
  )

# --- Plot ---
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
      "OR > 1 increases distress probability; OR < 1 is protective. ",
      nrow(coefs), " features selected from 77 candidates."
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

# --- Save ---
ggsave(fs::path(fig_dir, "fig5_coefs.tiff"), plot = fig5,
       width = 17, height = 12, units = "cm", dpi = 300,
       compression = "lzw", bg = "white")
ggsave(fs::path(fig_dir, "fig5_coefs.png"), plot = fig5,
       width = 17, height = 12, units = "cm", dpi = 300,
       bg = "white")

cli_alert_success("fig5_coefs: TIFF + PNG saved (17 x 12 cm, 300 dpi)")
cli_rule()