# Machine Learning Early Warning for Financial Distress in Health Plan Operators

[![License: MIT](https://img.shields.io/badge/License-MIT-blue.svg)](LICENSE)
[![R](https://img.shields.io/badge/R-4.4.x-276DC3.svg)](https://www.r-project.org/)
[![Data: Open](https://img.shields.io/badge/Data-Open%20(ANS)-green.svg)](https://dados.gov.br/dados/conjuntos-dados/informacoes-consolidadas-de-beneficiarios)

## Overview

Replication code and processed data for the paper:

> **Machine Learning Early Warning for Financial Distress in Health Plan Operators**
>
> Submitted to *RAE — Revista de Administração de Empresas* (FGV EAESP), 2026.

This study develops and validates the first machine learning–based early warning system (EWS) for financial distress among Brazilian health plan operators, using publicly available regulatory data from the Agência Nacional de Saúde Suplementar (ANS).

## Key Results

| Model | AUC (95% CI) | Generalization Gap |
|-------|-------------|-------------------|
| LASSO | 0.716 (0.646–0.786) | 0.014 |
| Random Forest | **0.847 (0.809–0.885)** | 0.119 |
| XGBoost | 0.802 (0.752–0.853) | 0.197 |

## Repository Structure

```
├── scripts/
│   ├── 00_setup.R                  # Packages and global configuration
│   ├── 01_download_ans.R           # Download raw data from ANS open data portal
│   ├── 02_clean_diops.R            # Clean DIOPS financial statements
│   ├── 02b_deaccumulate.R          # Deaccumulate income statement accounts (quarterly isolation)
│   ├── 02c_clean_sib.R             # Beneficiary data from SIB (ablation analysis)
│   ├── 03_build_target.R           # Target variable Y: distress definition (S3/S4 + special regimes)
│   ├── 04_feature_engineering.R    # 77 candidate features (rolling windows, temporal dynamics)
│   ├── 05_model_comparison.R       # LASSO vs RF vs XGBoost + SHAP + Hapvida backtest
│   ├── 06_manuscript_figures.R     # Publication-quality figures (Figures 1–5)
│   └── 07_fix_fig5_labels.R        # English labels for Figure 5
├── data/
│   └── processed/                  # Processed analytical datasets
├── output/
│   └── figures/                    # Publication-ready figures (300 dpi)
├── README.md
└── LICENSE
```

### Pipeline Execution Order

```
00_setup.R → 01_download_ans.R → 02_clean_diops.R → 02b_deaccumulate.R
     ↓                                                       ↓
02c_clean_sib.R (optional, ablation)              03_build_target.R
                                                          ↓
                                              04_feature_engineering.R
                                                          ↓
                                              05_model_comparison.R
                                                          ↓
                                              06_manuscript_figures.R → 07_fix_fig5_labels.R
```

## Data Sources

All data are publicly available:

- **DIOPS** (quarterly financial statements): [ANS Data Repository](https://dados.gov.br/dados/conjuntos-dados/informacoes-consolidadas-de-beneficiarios) or `ftp://ftp.ans.gov.br`
- **Regulatory events** (special regimes, cancellations): [ANS Open Data](https://www.gov.br/ans/pt-br/acesso-a-informacao/perfil-do-setor/dados-e-indicadores-do-setor)
- **Prudential classifications**: [ANS Institutional Performance](https://www.gov.br/ans/pt-br/acesso-a-informacao/perfil-do-setor/dados-e-indicadores-do-setor)

## Reproducing the Analysis

### Requirements

- R ≥ 4.4.x
- Key packages: `glmnet`, `ranger`, `xgboost`, `pROC`, `SHAPforxgboost`, `tidyverse`, `data.table`

A complete list of dependencies is installed by `00_setup.R`.

### Steps

```bash
# 1. Clone this repository
git clone https://github.com/guilcoel/ews-health-operators.git
cd ews-health-operators

# 2. Run the pipeline in order
Rscript scripts/00_setup.R
Rscript scripts/01_download_ans.R
Rscript scripts/02_clean_diops.R
Rscript scripts/02b_deaccumulate.R
Rscript scripts/03_build_target.R
Rscript scripts/04_feature_engineering.R
Rscript scripts/05_model_comparison.R
Rscript scripts/06_manuscript_figures.R
Rscript scripts/07_fix_fig5_labels.R
```

All stochastic procedures use `set.seed(42)` for exact reproducibility.

### Optional: Ablation Analysis (SIB data)

The beneficiary data from SIB was tested but did not improve model performance and was excluded from the final specification (see Methods). To reproduce the ablation:

```bash
Rscript scripts/02c_clean_sib.R
```

## Sample Period

- **Training set:** 2018Q1–2023Q3 (17,812 operator-quarter observations)
- **Test set:** 2024Q1–2025Q3 (6,628 operator-quarter observations)
- **Hapvida backtest:** 2020Q1–2025Q3 (expanding window)

## Citation

If you use this code or data, please cite:

```bibtex
@article{author2026ews,
  title={Machine Learning Early Warning for Financial Distress in Health Plan Operators},
  author={Coelho, G. & Coelho, C. J.},
  journal={RAE — Revista de Administração de Empresas},
  year={2026},
  note={Submitted}
}
```

## License

This project is licensed under the MIT License — see [LICENSE](LICENSE) for details.

## Contact

For questions about the code or data, please open an issue or contact the corresponding author.
