# Codes_PRTree_package

Replication script for the paper:

> Prass, T. S., Neimaier, A. S., & Pumi, G. (2025). *PRTree: An R Package for Probabilistic Regression Trees with Built-in Missing Data Handling*. arXiv:2510.03634. https://doi.org/10.48550/arXiv.2510.03634

Related R package: [PRTree](https://github.com/tsprass/PRTree) ([CRAN](https://CRAN.R-project.org/package=PRTree)).

---

## Script Overview

Run `article.R` from the repository root to reproduce all outputs and figures in Sections 3 and 4 of the paper.

| File | Description |
|---|---|
| `article.R` | Full replication script for the paper: demonstrates the main interface (`pr_tree_control()`), auxiliary functions (`expand_sigma_grid()`, `train_test_split()`), and all illustrative examples using the `economics` dataset (basic model fitting, handling missing predictors with PRTree vs. CART under MNAR, and 10-fold cross-validation across `fill_type` 0–2). Includes commented lines to export `plot.pdf`, `plot_tree.pdf`, `missing.pdf`, `plot_cv.pdf`, and `comparison.pdf`. |

## Requirements

- **R** ($\ge 4.3$)
- **Packages:** `PRTree` ($\ge 1.1.0$), `ggplot2`, `rpart`, `dplyr`

## Citation

If you use this code, please cite:

```bibtex
@misc{prass2025prtree_pkg,
  title         = {PRTree: An R Package for Probabilistic Regression Trees with Built-in Missing Data Handling},
  author        = {Prass, Taiane Schaedler and Neimaier, Alisson Silva and Pumi, Guilherme},
  year          = {2025},
  eprint        = {2510.03634},
  archivePrefix = {arXiv},
  doi           = {10.48550/arXiv.2510.03634}
}
```
