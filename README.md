# LukeFrameworkR (`LUKE`)

### Trustworthy AI explanations for biologists

**LUKE** (*Leverage UBiQTree, Keep Explanations*) is an R package that helps researchers understand how much they can trust feature importance explanations from tree-based machine learning models.

Most explainability methods, such as SHAP, provide a single importance score for each feature (gene, biomarker, clinical variable, etc.) but do not indicate how reliable that score is. **Luke** adds **error bars and reliability checks** around SHAP values, allowing users to distinguish robust biological signals from potential noise.

The package implements the **UBiQTree** framework ([Dubey et al., *Patterns*, 2026](https://www.cell.com/patterns/fulltext/S2666-3899(25)00302-2); original Python code: [dubeyakshat07/UBiQTree](https://github.com/dubeyakshat07/UBiQTree)) while providing a simpler, R-native workflow designed for biologists, bioinformaticians, clinical researchers, and data scientists.

## Supported Models

* `ranger`
* `randomForest`
* `xgboost`

## Why LUKE?

**LUKE** helps answer a simple but important question:

> *"Is this feature truly important, or is the explanation unstable?"*

By quantifying uncertainty in model explanations, **LUKE** enables life-science and clinical researchers to separate **true biological drivers** from **random noise**.
---

## Contents

- [Why use LUKEFrameworkR?](#why-use-LUKEframeworkr)
- [Installation](#installation)
- [5-minute quick start](#5-minute-quick-start)
- [How to interpret the output](#how-to-interpret-the-output)
- [Key functions and parameters](#key-functions-and-parameters)
- [Best practices for biological and clinical studies](#best-practices-for-biological-and-clinical-studies)
- [Full walkthrough](#full-walkthrough)
- [Citation and license](#citation-and-license)

---

## Why use LUKEFrameworkR?

Traditional SHAP analysis identifies features that appear important to a machine learning model but provides little information about how certain the model is about those explanations.

This can be problematic in biological and clinical studies, where datasets are often noisy, heterogeneous, and relatively small. A feature that appears highly important may simply reflect sampling variation rather than a true biological signal.

**LUKE** evaluates the consistency of explanations across many alternative versions of the model and reports not only the average SHAP value, but also how stable that value remains.

For each feature, **LUKE** provides:

* **Mean SHAP value:** Average contribution
* **95% credible interval:** Uncertainty around the contribution
* **Standard deviation:** Variation across alternative model weightings
* **Entropy:** Spread of the explanation distribution
* **Sign stability:** Agreement on the direction of effect
* **Reliability status:** *Reliable*, *Review Recommended*, or *Unstable Direction*

### An intuitive analogy

Think of a Random Forest as a panel of experts reviewing the same biological question.

Standard SHAP reports the average opinion of those experts. **LUKE** asks an additional question:

> *"Do the experts actually agree?"*

If most experts reach similar conclusions, the explanation is more trustworthy. If they disagree substantially, **LUKE** highlights this uncertainty so researchers can interpret results more cautiously.

This helps separate potentially meaningful biological drivers from explanations that may be unstable or influenced by noise.

---

## Installation

Install the development version from GitHub using `remotes` (or `devtools`):

```r
# install.packages("remotes")
remotes::install_github("insilicobiology/LUKEFramework_R")
```

**Dependencies.** `LukeFrameworkR` automatically installs `dplyr`, `ggplot2`, `patchwork`, `ranger`, `rlang`, `tidyr`, and `treeshap`. To explain `randomForest` or `xgboost` models, make sure those packages are installed too.

---

## 5-minute quick start

This minimal workflow trains a Random Forest (`ranger`) to predict a clinical or biological outcome, then explains a single sample. Replace `train_df` and `test_df` with your own data: one column per predictor (gene, biomarker, measurement) plus a factor column named `Outcome`.

### 1. Train your model

For classification, set `probability = TRUE` so the explainer can access class probabilities.

```r
library(LukeFrameworkR)
library(ranger)

set.seed(42)
rf_model <- ranger(
  Outcome ~ .,
  data        = train_df,
  num.trees   = 100,
  probability = TRUE,
  seed        = 42
)
```

### 2. Create the UBiQTree explainer

Provide the fitted model, the **training predictors** (`X_train`), and the **training outcome** (`y_train`). This step scores each tree by its predictive performance.

```r
feature_cols <- setdiff(names(train_df), "Outcome")

explainer <- ubiq_explainer(
  model   = rf_model,
  X_train = train_df[, feature_cols],
  y_train = train_df$Outcome,
  beta    = 5.0,   # how strongly accurate trees are favored
  seed    = 42
)
```

### 3. Explain one patient or sample, with uncertainty

Select a single row of predictors and name the outcome class you want to explain.

```r
patient_x <- test_df[1, feature_cols, drop = FALSE]

explanation <- explain_uncertainty(
  explainer = explainer,
  x         = patient_x,
  n_samples = 500,     # number of alternative tree weightings
  alpha     = 0.5,     # Dirichlet concentration (see parameters below)
  class_idx = "Case"   # class name or integer index
)

# Top 10 features with 95% intervals and reliability flags
print(explanation)
```

### 4. Visualize the results

```r
# Bar chart with uncertainty violins and 95% credible intervals
plot_uncertainty_bars(explanation)

# Full SHAP distribution for one gene or biomarker
plot_uncertainty_distribution(explanation, feature = "Biomarker_A")

# 3-panel comparison of SD, entropy, and sign stability
plot_uncertainty_comparison(explanation)
```

## How to interpret the output

`print(explanation)` and `explanation$summary` contain the following columns:

| Column | Plain-language meaning | What to look for |
| :--- | :--- | :--- |
| `mean` | Average SHAP push on the model's prediction (predicted probability for classification, or predicted value for regression). | Positive values push *toward* the target class (or higher value); negative values push *away* from it. |
| `std` | Standard deviation across the re-weighted model versions. | Smaller values mean the model versions agree more. |
| `ci_low`, `ci_high` | Lower and upper bounds of the 95% credible interval (error bar around `mean`). | If the interval crosses `0`, the direction of effect is uncertain. |
| `sign_stability` | Percentage of model versions that agree on the direction (`+` or `-`). | Above 90% is consistent; near 50% is a coin flip. |
| `entropy` | How spread out the SHAP distribution is. | Lower entropy means a sharper, more concentrated signal. |
| `status` | Automatic triage flag: `Reliable`, `Review Recommended`, or `Unstable Direction`. | Prioritize `Reliable` features; treat `Unstable Direction` with caution. |

## Key functions and parameters

### `ubiq_explainer(model, X_train, y_train, beta = 5.0, seed = NULL)`

| Argument | Description |
| :--- | :--- |
| `model` | A trained `ranger`, `randomForest`, or `xgb.Booster` object. |
| `X_train` | Training predictors (data frame). |
| `y_train` | Training outcome vector. |
| `beta` | Softmax temperature (default `5.0`). Higher values give more weight to the best-performing trees. |
| `seed` | Random seed for reproducibility. |

### `explain_uncertainty(explainer, x, n_samples = 500, alpha = 1.0, class_idx = 1L)`

| Argument | Description |
| :--- | :--- |
| `explainer` | Object returned by `ubiq_explainer()`. |
| `x` | A single-row data frame of predictors. |
| `n_samples` | Number of alternative tree weightings (Dirichlet draws) to generate. Default `500`. |
| `alpha` | Dirichlet concentration parameter. Default `1.0`. Smaller values (e.g. `0.5`) produce more uneven weightings, where a few trees dominate each draw. |
| `class_idx` | Name or integer index of the class to explain. Ignored for regression. |

### Plotting functions

| Function | What it shows |
| :--- | :--- |
| `plot_uncertainty_bars(explanation, top_n = 15, title = ...)` | Mean SHAP bars overlaid with distribution violins and dashed 95% error bars. |
| `plot_uncertainty_distribution(explanation, feature, title = ...)` | Full density curve for one feature, with the shaded 95% region and a zero line. |
| `plot_uncertainty_comparison(explanation, top_n = 15, title = ...)` | Three panels comparing standard deviation, entropy, and sign stability (reference cutoffs at 90%, 70%, and 40%). |

---

## Best practices for biological and clinical studies

1. **Include a negative control.** Add a column of random noise to your dataset, the in-silico equivalent of a vehicle or scrambled control. If it shows high `sign_stability` or a narrow interval, your results are likely overconfident: be more conservative about which features you trust, and re-examine your model.
2. **Check direction before magnitude.** A biomarker whose direction flips across model versions (`sign_stability` below 70%) should not support a biological claim, even if its average SHAP value looks large.
3. **Evaluate across a cohort.** Single-patient explanations can be noisy. Loop `explain_uncertainty()` over many test samples and report how often each feature is flagged `Reliable`.
4. **Association is not causation.** SHAP with uncertainty tells you what the *model* reliably depends on, not necessarily the underlying biological mechanism.

---

## Full walkthrough

For a complete tutorial, including a simulated clinical length-of-stay (LOS) cohort with known true drivers, decoy variables, and a template for aggregating results across many patients, open the vignette in R:

```r
vignette("clinical_los_experiment", package = "LukeFrameworkR")
```

---
### Why the name LUKE?
The LUKE Framework is an R implementation designed to make the UBiQTree uncertainty framework easier to use in everyday biological and biomedical research.

While the original method provides a powerful approach for uncertainty-aware explainable artificial intelligence, this package aims to lower the barrier to adoption through a simple and researcher-friendly interface for R users.

The name LUKE also carries a personal meaning.

It is dedicated to my little cousin, Luke, who passed away from cancer at the age of 12. His curiosity, courage, and kindness continue to inspire me. Naming this project after him is a small tribute to his memory and a reminder of why many of us work in science: to better understand disease and ultimately improve people's lives.

If this framework helps researchers generate more reliable insights and contributes, even in a small way, to advances in human health, then it carries forward a piece of that spirit.
---

## Citation and license

If you use `LukeFrameworkR` or the UBiQTree method in your research, please cite the original paper:

> Dubey A, Anžel A, İlgen B, Hattab G. **UbiQTree: Uncertainty quantification in XAI with tree ensembles.** *Patterns* (2026). DOI: [10.1016/j.patter.2025.101454](https://doi.org/10.1016/j.patter.2025.101454)

- **Original Python implementation:** [github.com/dubeyakshat07/UBiQTree](https://github.com/dubeyakshat07/UBiQTree)
- **License:** MIT (see `LICENSE.md`)
