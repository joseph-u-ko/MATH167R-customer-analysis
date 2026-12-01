# MATH-167R Project 03: Customer Analysis

This project analyzes household purchasing behavior using the dunnhumby Complete Journey data. It combines customer-level feature construction, PCA, k-means clustering, logistic regression, and marketing-budget allocation to support a $1,000,000 marketing decision.

Repository: https://github.com/joseph-u-ko/MATH167R-customer-analysis

## Project questions

1. What kinds of households are represented in the customer base?
2. Which households are likely to return during the holdout period?
3. How should the company allocate a fixed $1,000,000 marketing budget?

## Analysis design

The unit of analysis is one household rather than one transaction.

- Feature period: January 1–September 30
- Holdout period: October 1–December 31
- retained = 1 when a household makes at least one holdout-period purchase
- retained = 0 otherwise

The feature period creates the predictors. The holdout period creates the future-return outcome, which prevents information leakage.

Customer-level variables include:

- recency: days since the most recent feature-period purchase
- frequency: number of distinct shopping baskets
- monetary: total feature-period spending
- avg_basket: average spending per basket
- product_diversity: number of distinct products purchased
- category_count: number of distinct departments purchased

## Methods

### PCA

PCA summarizes correlations among standardized behavioral variables. The analysis reports explained variance, cumulative variance, loadings, PCA scores, and a scree plot.

### K-means clustering

The script evaluates k = 2 through k = 6 using total within-cluster sum of squares, average silhouette width, minimum cluster size, random-start stability, and business actionability. Final clusters are profiled using the original customer variables before they are translated into business segments.

### Logistic regression

Logistic regression estimates each household's probability of returning during the holdout period. Held-out evaluation includes a confusion matrix, accuracy, sensitivity, specificity, precision, ROC-AUC, calibration, and performance by segment. Variance inflation factors and model comparisons are also included.

### Marketing allocation

The $1,000,000 budget is allocated using:

- 40% historical customer value
- 35% growth opportunity
- 25% reactivation risk

Return probability is not used by itself because customers with a high predicted return probability may purchase without additional marketing.

## Current allocation result

| Segment | Customers | Predicted return rate | Value measure | Allocation | Percent of budget |
|---|---:|---:|---:|---:|---:|
| High-value customers at risk | 755 | 98.9% | $161.32 | $556,000 | 55.6% |
| Promotion-driven growth customers | 1,573 | 79.6% | $32.29 | $444,000 | 44.4% |
| Total | 2,328 | 85.8% weighted average | $74.14 weighted average | $1,000,000 | 100% |

These values come from marketing_budget_allocation.csv and may change if the data, package version, random seed, or model settings change.

## Repository structure

~~~text
MATH167R-customer-analysis/
├── analysis.R
├── project-03-customer-analysis.Rproj
├── project_3_customer_segmentation_retention-1.qmd
├── project_3_customer_segmentation_retention-1.html
├── report.qmd
├── report.html
├── output/
│   ├── customer_features.csv
│   ├── PCA outputs
│   ├── k-means outputs
│   ├── logistic-regression outputs
│   └── marketing_budget_allocation.csv
├── project_3_customer_segmentation_retention-1_files/
│   └── libs/
└── report_files/
    └── libs/
~~~

| File or directory | Purpose |
|---|---|
| analysis.R | Reproducible Parts 1–7 analysis script |
| report.qmd | Quarto report source |
| report.html | Rendered HTML report |
| project_3_customer_segmentation_retention-1.qmd | Original project/instruction source |
| project_3_customer_segmentation_retention-1.html | Rendered project instructions |
| output/ | Generated data, diagnostics, model results, plots, and allocation tables |
| *.Rproj | RStudio project file |
| *_files/libs/ | Quarto rendering support files |

## Reproduction

### Requirements

Install R, RStudio or another R environment, and Quarto if the report will be rendered.

Install the required R packages once:

~~~r
install.packages(c(
  "completejourney",
  "tidyverse",
  "lubridate",
  "cluster"
))
~~~

Clone the repository:

~~~bash
git clone https://github.com/joseph-u-ko/MATH167R-customer-analysis.git
cd MATH167R-customer-analysis
~~~

Open the R project in RStudio or set the repository as the working directory. Run:

~~~r
source("analysis.R")
~~~

The script loads demographics, transactions_sample, and products from completejourney. It then creates household features, runs PCA, selects and fits k-means clusters, creates segment profiles, evaluates logistic regression, and writes the marketing allocation.

Render the report with:

~~~bash
quarto render report.qmd
~~~

Run analysis.R before rendering so the report can read the generated files in output/.

## Generated outputs

Customer data:

- customer_features.csv
- data_audit.csv
- missing_summary.csv

PCA:

- pca_explained_variance.csv
- pca_loadings.csv
- pca_scores.csv
- pca_scree_plot.png

K-means and segmentation:

- kmeans_diagnostics.csv
- cluster_profiles.csv
- cluster_assignments.csv
- kmeans_elbow_plot.png
- kmeans_silhouette_plot.png

Logistic regression:

- logistic_test_predictions.csv
- logistic_metrics.csv
- logistic_calibration.csv
- logistic_calibration_plot.png
- segment_model_evaluation.csv
- behavior_vif.csv
- logistic_model_comparison.csv

Marketing decision:

- marketing_budget_allocation.csv

## Git structure and workflow

The repository separates source code, report sources, rendered reports, and generated analysis outputs.

1. analysis.R is the main computational source.
2. report.qmd is the written-report source.
3. output/ stores files produced by the analysis.
4. report.html is the viewable rendered report.
5. Quarto support files are stored in the corresponding *_files directories.

Typical workflow:

~~~bash
git pull origin main
# edit analysis.R or report.qmd
Rscript -e 'source("analysis.R")'
quarto render report.qmd
git status
git add analysis.R report.qmd report.html output/
git commit -m "Update customer analysis and report"
git push origin main
~~~

If Rscript is unavailable, run the script from RStudio. Before committing, check that generated outputs correspond to the current analysis script and that temporary files or raw data are not included.

## Limitations

The retained outcome records only whether a household made at least one holdout-period purchase. It does not measure profitability or incremental campaign response. The budget allocation is a planning recommendation based on observational behavior; a randomized treatment-control experiment is needed to determine whether marketing caused additional purchases. Results may vary with package versions, random sampling, clustering initialization, and available transaction-date fields.
