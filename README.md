# Customer Segmentation, Retention Modeling, and Marketing Allocation

[![R](https://img.shields.io/badge/R-4.6.1-276DC3?logo=r&logoColor=white)](https://www.r-project.org/) [![Quarto](https://img.shields.io/badge/Quarto-report-75AADB?logo=quarto&logoColor=white)](https://quarto.org/) [![Data](https://img.shields.io/badge/data-dunnhumby%20Complete%20Journey-orange)](https://cran.r-project.org/package=completejourney) [![Methods](https://img.shields.io/badge/methods-PCA%20%7C%20k--means%20%7C%20logistic%20regression-6f42c1)](#approach) [![Report](https://img.shields.io/badge/report-live-brightgreen)](https://vincentheqi.github.io/customer-segmentation-project/)

**MATH 167R — Project 3** · Zhanxiang He · San José State University

### 📊 [Read the full report →](https://vincentheqi.github.io/customer-segmentation-project/)

A retail company wants to spend a **\$1,000,000** marketing budget more intelligently. Using 1.47 million purchase records from 2,469 households, this project answers three questions:

1.  **What kinds of customers do we have?** → PCA + k-means + business rules
2.  **Which customers are likely to return?** → logistic regression on held-out data
3.  **How should the budget be allocated?** → evidence-based, non-equal allocation with a built-in experiment

------------------------------------------------------------------------

## Key results

### Four customer segments

![Business segments: k-means clusters plus a spending-trend rule](output/figures/segments_pca.png)

| Segment | Customers | Median spend (Jan–Sep) | Share of revenue | Returned Oct–Dec |
|---------------|--------------:|--------------:|--------------:|--------------:|
| **Loyal high-value core** | 1,153 (47%) | \$1,836 | 83% | 99.5% |
| **Steady mid-value regulars** | 702 (29%) | \$489 | 12% | 96.9% |
| **Fading mid-value regulars** | 212 (9%) | \$475 | 4% | 90.6% |
| **Occasional light shoppers** | 377 (15%) | \$82 | 1% | 75.6% |

- **One dominant dimension:** PC1 (*overall engagement*: spending, frequency, breadth, recency) explains 39% of the variation in 15 behavior variables.
- **k = 3 clusters** are the only stable choice above k = 2 (adjusted Rand index 0.97 vs. 0.73 for k = 4). One business rule (spending fell in Jul–Sep) splits the middle cluster into steady and fading regulars.

### Who will return?

| Model                                               |  Test AUC | Max VIF |
|-----------------------------------------------------|----------:|--------:|
| **RFM (recency, frequency, monetary)**: final model | **0.888** |     4.0 |
| All 14 behavior features                            |     0.886 |     399 |
| PC1–PC5                                             |     0.874 |     1.1 |
| Segment only                                        |     0.831 |       — |

Recency is the strongest predictor: doubling the days since the last visit cuts the odds of returning by about 40%. The model is well calibrated, but its power comes mostly from separating segments (within-segment AUC 0.63–0.72).

### \$1,000,000 allocation

![Budget compared with each segment's size, value, and risk](output/figures/budget_shares.png)

| Segment | Strategy | Allocation | Share |
|------------------|------------------|-----------------:|-----------------:|
| Loyal high-value core | **Protect**: recognition and personalized offers, no blanket discounts | \$320,000 | 32% |
| Steady mid-value regulars | **Grow**: cross-sell and frequency incentives | \$380,000 | 38% |
| Fading mid-value regulars | **Win back**: triggered reactivation offers | \$220,000 | 22% |
| Occasional light shoppers | **Low-touch**: automated reminders | \$80,000 | 8% |

The group most likely to return does **not** get the most money: the loyal core returns 99% anyway, so extra spending buys little *incremental* behavior. Every segment keeps a random 10% no-contact control group so the campaign's causal effect can be measured.

------------------------------------------------------------------------

## Approach

| Step | What it does | Script |
|------------------------|------------------------|------------------------|
| 1 | Import full transactions; split Jan 1–Sep 30 (features) / Oct 1–Dec 31 (holdout); define `retained` | [`R/01_import.R`](R/01_import.R) |
| 2 | One row per household: RFM, basket size, discounts, product breadth, department mix, spending trend | [`R/02_features.R`](R/02_features.R) |
| 3 | PCA on 15 log-transformed, standardized behavior variables | [`R/03_pca.R`](R/03_pca.R) |
| 4 | K-means on 5 PC scores for k = 2–6: elbow, silhouette, size, subsample stability | [`R/04_kmeans.R`](R/04_kmeans.R) |
| 5 | Cluster profiles, a business rule, segment labels and actions | [`R/05_segments.R`](R/05_segments.R) |
| 6 | Logistic regression: model comparison, VIF, cutoffs, calibration, per-segment performance | [`R/06_logistic.R`](R/06_logistic.R) |
| 7 | Budget allocation compared with equal / by-revenue / by-predicted-return rules | [`R/07_budget.R`](R/07_budget.R) |

**Data decisions worth noting**

- Uses the **full** transactions (`get_transactions()`, 1,469,307 rows), not `transactions_sample`. The sample is a random 5% of *rows*, which splits baskets apart.
- Dates are computed in the store's time zone (`America/New_York`). Plain `as.Date()` moves 383 evening purchases across the Sep 30 / Oct 1 cutoff.
- Demographics cover only 801 households (799 of them returned), so they **describe** segments and are not used to build them.

## Repository structure

```         
customer-segmentation-project/
├── README.md
├── customer-segmentation-project.Rproj
├── renv.lock                  # exact package versions
├── project3_report.qmd        # Quarto report source
├── R/                         # analysis scripts, run in order
│   ├── 01_import.R
│   ├── 02_features.R
│   ├── 03_pca.R
│   ├── 04_kmeans.R
│   ├── 05_segments.R
│   ├── 06_logistic.R
│   └── 07_budget.R
├── data/                      # large intermediate .rds files (git-ignored, rebuilt by scripts)
├── output/                    # small results the report reads
│   ├── *.rds                  # tables and models
│   └── figures/               # PNG figures
└── docs/
    └── index.html             # rendered report, served by GitHub Pages
```

## How to reproduce

1.  Clone the repository and open `customer-segmentation-project.Rproj` in RStudio.

2.  Restore the exact package versions:

    ``` r
    install.packages("renv")
    renv::restore()
    ```

3.  Run the scripts in order from the project root. `01_import.R` needs internet the first time because `get_transactions()` downloads the data from GitHub.

    ``` r
    for (f in sort(list.files("R", full.names = TRUE))) source(f)
    ```

4.  Render the report in Terminal:

    ``` bash
    quarto render project3_report.qmd --output-dir docs
    ```

## Git structure

- Single `main` branch with one commit per analysis step (`Step 2: household features`, `Step 3: PCA`, …).
- Scripts, small outputs in `output/` and the rendered report in `docs/` are committed. Large intermediate data in `data/` are git-ignored and rebuilt by `R/01_import.R`–`R/06_logistic.R`.
- GitHub Pages serves `docs/index.html` from `main` / `docs`.

## Data source

dunnhumby, *The Complete Journey*, via the R package [`completejourney`](https://cran.r-project.org/package=completejourney). Data cover one year (2017) of grocery transactions for 2,469 households.
