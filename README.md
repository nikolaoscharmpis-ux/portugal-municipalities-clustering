# Young and Ageing Municipalities: Clustering Portugal's 308 Municipalities by Age Structure (R)

University project for the course *Statistical and Machine Learning Methods* (Project I – Clustering), Department of Statistics, Athens University of Economics and Business, December 2026.

## Question

Portugal is one of the oldest countries in the EU, but ageing is not the same everywhere. Can its 308 municipalities be grouped into a few types based on how their population is spread across ages? How many types are there, what characterises each one, and how reliable is the grouping?

## Data

[PORDATA](https://www.pordata.pt): estimated resident population of each municipality in 2022, in 18 five-year age groups (0–4, …, 85+), plus per-capita gross income and the Gini coefficient (used only to describe the clusters, not to build them). The data file was provided by the course and is not included here.

## Methods

- **Preparation**: counts converted to percentages of each municipality's population; each age group standardised so that the older ages, which vary about three times more, do not dominate
- **PCA**: PC1 (71.8% of the variance) is a single "young ↔ old" axis
- **Hierarchical clustering (Ward)**, after comparing single, average and complete linkage
- **K-means** (50 random starts)
- **Model-based clustering (mclust)** on the first 5 principal components, because the 18 percentages sum to 100 and their covariance matrix is singular
- **Choosing K**: dendrogram heights, elbow, average silhouette, Gap statistic
- **Evaluation**: silhouette, share of variance explained, Adjusted Rand Index between methods, sensitivity of mclust to the number of PCs, Kruskal–Wallis test for income differences

## Main findings

- Municipalities form a **continuum, not separate groups**: the distribution along PC1 has a single peak.
- The most reliable answer is **two clusters** (silhouette 0.39 for both Ward and K-means: a weak but real structure). The 133 older municipalities are almost half of the country but hold only 14% of its population; they are small, inland and have lower income (Kruskal–Wallis p < 0.001).
- **Ward and K-means agree closely** (ARI 0.89 for K = 2) and disagree only on municipalities at the border. With K = 4 they describe successive "steps" of ageing, with income falling at each step.
- **mclust answers a different question**: it separates typical from unusual municipalities and finds a group in the North with a large 55–59 cohort ("upcoming ageing"), but its clusters are less stable.
- Younger municipalities tend to have higher income (Spearman ρ = 0.56, p < 0.001).

## Files

| File | Contents |
| --- | --- |
| `portugal_clustering.R` | Full R code, from data preparation to the report's figures |
| `portugal_clustering_report.pdf` | 24-page report (in Greek) |

## Tools

R: `readxl`, `cluster`, `factoextra`, `mclust`
