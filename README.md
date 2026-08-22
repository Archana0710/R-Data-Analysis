# Titanic Survival Analysis Using R

A four-week data analytics internship project exploring the Titanic passenger dataset using **R**.

The project covers the complete data analysis workflow from data cleaning and visualization to statistical testing, predictive modeling, and final reporting.

## Project Tasks

### Week 1 — Data Cleaning & Preliminary Analysis
- Missing-value analysis and treatment
- Duplicate detection
- Outlier detection using IQR
- Data-type transformation
- Min-max normalization
- Categorical encoding
- Preliminary exploratory analysis

### Week 2 — Data Visualization
Created visualizations to investigate:
- Overall survival
- Survival by sex
- Survival by passenger class
- Age distribution
- Fare distribution
- Age and survival
- Fare and passenger class
- Embarkation port and survival
- Age vs. Fare
- Correlations between numerical variables

### Week 3 — Statistical Analysis & Predictive Modeling
Performed:
- Shapiro-Wilk normality tests
- Chi-square tests
- Wilcoxon rank-sum test
- Spearman correlation
- Binary logistic regression
- Train/test evaluation
- ROC and AUC analysis
- 5-fold cross-validation
- Model diagnostics

### Week 4 — Comprehensive Final Analysis
Integrated the previous three weeks into a complete analytical report containing:
- Data preparation
- Exploratory analysis
- Statistical findings
- Predictive modeling
- Model evaluation
- Discussion
- Limitations
- Recommendations
- Future directions

## Key Results

| Result | Value |
|---|---:|
| Total passengers | 891 |
| Survivors | 342 (38.38%) |
| Non-survivors | 549 (61.62%) |
| Logistic model accuracy | 78.53% |
| Sensitivity | 64.71% |
| Specificity | 87.16% |
| Balanced accuracy | 75.93% |
| Test AUC | 0.8336 |
| 5-fold CV ROC | 0.8504 |

Sex and passenger class showed particularly strong relationships with passenger survival.

## Repository Structure

```text
├── Task 1/
├── Task 2/
├── Task 3/
├── Task 4/
├── plots/
├── titanic_cleaned.csv
├── Yuva_Intern.Rproj
└── README.md
