# Juvenile Crime in the US: Patterns, Causes and Trends (1994–2016)

A statistical analysis in **R** of US juvenile arrest data. It asks how juvenile crime changed over time, and how arrests differ by race, gender and age group. It ends with a logistic regression model that predicts whether an offense is violent or property crime.

> Team project for *Statistical Programming using R*, Xiamen University Malaysia (Oct 2025 – Jan 2026).
> **My contribution:** Problem Statements 1 and 2, covering the descriptive statistics and exploratory visualizations, and the trend analysis of arrest rates over time (linear regression, assumption checks with Durbin-Watson, LOESS and Shapiro-Wilk, and the Mann-Kendall test).

---

## What is this project about?

This project uses 23 years of FBI arrest records (1994–2016) to answer simple questions about juvenile crime in the US. Is it going up or down? Do boys and girls get arrested for different kinds of crime? Does that change with age? Can age and gender predict whether a crime is violent?

**What did we find?**
- **Juvenile crime has dropped sharply.** The arrest rate fell from about 11 to about 3 per 1,000 people, and the decline is statistically significant, not random noise.
- **Boys are arrested about 2.5 times as often as girls.** Boys are arrested more for drug offenses, burglary and vandalism; girls more for running away, theft and alcohol offenses.
- **Crime changes with age.** Young children are mostly arrested for vandalism, while 16–17-year-olds shift towards drug and alcohol offenses.
- **Age and gender alone are poor predictors of whether a crime is violent** (AUC 0.52, close to guessing). Factors this dataset doesn't contain, such as family and school background, probably matter more.

**How?** Everything is done in R: data cleaning, charts with ggplot2, and statistical tests chosen after checking each test's assumptions.

---

## Key findings

| # | Question | Method | Result |
|---|----------|--------|--------|
| 1 | What does the data look like? | Descriptive statistics, ggplot2 charts | Arrests fall from 1994 to 2016. Males make up about 2.5× as many arrests as females (mean 1,136,687 vs 447,701 a year). Larceny is the most common offense in every age group. |
| 2 | Is juvenile crime going down over time? | Linear regression → Durbin-Watson, LOESS, Shapiro-Wilk → **Mann-Kendall** | **Yes.** There is a significant downward trend (Kendall's τ = −0.945, p = 3.3 × 10⁻¹⁰). The arrest rate falls from about 11 to about 3 per 1,000. |
| 3 | Do arrest rates differ by race? | One-way ANOVA → Shapiro-Wilk, Q-Q, Levene → **Welch's ANOVA + Games-Howell** | **Yes** (Welch F = 191.56, p < 2.2 × 10⁻¹⁶). Ranked from highest mean rate: White (0.163) > Black (0.069) > Asian/Pacific Islander (0.004) > American Indian (0.003). |
| 4 | Is offense type linked to gender? | **Chi-Square test**, Cramér's V, standardized residuals | **Yes, but the link is weak to moderate** (V = 0.257). Males are over-represented in drug abuse violations, burglary and vandalism. Females are over-represented in runaway, larceny and liquor law violations. |
| 5 | Is offense type linked to age group? | **Chi-Square test**, Cramér's V, standardized residuals | **Yes, but the link is weak** (V = 0.125). Younger children are over-represented in vandalism and arson. 17-year-olds are over-represented in liquor laws, drug abuse violations and DUI. |
| 6 | Can age and gender predict violent vs property crime? | **Logistic regression** (additive vs interaction), ANOVA χ², ROC/AUC | The interaction model fits significantly better (p < 2.2 × 10⁻¹⁶). Even so, its test AUC is only **0.52**, so age and gender alone are weak predictors. |

---

## Charts

| Arrest rate trend (LOESS) | Top 10 juvenile crimes |
|---|---|
| ![LOESS trend](figures/loess_trend.png) | ![Top 10 crimes](figures/top10_crimes.png) |
| **Arrests by age group** | **Arrest rates by race** |
| ![Age groups](figures/arrests_by_age_group.png) | ![Race boxplot](figures/arrest_rates_by_race_boxplot.png) |

---

## Dataset

- **Source:** [US Juvenile Arrests by Crime](https://www.kaggle.com/datasets/tjkyner/us-juvenile-arrests-by-crime) on Kaggle. It is based on the FBI Uniform Crime Reporting (UCR) Program.
- **Size:** 691 rows × 27 variables (CSV).
- **Coverage:** United States, 1994–2016.
- **Variables:**
  - year
  - offense category (30+ types)
  - arrests by gender
  - arrests by age group (0–9, 10–12, 13–14, 15, 16, 17)
  - arrests by race (White, Black, Asian/Pacific Islander, American Indian/Alaska Native)
  - population

## Data cleaning and feature engineering

- **Dropped columns:** `id`, `state_abbrv`, `offense_code`, `agencies` and the raw race counts. They were not needed after the rates were computed.
- **New columns:**
  - `total_juvenile`
  - `arrest_rate`, the number of arrests per 1,000 population
  - an arrest rate for each racial group
- **Missing values:** missing age-group counts and missing race arrest rates were set to 0.
- **Reshaping:** the data was converted to long format for ANOVA and plotting, and into contingency tables for the Chi-Square tests.

---

## Methods in detail

### 1. Exploratory analysis *(my part)*
- Built summary statistics (mean and SD) by gender, age group and race.
- Plotted yearly trends, the top 10 offenses, the top offenses by gender and age group, and boxplots of yearly arrests.

### 2. Trend over time *(my part)*
- **Simple linear regression** of the yearly arrest rate on year gave R² = 0.963 and a slope of −0.372 per year.
- **Assumption checks** found two problems with that model:
  - The **Durbin-Watson** statistic was 0.44 (p < 0.001). This means strong autocorrelation, which breaks the independence assumption.
  - The residuals showed a wave pattern, and **LOESS** smoothing confirmed the trend is not linear. The decline paused around 2003–2005.
  - **Shapiro-Wilk** on the residuals gave p = 0.078, so normality holds.
- Because two assumptions failed, we used the **Mann-Kendall** test instead. It is non-parametric and does not need linearity or independence. It gave τ = −0.945, a strong and significant downward trend.

### 3. Race and arrest rate
- A one-way ANOVA was significant, but its assumptions failed:
  - Shapiro-Wilk gave W = 0.64 (p < 2.2 × 10⁻¹⁶), so the residuals are not normal.
  - Levene's test was significant, so the variances are not equal.
- We therefore used **Welch's ANOVA**, which does not assume equal variances, and the **Games-Howell** post-hoc test. All six pairs of racial groups differ significantly.
- **Caveat:** each race's arrests were divided by the *total* population, not that race's own population. White juveniles are the largest group, so their rate is inflated. The race result describes this dataset only.

### 4–5. Offense type by gender and age group
- **Pearson Chi-Square** tests of independence were run on the contingency tables. All expected counts were above 5.
  - Gender: χ² = 2,406,000, df = 29.
  - Age group: χ² = 2,852,138, df = 145.
- **Cramér's V** measured how strong each association is.
- **Standardized residuals** (|z| ≥ 1.96) showed which offenses each group is over-represented in.

### 6. Predicting violent vs property crime
- **Target:** FBI UCR Part I crimes.
  - Violent (1): homicide, rape, robbery, aggravated assault.
  - Property (0): burglary, larceny, motor vehicle theft, arson.
- **Predictors:** age group and gender. Race was left out because the dataset has no joint distribution of race with gender or age.
- **Split:** 70% train (6,771,450 grouped arrest records) and 30% test.
- **Model 1, additive** (`Age_Group + Gender`):
  - Male coefficient = +0.812, so males are more likely to commit violent crime.
  - Residual deviance was 12,789 on 5 df, so this model underfits.
- **Model 2, interaction** (`Age_Group * Gender`): the model is saturated. The gender gap grows with age; for example, the coefficient for Age 17 × Male is +0.481.
- **Comparison on the test set:**

  | Metric | Additive | Interaction |
  |---|---|---|
  | RMSE | 0.0544 | 0.0642 |
  | AUC | 0.4869 | **0.5213** |
  | Residual deviance | 1,509 | ~0 |

- **Interpretation:**
  - The interaction model is the better of the two. It captures the male risk of violent crime rising past 22% at ages 16–17, while the female risk falls below 10%.
  - An AUC this close to 0.5 means demographics alone cannot tell violent from property crime well. Other factors, such as family background and school or mental health, are likely to matter more.

---

## Limitations
- The results apply to the US only.
- There are no socioeconomic, school or family variables.
- Race cannot be cross-tabulated with gender or age, which stopped us from building a richer model.

---

## Repository structure

```
.
├── data/
│   └── arrests_national_juvenile.csv   # Kaggle dataset
├── scripts/
│   └── analysis.R                      # cleaning, EDA, tests and models
├── figures/                            # charts saved by analysis.R
├── report/
│   └── Crime_Cases_in_US_Report.pdf    # full written report
├── us-juvenile-crime-analysis.Rproj
└── README.md
```

**What the script covers:** Problem Statements 1–4 in full, plus the additive logistic regression model from Problem Statement 6. The age-group Chi-Square test (Problem Statement 5) and the interaction model, train/test split and ROC/AUC from Problem Statement 6 are described in the report but are not in this script.

## How to run

1. Install R (4.4 or later) and RStudio.
2. Install the packages:
   ```r
   install.packages(c("tidyverse", "vcd", "lmtest", "Kendall", "car", "rstatix"))
   ```
3. Open `us-juvenile-crime-analysis.Rproj` in RStudio. This sets the working directory to the repo root.
4. Open `scripts/analysis.R` and run it from top to bottom. The charts are saved to `figures/`.

## References
- James, G., Witten, D., Hastie, T., & Tibshirani, R. (2013). *An Introduction to Statistical Learning.* Springer.
- Wooldridge, J. M. (2015). *Introductory Econometrics: A Modern Approach.* Cengage Learning.
- FBI (2019). *Offense Definitions*, Crime in the U.S. 2019. https://ucr.fbi.gov/crime-in-the-u.s/2019/crime-in-the-u.s.-2019/topic-pages/offense-definitions
