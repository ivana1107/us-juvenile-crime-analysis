# =============================================================================
# US Juvenile Crime Analysis (1994-2016)
# Run from the repository root (open us-juvenile-crime-analysis.Rproj in RStudio).
# Charts are saved to figures/.
# =============================================================================

# --- Packages -----------------------------------------------------------------
# Run once if needed:
# install.packages(c("tidyverse", "vcd", "lmtest", "Kendall", "car", "rstatix"))

library(vcd)       # mosaic plot
library(lmtest)    # Durbin-Watson test
library(Kendall)   # Mann-Kendall trend test
library(car)       # Levene's test
library(rstatix)   # Games-Howell post-hoc test
library(tidyverse) # readr, dplyr, tidyr, ggplot2, stringr, tibble (loaded last so dplyr wins)

dir.create("figures", showWarnings = FALSE)

# =============================================================================
# Data cleaning and preparation
# =============================================================================
data <- read_csv("data/arrests_national_juvenile.csv")
summary(data)

new_data <- subset(data, select = -c(id, state_abbr, offense_code, agencies))

new_data$total_juveniles <- new_data$total_male + new_data$total_female
new_data$arrest_rate <- (new_data$total_juveniles / new_data$population) * 1000
new_data$white_arrest_rate <- (new_data$white / new_data$race_population) * 1000
new_data$black_arrest_rate <- (new_data$black / new_data$race_population) * 1000
new_data$asianPacific_arrest_rate <- (new_data$asian_pacific_islander / new_data$race_population) * 1000
new_data$americanIndian_arrest_rate <- (new_data$american_indian / new_data$race_population) * 1000

clean_data <- subset(new_data, select = -c(white, black, asian_pacific_islander, american_indian))

missing_values <- colSums(is.na(clean_data))
print(missing_values[missing_values > 0])

# Missing counts / rates are treated as 0 arrests
na_cols <- c("m_0_9", "f_0_9", "m_10_12", "f_10_12", "f_13_14", "f_15",
             "f_16", "asianPacific_arrest_rate", "americanIndian_arrest_rate")
clean_data[na_cols][is.na(clean_data[na_cols])] <- 0

cat("\nAfter filling in missing values:\n")
print(colSums(is.na(clean_data)))

# =============================================================================
# Problem Statement 1: Descriptive statistics and exploratory analysis
# =============================================================================

# --- 1.1 Total juvenile arrests over the years by gender ---
gender_summary <- aggregate(
  cbind(total_male, total_female) ~ year,
  data = clean_data,
  FUN = sum,
  na.rm = TRUE
)

gender_plot_data <- pivot_longer(
  gender_summary,
  cols = c(total_male, total_female),
  names_to = "Gender",
  values_to = "Total_Arrests"
)

gender_plot_data$Gender <- factor(gender_plot_data$Gender,
                                  levels = c("total_male", "total_female"),
                                  labels = c("Male", "Female"))

p_gender <- ggplot(gender_plot_data, aes(x = year, y = Total_Arrests, color = Gender)) +
  geom_line(linewidth = 1) +
  labs(title = "Total Juvenile Arrests by Gender Over Years",
       x = "Year",
       y = "Total Arrests") +
  theme_minimal()
print(p_gender)
ggsave("figures/arrests_by_gender.png", p_gender, width = 7, height = 5, bg = "white")

# --- 1.2 Total juvenile arrests over the years by age group ---
age_data <- clean_data %>%
  mutate(
    total_0_9   = m_0_9 + f_0_9,
    total_10_12 = m_10_12 + f_10_12,
    total_13_14 = m_13_14 + f_13_14,
    total_15    = m_15 + f_15,
    total_16    = m_16 + f_16,
    total_17    = m_17 + f_17
  )

age_summary <- aggregate(
  cbind(total_0_9, total_10_12, total_13_14, total_15, total_16, total_17) ~ year,
  data = age_data,
  FUN = sum,
  na.rm = TRUE
)

age_plot_data <- pivot_longer(
  age_summary,
  cols = starts_with("total_"),
  names_to = "Age_Group",
  values_to = "Total_Arrests"
)
age_plot_data$Age_Group <- factor(age_plot_data$Age_Group,
                                  levels = c("total_0_9", "total_10_12", "total_13_14", "total_15", "total_16", "total_17"),
                                  labels = c("0-9", "10-12", "13-14", "15", "16", "17"))

p_age <- ggplot(age_plot_data, aes(x = year, y = Total_Arrests, color = Age_Group)) +
  geom_line(linewidth = 1) +
  labs(title = "Total Juvenile Arrests by Age Group Over Years",
       x = "Year",
       y = "Total Arrests") +
  theme_minimal()
print(p_age)
ggsave("figures/arrests_by_age_group.png", p_age, width = 7, height = 5, bg = "white")

age_spread_analysis <- age_plot_data %>%
  group_by(Age_Group) %>%
  summarise(
    Average_Arrests = mean(Total_Arrests, na.rm = TRUE),
    Variance = var(Total_Arrests, na.rm = TRUE),
    Standard_Deviation = sd(Total_Arrests, na.rm = TRUE)
  )

cat("\n--- Variance and Standard Deviation of Total Arrests by Age Group (over the years) ---\n")
print(age_spread_analysis)

# --- 1.3 Average arrest rates over the years by racial group ---
race_summary_rates <- clean_data %>%
  group_by(year) %>%
  summarise(
    White_Rate = mean(white_arrest_rate, na.rm = TRUE),
    Black_Rate = mean(black_arrest_rate, na.rm = TRUE),
    Asian_Pacific_Rate = mean(asianPacific_arrest_rate, na.rm = TRUE),
    American_Indian_Rate = mean(americanIndian_arrest_rate, na.rm = TRUE)
  )

race_plot_data_rates <- pivot_longer(
  race_summary_rates,
  cols = c(White_Rate, Black_Rate, Asian_Pacific_Rate, American_Indian_Rate),
  names_to = "Race",
  values_to = "Average_Arrest_Rate"
)

race_plot_data_rates$Race <- factor(race_plot_data_rates$Race,
                                    levels = c("White_Rate", "Black_Rate", "Asian_Pacific_Rate", "American_Indian_Rate"),
                                    labels = c("White", "Black", "Asian/Pacific Islander", "American Indian"))

p_race <- ggplot(race_plot_data_rates, aes(x = year, y = Average_Arrest_Rate, color = Race)) +
  geom_line(linewidth = 1) +
  labs(title = "Juvenile Arrest Rates by Racial Group Over Years",
       x = "Year",
       y = "Average Arrest Rate") +
  theme_minimal()
print(p_race)
ggsave("figures/arrest_rates_by_race.png", p_race, width = 7, height = 5, bg = "white")

# --- 1.4 Top 10 crimes committed by juveniles ---
top_crimes_by_arrest_volume <- clean_data %>%
  filter(offense_name != "All Other Offenses") %>%
  group_by(offense_name) %>%
  summarise(
    Total_Juvenile_Arrests = sum(total_male, na.rm = TRUE) + sum(total_female, na.rm = TRUE)
  ) %>%
  arrange(desc(Total_Juvenile_Arrests)) %>%
  head(10)

cat("Top 10 Most Committed Crimes by Juveniles (ranked by total male + female arrests):\n")
print(top_crimes_by_arrest_volume)

p_top10 <- ggplot(top_crimes_by_arrest_volume,
                  aes(x = reorder(offense_name, -Total_Juvenile_Arrests),
                      y = Total_Juvenile_Arrests,
                      fill = offense_name)) +
  geom_bar(stat = "identity") +
  labs(title = "Top 10 Most Committed Juvenile Crimes (by Total Arrests)",
       x = "Crime Type",
       y = "Total Number of Juvenile Arrests") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1), legend.position = "none")
print(p_top10)
ggsave("figures/top10_crimes.png", p_top10, width = 7, height = 5, bg = "white")

# --- 1.5 Top 10 crimes by gender ---
top_male <- clean_data %>%
  filter(offense_name != "All Other Offenses") %>%
  count(offense_name, wt = total_male, name = "Total_Arrests", sort = TRUE) %>%
  head(10)

p_top_male <- ggplot(top_male, aes(x = reorder(offense_name, -Total_Arrests), y = Total_Arrests)) +
  geom_bar(stat = "identity", fill = "steelblue") +
  labs(title = "Top 10 Crimes (Male)",
       x = "Crime Type",
       y = "Arrests") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))
print(p_top_male)

top_female <- clean_data %>%
  filter(offense_name != "All Other Offenses") %>%
  count(offense_name, wt = total_female, name = "Total_Arrests", sort = TRUE) %>%
  head(10)

p_top_female <- ggplot(top_female, aes(x = reorder(offense_name, -Total_Arrests), y = Total_Arrests)) +
  geom_bar(stat = "identity", fill = "salmon") +
  labs(title = "Top 10 Crimes (Female)",
       x = "Crime Type",
       y = "Arrests") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))
print(p_top_female)

# --- 1.6 Spread of yearly arrests for the top 10 crimes ---
crime_yearly_data <- clean_data %>%
  group_by(year, offense_name) %>%
  summarise(
    Yearly_Total = sum(total_male, na.rm = TRUE) + sum(total_female, na.rm = TRUE),
    .groups = "drop"
  )

top_10_names <- top_crimes_by_arrest_volume$offense_name
crime_yearly_top10 <- crime_yearly_data %>%
  filter(offense_name %in% top_10_names)

crime_spread_analysis <- crime_yearly_top10 %>%
  group_by(offense_name) %>%
  summarise(
    Average_Arrests = mean(Yearly_Total, na.rm = TRUE),
    Variance = var(Yearly_Total, na.rm = TRUE),
    Standard_Deviation = sd(Yearly_Total, na.rm = TRUE)
  ) %>%
  arrange(desc(Average_Arrests))

cat("\n--- Variance and Standard Deviation for Top 10 Crimes ---\n")
print(crime_spread_analysis)

p_box <- ggplot(crime_yearly_top10,
                aes(x = reorder(offense_name, -Yearly_Total, FUN = median),
                    y = Yearly_Total,
                    fill = offense_name)) +
  geom_boxplot() +
  labs(title = "Distribution of Yearly Arrests for Top 10 Crimes",
       x = "Crime Type",
       y = "Yearly Arrests") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1), legend.position = "none")
print(p_box)
ggsave("figures/top10_crimes_boxplot.png", p_box, width = 7, height = 5, bg = "white")

# --- 1.7 Top 10 crimes, stacked by gender ---
gender_crime_counts <- clean_data %>%
  group_by(offense_name) %>%
  summarise(
    Male_Arrests = sum(total_male, na.rm = TRUE),
    Female_Arrests = sum(total_female, na.rm = TRUE)
  ) %>%
  ungroup() %>%
  mutate(Total_Arrests = Male_Arrests + Female_Arrests) %>%
  arrange(desc(Total_Arrests))

top_N_crimes <- 10
top_crimes_by_gender <- head(gender_crime_counts, top_N_crimes)

top_crimes_long <- top_crimes_by_gender %>%
  select(offense_name, Male_Arrests, Female_Arrests) %>%
  pivot_longer(
    cols = c(Male_Arrests, Female_Arrests),
    names_to = "Gender",
    values_to = "Number_of_Arrests"
  )

top_crimes_long$offense_name <- factor(top_crimes_long$offense_name,
                                       levels = top_crimes_by_gender$offense_name)

top_crimes_long$Gender <- factor(top_crimes_long$Gender,
                                 levels = c("Male_Arrests", "Female_Arrests"),
                                 labels = c("Male", "Female"))

p_stacked <- ggplot(top_crimes_long, aes(x = offense_name, y = Number_of_Arrests, fill = Gender)) +
  geom_bar(stat = "identity", position = "stack") +
  labs(title = paste("Top", top_N_crimes, "Juvenile Crimes by Gender"),
       x = "Crime Type",
       y = "Number of Arrests") +
  scale_fill_manual(values = c("Male" = "steelblue", "Female" = "salmon")) +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))
print(p_stacked)

# =============================================================================
# Problem Statement 2: Trend of juvenile arrest rates over time
# =============================================================================

# --- 2.1 Prepare yearly data ---
yearly_slr_data <- clean_data %>%
  group_by(year) %>%
  summarise(
    Total_Annual_Arrests = sum(total_male, na.rm = TRUE) + sum(total_female, na.rm = TRUE),
    Population = max(population, na.rm = TRUE)
  ) %>%
  mutate(Annual_Arrest_Rate = (Total_Annual_Arrests / Population) * 1000)

# --- 2.2 Fit the Simple Linear Regression (SLR) model ---
slr_model <- lm(Annual_Arrest_Rate ~ year, data = yearly_slr_data)
print(summary(slr_model))

# --- 2.3 Assumption checking ---

# A. Linearity & homoscedasticity (diagnostic plots)
par(mfrow = c(2, 2))
plot(slr_model)
par(mfrow = c(1, 1))

# B. Normality of residuals: Shapiro-Wilk (p > 0.05 => normal)
shapiro_result <- shapiro.test(residuals(slr_model))
cat("\n--- Shapiro-Wilk Test for Normality ---\n")
print(shapiro_result)

# C. Independence of errors (autocorrelation), important for time series
# Durbin-Watson: H0 = no autocorrelation.
# DW near 2 = no autocorrelation (good); DW < 1 or > 3 = high autocorrelation (regression unreliable).
dw_result <- dwtest(slr_model)
cat("\n--- Durbin-Watson Test for Autocorrelation ---\n")
print(dw_result)

# --- 2.4 Prediction & confidence intervals ---
pred_years <- data.frame(year = seq(min(yearly_slr_data$year), max(yearly_slr_data$year), length.out = 100))

pi_preds <- predict(slr_model, newdata = pred_years, interval = "prediction", level = 0.95)
ci_preds <- predict(slr_model, newdata = pred_years, interval = "confidence", level = 0.95)

plot_data <- data.frame(
  year = pred_years$year,
  fit = pi_preds[, "fit"],
  lwr_pi = pi_preds[, "lwr"],
  upr_pi = pi_preds[, "upr"],
  lwr_ci = ci_preds[, "lwr"],
  upr_ci = ci_preds[, "upr"]
)

study_years_data <- yearly_slr_data %>%
  filter(year >= 2008 & year <= 2014)

p_slr <- ggplot() +
  geom_ribbon(data = plot_data, aes(x = year, ymin = lwr_pi, ymax = upr_pi), fill = "red", alpha = 0.1) +
  geom_ribbon(data = plot_data, aes(x = year, ymin = lwr_ci, ymax = upr_ci), fill = "blue", alpha = 0.2) +
  geom_line(data = plot_data, aes(x = year, y = fit), color = "blue", linewidth = 1) +
  geom_point(data = yearly_slr_data, aes(x = year, y = Annual_Arrest_Rate), size = 2) +
  geom_point(data = study_years_data, aes(x = year, y = Annual_Arrest_Rate), color = "red", size = 3) +
  labs(title = "Trend of Juvenile Crime Rates (1994-2016)",
       subtitle = "Shaded Red = Prediction Interval, Shaded Blue = Confidence Interval",
       x = "Year",
       y = "Arrest Rate (per 1000 Population)") +
  theme_minimal()
print(p_slr)
ggsave("figures/linear_trend.png", p_slr, width = 7, height = 5, bg = "white")

# --- 2.5 LOESS smoothing (non-linear trend) ---
p_loess <- ggplot(yearly_slr_data, aes(x = year, y = Annual_Arrest_Rate)) +
  geom_point() +
  geom_smooth(method = "loess", formula = y ~ x, color = "darkgreen", fill = "lightgreen") +
  labs(title = "Smoothed Trend of Juvenile Arrest Rates",
       x = "Year",
       y = "Arrest Rate (per 1000 Population)") +
  theme_minimal()
print(p_loess)
ggsave("figures/loess_trend.png", p_loess, width = 7, height = 5, bg = "white")

# --- 2.6 Mann-Kendall trend test (no linearity / independence assumption) ---
mk_test <- MannKendall(yearly_slr_data$Annual_Arrest_Rate)
summary(mk_test)

# =============================================================================
# Problem Statement 3: Race and juvenile arrest rates
# =============================================================================

# --- 3.1 Reshape race arrest rates from wide to long format ---
arrest_rate_long <- clean_data %>%
  pivot_longer(
    cols = c(white_arrest_rate, black_arrest_rate, asianPacific_arrest_rate, americanIndian_arrest_rate),
    names_to = "Race_Category_Raw",
    values_to = "Arrest_Rate"
  ) %>%
  mutate(
    Race = case_when(
      str_detect(Race_Category_Raw, "white") ~ "White",
      str_detect(Race_Category_Raw, "black") ~ "Black",
      str_detect(Race_Category_Raw, "asianPacific") ~ "Asian/Pacific Islander",
      str_detect(Race_Category_Raw, "americanIndian") ~ "American Indian/Alaska Native",
      TRUE ~ "Other"
    ),
    Race = as.factor(Race)
  ) %>%
  drop_na(Arrest_Rate)

# --- 3.2 Box plot of arrest rates by race ---
p_race_box <- ggplot(arrest_rate_long, aes(x = Race, y = Arrest_Rate, fill = Race)) +
  geom_boxplot() +
  labs(title = "Distribution of Juvenile Arrest Rates by Race",
       y = "Arrest Rate (per 1,000)",
       x = "Racial Group") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1), legend.position = "none")
print(p_race_box)
ggsave("figures/arrest_rates_by_race_boxplot.png", p_race_box, width = 7, height = 5, bg = "white")

# --- 3.3 One-way ANOVA ---
anova_model <- aov(Arrest_Rate ~ Race, data = arrest_rate_long)
summary(anova_model)

# Assumption checks: normality (Shapiro-Wilk + Q-Q plot)
anova_residuals <- residuals(anova_model)
shapiro.test(anova_residuals)

qqnorm(anova_residuals)
qqline(anova_residuals)

# Assumption checks: homogeneity of variances (Levene's test)
leveneTest(Arrest_Rate ~ Race, data = arrest_rate_long)

# --- 3.4 Welch's one-way ANOVA (does not assume equal variances) ---
welch_anova_result <- oneway.test(Arrest_Rate ~ Race,
                                  data = arrest_rate_long,
                                  var.equal = FALSE)
print(welch_anova_result)

# --- 3.5 Games-Howell post-hoc test ---
gh_results <- arrest_rate_long %>%
  games_howell_test(Arrest_Rate ~ Race)
print(gh_results, width = Inf)

# =============================================================================
# Problem Statement 4: Gender and offense type
# =============================================================================

# Normality check of arrest counts by gender
qqnorm(clean_data$total_male)
qqline(clean_data$total_male)
# Points do not follow the line: normality assumption violated

qqnorm(clean_data$total_female)
qqline(clean_data$total_female)

# Non-parametric comparison of medians
wilcox.test(clean_data$total_male, clean_data$total_female, alternative = "two.sided")
# Small p-value: median arrests differ significantly between genders

# --- 4.1 Contingency table of offense x gender (all years combined) ---
aggregated_arrests <- clean_data %>%
  group_by(offense_name) %>%
  summarise(
    Total_Male_Arrests = sum(total_male, na.rm = TRUE),
    Total_Female_Arrests = sum(total_female, na.rm = TRUE),
    .groups = "drop"
  )

contingency_matrix <- aggregated_arrests %>%
  column_to_rownames(var = "offense_name") %>%
  as.matrix()
print(contingency_matrix)

# --- 4.2 Chi-Square test of independence ---
chi_sq_result <- chisq.test(contingency_matrix)
print(chi_sq_result)
# Small p-value: significant association between gender and offense category

print(chi_sq_result$expected)
# Assumption check: all expected counts > 5, so the test is reliable

# --- 4.3 Standardized residuals (Z-scores) ---
std_residuals <- chi_sq_result$stdres
print("--- Standardized Residuals (Z-Scores) ---")
print(std_residuals)

# Mosaic plot: blue = more arrests than expected, red = fewer
mosaic(contingency_matrix,
       shade = TRUE,
       legend = TRUE,
       main = "Mosaic Plot of Gender vs. Offense (with Residuals)",
       labeling = labeling_border(rot_labels = c(0, 90, 0, 0)))

residual_df <- as.data.frame(std_residuals) %>%
  rownames_to_column(var = "Offense_Name") %>%
  pivot_longer(
    cols = starts_with("Total_"),
    names_to = "Gender",
    values_to = "Standardized_Residual"
  ) %>%
  mutate(Gender = str_remove(Gender, "Total_") %>% str_remove("_Arrests"))

# Top 3 offenses disproportionately HIGH for males (Z >= 1.96)
top_male_residuals <- residual_df %>%
  filter(Gender == "Male", Standardized_Residual >= 1.96) %>%
  arrange(desc(Standardized_Residual)) %>%
  head(3)
print("--- TOP 3 OFFENSES: DISPROPORTIONATELY HIGH FOR MALES (Z >= 1.96) ---")
print(top_male_residuals)

# Top 3 offenses disproportionately HIGH for females (Z >= 1.96)
top_female_residuals <- residual_df %>%
  filter(Gender == "Female", Standardized_Residual >= 1.96) %>%
  arrange(desc(Standardized_Residual)) %>%
  head(3)
print("--- TOP 3 OFFENSES: DISPROPORTIONATELY HIGH FOR FEMALES (Z >= 1.96) ---")
print(top_female_residuals)

# Top 3 offenses disproportionately LOW for males (Z <= -1.96)
top_male_low_residuals <- residual_df %>%
  filter(Gender == "Male", Standardized_Residual <= -1.96) %>%
  arrange(Standardized_Residual) %>%
  head(3)
print("--- TOP 3 OFFENSES: DISPROPORTIONATELY LOW FOR MALES (Z <= -1.96) ---")
print(top_male_low_residuals)

# Top 3 offenses disproportionately LOW for females (Z <= -1.96)
top_female_low_residuals <- residual_df %>%
  filter(Gender == "Female", Standardized_Residual <= -1.96) %>%
  arrange(Standardized_Residual) %>%
  head(3)
print("--- TOP 3 OFFENSES: DISPROPORTIONATELY LOW FOR FEMALES (Z <= -1.96) ---")
print(top_female_low_residuals)

# =============================================================================
# Problem Statement 6: Logistic regression, violent vs property crime
# (FBI UCR Part I crimes)
# =============================================================================
violent_crimes <- c("Homicide", "Rape", "Robbery", "Aggravated Assault")
property_crimes <- c("Burglary", "Larceny", "Motor Vehicle Theft", "Arson")

# --- 6.1 Keep Part I crimes and label the outcome ---
logistic_base <- clean_data %>%
  mutate(
    Outcome = case_when(
      offense_name %in% violent_crimes ~ "Violent",
      offense_name %in% property_crimes ~ "Property",
      TRUE ~ "Other"
    )
  ) %>%
  filter(Outcome != "Other") %>%
  select(year, Outcome, starts_with("m_"), starts_with("f_"))

# --- 6.2 Pivot age/gender count columns to long format ---
logistic_long <- logistic_base %>%
  pivot_longer(
    cols = starts_with("m_") | starts_with("f_"),
    names_to = "Age_Gender_Group",
    values_to = "Count"
  ) %>%
  drop_na(Count) %>%
  filter(Count > 0)

# --- 6.3 Split into Age_Group and Gender predictors; Success = violent, Failure = property ---
final_model_data <- logistic_long %>%
  mutate(
    Gender = factor(substr(Age_Gender_Group, 1, 1), levels = c("f", "m"), labels = c("Female", "Male")),
    Age_Group = factor(substr(Age_Gender_Group, 3, nchar(Age_Gender_Group)))
  ) %>%
  group_by(Age_Group, Gender, Outcome) %>%
  summarise(Total_Arrests = sum(Count, na.rm = TRUE), .groups = "drop") %>%
  pivot_wider(names_from = Outcome, values_from = Total_Arrests) %>%
  mutate(Success = Violent, Failure = Property) %>%
  select(Age_Group, Gender, Success, Failure) %>%
  drop_na()

# --- 6.4 Additive logistic regression: log-odds of violent crime ~ age group + gender ---
multi_log_model <- glm(
  cbind(Success, Failure) ~ Age_Group + Gender,
  data = final_model_data,
  family = binomial(link = "logit")
)
summary(multi_log_model)

# --- 6.5 Example prediction ---
new_data_pred <- data.frame(
  Age_Group = factor("15", levels = levels(final_model_data$Age_Group)),   # change age group here
  Gender = factor("Male", levels = levels(final_model_data$Gender))        # change Male / Female here
)

predicted_log_odds <- predict(multi_log_model, new_data_pred, type = "link")
predicted_probability <- plogis(predicted_log_odds)

cat(sprintf(
  "\nPredicted Probability of a Violent Crime for a Male, Age 15: %.4f\n", predicted_probability
))
