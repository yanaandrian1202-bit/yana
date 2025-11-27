#b. ekplorasi data
library(ggplot2)
library(nnet)

# Read data
setwd("C:\\Users\\DELL\\Documents\\yanaS.Mat\\andat teori\\uts")
getwd()
depresi <- read.csv("depresi.csv")

# Basic info menggunakan base R
cat("Dataset dimensions:", dim(depresi), "\n")
cat("Column names:", names(depresi), "\n\n")

# Check structure menggunakan base R
str(depresi)

# Check first few rows
head(depresi)

# Last 10 rows  
cat("\nLast 10 rows:\n")
tail(depresi, 10)

# Check for missing values
cat("\nMissing values by column:\n")
colSums(is.na(depresi))

# Summary statistics menggunakan base R
summary(depresi)

# Check for zeros and special values
cat("\nZero values in bmi:", sum(depresi$bmi == 0, na.rm = TRUE))
cat("\nSpecial values in who_bmi:\n")
print(table(depresi$who_bmi, useNA = "always"))

# Check sample sizes by groups
cat("\nSample size by school year:\n")
print(table(depresi$school_year))

cat("\nSample size by gender:\n")
print(table(depresi$gender))

cat("\nSample size by BMI category:\n")
print(table(depresi$who_bmi))

cat("\nSample size by depression severity:\n")
print(table(depresi$depression_severity, useNA = "always"))

# PERBAIKAN: Gunakan base R untuk membuat calculated_bmi_cat
depresi$calculated_bmi_cat <- with(depresi, {
  ifelse(bmi < 18.5, "Underweight",
         ifelse(bmi >= 18.5 & bmi < 25, "Normal",
                ifelse(bmi >= 25 & bmi < 30, "Overweight",
                       ifelse(bmi >= 30 & bmi < 35, "Class I Obesity",
                              ifelse(bmi >= 35 & bmi < 40, "Class II Obesity",
                                     ifelse(bmi >= 40, "Class III Obesity", "Missing"))))))
})

# PERBAIKAN: Validasi BMI categories
cat("\nComparison of BMI categories:\n")
print(table(Original = depresi$who_bmi, Calculated = depresi$calculated_bmi_cat))

# PERBAIKAN: Validasi PHQ-9 scores dengan depression severity
depresi$calculated_severity <- with(depresi, {
  ifelse(phq_score >= 0 & phq_score <= 4, "None-minimal",
         ifelse(phq_score >= 5 & phq_score <= 9, "Mild",
                ifelse(phq_score >= 10 & phq_score <= 14, "Moderate",
                       ifelse(phq_score >= 15 & phq_score <= 19, "Moderately severe",
                              ifelse(phq_score >= 20 & phq_score <= 27, "Severe", "Invalid")))))
})

cat("\nPHQ-9 score validation:\n")
print(table(Original = depresi$depression_severity, Calculated = depresi$calculated_severity, useNA = "always"))

# PERBAIKAN: Data cleaning untuk visualisasi
# Bersihkan data untuk depression severity
depresi_clean <- depresi[!is.na(depresi$depression_severity) & depresi$depression_severity != "", ]
depresi_clean$depression_severity <- factor(depresi_clean$depression_severity, 
                                            levels = c("None-minimal", "Mild", "Moderate", 
                                                       "Moderately severe", "Severe", "none"))

# Bersihkan data untuk BMI
bmi_clean <- depresi[!is.na(depresi$who_bmi) & depresi$who_bmi != "Not Availble", ]
bmi_clean$who_bmi <- factor(bmi_clean$who_bmi)

# Data untuk hubungan BMI dan depression
both_clean <- depresi[!is.na(depresi$who_bmi) & !is.na(depresi$depression_severity) & 
                        depresi$who_bmi != "Not Availble" & depresi$depression_severity != "", ]
both_clean$who_bmi <- factor(both_clean$who_bmi)
both_clean$depression_severity <- factor(both_clean$depression_severity,
                                         levels = c("None-minimal", "Mild", "Moderate", 
                                                    "Moderately severe", "Severe"))

# PERBAIKAN: Visualisasi dengan penanganan error
tryCatch({
  # 1. Distribution of depression severity
  p1 <- ggplot(depresi_clean, aes(x = depression_severity)) +
    geom_bar(fill = "steelblue", alpha = 0.8) +
    labs(title = "Distribusi Tingkat Keparahan Depresi",
         x = "Tingkat Depresi", y = "Jumlah") +
    theme(axis.text.x = element_text(angle = 45, hjust = 1))
  print(p1)
}, error = function(e) {
  cat("Error in plot 1:", e$message, "\n")
})

tryCatch({
  # 2. BMI categories distribution
  p2 <- ggplot(bmi_clean, aes(x = who_bmi)) +
    geom_bar(fill = "darkorange", alpha = 0.8) +
    labs(title = "Distribusi Kategori BMI",
         x = "Kategori BMI", y = "Jumlah") +
    theme(axis.text.x = element_text(angle = 45, hjust = 1))
  print(p2)
}, error = function(e) {
  cat("Error in plot 2:", e$message, "\n")
})

tryCatch({
  # 3. Relationship between BMI and depression
  p3 <- ggplot(both_clean, aes(x = who_bmi, fill = depression_severity)) +
    geom_bar(position = "fill") +
    labs(title = "Hubungan Kategori BMI dengan Tingkat Depresi",
         x = "Kategori BMI", y = "Proporsi") +
    scale_fill_brewer(palette = "Set2", name = "Tingkat Depresi") +
    theme(axis.text.x = element_text(angle = 45, hjust = 1))
  print(p3)
}, error = function(e) {
  cat("Error in plot 3:", e$message, "\n")
})

# PERBAIKAN: Cross tabulation dengan penanganan data bersih
cat("Cross tabulation: BMI vs Depression Severity\n")
contingency_table <- table(both_clean$who_bmi, both_clean$depression_severity)
print(contingency_table)

# PERBAIKAN: Chi-square test dengan penanganan error
tryCatch({
  cat("\nChi-square test for association:\n")
  chisq_test <- chisq.test(contingency_table)
  print(chisq_test)
}, error = function(e) {
  cat("Error in chi-square test:", e$message, "\n")
})

# PERBAIKAN: Summary statistics by group
cat("\nSummary statistics by depression severity:\n")
result <- aggregate(phq_score ~ depression_severity, 
                    data = depresi_clean, 
                    FUN = function(x) c(mean = mean(x), sd = sd(x), n = length(x)))
print(result)

# PERBAIKAN: Data quality assessment yang lebih komprehensif
cat("\n=== DATA QUALITY ASSESSMENT ===\n")
cat("Total observations:", nrow(depresi), "\n")
cat("Complete cases (no missing values):", sum(complete.cases(depresi)), "\n")
cat("Percentage complete:", round(mean(complete.cases(depresi)) * 100, 1), "%\n")

cat("\nMissing values summary:\n")
missing_summary <- colSums(is.na(depresi))
print(missing_summary[missing_summary > 0])

# PERBAIKAN: Demographic profile
cat("\n=== DEMOGRAPHIC PROFILE ===\n")
cat("Age range:", range(depresi$age, na.rm = TRUE), "\n")
cat("Mean age:", round(mean(depresi$age, na.rm = TRUE), 1), "\n")
cat("SD age:", round(sd(depresi$age, na.rm = TRUE), 1), "\n")

cat("\nGender distribution:\n")
gender_table <- table(depresi$gender)
print(gender_table)
cat("Percentage female:", round(gender_table["female"]/sum(gender_table)*100, 1), "%\n")

# PERBAIKAN: Mental health prevalence
cat("\n=== MENTAL HEALTH PREVALENCE ===\n")
cat("Depression diagnosis:", sum(depresi$depression_diagnosis == TRUE, na.rm = TRUE), 
    "(", round(mean(depresi$depression_diagnosis == TRUE, na.rm = TRUE)*100, 1), "%)\n")
cat("Anxiety diagnosis:", sum(depresi$anxiety_diagnosis == TRUE, na.rm = TRUE),
    "(", round(mean(depresi$anxiety_diagnosis == TRUE, na.rm = TRUE)*100, 1), "%)\n")
cat("Suicidal ideation:", sum(depresi$suicidal == TRUE, na.rm = TRUE),
    "(", round(mean(depresi$suicidal == TRUE, na.rm = TRUE)*100, 1), "%)\n")

# PERBAIKAN: Treatment rates
cat("\n=== TREATMENT RATES ===\n")
cat("Depression treatment:", sum(depresi$depression_treatment == TRUE, na.rm = TRUE),
    "(", round(mean(depresi$depression_treatment == TRUE, na.rm = TRUE)*100, 1), "%)\n")
cat("Anxiety treatment:", sum(depresi$anxiety_treatment == TRUE, na.rm = TRUE),
    "(", round(mean(depresi$anxiety_treatment == TRUE, na.rm = TRUE)*100, 1), "%)\n")

# PERBAIKAN: Additional plots
tryCatch({
  # PHQ-9 score distribution
  p4 <- ggplot(depresi[!is.na(depresi$phq_score), ], aes(x = phq_score)) +
    geom_histogram(binwidth = 1, fill = "purple", alpha = 0.7) +
    labs(title = "Distribusi Skor PHQ-9",
         x = "Skor PHQ-9", y = "Frekuensi")
  print(p4)
}, error = function(e) {
  cat("Error in plot 4:", e$message, "\n")
})

tryCatch({
  # Age distribution by depression severity
  p5 <- ggplot(depresi_clean, aes(x = depression_severity, y = age)) +
    geom_boxplot(fill = "lightgreen", alpha = 0.7) +
    labs(title = "Distribusi Usia berdasarkan Tingkat Depresi",
         x = "Tingkat Depresi", y = "Usia") +
    theme(axis.text.x = element_text(angle = 45, hjust = 1))
  print(p5)
}, error = function(e) {
  cat("Error in plot 5:", e$message, "\n")
})
# TAMBAHAN 1: Analisis korelasi antara variabel numerik
cat("\n=== KORELASI VARIABEL NUMERIK ===\n")
numerical_vars <- depresi[, c("phq_score", "gad_score", "epworth_score", "age", "bmi")]
cor_matrix <- cor(numerical_vars, use = "complete.obs")
print(round(cor_matrix, 2))

# Analisis berdasarkan gender
cat("\n=== ANALISIS BERDASARKAN GENDER ===\n")
cat("Depression severity by gender:\n")
gender_depression <- table(depresi_clean$gender, depresi_clean$depression_severity)
print(gender_depression)

cat("\nBMI categories by gender:\n")
gender_bmi <- table(bmi_clean$gender, bmi_clean$who_bmi)
print(gender_bmi)

# Analisis tren berdasarkan school year
cat("\n=== TREN BERDASARKAN TAHUN SEKOLAH ===\n")
cat("Depression prevalence by school year:\n")
year_depression <- table(depresi$school_year, depresi$depression_severity)
print(year_depression)

# Outlier detection untuk variabel numerik
cat("\n=== OUTLIER DETECTION ===\n")
outlier_check <- function(x) {
  Q1 <- quantile(x, 0.25, na.rm = TRUE)
  Q3 <- quantile(x, 0.75, na.rm = TRUE)
  IQR <- Q3 - Q1
  lower <- Q1 - 1.5 * IQR
  upper <- Q3 + 1.5 * IQR
  return(sum(x < lower | x > upper, na.rm = TRUE))
}

cat("Outliers in phq_score:", outlier_check(depresi$phq_score), "\n")
cat("Outliers in gad_score:", outlier_check(depresi$gad_score), "\n")
cat("Outliers in bmi:", outlier_check(depresi$bmi), "\n")
cat("Outliers in age:", outlier_check(depresi$age), "\n")

# Analisis sleepiness dan hubungannya dengan depresi
cat("\n=== ANALISIS MENGANTUK (SLEEPINESS) ===\n")
cat("Sleepiness by depression severity:\n")
sleep_depression <- table(depresi$sleepiness, depresi$depression_severity, useNA = "always")
print(sleep_depression)

tryCatch({
  # Scatter plot PHQ-9 vs GAD-7
  p6 <- ggplot(depresi, aes(x = phq_score, y = gad_score)) +
    geom_point(alpha = 0.6, color = "blue") +
    geom_smooth(method = "lm", color = "red") +
    labs(title = "Hubungan Skor PHQ-9 dan GAD-7",
         x = "Skor PHQ-9 (Depresi)", y = "Skor GAD-7 (Kecemasan)")
  print(p6)
}, error = function(e) {
  cat("Error in plot 6:", e$message, "\n")
})

tryCatch({
  # Depression severity by gender
  p7 <- ggplot(depresi_clean, aes(x = depression_severity, fill = gender)) +
    geom_bar(position = "dodge") +
    labs(title = "Tingkat Depresi berdasarkan Gender",
         x = "Tingkat Depresi", y = "Jumlah") +
    theme(axis.text.x = element_text(angle = 45, hjust = 1))
  print(p7)
}, error = function(e) {
  cat("Error in plot 7:", e$message, "\n")
})

### c. BUILDING FORMAL STATISTICAL MODELS ###

cat("=== c. BUILDING FORMAL STATISTICAL MODELS ===\n")

# Load required libraries untuk modeling
library(dplyr)
library(MASS)

# Persiapan data untuk modeling - menggunakan base R sebagai alternatif
model_data <- both_clean
model_data <- model_data[!is.na(model_data$gender) & !is.na(model_data$age), ]

# Buat variabel baru menggunakan base R
model_data$depression_binary <- ifelse(model_data$depression_severity %in% c("Moderate", "Moderately severe", "Severe"), 1, 0)
model_data$bmi_category <- factor(model_data$who_bmi)
model_data$gender <- factor(model_data$gender)

cat("Sample size for modeling:", nrow(model_data), "\n\n")

# MODEL 1: Logistic Regression untuk Depression Binary
cat("1. BINARY LOGISTIC REGRESSION MODEL\n")
cat("Outcome: Depression (Binary - Moderate/Severe vs None/Mild)\n")
cat("Predictors: BMI category, gender, age\n\n")

logit_model <- glm(depression_binary ~ bmi_category + gender + age,
                   data = model_data, family = binomial)

cat("Model Summary:\n")
print(summary(logit_model))

# Hitung odds ratios
cat("\nOdds Ratios and Confidence Intervals:\n")
odds_ratios <- exp(coef(logit_model))
conf_int <- exp(confint(logit_model))

results_table <- data.frame(
  Predictor = names(odds_ratios),
  Odds_Ratio = round(odds_ratios, 3),
  CI_2.5 = round(conf_int[,1], 3),
  CI_97.5 = round(conf_int[,2], 3),
  P_Value = round(summary(logit_model)$coefficients[,4], 4)
)
print(results_table)

# MODEL 2: Linear Regression untuk PHQ Score
cat("\n\n2. LINEAR REGRESSION MODEL\n")
cat("Outcome: PHQ-9 Score (Continuous)\n")
cat("Predictors: BMI category, gender, age\n\n")

linear_model <- lm(phq_score ~ bmi_category + gender + age,
                   data = model_data)

cat("Model Summary:\n")
print(summary(linear_model))

# MODEL 3: Ordinal Logistic Regression
cat("\n\n3. ORDINAL LOGISTIC REGRESSION MODEL\n")
cat("Outcome: Depression Severity (Ordinal)\n")
cat("Predictors: BMI category, gender, age\n\n")

# Filter data untuk ordinal model
ordinal_data <- model_data
ordinal_data$depression_ordinal <- factor(ordinal_data$depression_severity,
                                          levels = c("None-minimal", "Mild", "Moderate", "Moderately severe", "Severe"))

ordinal_model <- polr(depression_ordinal ~ bmi_category + gender + age,
                      data = ordinal_data, Hess = TRUE)

cat("Model Summary:\n")
print(summary(ordinal_model))

# MODEL 4: Multinomial Logistic Regression
cat("\n\n4. MULTINOMIAL LOGISTIC REGRESSION MODEL\n")
cat("Outcome: Depression Severity (Multinomial)\n")
cat("Predictors: BMI category, gender\n\n")

multi_data <- ordinal_data
multi_model <- multinom(depression_ordinal ~ bmi_category + gender,
                        data = multi_data)

cat("Model Summary:\n")
print(summary(multi_model))

# Predicted probabilities untuk interpretasi
cat("\n\n5. PREDICTED PROBABILITIES\n")

# Buat data baru untuk prediksi menggunakan base R
bmi_levels <- levels(model_data$bmi_category)
gender_levels <- c("male", "female")

new_data <- expand.grid(
  bmi_category = bmi_levels,
  gender = gender_levels,
  age = mean(model_data$age)
)

# Prediksi dari logistic model
new_data$pred_prob <- predict(logit_model, newdata = new_data, type = "response")

cat("Predicted Probabilities of Depression by BMI and Gender:\n")
pred_results <- new_data
pred_results$pred_prob <- round(pred_results$pred_prob * 100, 1)
print(pred_results[order(pred_results$bmi_category, pred_results$gender), ])

# Visualisasi hasil model
cat("\n6. MODEL VISUALIZATION...\n")

# Plot predicted probabilities
p4 <- ggplot(pred_results, aes(x = bmi_category, y = pred_prob, fill = gender)) +
  geom_bar(stat = "identity", position = "dodge", alpha = 0.8) +
  labs(title = "Predicted Probability of Depression by BMI Category and Gender",
       subtitle = "Based on Logistic Regression Model",
       x = "BMI Category", y = "Predicted Probability (%)",
       fill = "Gender") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))
print(p4)

# Model comparison
cat("\n7. MODEL COMPARISON\n")
cat("Logistic Regression AIC:", round(AIC(logit_model), 2), "\n")
cat("Linear Regression AIC:", round(AIC(linear_model), 2), "\n")
cat("Sample sizes:\n")
cat("  - All models:", nrow(model_data), "\n")

# Diagnostic plots untuk linear model
cat("\n8. MODEL DIAGNOSTICS\n")
par(mfrow = c(2, 2))
plot(linear_model, main = "Diagnostic Plots for Linear Regression Model")
par(mfrow = c(1, 1))

# Additional analysis: ANOVA untuk perbedaan mean PHQ score across BMI categories
cat("\n9. ANOVA - PHQ SCORE ACROSS BMI CATEGORIES\n")
anova_model <- aov(phq_score ~ bmi_category, data = model_data)
print(summary(anova_model))

# Post-hoc test jika ANOVA signifikan
cat("\nPOST-HOC TEST (Tukey HSD):\n")
tukey_result <- TukeyHSD(anova_model)
print(tukey_result)

