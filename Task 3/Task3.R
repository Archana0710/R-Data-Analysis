# ============================================================
# WEEK 3 TASK
# STATISTICAL ANALYSIS AND PREDICTIVE MODELING USING R
# ============================================================


# ------------------------------------------------------------
# 1. LOAD REQUIRED PACKAGES
# ------------------------------------------------------------

library(tidyverse)

# Install these packages ONLY if they are not already installed
packages_needed <- c(
  "caret",
  "pROC"
)

new_packages <- packages_needed[
  !(packages_needed %in% installed.packages()[, "Package"])
]

if (length(new_packages) > 0) {
  install.packages(new_packages)
}

library(caret)
library(pROC)


# ------------------------------------------------------------
# 2. IMPORT DATASET
# ------------------------------------------------------------

url <- "https://raw.githubusercontent.com/datasciencedojo/datasets/master/titanic.csv"

titanic <- read.csv(
  url,
  stringsAsFactors = FALSE
)

dim(titanic)
head(titanic)
str(titanic)


# ------------------------------------------------------------
# 3. DATA PREPARATION
# ------------------------------------------------------------

# Convert blank strings to NA
titanic$Embarked[
  titanic$Embarked == ""
] <- NA

# Median imputation for Age
median_age <- median(
  titanic$Age,
  na.rm = TRUE
)

titanic$Age[
  is.na(titanic$Age)
] <- median_age


# Mode imputation for Embarked
embarked_mode <- names(
  sort(
    table(titanic$Embarked),
    decreasing = TRUE
  )
)[1]

titanic$Embarked[
  is.na(titanic$Embarked)
] <- embarked_mode


# Convert variables to factors
titanic <- titanic %>%
  mutate(
    
    SurvivedFactor = factor(
      Survived,
      levels = c(0, 1),
      labels = c(
        "No",
        "Yes"
      )
    ),
    
    Sex = factor(Sex),
    
    PclassFactor = factor(
      Pclass,
      levels = c(1, 2, 3),
      labels = c(
        "First",
        "Second",
        "Third"
      )
    ),
    
    Embarked = factor(Embarked)
  )


# Verify cleaned dataset
str(titanic)

colSums(
  is.na(
    titanic[
      c(
        "Survived",
        "Sex",
        "Pclass",
        "Age",
        "Fare",
        "SibSp",
        "Parch"
      )
    ]
  )
)

# ============================================================
# 4. DESCRIPTIVE STATISTICAL ANALYSIS
# ============================================================

summary(
  titanic[
    c(
      "Age",
      "Fare",
      "SibSp",
      "Parch"
    )
  ]
)

# Survival distribution
table(
  titanic$SurvivedFactor
)

round(
  prop.table(
    table(titanic$SurvivedFactor)
  ) * 100,
  2
)

# Survival by sex
table(
  titanic$Sex,
  titanic$SurvivedFactor
)

# Survival by passenger class
table(
  titanic$PclassFactor,
  titanic$SurvivedFactor
)

# ============================================================
# 5. NORMALITY TESTING
# ============================================================

set.seed(123)

age_sample <- sample(
  titanic$Age,
  size = 500
)

fare_sample <- sample(
  titanic$Fare,
  size = 500
)

# Shapiro-Wilk normality tests
shapiro_age <- shapiro.test(
  age_sample
)

shapiro_fare <- shapiro.test(
  fare_sample
)

shapiro_age
shapiro_fare

# ============================================================
# 6. HYPOTHESIS TEST 1
# SEX AND SURVIVAL
# ============================================================

sex_survival_table <- table(
  titanic$Sex,
  titanic$SurvivedFactor
)

sex_survival_table

chi_sex <- chisq.test(
  sex_survival_table
)

chi_sex
chi_sex$expected

# ============================================================
# 7. HYPOTHESIS TEST 2
# PASSENGER CLASS AND SURVIVAL
# ============================================================

class_survival_table <- table(
  titanic$PclassFactor,
  titanic$SurvivedFactor
)

class_survival_table

chi_class <- chisq.test(
  class_survival_table
)

chi_class
chi_class$expected

# ============================================================
# 8. HYPOTHESIS TEST 3
# FARE AND SURVIVAL
# ============================================================

wilcox_fare <- wilcox.test(
  Fare ~ SurvivedFactor,
  data = titanic,
  exact = FALSE
)

wilcox_fare

# ============================================================
# 9. CORRELATION ANALYSIS
# ============================================================

numeric_data <- titanic %>%
  select(
    Survived,
    Pclass,
    Age,
    SibSp,
    Parch,
    Fare
  )

cor_matrix <- cor(
  numeric_data,
  method = "spearman",
  use = "complete.obs"
)

round(
  cor_matrix,
  2
)

# Formal correlation test:
# Passenger class and fare



# ============================================================
# 10. CREATE MODELING DATASET
# ============================================================

model_data <- titanic %>%
  select(
    SurvivedFactor,
    Sex,
    PclassFactor,
    Age,
    Fare,
    SibSp,
    Parch
  )

str(model_data)


# ============================================================
# 11. TRAIN-TEST SPLIT
# ============================================================

set.seed(123)

train_index <- createDataPartition(
  model_data$SurvivedFactor,
  p = 0.80,
  list = FALSE
)

train_data <- model_data[
  train_index,
]

test_data <- model_data[
  -train_index,
]


# Verify dimensions
dim(train_data)
dim(test_data)


# Check outcome proportions
prop.table(
  table(train_data$SurvivedFactor)
)

prop.table(
  table(test_data$SurvivedFactor)
)

# ============================================================
# 12. LOGISTIC REGRESSION MODEL
# ============================================================

logistic_model <- glm(
  SurvivedFactor ~
    Sex +
    PclassFactor +
    Age +
    Fare +
    SibSp +
    Parch,
  data = train_data,
  family = binomial
)

summary(
  logistic_model
)

# ============================================================
# 13. ODDS RATIOS
# ============================================================

odds_ratios <- exp(
  coef(logistic_model)
)

round(
  odds_ratios,
  3
)

# Odds ratios with confidence intervals
OR_table <- exp(
  cbind(
    OR = coef(logistic_model),
    confint.default(logistic_model)
  )
)

round(
  OR_table,
  3
)

# ============================================================
# 14. MODEL PREDICTIONS
# ============================================================

predicted_probabilities <- predict(
  logistic_model,
  newdata = test_data,
  type = "response"
)

head(
  predicted_probabilities
)


# Convert probabilities to classes
predicted_classes <- ifelse(
  predicted_probabilities >= 0.5,
  "Yes",
  "No"
)

predicted_classes <- factor(
  predicted_classes,
  levels = c(
    "No",
    "Yes"
  )
)

# ============================================================
# 15. CONFUSION MATRIX
# ============================================================

conf_matrix <- confusionMatrix(
  predicted_classes,
  test_data$SurvivedFactor,
  positive = "Yes"
)

conf_matrix

# ============================================================
# 16. ROC CURVE AND AUC
# ============================================================

# Calculate ROC curve
roc_model <- roc(
  response = test_data$SurvivedFactor,
  predictor = predicted_probabilities,
  levels = c("No", "Yes"),
  direction = "<"
)

# Calculate Area Under the Curve
auc_value <- auc(
  roc_model
)

# Display AUC
auc_value


# ============================================================
# SAVE ROC CURVE
# ============================================================

# Create Week 3 plots folder
if (!dir.exists(file.path("plots", "Week3"))) {
  dir.create(
    file.path("plots", "Week3"),
    recursive = TRUE
  )
}

png(
  filename = file.path(
    "plots",
    "Week3",
    "01_ROC_Curve.png"
  ),
  width = 2400,
  height = 1800,
  res = 300
)

par(
  mar = c(5, 5, 4, 2)
)

plot(
  roc_model,
  main = "ROC Curve for Titanic Survival Model",
  lwd = 2
)

abline(
  a = 0,
  b = 1,
  lty = 2
)

legend(
  "bottomright",
  legend = paste(
    "AUC =",
    round(
      as.numeric(auc_value),
      4
    )
  ),
  bty = "n"
)

dev.off()

# Verify saved file
file.exists(
  file.path(
    "plots",
    "Week3",
    "01_ROC_Curve.png"
  )
)

# ============================================================
# 17. 5-FOLD CROSS-VALIDATION
# ============================================================

set.seed(123)

cv_control <- trainControl(
  method = "cv",
  number = 5,
  classProbs = TRUE,
  summaryFunction = twoClassSummary
)

cv_model <- train(
  SurvivedFactor ~
    Sex +
    PclassFactor +
    Age +
    Fare +
    SibSp +
    Parch,
  data = train_data,
  method = "glm",
  family = binomial,
  trControl = cv_control,
  metric = "ROC"
)

cv_model

# ============================================================
# 18. MODEL DIAGNOSTICS
# ============================================================

# ============================================================
# 18. MODEL DIAGNOSTICS
# ============================================================

png(
  filename = file.path(
    "plots",
    "Week3",
    "02_Model_Diagnostics.png"
  ),
  width = 2400,
  height = 1800,
  res = 300
)

par(
  mfrow = c(2, 2),
  mar = c(4, 4, 3, 2)
)

plot(
  logistic_model
)

dev.off()

# Reset plotting layout
par(
  mfrow = c(1, 1)
)

# Verify saved file
file.exists(
  file.path(
    "plots",
    "Week3",
    "02_Model_Diagnostics.png"
  )
)


# ============================================================
# WEEK 3 RESULTS FOR DOCUMENTATION
# ============================================================

cat("\n===== NORMALITY: AGE =====\n")
shapiro_age

cat("\n===== NORMALITY: FARE =====\n")
shapiro_fare

cat("\n===== CHI-SQUARE: SEX VS SURVIVAL =====\n")
chi_sex

cat("\n===== CHI-SQUARE: CLASS VS SURVIVAL =====\n")
chi_class

cat("\n===== WILCOX: FARE VS SURVIVAL =====\n")
wilcox_fare

cat("\n===== SPEARMAN: CLASS VS FARE =====\n")
cor_test_class_fare

cat("\n===== LOGISTIC REGRESSION =====\n")
summary(logistic_model)

cat("\n===== ODDS RATIOS =====\n")
round(OR_table, 3)

cat("\n===== CONFUSION MATRIX =====\n")
conf_matrix

cat("\n===== AUC =====\n")
auc_value

cat("\n===== 5-FOLD CROSS-VALIDATION =====\n")
cv_model
