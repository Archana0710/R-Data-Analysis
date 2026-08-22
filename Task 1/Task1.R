# ============================================================
# WEEK 1 TASK: DATA CLEANING AND PRELIMINARY ANALYSIS
# Dataset: Titanic
# ============================================================


# ------------------------------------------------------------
# 1. LOAD REQUIRED PACKAGES
# ------------------------------------------------------------

library(tidyverse)
library(janitor)
library(skimr)
library(corrplot)


# ------------------------------------------------------------
# 2. IMPORT DATASET
# ------------------------------------------------------------

url <- "https://raw.githubusercontent.com/datasciencedojo/datasets/master/titanic.csv"

titanic <- read.csv(
  url,
  stringsAsFactors = FALSE
)

# Keep a copy of the original dataset
titanic_original <- titanic


# ------------------------------------------------------------
# 3. INITIAL DATA EXPLORATION
# ------------------------------------------------------------

# Dataset dimensions
dim(titanic)

# Structure
str(titanic)

# First few rows
head(titanic)

# Summary statistics
summary(titanic)


# ------------------------------------------------------------
# 4. STANDARDIZE MISSING VALUES
# ------------------------------------------------------------

# In this dataset, some missing categorical values are stored
# as empty strings instead of NA.

# Convert blank Cabin values to NA
titanic$Cabin[titanic$Cabin == ""] <- NA

# Convert blank Embarked values to NA
titanic$Embarked[titanic$Embarked == ""] <- NA


# ------------------------------------------------------------
# 5. MISSING-VALUE ANALYSIS
# ------------------------------------------------------------

# Count missing values
missing_count <- colSums(is.na(titanic))

# Calculate missing percentages
missing_percentage <- round(
  (missing_count / nrow(titanic)) * 100,
  2
)

# Create missing-value summary table
missing_summary <- data.frame(
  Variable = names(missing_count),
  Missing_Count = missing_count,
  Missing_Percentage = missing_percentage
)

# Display missing-value summary
missing_summary


# ------------------------------------------------------------
# 6. HANDLE MISSING AGE VALUES
# ------------------------------------------------------------

# Calculate median age while ignoring missing values
median_age <- median(
  titanic$Age,
  na.rm = TRUE
)

median_age

# Replace missing Age values with median
titanic$Age[
  is.na(titanic$Age)
] <- median_age

# Confirm no missing Age values remain
sum(is.na(titanic$Age))


# ------------------------------------------------------------
# 7. HANDLE MISSING EMBARKED VALUES
# ------------------------------------------------------------

# Inspect frequency of Embarked categories
table(
  titanic$Embarked,
  useNA = "ifany"
)

# Find most frequent category (mode)
embarked_mode <- names(
  sort(
    table(titanic$Embarked),
    decreasing = TRUE
  )
)[1]

embarked_mode

# Replace missing Embarked values with mode
titanic$Embarked[
  is.na(titanic$Embarked)
] <- embarked_mode

# Confirm no missing Embarked values remain
sum(is.na(titanic$Embarked))


# ------------------------------------------------------------
# 8. HANDLE CABIN MISSING VALUES
# ------------------------------------------------------------

# Instead of imputing Cabin values, create a new variable
# indicating whether Cabin information was available.

titanic$CabinKnown <- ifelse(
  is.na(titanic$Cabin),
  "No",
  "Yes"
)

# Check counts
table(titanic$CabinKnown)

# Remove original Cabin variable because it contains
# a very high proportion of missing values.
titanic <- titanic %>%
  select(-Cabin)


# ------------------------------------------------------------
# 9. DUPLICATE ANALYSIS
# ------------------------------------------------------------

# Count completely duplicated rows
duplicate_count <- sum(
  duplicated(titanic)
)

duplicate_count

# Check number of unique Passenger IDs
unique_passenger_ids <- length(
  unique(titanic$PassengerId)
)

unique_passenger_ids

# Compare with total number of rows
nrow(titanic)

# Remove exact duplicates if any exist
titanic <- titanic %>%
  distinct()


# ------------------------------------------------------------
# 10. DATA-TYPE CORRECTION
# ------------------------------------------------------------

titanic <- titanic %>%
  mutate(
    
    # Survival as categorical factor
    SurvivedFactor = factor(
      Survived,
      levels = c(0, 1),
      labels = c("No", "Yes")
    ),
    
    # Passenger class as categorical factor
    PclassFactor = factor(
      Pclass,
      levels = c(1, 2, 3),
      labels = c(
        "First",
        "Second",
        "Third"
      )
    ),
    
    # Convert remaining categorical variables to factors
    Sex = factor(Sex),
    
    Embarked = factor(Embarked),
    
    CabinKnown = factor(
      CabinKnown,
      levels = c(
        "No",
        "Yes"
      )
    )
  )
# Check updated structure
str(titanic)


# ------------------------------------------------------------
# 11. OUTLIER DETECTION
# ------------------------------------------------------------

# Select important numerical variables
numeric_vars <- titanic %>%
  select(
    Age,
    Fare,
    SibSp,
    Parch
  )

# Summary statistics
summary(numeric_vars)


# ------------------------------------------------------------
# 12. AGE BOXPLOT
# ------------------------------------------------------------

# Use a separate graphics window because the RStudio
# plot pane produced the "figure margins too large" error.

windows()

boxplot(
  titanic$Age,
  main = "Boxplot of Passenger Age",
  ylab = "Age"
)


# ------------------------------------------------------------
# 13. FARE BOXPLOT
# ------------------------------------------------------------

boxplot(
  titanic$Fare,
  main = "Boxplot of Passenger Fare",
  ylab = "Fare"
)


# ------------------------------------------------------------
# 14. FARE OUTLIER DETECTION USING IQR
# ------------------------------------------------------------

# First quartile
Q1 <- quantile(
  titanic$Fare,
  0.25,
  na.rm = TRUE
)

# Third quartile
Q3 <- quantile(
  titanic$Fare,
  0.75,
  na.rm = TRUE
)

# Interquartile range
IQR_fare <- IQR(
  titanic$Fare,
  na.rm = TRUE
)

# Lower outlier threshold
lower_bound <- Q1 - 1.5 * IQR_fare

# Upper outlier threshold
upper_bound <- Q3 + 1.5 * IQR_fare

# Display thresholds
Q1
Q3
IQR_fare
lower_bound
upper_bound

# Identify Fare outliers
fare_outliers <- titanic %>%
  filter(
    Fare < lower_bound |
      Fare > upper_bound
  )

# Count Fare outliers
nrow(fare_outliers)

# View some outlier observations
head(fare_outliers)


# ------------------------------------------------------------
# 15. NORMALIZATION
# ------------------------------------------------------------

# Create min-max normalization function
min_max_normalize <- function(x) {
  
  (x - min(
    x,
    na.rm = TRUE
  )) /
    (
      max(
        x,
        na.rm = TRUE
      ) -
        min(
          x,
          na.rm = TRUE
        )
    )
}


# Create normalized Age and Fare variables
titanic <- titanic %>%
  mutate(
    
    Age_Normalized =
      min_max_normalize(Age),
    
    Fare_Normalized =
      min_max_normalize(Fare)
  )


# Check normalized variables
summary(
  titanic$Age_Normalized
)

summary(
  titanic$Fare_Normalized
)

# Confirm both variables range from 0 to 1
range(
  titanic$Age_Normalized
)

range(
  titanic$Fare_Normalized
)


# ------------------------------------------------------------
# 16. CATEGORICAL VARIABLE ENCODING
# ------------------------------------------------------------

# Create dummy/one-hot encoded variables
encoded_variables <- model.matrix(
  ~ Sex + Embarked - 1,
  data = titanic
)

# View encoded variables
head(encoded_variables)

# Check dimensions
dim(encoded_variables)


# Create separate encoded dataset
encoded_df <- cbind(
  
  titanic %>%
    select(
      PassengerId,
      Survived
    ),
  
  encoded_variables
)

# View encoded dataset
head(encoded_df)


# ------------------------------------------------------------
# 17. FINAL DATA-CLEANING CHECK
# ------------------------------------------------------------

# Dataset dimensions
dim(titanic)

# Final structure
str(titanic)

# Remaining missing values
colSums(
  is.na(titanic)
)

# Duplicate check
sum(
  duplicated(titanic)
)

# Cabin information counts
table(
  titanic$CabinKnown
)

# Embarkation port counts
table(
  titanic$Embarked
)

# Final summary
summary(titanic)


# ------------------------------------------------------------
# 18. EXPLORATORY DATA ANALYSIS
# ------------------------------------------------------------

# Detailed dataset overview
skim(titanic)


# ------------------------------------------------------------
# 19. SURVIVAL DISTRIBUTION
# ------------------------------------------------------------

table(
  titanic$SurvivedFactor
)

prop.table(
  table(
    titanic$SurvivedFactor
  )
) * 100


# Survival bar chart
ggplot(
  titanic,
  aes(
    x = SurvivedFactor
  )
) +
  geom_bar() +
  labs(
    title = "Distribution of Passenger Survival",
    x = "Survival Status",
    y = "Number of Passengers"
  ) +
  theme_minimal()


# ------------------------------------------------------------
# 20. SURVIVAL BY SEX
# ------------------------------------------------------------

table(
  titanic$Sex,
  titanic$SurvivedFactor
)

prop.table(
  table(
    titanic$Sex,
    titanic$SurvivedFactor
  ),
  margin = 1
) * 100


ggplot(
  titanic,
  aes(
    x = Sex,
    fill = SurvivedFactor
  )
) +
  geom_bar(
    position = "fill"
  ) +
  labs(
    title = "Survival Proportion by Sex",
    x = "Sex",
    y = "Proportion",
    fill = "Survived"
  ) +
  theme_minimal()


# ------------------------------------------------------------
# 21. SURVIVAL BY PASSENGER CLASS
# ------------------------------------------------------------

table(
  titanic$PclassFactor,
  titanic$SurvivedFactor
)

prop.table(
  table(
    titanic$PclassFactor,
    titanic$SurvivedFactor
  ),
  margin = 1
) * 100


ggplot(
  titanic,
  aes(
    x = PclassFactor,
    fill = SurvivedFactor
  )
) +
  geom_bar(
    position = "fill"
  ) +
  labs(
    title = "Survival Proportion by Passenger Class",
    x = "Passenger Class",
    y = "Proportion",
    fill = "Survived"
  ) +
  theme_minimal()


# ------------------------------------------------------------
# 22. AGE DISTRIBUTION
# ------------------------------------------------------------

ggplot(
  titanic,
  aes(
    x = Age
  )
) +
  geom_histogram(
    bins = 30,
    color = "black"
  ) +
  labs(
    title = "Distribution of Passenger Age",
    x = "Age",
    y = "Frequency"
  ) +
  theme_minimal()


# ------------------------------------------------------------
# 23. AGE BY SURVIVAL STATUS
# ------------------------------------------------------------

ggplot(
  titanic,
  aes(
    x = SurvivedFactor,
    y = Age
  )
) +
  geom_boxplot() +
  labs(
    title = "Passenger Age by Survival Status",
    x = "Survival Status",
    y = "Age"
  ) +
  theme_minimal()


# ------------------------------------------------------------
# 24. FARE BY PASSENGER CLASS
# ------------------------------------------------------------

ggplot(
  titanic,
  aes(
    x = PclassFactor,
    y = Fare
  )
) +
  geom_boxplot() +
  labs(
    title = "Fare Distribution by Passenger Class",
    x = "Passenger Class",
    y = "Fare"
  ) +
  theme_minimal()


# ------------------------------------------------------------
# 25. CORRELATION ANALYSIS
# ------------------------------------------------------------

cor_data <- titanic %>%
  select(
    Survived,
    Pclass,
    Age,
    SibSp,
    Parch,
    Fare
  )

# Calculate correlation matrix
cor_matrix <- cor(
  cor_data,
  use = "complete.obs"
)

# Display rounded correlations
round(
  cor_matrix,
  2
)


# Correlation plot
corrplot(
  cor_matrix,
  method = "color",
  type = "upper",
  tl.col = "black",
  tl.srt = 45
)


# ------------------------------------------------------------
# 26. SAVE CLEANED DATASET
# ------------------------------------------------------------

write.csv(
  titanic,
  "titanic_cleaned.csv",
  row.names = FALSE
)

# Confirm file location
getwd()
