# ============================================================
# WEEK 2 TASK
# DATA VISUALIZATION AND INSIGHT COMMUNICATION USING R
# Dataset: Titanic
# ============================================================

# ------------------------------------------------------------
# 1. LOAD PACKAGES
# ------------------------------------------------------------

library(tidyverse)
library(ggplot2)
library(corrplot)
library(scales)


# ------------------------------------------------------------
# 2. IMPORT DATASET
# ------------------------------------------------------------

url <- "https://raw.githubusercontent.com/datasciencedojo/datasets/master/titanic.csv"

titanic <- read.csv(
  url,
  stringsAsFactors = FALSE
)


# ------------------------------------------------------------
# 3. BASIC PREPROCESSING
# ------------------------------------------------------------

# Convert blank strings to NA
titanic$Cabin[titanic$Cabin == ""] <- NA
titanic$Embarked[titanic$Embarked == ""] <- NA


# Impute missing Age using median
median_age <- median(
  titanic$Age,
  na.rm = TRUE
)

titanic$Age[
  is.na(titanic$Age)
] <- median_age


# Impute missing Embarked using mode
embarked_mode <- names(
  sort(
    table(titanic$Embarked),
    decreasing = TRUE
  )
)[1]

titanic$Embarked[
  is.na(titanic$Embarked)
] <- embarked_mode


# Create useful categorical variables
titanic <- titanic %>%
  mutate(
    
    SurvivedFactor = factor(
      Survived,
      levels = c(0, 1),
      labels = c("Did Not Survive", "Survived")
    ),
    
    PclassFactor = factor(
      Pclass,
      levels = c(1, 2, 3),
      labels = c("First", "Second", "Third")
    ),
    
    Sex = factor(Sex),
    
    Embarked = factor(
      Embarked,
      levels = c("C", "Q", "S"),
      labels = c(
        "Cherbourg",
        "Queenstown",
        "Southampton"
      )
    )
  )


# ------------------------------------------------------------
# 4. VERIFY DATA
# ------------------------------------------------------------

dim(titanic)
str(titanic)
summary(titanic)

table(titanic$SurvivedFactor)
table(titanic$Sex)
table(titanic$PclassFactor)
table(titanic$Embarked)


# ============================================================
# VISUALIZATION 1
# OVERALL PASSENGER SURVIVAL
# ============================================================

ggplot(
  titanic,
  aes(
    x = SurvivedFactor,
    fill = SurvivedFactor
  )
) +
  geom_bar(
    width = 0.65
  ) +
  geom_text(
    stat = "count",
    aes(label = after_stat(count)),
    vjust = -0.5,
    size = 4
  ) +
  labs(
    title = "Overall Passenger Survival on the Titanic",
    subtitle = "Comparison of survivors and non-survivors",
    x = "Survival Status",
    y = "Number of Passengers",
    fill = "Survival Status"
  ) +
  theme_minimal() +
  theme(
    legend.position = "none",
    plot.title = element_text(
      face = "bold",
      size = 14
    )
  )

# ============================================================
# VISUALIZATION 2
# SURVIVAL BY SEX
# ============================================================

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
  scale_y_continuous(
    labels = percent_format()
  ) +
  labs(
    title = "Survival Proportion by Sex",
    subtitle = "Female passengers had a much higher survival proportion",
    x = "Sex",
    y = "Proportion of Passengers",
    fill = "Survival Status"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold")
  )


# ============================================================
# VISUALIZATION 3
# SURVIVAL BY PASSENGER CLASS
# ============================================================

S

# ============================================================
# VISUALIZATION 4
# PASSENGER AGE DISTRIBUTION
# ============================================================

ggplot(
  titanic,
  aes(x = Age)
) +
  geom_histogram(
    bins = 30,
    color = "black"
  ) +
  labs(
    title = "Distribution of Passenger Age",
    subtitle = "Age distribution of Titanic passengers",
    x = "Age",
    y = "Number of Passengers"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold")
  )


# ============================================================
# VISUALIZATION 5
# AGE BY SURVIVAL STATUS
# ============================================================

ggplot(
  titanic,
  aes(
    x = SurvivedFactor,
    y = Age,
    fill = SurvivedFactor
  )
) +
  geom_boxplot(
    width = 0.6
  ) +
  labs(
    title = "Passenger Age by Survival Status",
    subtitle = "Comparison of age distributions between survivors and non-survivors",
    x = "Survival Status",
    y = "Age",
    fill = "Survival Status"
  ) +
  theme_minimal() +
  theme(
    legend.position = "none",
    plot.title = element_text(face = "bold")
  )

# ============================================================
# VISUALIZATION 6
# PASSENGER FARE DISTRIBUTION
# ============================================================

ggplot(
  titanic,
  aes(x = Fare)
) +
  geom_histogram(
    bins = 40,
    color = "black"
  ) +
  labs(
    title = "Distribution of Passenger Fares",
    subtitle = "Passenger fares show a strongly right-skewed distribution",
    x = "Fare",
    y = "Number of Passengers"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold")
  )


# ============================================================
# VISUALIZATION 7
# FARE BY PASSENGER CLASS
# ============================================================

ggplot(
  titanic,
  aes(
    x = PclassFactor,
    y = Fare,
    fill = PclassFactor
  )
) +
  geom_boxplot(
    width = 0.6
  ) +
  labs(
    title = "Passenger Fare by Ticket Class",
    subtitle = "Fare distributions differ substantially across passenger classes",
    x = "Passenger Class",
    y = "Fare",
    fill = "Passenger Class"
  ) +
  theme_minimal() +
  theme(
    legend.position = "none",
    plot.title = element_text(face = "bold")
  )


# ============================================================
# VISUALIZATION 8
# SURVIVAL BY EMBARKATION PORT
# ============================================================

ggplot(
  titanic,
  aes(
    x = Embarked,
    fill = SurvivedFactor
  )
) +
  geom_bar(
    position = "fill"
  ) +
  scale_y_continuous(
    labels = percent_format()
  ) +
  labs(
    title = "Survival Proportion by Embarkation Port",
    subtitle = "Comparison of survival patterns across passenger embarkation locations",
    x = "Port of Embarkation",
    y = "Proportion of Passengers",
    fill = "Survival Status"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold")
  )


# ============================================================
# VISUALIZATION 9
# AGE VS FARE SCATTER PLOT
# ============================================================

ggplot(
  titanic,
  aes(
    x = Age,
    y = Fare,
    color = SurvivedFactor
  )
) +
  geom_point(
    alpha = 0.6
  ) +
  labs(
    title = "Relationship Between Passenger Age and Fare",
    subtitle = "Points are grouped according to passenger survival status",
    x = "Age",
    y = "Fare",
    color = "Survival Status"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold")
  )


# ============================================================
# VISUALIZATION 10
# CORRELATION HEATMAP
# ============================================================

cor_data <- titanic %>%
  select(
    Survived,
    Pclass,
    Age,
    SibSp,
    Parch,
    Fare
  )

cor_matrix <- cor(
  cor_data,
  use = "complete.obs"
)

# Display numerical correlation matrix
round(
  cor_matrix,
  2
)

# Create correlation heatmap
corrplot(
  cor_matrix,
  method = "color",
  type = "upper",
  addCoef.col = "black",
  number.cex = 0.7,
  tl.col = "black",
  tl.srt = 45,
  title = "Correlation Matrix of Selected Titanic Variables",
  mar = c(0, 0, 2, 0)
)

# ============================================================
# SUPPORTING STATISTICS FOR INTERPRETATION
# ============================================================

# Overall survival percentages
round(
  prop.table(
    table(titanic$SurvivedFactor)
  ) * 100,
  2
)


# Survival percentage by sex
round(
  prop.table(
    table(
      titanic$Sex,
      titanic$SurvivedFactor
    ),
    margin = 1
  ) * 100,
  2
)


# Survival percentage by passenger class
round(
  prop.table(
    table(
      titanic$PclassFactor,
      titanic$SurvivedFactor
    ),
    margin = 1
  ) * 100,
  2
)


# Survival percentage by embarkation port
round(
  prop.table(
    table(
      titanic$Embarked,
      titanic$SurvivedFactor
    ),
    margin = 1
  ) * 100,
  2
)


# Correlation matrix
round(
  cor_matrix,
  2
)

# Create plots folder inside the current RStudio project
if (!dir.exists("plots")) {
  dir.create("plots")
}

if (!dir.exists(file.path("plots", "Week2"))) {
  dir.create(
    file.path("plots", "Week2"),
    recursive = TRUE
  )
}

output_folder <- file.path(
  "plots",
  "Week2"
)

normalizePath(output_folder)
# ============================================================
# SAVE VISUALIZATION 1
# ============================================================

plot1 <- ggplot(
  titanic,
  aes(
    x = SurvivedFactor,
    fill = SurvivedFactor
  )
) +
  geom_bar(width = 0.65) +
  geom_text(
    stat = "count",
    aes(label = after_stat(count)),
    vjust = -0.5,
    size = 4
  ) +
  labs(
    title = "Overall Passenger Survival on the Titanic",
    subtitle = "Comparison of survivors and non-survivors",
    x = "Survival Status",
    y = "Number of Passengers",
    fill = "Survival Status"
  ) +
  theme_minimal() +
  theme(
    legend.position = "none",
    plot.title = element_text(face = "bold")
  )

ggsave(
  filename = file.path(
    output_folder,
    "01_Overall_Passenger_Survival.png"
  ),
  plot = plot1,
  width = 8,
  height = 6,
  dpi = 300
)


# ============================================================
# SAVE VISUALIZATION 2
# ============================================================

plot2 <- ggplot(
  titanic,
  aes(
    x = Sex,
    fill = SurvivedFactor
  )
) +
  geom_bar(position = "fill") +
  scale_y_continuous(
    labels = percent_format()
  ) +
  labs(
    title = "Survival Proportion by Sex",
    subtitle = "Female passengers had a much higher survival proportion",
    x = "Sex",
    y = "Proportion of Passengers",
    fill = "Survival Status"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold")
  )

ggsave(
  file.path(
    output_folder,
    "02_Survival_by_Sex.png"
  ),
  plot = plot2,
  width = 8,
  height = 6,
  dpi = 300
)


# ============================================================
# SAVE VISUALIZATION 3
# ============================================================

plot3 <- ggplot(
  titanic,
  aes(
    x = PclassFactor,
    fill = SurvivedFactor
  )
) +
  geom_bar(position = "fill") +
  scale_y_continuous(
    labels = percent_format()
  ) +
  labs(
    title = "Survival Proportion by Passenger Class",
    subtitle = "Survival varied substantially across ticket classes",
    x = "Passenger Class",
    y = "Proportion of Passengers",
    fill = "Survival Status"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold")
  )

ggsave(
  file.path(
    output_folder,
    "03_Survival_by_Passenger_Class.png"
  ),
  plot = plot3,
  width = 8,
  height = 6,
  dpi = 300
)


# ============================================================
# SAVE VISUALIZATION 4
# ============================================================

plot4 <- ggplot(
  titanic,
  aes(x = Age)
) +
  geom_histogram(
    bins = 30,
    color = "black"
  ) +
  labs(
    title = "Distribution of Passenger Age",
    subtitle = "Age distribution of Titanic passengers",
    x = "Age",
    y = "Number of Passengers"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold")
  )

ggsave(
  file.path(
    output_folder,
    "04_Passenger_Age_Distribution.png"
  ),
  plot = plot4,
  width = 8,
  height = 6,
  dpi = 300
)


# ============================================================
# SAVE VISUALIZATION 5
# ============================================================

plot5 <- ggplot(
  titanic,
  aes(
    x = SurvivedFactor,
    y = Age,
    fill = SurvivedFactor
  )
) +
  geom_boxplot(width = 0.6) +
  labs(
    title = "Passenger Age by Survival Status",
    subtitle = "Comparison of age distributions between survivors and non-survivors",
    x = "Survival Status",
    y = "Age",
    fill = "Survival Status"
  ) +
  theme_minimal() +
  theme(
    legend.position = "none",
    plot.title = element_text(face = "bold")
  )

ggsave(
  file.path(
    output_folder,
    "05_Age_by_Survival_Status.png"
  ),
  plot = plot5,
  width = 8,
  height = 6,
  dpi = 300
)


# ============================================================
# SAVE VISUALIZATION 6
# ============================================================

plot6 <- ggplot(
  titanic,
  aes(x = Fare)
) +
  geom_histogram(
    bins = 40,
    color = "black"
  ) +
  labs(
    title = "Distribution of Passenger Fares",
    subtitle = "Passenger fares show a strongly right-skewed distribution",
    x = "Fare",
    y = "Number of Passengers"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold")
  )

ggsave(
  file.path(
    output_folder,
    "06_Passenger_Fare_Distribution.png"
  ),
  plot = plot6,
  width = 8,
  height = 6,
  dpi = 300
)


# ============================================================
# SAVE VISUALIZATION 7
# ============================================================

plot7 <- ggplot(
  titanic,
  aes(
    x = PclassFactor,
    y = Fare,
    fill = PclassFactor
  )
) +
  geom_boxplot(width = 0.6) +
  labs(
    title = "Passenger Fare by Ticket Class",
    subtitle = "Fare distributions differ substantially across passenger classes",
    x = "Passenger Class",
    y = "Fare",
    fill = "Passenger Class"
  ) +
  theme_minimal() +
  theme(
    legend.position = "none",
    plot.title = element_text(face = "bold")
  )

ggsave(
  file.path(
    output_folder,
    "07_Fare_by_Passenger_Class.png"
  ),
  plot = plot7,
  width = 8,
  height = 6,
  dpi = 300
)


# ============================================================
# SAVE VISUALIZATION 8
# ============================================================

plot8 <- ggplot(
  titanic,
  aes(
    x = Embarked,
    fill = SurvivedFactor
  )
) +
  geom_bar(position = "fill") +
  scale_y_continuous(
    labels = percent_format()
  ) +
  labs(
    title = "Survival Proportion by Embarkation Port",
    subtitle = "Comparison of survival patterns across embarkation locations",
    x = "Port of Embarkation",
    y = "Proportion of Passengers",
    fill = "Survival Status"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold")
  )

ggsave(
  file.path(
    output_folder,
    "08_Survival_by_Embarkation_Port.png"
  ),
  plot = plot8,
  width = 8,
  height = 6,
  dpi = 300
)


# ============================================================
# SAVE VISUALIZATION 9
# ============================================================

plot9 <- ggplot(
  titanic,
  aes(
    x = Age,
    y = Fare,
    color = SurvivedFactor
  )
) +
  geom_point(alpha = 0.6) +
  labs(
    title = "Relationship Between Passenger Age and Fare",
    subtitle = "Points are grouped according to passenger survival status",
    x = "Age",
    y = "Fare",
    color = "Survival Status"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold")
  )

ggsave(
  file.path(
    output_folder,
    "09_Age_vs_Fare_Scatterplot.png"
  ),
  plot = plot9,
  width = 8,
  height = 6,
  dpi = 300
)
# ============================================================
# SAVE VISUALIZATION 10 - CORRELATION HEATMAP
# ============================================================

png(
  filename = file.path(
    output_folder,
    "10_Correlation_Heatmap.png"
  ),
  width = 2400,
  height = 1800,
  res = 300
)

corrplot(
  cor_matrix,
  method = "color",
  type = "upper",
  addCoef.col = "black",
  number.cex = 0.7,
  tl.col = "black",
  tl.srt = 45,
  title = "Correlation Matrix of Selected Titanic Variables",
  mar = c(0, 0, 2, 0)
)

dev.off()

#verify the files
list.files(
  output_folder
)
