
################################################
# MAST6100 - OBESITY CLASSIFICATION
# Initial dataset import and data quality checks
################################################

# 1. Load packages

install.packages("tidyverse")

library(tidyverse)

# 2. Import dataset

data <- read.csv(
  "data/ObesityDataSet_raw_and_data_sinthetic.csv",
  sep = ",",
  stringsAsFactors = FALSE,
  check.names = FALSE
)

# 3. Display first six observations
head(data)

# 4. Check dataset dimensions
dim(data)

# 5. Check column names
names(data)

# 6. Check variable types
str(data)

# 7. Produce summary statistics
summary(data)

# 8. Check missing values
colSums(is.na(data))

# 9. Count duplicate rows
sum(duplicated(data))

# 10. Check target variable distribution
table(data$NObeyesdad)

# 11. Check target proportions
prop.table(table(data$NObeyesdad))

# 12. Check numerical variables
summary(data %>% select(where(is.numeric)))

# 13. Check categorical variables
data %>%
  select(where(is.character)) %>%
  summarise(across(everything(), ~ n_distinct(.x)))

# 14. Save initial data checks
capture.output(
  {
    print(dim(data))
    print(names(data))
    print(str(data))
    print(summary(data))
    print(colSums(is.na(data)))
    print(sum(duplicated(data)))
    print(table(data$NObeyesdad))
  },
  file = "initial_data_checks.txt"
)


# Create a modelling dataset where height and weight aren't included
model_data <- data %>%
  select(-Height, -Weight)

# Convert categorical predictors into factors
categorical_vars <- c(
  "Gender",
  "family_history_with_overweight",
  "FAVC",
  "CAEC",
  "SMOKE",
  "SCC",
  "CALC",
  "MTRANS"
)

model_data <- model_data %>%
  mutate(
    across(all_of(categorical_vars), as.factor),
    NObeyesdad = as.factor(NObeyesdad)
  )

# Check the new dataset
dim(model_data)

# Check variable types
str(model_data)

# Check target categories
levels(model_data$NObeyesdad)

# Check number of predictors
ncol(model_data) - 1


