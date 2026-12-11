# 1. Load and install packages
install.packages("caret")
library(tidyverse)

library(caret)

# 2. Import original dataset
data <- read.csv("data/ObesityDataSet_raw_and_data_sinthetic.csv",
  sep =",", stringsAsFactors = FALSE, check.names = FALSE)

# 3. Remove height and weight from the predictors 
model_data <- data %>%
  select(-Height, -Weight)

# 4. Identify categorical predictors 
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

# 5. Convert categorical variables and targets to factors
model_data <- model_data %>%
  mutate( across(all_of(categorical_vars), as.factor), 
          NObeyesdad = as.factor(NObeyesdad))

# 6. Check the prepared dataset
dim(model_data)
str(model_data)

# 7. Set a seed so the split can be reproduced 
set.seed(6100)

# 8. Create an 80/20 stratified split 
train_rows <- createDataPartition(
  y = model_data$NObeyesdad,
  p = 0.80,
  list = FALSE
)
# 9. Create training and testing datasets
train_data <- model_data[train_rows, ]
test_data <- model_data[-train_rows, ]
                          
# 10. Check the number of observations
cat("Training observations:", nrow(train_data), "\n")
cat("Testing observations:", nrow(test_data), "\n")

# 11. Compare the class proportions
train_distribution <- prop.table(table(train_data$NObeyesdad))
test_distribution <- prop.table(table(test_data$NObeyesdad))

print(train_distribution)
print(test_distribution)

# 12. Create a comparison table 
split_comparison <- data.frame(
  Category = levels(model_data$NObeyesdad),
  Training = as.numeric(train_distribution),
  Testing = as.numeric(test_distribution))

print(split_comparison)

# 13. Check that all seven categories are present
table(train_data$NObeyesdad)
table(test_data$NObeyesdad)

# 14. Svae the split indicies for the reproducibility
dir.create("results", showWarnings = FALSE)

saveRDS(train_rows, "results/train_indices.rds")

# 15. Save the class distribution comparison 
write.csv(split_comparison,"results/train_test_class_distribution.csv",
  row.names = FALSE)


