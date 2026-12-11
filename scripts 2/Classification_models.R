# 1. Install packages 
install.packages("tidyverse"),
install.packages("caret"),
install.packages("nnet"),
install.packages("e1071"),
install.packages("randomForest")

# 2. Load packages
library(tidyverse)
library(caret)
library(nnet)
library(e1071)
library(randomForest)

# 3. Import dataset
data <- read.csv("data/ObesityDataSet_raw_and_data_sinthetic.csv",
  sep = ",",stringsAsFactors = FALSE,check.names = FALSE)

# 4. Remove height and weight from the predictors 
model_data <- data %>%
  select(-Height, -Weight)

# 5. Identify categorical predictors 
categorical_vars <- c(
  "Gender",
  "family_history_with_overweight",
  "FAVC",
  "CAEC",
  "SMOKE",
  "SCC",
  "CALC",
  "MTRANS")

# 6. Convert categorical variables and targets to factors
model_data <- model_data %>%
  mutate( across(all_of(categorical_vars), as.factor), 
          NObeyesdad = as.factor(NObeyesdad))

# 7. Set a seed so the split can be reproduced 
set.seed(6100)

# 8. Reuse saved training and test split from stratified test and training data.R
if (file.exists("results/train_indices.rds")) {
  train_rows <- readRDS("results/train_indices.rds")
} else {
  # Create an 80/20 stratified split if no saved split exists
  train_rows <- createDataPartition(model_data$NObeyesdad, p = 0.80, list = FALSE)
  
  dir.create("results", showWarnings = FALSE)
  saveRDS(train_rows, "results/train_indices.rds")
}


# 9. Create training and testing datasets
train_data <- model_data[train_rows, ]
test_data <- model_data[-train_rows, ]

# 10. Check the datasets
dim(train_data)
dim(test_data)

# 11. Check the seven outcome categories
table(train_data$NObeyesdad)

# 12. Separate predictors (X) and response (Y)
x_train_raw <- train_data %>%
  select(-NObeyesdad)

x_test_raw <- test_data %>%
  select(-NObeyesdad)

y_train <- train_data$NObeyesdad
y_test <- test_data$NObeyesdad

# 13. Convert categorical predictors into dummy variables
dummy_model <- dummyVars( ~ .,data = x_train_raw,fullRank = TRUE)

x_train <- predict(dummy_model, newdata = x_train_raw)
x_test <- predict(dummy_model, newdata = x_test_raw)

# 14. Standardise predictors using training data
scaling_model <- preProcess(x_train,method = c("center", "scale"))

x_train_scaled <- predict(scaling_model, x_train)
x_test_scaled <- predict(scaling_model, x_test)

# 15. Check the predictor data
dim(x_train)
dim(x_test)

# 16. Check the response categories
levels(y_train)



# 17. Model evaluation function
evaluate_model <- function(predictions, actual, model_name) {
  
  # Ensure predictions have the same class levels
  predictions <- factor(predictions,levels = levels(actual))
  
  # Create confusion matrix
  results <- confusionMatrix(predictions,actual)
  
  # Display results
  cat("\n-----------------------------\n")
  cat(model_name, "\n")
  cat("-----------------------------\n")
  
  print(results)
  
  # Return accuracy and Kappa
  return(data.frame(
    Model = model_name,
    Accuracy = as.numeric(results$overall["Accuracy"]),
    Kappa = as.numeric(results$overall["Kappa"])
  ))
}


# Multinomial Logistic Regression (GLM)
# 18. Fit multinomial logistic regression
glm_model <- multinom( NObeyesdad ~ .,
  data = data.frame(NObeyesdad = y_train,x_train_scaled),
  maxit = 500,trace = FALSE)

# 19. Predict obesity categories
glm_predictions <- predict(glm_model,newdata = as.data.frame(x_test_scaled))

# 20. Evaluate model
glm_results <- evaluate_model(glm_predictions,y_test,"Multinomial Logistic Regression")

# 21. View model summary
summary(glm_model)


# Support Vector Machine (SVM)
# 22. Create training data
svm_train <- data.frame( NObeyesdad = y_train,x_train_scaled)

# 23. Tune the SVM using five-fold cross-validation
svm_tuning <- tune.svm( NObeyesdad ~ .,
  data = svm_train,
  kernel = "radial",
  cost = c(0.1, 1, 10, 100),
  gamma = c(0.001, 0.01, 0.1, 1),
  tunecontrol = tune.control(cross = 5))

# 24. Display best tuning parameters
print(svm_tuning)

# 25. Fit SVM using the best parameters
svm_model <- svm(NObeyesdad ~ .,
data = svm_train,
kernel = "radial",
cost = svm_tuning$best.parameters$cost,
gamma = svm_tuning$best.parameters$gamma)

# 26. Predict obesity categories
svm_predictions <- predict(svm_model,newdata = as.data.frame(x_test_scaled))

# 27. Evaluate model
svm_results <- evaluate_model(svm_predictions,y_test,"Support Vector Machine")


# Random Forest (RF)
# 28. Fit Random Forest
rf_model <- randomForest(NObeyesdad ~ .,
  data = train_data,
  ntree = 500,
  importance = TRUE)

# 29. Display model results
print(rf_model)

# 30. Predict obesity categories
rf_predictions <- predict(rf_model,newdata = test_data)

# 31. Evaluate model
rf_results <- evaluate_model(rf_predictions,y_test,"Random Forest")

# 32. Display predictor importance
importance(rf_model)

# 33. Plot predictor importance
varImpPlot(rf_model)


# Deep Neural Network 
# 34. Install Keras 
install.packages("keras3")
keras3::install_keras()

# 35. Load Keras
library(keras3)

# 36. Convert outcome categories into one-hot format 
ann_y_train <- model.matrix(~ y_train - 1)
ann_y_test <- model.matrix(~ y_test - 1)

# 37. Give the columns the correct class names
classes <- levels(y_train)

colnames(ann_y_train) <- classes
colnames(ann_y_test) <- classes

# 38. Build neural network
ann_model <- keras_model_sequential(
  input_shape = c(ncol(x_train_scaled))) |>
  layer_dense(units = 64,activation = "relu") |>
  layer_dropout(rate = 0.2) |>
  layer_dense(units = 32,activation = "relu") |>
  layer_dropout(rate = 0.2) |>
  layer_dense(units = 7,activation = "softmax")

# 39. Set up the model
ann_model |> compile(loss = "categorical_crossentropy",
  optimizer = optimizer_rmsprop(),
  metrics = c("accuracy")
)

# 40. Fit the neural network
ann_history <- ann_model |> fit(
  x_train_scaled,
  ann_y_train,
  epochs = 100,
  batch_size = 32,
  validation_split = 0.2,
  callbacks = list(
    callback_early_stopping(
      monitor = "val_loss",
      patience = 10,
      restore_best_weights = TRUE
    )
  )
)

# 41. Plot training and validation performance
plot(ann_history)

# 42. Predict probabilities for each class
ann_probabilities <- predict( ann_model,x_test_scaled)

# 43. Choose the class with the highest probability
ann_predictions <- factor(classes[max.col(ann_probabilities)],levels = classes)

# 44. Evaluate model
ann_results <- evaluate_model(ann_predictions, y_test,"Artificial Neural Network")


# Compare all 4 models 
# 45. Combine the four model results
model_comparison <- bind_rows(glm_results,svm_results,rf_results,ann_results)

# 46. Arrange by highest accuracy
model_comparison <- model_comparison %>%
  arrange(desc(Accuracy))

# 47. Display comparison
print(model_comparison)

# 48. Create results folder
dir.create("results", showWarnings = FALSE)

# 49. Save results
write.csv(model_comparison,"results/model_comparison.csv",row.names = FALSE)

# 50. Plot model accuracy
ggplot(model_comparison,aes(x = reorder(Model, Accuracy), y = Accuracy)) +
  geom_col() +
  coord_flip() +
  labs(
    title = "Comparison of Classification Models",
    x = "Classification Model",
    y = "Test Accuracy"
  ) +
  theme_minimal()

# 51. Save the models
saveRDS(glm_model, "results/glm_model.rds")
saveRDS(svm_model, "results/svm_model.rds")
saveRDS(rf_model, "results/rf_model.rds")
saveRDS(ann_model, "results/ann_model.rds")








