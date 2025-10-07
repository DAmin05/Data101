library(tidyverse)
library(randomForest)
library(caret)

train_data <- read.csv("UniPredTrain_Students.csv")
university_data <- read.csv("UniversityData.csv")
test_data <- read.csv("UniPredTest_Students.csv")

merged_train <- merge(train_data, university_data, by = "Uni")
merged_test <- merge(test_data, university_data, by = "Uni")

merged_train$Private <- as.factor(merged_train$Private)
merged_train$Location <- as.factor(merged_train$Location)
merged_test$Private <- as.factor(merged_test$Private)
merged_test$Location <- as.factor(merged_test$Location)

train_X <- merged_train %>% select(GPA, Grad, Tuition, Private, Location)
train_y <- merged_train$Salary

set.seed(42)
rf_grid <- expand.grid(
  mtry = seq(2, ncol(train_X), 1),
  min.node.size = c(1, 5, 10),
  splitrule = "variance"
)

train_control <- trainControl(method = "cv", number = 5)

rf_model <- train(
  x = train_X,
  y = train_y,
  method = "ranger",
  tuneGrid = rf_grid,
  trControl = train_control,
  importance = "permutation"
)

train_predictions <- predict(rf_model, train_X)

#accuracy score
r_squared <- 1 - sum((train_y - train_predictions)^2) / sum((train_y - mean(train_y))^2)

merged_train$PredictedSalary <- train_predictions


#####################################################

test_X <- merged_test %>% select(GPA, Grad, Tuition, Private, Location)

test_predictions <- predict(rf_model, test_X)
#rounding the predictions to 4 decimal place because train dataset has upto 4 decimal place
test_predictions <- round(test_predictions, 4)

submission <- read.csv("submission4.csv")

submission$Salary <- test_predictions

write.csv(submission, "submission4.csv", row.names = FALSE)
