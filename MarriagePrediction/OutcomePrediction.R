library(rpart)

train_data <- read.csv("couplesTrain.csv")
test_data <- read.csv("CouplesTestStudents.csv")

# Ensure the Outcome is treated as a factor
train_data$Outcome <- as.factor(train_data$Outcome)

# Define thresholds for income categories
groom_income_thresholds <- quantile(train_data$GroomInc, probs = c(1/3, 2/3))
bride_income_thresholds <- quantile(train_data$BrideInc, probs = c(1/3, 2/3))

# assigning income category
train_data$GroomIncCategory <- cut(train_data$GroomInc, breaks = c(-Inf, groom_income_thresholds, Inf), labels = c("Low", "Medium", "High"), right = TRUE)
train_data$BrideIncCategory <- cut(train_data$BrideInc, breaks = c(-Inf, bride_income_thresholds, Inf), labels = c("Low", "Medium", "High"), right = TRUE)

# training separate models for each combination of GroomIncCategory and BrideIncCategory
model_Low_Low <- rpart(Outcome ~ ., data = train_data[train_data$GroomIncCategory == "Low" & train_data$BrideIncCategory == "Low", ])
model_Low_Medium <- rpart(Outcome ~ ., data = train_data[train_data$GroomIncCategory == "Low" & train_data$BrideIncCategory == "Medium", ])
model_Low_High <- rpart(Outcome ~ ., data = train_data[train_data$GroomIncCategory == "Low" & train_data$BrideIncCategory == "High", ])
model_Medium_Low <- rpart(Outcome ~ ., data = train_data[train_data$GroomIncCategory == "Medium" & train_data$BrideIncCategory == "Low", ])
model_Medium_Medium <- rpart(Outcome ~ ., data = train_data[train_data$GroomIncCategory == "Medium" & train_data$BrideIncCategory == "Medium", ])
model_Medium_High <- rpart(Outcome ~ ., data = train_data[train_data$GroomIncCategory == "Medium" & train_data$BrideIncCategory == "High", ])
model_High_Low <- rpart(Outcome ~ ., data = train_data[train_data$GroomIncCategory == "High" & train_data$BrideIncCategory == "Low", ])
model_High_Medium <- rpart(Outcome ~ ., data = train_data[train_data$GroomIncCategory == "High" & train_data$BrideIncCategory == "Medium", ])
model_High_High <- rpart(Outcome ~ ., data = train_data[train_data$GroomIncCategory == "High" & train_data$BrideIncCategory == "High", ])

# Predictions for the training data
pred_Low_Low <- predict(model_Low_Low, newdata = train_data[train_data$GroomIncCategory == "Low" & train_data$BrideIncCategory == "Low", ], type = "class")
pred_Low_Medium <- predict(model_Low_Medium, newdata = train_data[train_data$GroomIncCategory == "Low" & train_data$BrideIncCategory == "Medium", ], type = "class")
pred_Low_High <- predict(model_Low_High, newdata = train_data[train_data$GroomIncCategory == "Low" & train_data$BrideIncCategory == "High", ], type = "class")
pred_Medium_Low <- predict(model_Medium_Low, newdata = train_data[train_data$GroomIncCategory == "Medium" & train_data$BrideIncCategory == "Low", ], type = "class")
pred_Medium_Medium <- predict(model_Medium_Medium, newdata = train_data[train_data$GroomIncCategory == "Medium" & train_data$BrideIncCategory == "Medium", ], type = "class")
pred_Medium_High <- predict(model_Medium_High, newdata = train_data[train_data$GroomIncCategory == "Medium" & train_data$BrideIncCategory == "High", ], type = "class")
pred_High_Low <- predict(model_High_Low, newdata = train_data[train_data$GroomIncCategory == "High" & train_data$BrideIncCategory == "Low", ], type = "class")
pred_High_Medium <- predict(model_High_Medium, newdata = train_data[train_data$GroomIncCategory == "High" & train_data$BrideIncCategory == "Medium", ], type = "class")
pred_High_High <- predict(model_High_High, newdata = train_data[train_data$GroomIncCategory == "High" & train_data$BrideIncCategory == "High", ], type = "class")

# Combine predictions into one dataset
decision <- rep("Failure", nrow(train_data)) # Default to "Failure"

decision[train_data$GroomIncCategory == "Low" & train_data$BrideIncCategory == "Low"] <- as.character(pred_Low_Low)
decision[train_data$GroomIncCategory == "Low" & train_data$BrideIncCategory == "Medium"] <- as.character(pred_Low_Medium)
decision[train_data$GroomIncCategory == "Low" & train_data$BrideIncCategory == "High"] <- as.character(pred_Low_High)
decision[train_data$GroomIncCategory == "Medium" & train_data$BrideIncCategory == "Low"] <- as.character(pred_Medium_Low)
decision[train_data$GroomIncCategory == "Medium" & train_data$BrideIncCategory == "Medium"] <- as.character(pred_Medium_Medium)
decision[train_data$GroomIncCategory == "Medium" & train_data$BrideIncCategory == "High"] <- as.character(pred_Medium_High)
decision[train_data$GroomIncCategory == "High" & train_data$BrideIncCategory == "Low"] <- as.character(pred_High_Low)
decision[train_data$GroomIncCategory == "High" & train_data$BrideIncCategory == "Medium"] <- as.character(pred_High_Medium)
decision[train_data$GroomIncCategory == "High" & train_data$BrideIncCategory == "High"] <- as.character(pred_High_High)


# accuracy
accuracy <- mean(train_data$Outcome == decision) #87.24% accurate


#########################
test_data$GroomIncCategory <- cut(test_data$GroomInc, breaks = c(-Inf, groom_income_thresholds, Inf), labels = c("Low", "Medium", "High"), right = TRUE)

test_data$BrideIncCategory <- cut(test_data$BrideInc, breaks = c(-Inf, bride_income_thresholds, Inf), labels = c("Low", "Medium", "High"), right = TRUE)

# Predict outcomes for each test data subset based on GroomIncCategory and BrideIncCategory
pred_Low_Low <- predict(model_Low_Low, newdata = test_data[test_data$GroomIncCategory == "Low" & test_data$BrideIncCategory == "Low", ], type = "class")
pred_Low_Medium <- predict(model_Low_Medium, newdata = test_data[test_data$GroomIncCategory == "Low" & test_data$BrideIncCategory == "Medium", ], type = "class")
pred_Low_High <- predict(model_Low_High, newdata = test_data[test_data$GroomIncCategory == "Low" & test_data$BrideIncCategory == "High", ], type = "class")
pred_Medium_Low <- predict(model_Medium_Low, newdata = test_data[test_data$GroomIncCategory == "Medium" & test_data$BrideIncCategory == "Low", ], type = "class")
pred_Medium_Medium <- predict(model_Medium_Medium, newdata = test_data[test_data$GroomIncCategory == "Medium" & test_data$BrideIncCategory == "Medium", ], type = "class")
pred_Medium_High <- predict(model_Medium_High, newdata = test_data[test_data$GroomIncCategory == "Medium" & test_data$BrideIncCategory == "High", ], type = "class")
pred_High_Low <- predict(model_High_Low, newdata = test_data[test_data$GroomIncCategory == "High" & test_data$BrideIncCategory == "Low", ], type = "class")
pred_High_Medium <- predict(model_High_Medium, newdata = test_data[test_data$GroomIncCategory == "High" & test_data$BrideIncCategory == "Medium", ], type = "class")
pred_High_High <- predict(model_High_High, newdata = test_data[test_data$GroomIncCategory == "High" & test_data$BrideIncCategory == "High", ], type = "class")

# Combine predictions into one dataset
testDecision <- rep("Failure", nrow(test_data)) # Default to "Failure"

testDecision[test_data$GroomIncCategory == "Low" & test_data$BrideIncCategory == "Low"] <- as.character(pred_Low_Low)
testDecision[test_data$GroomIncCategory == "Low" & test_data$BrideIncCategory == "Medium"] <- as.character(pred_Low_Medium)
testDecision[test_data$GroomIncCategory == "Low" & test_data$BrideIncCategory == "High"] <- as.character(pred_Low_High)
testDecision[test_data$GroomIncCategory == "Medium" & test_data$BrideIncCategory == "Low"] <- as.character(pred_Medium_Low)
testDecision[test_data$GroomIncCategory == "Medium" & test_data$BrideIncCategory == "Medium"] <- as.character(pred_Medium_Medium)
testDecision[test_data$GroomIncCategory == "Medium" & test_data$BrideIncCategory == "High"] <- as.character(pred_Medium_High)
testDecision[test_data$GroomIncCategory == "High" & test_data$BrideIncCategory == "Low"] <- as.character(pred_High_Low)
testDecision[test_data$GroomIncCategory == "High" & test_data$BrideIncCategory == "Medium"] <- as.character(pred_High_Medium)
testDecision[test_data$GroomIncCategory == "High" & test_data$BrideIncCategory == "High"] <- as.character(pred_High_High)



submission <-read.csv('https://raw.githubusercontent.com/paramshah4/data101_tutorial/main/files/dataset/submissionC.csv')
submission$Outcome <- testDecision
write.csv(submission, 'submission.csv', row.names=FALSE)
