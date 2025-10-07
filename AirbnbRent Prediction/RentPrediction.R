library(rpart)

trainData <- read.csv("airbnbTrain.csv")
testData <- read.csv("airbnbTestStudents.csv")
boroughs <- read.csv("Boroughs.csv")

#Adding borough to train datasets
trainData$borough <- boroughs$borough[match(trainData$neighbourhood, boroughs$neighborhood)]
trainData$Deal <- as.factor(trainData$Deal)

#Converting borough to numeric if needed
if (is.factor(trainData$borough) || is.character(trainData$borough)) {
  trainData$borough <- as.numeric(as.factor(trainData$borough))
}

# Normalize review scores by borough to account for location-based differences
trainData$ScaledReview <- trainData$avgreview / (trainData$borough + 1)

#figuring out skewness of data
trainData$PriceLog <- log(trainData$price + 1)  # adding 1 to ignore log(0)

#thresholds for price categories at 1/3 & 2/3
sorted_prices <- sort(trainData$price, na.last = TRUE)
threshold_1 <- sorted_prices[round(length(sorted_prices) * 1/3)]
threshold_2 <- sorted_prices[round(length(sorted_prices) * 2/3)]
price_thresholds <- c(threshold_1, threshold_2)

#Dividing price into Low, Medium and High categories
trainData$PriceCategory <- cut(trainData$price, breaks = c(-Inf, price_thresholds, Inf), labels = c("Low", "Medium", "High"), right = TRUE)

#calculating footage log for skewness
trainData$PriceBoroughInteraction <- as.numeric(trainData$PriceCategory) * trainData$borough
trainData$FootageLog <- log(trainData$footage + 1)
trainData$ReviewFootageInteraction <- trainData$avgreview * trainData$footage

#removing rows with missing values
trainData <- subset(trainData, complete.cases(trainData))
reduced_train <- trainData[, c("Deal", "PriceCategory", "footage", "avgreview", "borough", "ScaledReview", "PriceLog", "PriceBoroughInteraction", "FootageLog", "ReviewFootageInteraction")]
model <- rpart(Deal ~ ., data = reduced_train, method = "class", control = rpart.control(cp = 0.001, minsplit = 5, maxdepth = 20))



train_predictions <- predict(model, reduced_train, type = "class")
train_accuracy <- mean(reduced_train$Deal == train_predictions)



#######################


testData$borough <- boroughs$borough[match(testData$neighbourhood, boroughs$neighborhood)]

if (is.factor(testData$borough) || is.character(testData$borough)) {
  testData$borough <- as.numeric(as.factor(testData$borough))
}

testData$ScaledReview <- testData$avgreview / (testData$borough + 1)
testData$PriceLog <- log(testData$price + 1)
testData$PriceCategory <- cut(testData$price, breaks = c(-Inf, price_thresholds, Inf), labels = c("Low", "Medium", "High"), right = TRUE)

testData$PriceBoroughInteraction <- as.numeric(testData$PriceCategory) * testData$borough
testData$FootageLog <- log(testData$footage + 1)  # Adding 1 to avoid log(0) errors
testData$ReviewFootageInteraction <- testData$avgreview * testData$footage

testData <- subset(testData, complete.cases(testData))

reduced_test <- testData[, c("PriceCategory", "footage", "avgreview", "borough", "ScaledReview", "PriceLog", "PriceBoroughInteraction", "FootageLog", "ReviewFootageInteraction")]

# Predictions for the test data
testPredictions <- predict(model, reduced_test, type = "class")


submission <- read.csv('submission_airbnb.csv')
submission$Deal <- testPredictions
write.csv(submission, 'submission_airbnb.csv', row.names=FALSE)

