data <- read.csv('mobileUsage.csv')
colnames(data)
summary(data)

sizeData <- nrow(data)

#task 1
z <- qnorm(1-0.025) #z-value at 95% confidence interval

#1% sample size
threshold1 <- sizeData * 0.01
sample1 <- data[data$User.ID <= threshold1 ,]

#numerical value is app usage time
mean.AveUsage1 <- mean(sample1$App.Usage.Time..min.day.)
sd.AveUsage1 <- sd(sample1$App.Usage.Time..min.day.)
se.AveUsage1 <- sd.AveUsage1 / sqrt(nrow(sample1))
moe.AveUssage1 <- z*se.AveUsage1
lower_ConfidenceInteval_aveUssage1 <- mean.AveUsage1 - moe.AveUssage1
upper_ConfidenceInteval_aveUssage1 <- mean.AveUsage1 + moe.AveUssage1
#categorical variable: Operating System (proportion of Android)
p.OS1 <- mean(sample1$Operating.System == 'Android')
se.OS1 <- sqrt(p.OS1 * (1-p.OS1) / nrow(sample1))
moe.OS1 <- z * se.OS1
lower_ConfidenceInteval_OS1 <- p.OS1 - moe.OS1
upper_ConfidenceInteval_OS1 <- p.OS1 + moe.OS1


#5% sample size
threshold5 <- sizeData * 0.05
sample5 <- data[data$User.ID <= threshold5 ,]

#numerical value is app usage time
mean.AveUsage5 <- mean(sample5$App.Usage.Time..min.day.)
sd.AveUsage5 <- sd(sample5$App.Usage.Time..min.day.)
se.AveUsage5 <- sd.AveUsage5 / sqrt(nrow(sample5))
moe.AveUssage5 <- z * se.AveUsage5
lower_ConfidenceInteval_aveUssage5 <- mean.AveUsage5 - moe.AveUssage5
upper_ConfidenceInteval_aveUssage5 <- mean.AveUsage5 + moe.AveUssage5
#categorical variable: Operating System (proportion of Android)
p.OS5 <- mean(sample5$Operating.System == 'Android')
se.OS5 <- sqrt(p.OS5 * (1-p.OS5) / nrow(sample5))
moe.OS5 <- z * se.OS5
lower_ConfidenceInteval_OS5 <- p.OS5 - moe.OS5
upper_ConfidenceInteval_OS5 <- p.OS5 + moe.OS5


#50% sample size
threshold50 <- sizeData * 0.50
sample50 <- data[data$User.ID <= threshold50 ,]

#numerical value is app usage time
mean.AveUsage50 <- mean(sample50$App.Usage.Time..min.day.)
sd.AveUsage50 <- sd(sample50$App.Usage.Time..min.day.)
se.AveUsage50 <- sd.AveUsage50 / sqrt(nrow(sample50))
moe.AveUssage50 <- z*se.AveUsage50
lower_ConfidenceInteval_aveUssage50 <- mean.AveUsage50 - moe.AveUssage50
upper_ConfidenceInteval_aveUssage50 <- mean.AveUsage50 + moe.AveUssage50
#categorical variable: Operating System (proportion of Android)
p.OS50 <- mean(sample50$Operating.System == 'Android')
se.OS50 <- sqrt((p.OS50 * (1-p.OS50)) / nrow(sample50))
moe.OS50 <- z * se.OS50
lower_ConfidenceInteval_OS50 <- p.OS50 - moe.OS50
upper_ConfidenceInteval_OS50 <- p.OS50 + moe.OS50


#printing the outcomes
cat("1% sample: App Usage time in Mins: [" , lower_ConfidenceInteval_aveUssage1 , " , " , upper_ConfidenceInteval_aveUssage1 , "]")
cat("1% sample: Android Proportion Confidence Interval: [" , lower_ConfidenceInteval_OS1 , " , " , upper_ConfidenceInteval_OS1 , "]")
cat("5% sample: App Usage time in Mins: [" , lower_ConfidenceInteval_aveUssage5 , " , " , upper_ConfidenceInteval_aveUssage5 , "]")
cat("5% sample: Android Proportion Confidence Interval: [" , lower_ConfidenceInteval_OS5 , " , " , upper_ConfidenceInteval_OS5 , "]")
cat("50% sample: App Usage time in Mins: [" , lower_ConfidenceInteval_aveUssage50 , " , " , upper_ConfidenceInteval_aveUssage50 , "]")
cat("50% sample: Android Proportion Confidence Interval: [" , lower_ConfidenceInteval_OS50 , " , " , upper_ConfidenceInteval_OS50 , "]")

cat("1% sample - App Usage MOE:", moe.AveUssage1)
cat("1% sample - Android Proportion MOE:", moe.OS1)
cat("5% sample - App Usage MOE:", moe.AveUssage5)
cat("5% sample - Android Proportion MOE:", moe.OS5)
cat("50% sample - App Usage MOE:", moe.AveUssage50)
cat("50% sample - Android Proportion MOE:", moe.OS50)
cat("As the sample size increases the MOE decreases ")



#task 2, smaller margin of error
new_mer_AveUsage <- moe.AveUssage5 / 2 #50% smaller margin of error fir App Usage
new_mer_OS <- moe.OS5 / 2 #50% smaller margin of error for Android proportion


new_z_appUsage <- new_mer_AveUsage / se.AveUsage5
confidenceLevel_appUsage <- 2*pnorm(new_z_appUsage) - 1

new_z_Os <- new_mer_OS / se.OS5
confidenceLevel_OS <- 2*pnorm(new_z_Os) - 1

cat("New confidence level for App Usage with smaller MER:", confidenceLevel_appUsage)
cat("New confidence level for Android Proportion with smaller MER:", confidenceLevel_OS)

#sample size for 90% confidence
z90 <- qnorm(1 - 0.05)
n_AppUsage <- (z90 * sd.AveUsage5 / new_mer_AveUsage)^2
n_Android <- (z90^2 * p.OS5 * (1-p.OS5)) / (new_mer_OS^2)
cat("Sample size needed for App Usage with 90% confidence:", n_AppUsage, "\n")
cat("Sample size needed for Android Proportion with 90% confidence:", n_Android, "\n")

#task 3, 2 categorical variables
C1 <- 'Operating.System'
C2 <- 'Gender'
c1 <- 'Android'
c2 <- 'Male'

subsetS <- data[data$Operating.System == c1 & data$Gender == c2 , ]
totalTuples <- nrow(data)

proportionS <- nrow(subsetS) / totalTuples

seS <- sqrt(proportionS * (1-proportionS) / totalTuples) #standard error for proportion

z90_S <- qnorm(1 - 0.05) #z-value for 90% confidence
moeS <- z90_S * seS

lower_ConfidenceInteval_S <- proportionS - moeS
upper_ConfidenceInteval_S <- proportionS + moeS

cat("Proportion of males who use Android (proportionS):", proportionS)
cat("90% Confidence Interval: [", lower_ConfidenceInteval_S, ",", upper_ConfidenceInteval_S , "]")



#task 4, 5% for numerical variable N
N <- 'App.Usage.Time..min.day.'

minRows <- 0.05 * nrow(data)
dataSubset <- data[sample(1:nrow(data), minRows) , ]

size <- nrow(dataSubset)
meanAppUsage <- mean(dataSubset[[N]])
sdAppUsage <- sd(dataSubset[[N]])
seAppUsage <- sdAppUsage / sqrt(size)
z90 <- qnorm(1 - 0.05)
moeAppUsage <- z90*seAppUsage
lower_ConfidenceInteval_appUsage <- meanAppUsage - moeAppUsage
upper_ConfidenceInteval_appUsage <- meanAppUsage + moeAppUsage
lowest_Gap <- upper_ConfidenceInteval_appUsage - lower_ConfidenceInteval_appUsage
bestSubset <- dataSubset

for(i in 2:100) {
  dataSubset <- data[sample(1:nrow(data), minRows + 10) , ]
  
  size <- nrow(dataSubset)
  meanAppUsage <- mean(dataSubset[[N]])
  sdAppUsage <- sd(dataSubset[[N]])
  seAppUsage <- sdAppUsage / sqrt(size)
  
  moeAppUsage <- z90 * seAppUsage
  lower_ConfidenceInteval_appUsage <- meanAppUsage - moeAppUsage
  upper_ConfidenceInteval_appUsage <- meanAppUsage + moeAppUsage
  
  ConfidenceInterval_Gap <- upper_ConfidenceInteval_appUsage - lower_ConfidenceInteval_appUsage
  
  if (ConfidenceInterval_Gap < lowest_Gap) {
    lowest_Gap <- ConfidenceInterval_Gap
    bestSubset <- dataSubset
  }
}


meanAppUsage_best <- mean(bestSubset[[N]])
sdAppUsage_best <- sd(bestSubset[[N]])
seAppUsage_best <- sdAppUsage_best / sqrt(nrow(bestSubset))
moeAppUsage_best <- z90 * seAppUsage_best
lower_ConfidenceInterval_best <- meanAppUsage_best - moeAppUsage_best
upper_ConfidenceInterval_best <- meanAppUsage_best + moeAppUsage_best

cat("Best Subset Size:", nrow(bestSubset))
cat("Mean App Usage Time in Best Subset:", meanAppUsage_best)
cat("90% Confidence Interval for Mean App Usage Time in Best Subset: [", lower_ConfidenceInterval_best, ",", upper_ConfidenceInterval_best, "]")
cat("Narrowest Confidence Interval Width:", upper_ConfidenceInterval_best - lower_ConfidenceInterval_best)


