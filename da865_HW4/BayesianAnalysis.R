data <- read.csv('leetcode.csv')

#task 1
#odds that a question with Medium difficulty is asked by FAANG
#belief: the question is asked by FAANG
#observation: the question has Medium difficulty level
size_faang <- nrow(data[data$asked_by_faang == 1 , ])
cat("Number of Questions in leetcode that are asked by FAANG Companies: " , size_faang)

size <- nrow(data)
cat("Number of Questions in leetcode: " , size)

prob <- size_faang/size

priorOdds <- prob/(1-prob)
cat("Prior Odds = ", priorOdds)

truePositive <- nrow(data[data$difficulty == 'Medium' & data$asked_by_faang == 1, ])/nrow(data[data$asked_by_faang == 1, ])
cat("True Positive = ", truePositive)

falsePositive <- nrow(data[data$difficulty == 'Medium' & data$asked_by_faang != 1, ])/nrow(data[data$asked_by_faang != 1, ])
cat("Flase Positive = ", falsePositive)

likelihoodRatio <- truePositive/falsePositive
cat("Likelihood Ratio = ", likelihoodRatio)

posteriorOdds <- likelihoodRatio * priorOdds
cat("Posterior Odds = ", posteriorOdds)

posterior <- posteriorOdds/(1 + posteriorOdds)
cat("Posterior = ", posterior)

k <- round(posteriorOdds/priorOdds , 2)
cat("The chances of medium questions asked by FAANG are " , k , " times higher than the chances of any difficulty level questions asked by FAANG")

#task 2
#since the data only contains 1 categorical variable, add one more categorical variable for ratings 0-60 is Low, 61-80 is Medium and 81-100 is High
data$rating_category <- cut(data$rating, breaks = c(0, 60, 80, 100), labels = c("Low", "Medium", "High"))

contigency_table <- table(data[data$asked_by_faang == 1 , ]$difficulty , data[data$asked_by_faang == 1 , ]$rating_category)
print(contigency_table)

# for contigency_table[i,j] - Medium difficulty and High Rating
# Observation: High rating, Belief: Medium difficulty FAANG Question
priorProb_med <- sum(contigency_table['Medium', ])/sum(contigency_table)

# Calculate Prior Odds
priorOdds_med <- priorProb_med/(1 - priorProb_med)

truePositive_med <- contigency_table["Medium", "High"]/sum(contigency_table["Medium", ])
cat("True Positive rate (High rating given Medium difficulty FAANG Question):", truePositive_med)

falsePositive_med <- sum(contigency_table[c("Easy", "Hard"), "High"])/sum(contigency_table[c("Easy", "Hard"), ])
cat("False Positive rate (High rating given non-Medium difficulty FAANG Question):", falsePositive_med)

likelihoodRatio_med <- round(truePositive_med/falsePositive_med , 2)
cat("Likelihood Ratio for Medium:", likelihoodRatio_med)


# for contigency_table[k,l] - Hard difficulty and High rating
# Observation: High rating, Belief: Hard difficulty FAANG Question
priorProb_Hard <- sum(contigency_table["Hard", ])/sum(contigency_table)

priorOdds_Hard <- priorProb_Hard / (1 - priorProb_Hard)

truePositive_Hard <- contigency_table["Hard", "High"]/sum(contigency_table["Hard", ])
cat("True Positive rate (High rating given Hard difficulty FAANG Question):", truePositive_Hard)

falsePositive_Hard <- sum(contigency_table[c("Easy", "Medium"), "High"])/sum(contigency_table[c("Easy", "Medium"), ])
cat("False Positive rate (High rating given non-Hard difficulty FAANG Question):", falsePositive_Hard)

likelihoodRatio_Hard <- round(truePositive_Hard/falsePositive_Hard , 2)
cat("Likelihood Ratio for Hard:", likelihoodRatio_Hard)
