# install and import necessary libraries
#install.packages("devtools")
#library(devtools)
#devtools::install_github("janish-parikh/ZTest")
library(HypothesisTesting)

#link of the data set - https://www.kaggle.com/datasets/gzipchrist/leetcode-problem-dataset
leetcode <- read.csv("leetcode.csv")

significance_value = 0.05

#Subset of Questions asked by FAANG
faangQuestions = leetcode[leetcode$asked_by_faang==1 , ]

#Strong Alternative Hypothesis
#Null Hypothesis: Frequency (no. of submission) of Easy non-premium FAANG Questions is similar to the frequency of Medium non-premium FAANG Questions
#Alternative Hypothesis: Frequency of Easy non-premium FAANG Questions iss more than the frequency of Medium non-premium FAANG Questions
p_value1 <- permutation_test(faangQuestions[faangQuestions$is_premium == 0 , ], "difficulty", "frequency", 50000, "Easy", "Medium")
p_value1 #0.0054


#Close Call Hypothesis
#Null Hypothesis: Rating of Medium FAANG Questions is similar to rating of Hard FAANG Questions
#Alternative Hypothesis: Rating of Medium Questions is similar to Hard Questions
p_value2 <- permutation_test(faangQuestions, "difficulty", "rating", 50000, "Medium", "Hard")
p_value2 #0.03836


#Reject Null Hypothesis
#Null Hypothesis: Likes on Easy FAANG Questions is more than likes on Medium FAANG Questions
#Alternative Hypothesis: Likes on Easy FAANG Questions is similar to Medium FAANG Questions
p_value3 <- permutation_test(faangQuestions, "difficulty", "likes", 50000, "Easy", "Medium")
p_value3 #0.08072


#Part B: Narrow Query
MO <- mean(leetcode$frequency) #Overall frequency Mean
M <- mean(leetcode[leetcode$asked_by_faang == 0 & leetcode$difficulty=='Easy', ]$frequency) #Mean Non-FAANG Easy questions
cat(M < MO/2) #Output = True, satisfies equation 2
