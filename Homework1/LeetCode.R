
#link of the data set - https://www.kaggle.com/datasets/gzipchrist/leetcode-problem-dataset
leetcode <- read.csv("leetcode.csv")

#peek view of leetcode
head(leetcode)

#removing the columns not needed
final_LC <- subset(leetcode, select = -c(description , similar_questions , is_premium , solution_link , url , discuss_count , companies , related_topics , likes , dislikes))
head(final_LC)
#num of columns after removing other columns
ncol(final_LC)

final_LC[final_LC$difficulty == 'Hard',]

head(final_LC)
summary(final_LC)

#questions difficulty distribution of the leetcode
questions_distribution <- table(final_LC$difficulty)
questions_distribution
barplot(questions_distribution, main = "Distribution of LeetCode Questions by Difficulty", xlab = "Difficulty", ylab = "Number of Questions", col = "red")

#question difficulty distribution who's acceptance rate is high than 70
questions_dis_rate <- table(final_LC[final_LC$acceptance_rate>=70 , ]$difficulty)
questions_dis_rate
barplot(questions_dis_rate, main = "LeetCode Questions: Acceptance Rate >= 70 vs Difficulty Level", xlab = "Difficulty", ylab = "Number of Questions", col = "green")

#max number of attempts to solve questions by difficulty;
max(final_LC[final_LC$difficulty == 'Easy' , ]$frequency) #100
max(final_LC[final_LC$difficulty == 'Medium' , ]$frequency) #99.2
max(final_LC[final_LC$difficulty == 'Hard' , ]$frequency) # 96.3

#average number of attempts to solve Questions based on their difficulty
tapply(final_LC[final_LC$difficulty == 'Easy' , ]$frequency, final_LC[final_LC$difficulty == 'Easy' , ]$difficulty, mean) #16.27
tapply(final_LC[final_LC$difficulty == 'Medium' , ]$frequency, final_LC[final_LC$difficulty == 'Medium' , ]$difficulty, mean) #22.55
tapply(final_LC[final_LC$difficulty == 'Hard' , ]$frequency, final_LC[final_LC$difficulty == 'Hard' , ]$difficulty, mean) #23.51

boxplot(frequency~difficulty , data = final_LC , xlab="Difficulty" , ylab = "Number of Attempts" , main = "Distribution of Attempts to Solve LeetCode Questions by Difficulty" , col=c('red' , 'lightblue' , 'lightgreen') , border = "black")


#number of questions asked by FAANG Companies
asked_by_faange <- table(final_LC$asked_by_faang , final_LC$difficulty)
asked_by_faange
#change 0 to Non FAANG and 1 to FAANG
new_row_names <- c("Non FAANG", "FAANG")
rownames(asked_by_faange) <- new_row_names
asked_by_faange
barplot(asked_by_faange , main = "FAANG vs Non-FAANG: LeetCode Questions Asked" , xlab = "Difficulty" , ylab = "Number of Questions" , col = c("lightblue", "red"), beside=TRUE, legend=TRUE) #using from recitation3 file


#max rate of acceptance of problems based on difficulty
a <- tapply(final_LC[final_LC$difficulty == 'Hard',]$acceptance_rate, final_LC[final_LC$difficulty == 'Hard',]$acceptance_rate,mean)
max(a) #87.7
b <- tapply(final_LC[final_LC$difficulty == 'Easy',]$acceptance_rate, final_LC[final_LC$difficulty == 'Easy',]$acceptance_rate,mean)
max(b) # 95.6

boxplot(rating~difficulty , data = final_LC , xlab="Difficulty" , ylab = "Rating" , main = "Rating of Problems based on Difficulty Level" , col=c('red' , 'lightblue' , 'lightgreen') , border = "black")

plot(final_LC$acceptance_rate, final_LC$frequency, main="Corelationship between Acceptance Rate and Number of Attempts", xlab="Acceptance Rate", ylab="Frequency" , col = "red")

plot(final_LC$acceptance_rate, final_LC$rating, main="Corelationship of Acceptance Rate and Questions Rating", xlab="Acceptance Rate", ylab="Rating" , col = "red")

