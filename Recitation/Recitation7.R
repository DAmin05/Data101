#' Recitation 7 Data 101
#' Last week we looked at a statistical test to see if one sample (group) is
#' significantly different from another. Naturally the question arises of
#' comparing more than two groups, for example let's say we want to compare
#' Sci-fi, Action, and Comedy movies all against each other. This is where this
#' week's recitation starts.

install.packages("devtools")
library(devtools)
devtools::install_github("janish-parikh/ZTest")
library(HypothesisTesting)

#Movies dataset
movies<-read.csv("https://raw.githubusercontent.com/paramshah4/data101_tutorial/main/files/dataset/Movies2022F-4-new.csv")
summary(movies)

#Summarizing every column
summary(movies$country)
summary(movies$content)
summary(movies$Gross)
summary(movies$Budget)
summary(movies$genre)

#Calulating the number of different values present in every categorical column
unique(movies$country)
country_count <- length(unique(movies$country))
country_count

content_count <- length(unique(movies$content))
content_count

gross_count <- length(unique(movies$Gross))
gross_count

budget_count <- length(unique(movies$Budget))
budget_count

genre_count <- length(unique(movies$genre))
genre_count

#' Types of Errors
#' Before we move on, I want to talk about the types of errors we can make in
#' hypothesis testing. There are two types of errors we can make, a type I
#' error and a type II error. A type I error is when we reject the null
#' hypothesis when it is actually true. A type II error is when we fail to
#' reject the null hypothesis when it is actually false.

#' In our dataset, a type I error would be if we rejected the null hypothesis
#' that the means of Action and Comedy movies are the same, when there really
#' is no difference in the quality of movies. A type II error would be if we
#' failed to reject the null hypothesis when there really is a difference in
#' the quality of movies.

#' So how do we decrease the probability of making a type I error?

#' Well the probability of making a type I error is simply called the
#' significance level, and is usually set at 5%. Remember that when
#' the p-value is less than the significance level, we reject the null
#' hypothesis. When the significance level is really low, we make it harder
#' to reject the null hypothesis.
 
#' Every comparison we do, when we reject the null hypothesis, we increase the 
#' probability of rejecting the null hypothesis by random chance. This is 
#' because the p-value gives us the probability that we observe this set of data 
#' given that the averages are the same. The more hypothesis tests we do, this 
#' probability compounds since at some point it might be the case that we reject 
#' the null by some random chance. This is called the multiple comparisons 
#' problem, and we fix it using the Bonferroni correction.

#' The Bonferroni correction is simple, we just make the significance value
#' equal to 0.05/m, where m is the number of hypotheses.
#' Moreover, if there are N groups, then m = N choose 2 pairs i.e m = N*(N-1)/2
m_country <- country_count*(country_count-1)/2
country_significance <- 0.05/m_country
cat("Number of possible combinations for country = ",m_country,"\nSignificance level for country = ",country_significance)

#Similarly, we can calculate the significance levels for other features like Content, Gross, Budget, and Genre
m_content <- content_count*(content_count-1)/2
content_significance <- 0.05/m_content
cat("Number of possible combinations for content = ",m_content,"\nSignificance level for content = ",content_significance)

m_gross <- gross_count*(gross_count-1)/2
gross_significance <- 0.05/m_gross
cat("Number of possible combinations for gross = ",m_gross,"\nSignificance level for gross = ",gross_significance)

m_budget <- budget_count*(budget_count-1)/2
budget_significance <- 0.05/m_budget
cat("Number of possible combinations for budget = ",m_budget,"\nSignificance level for budget = ",budget_significance)

m_genre <- genre_count*(genre_count-1)/2
genre_significance <- 0.05/m_genre
cat("Number of possible combinations for genre = ",m_genre,"\nSignificance level for genre = ",genre_significance)


#Execute a tapply function of mean IMDB score vs Country
tapply(movies$imdb_score, movies$country, mean)
#Does country affect the IMDB score?

cat("Significance level for country = ",country_significance)
#NULL Hypothesis : The average value of IMDB score is same when country='Chile' than when country='Netherlands'
#Alternative Hypothesis : The average value of IMDB score is greater when country='Netherlands' than when country='Chile'

permutation_test(movies, 'country', 'imdb_score', 10000, 'Chile', 'Netherlands')

permutation_test(movies, 'country', 'imdb_score', 10000, 'Taiwan', 'Brazil')
permutation_test(movies, 'country', 'imdb_score', 10000, 'Italy', 'India')
permutation_test(movies, 'country', 'imdb_score', 10000, 'Spain', 'Sweden')
permutation_test(movies, 'country', 'imdb_score', 10000, 'Hungary', 'USA')

#If the p-value is below the significance level, we have enough evidence to reject the Null Hypothesis
#Else we fail to reject the Null Hypothesis, as the data doesn't provide sufficient evidence to conclude a significant relationship

#Execute a few more tapply functions for mean IMDB score vs Country/Gross/Budget to find more Hypotheses
tapply(movies$imdb_score, movies$genre, mean)
tapply(movies$imdb_score, movies$Gross, mean)
tapply(movies$imdb_score, movies$Budget, mean)
#Try to run permutation tests to reject a Null Hypothesis



#Party Dataset
party <- read.csv("https://raw.githubusercontent.com/paramshah4/data101_tutorial/main/files/dataset/party2023.csv")
summary(party)

#Calulating the number of different values present in every categorical column
music_count <- length(unique(party$Music))
music_count
day_count <- length(unique(party$Day))
day_count
dj_count <- length(unique(party$DJ))
dj_count

#Calculating the Significance level for Multiple hypothesis using Bonferroni coefficient
m_music <- music_count*(music_count-1)/2
music_significance <- 0.05/m_music
cat("Number of possible combinations for Music = ",m_music,"\nSignificance level for Music = ",music_significance)

m_day <- day_count*(day_count-1)/2
day_significance <- 0.05/m_day
cat("Number of possible combinations for Day = ",m_day,"\nSignificance level for Day = ",day_significance)

m_dj <- dj_count*(dj_count-1)/2
dj_significance <- 0.05/m_dj
cat("Number of possible combinations for DJ = ",m_dj,"\nSignificance level for DJ = ",dj_significance)

#Execute a tapply function of mean Attendance vs DJ
tapply(party$Attendance, party$DJ, mean)

cat("Significance level for DJ = ",dj_significance)
#NULL Hypothesis : The average value of Attendance is same when DJ='Alex' than when DJ='Ania'
#Alternative Hypothesis : The average value of Attendance is greater when DJ='Ania' than when DJ='Alex'
permutation_test(party, 'DJ', 'Attendance', 10000, 'Alex', 'Ania')

permutation_test(party, 'DJ', 'Attendance', 10000, 'Alex', 'Blue')
permutation_test(party, 'DJ', 'Attendance', 10000, 'Rohit', 'Mski')
permutation_test(party, 'DJ', 'Attendance', 10000, 'Carol', 'Blue')

#If the p-value is below the significance level of 0.00333, we have enough evidence to reject the Null Hypothesis
#Else we fail to reject the Null Hypothesis, as the data doesn't provide sufficient evidence to conclude a significant relationship

#Execute a few more tapply functions for mean Attendance vs Music/Day to find more Hypotheses
tapply(party$Attendance, party$Music, mean)
tapply(party$Attendance, party$Day, mean)
#Try to run permutation tests to reject a Null Hypothesis

