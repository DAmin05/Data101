#' Recitation 6 Data 101
#' Now that we're aware of the randomness in data, we look at a method to
#' statistically prove whether differences in our samples are significant or
#' not. Like last week's recitation, we ask the question, "Is there a
#' difference in the average age of buyers across different car categories?"

# Install and import libraries
install.packages("devtools")
library(devtools)
devtools::install_github("janish-parikh/ZTest")
library(HypothesisTesting)

#' Some definitions:
#' Null Hypothesis is the initial assumption that there is no significant
#' relationship between the variables being studied.
#'
#' Alternative Hypothesis is the hypothesis that researchers want to test,
#' suggesting that there is a significant relationship between the variables.
#'
#' p-value: A statistical measure to assess the strength of evidence against
#' a null hypothesis. If the P is low, reject the Ho.
#'
#' Z-test: A statistical hypothesis test used to determine whether there is a 
#' significant difference between the means of two groups.

# Movies dataset
movies<-read.csv("https://raw.githubusercontent.com/paramshah4/data101_tutorial/main/files/dataset/Movies2022F-4-new.csv")
summary(movies)


#' Let's start off by taking a look at the IMDB movies dataset that we've
#' looked at before. Our claim is that movies made in the Netherlands have a
#' higher IMDB score than movies made in Chile. We state the problem as follows
#'
#' Null Hypothesis : The average value of IMDB_SCORE is the same when COUNTRY =
#' 'Netherlands' and when COUNTRY = 'Chile'
#'
#' Alternative Hypothesis : The average value of IMDB_SCORE is greater when 
#' COUNTRY = 'Netherlands' than when COUNTRY = 'Chile'
 
mean(movies[movies$country == 'Netherlands', ]$imdb_score)
mean(movies[movies$country == 'Chile', ]$imdb_score)

#' Well, looking at just the means, it does seem like the Dutch make better
#' movies. But is this difference significant? Or is it just the fact that our
#' dataset is skewed?
 
#' The permutation test works by taking the difference of the means of the two
#' groups and then comparing it to the difference of the means of the two
#' groups after rearranging the data. If the difference of the means of the
#' original data is significantly different from the difference of the means of
#' the permuted data, then we reject the null hypothesis.

# permutation_test(df, 'CAT', 'NUM', N, 'v1, 'v2'), where 
# df is the name of data frame, 
# CAT is a categorical variable, 
# NUM is the numerical variable (we are interested in mean(NUM)), 
# N is the number of permutations, 
# v1 and v2 are two values of CAT variable. 
permutation_test(movies, 'country', 'imdb_score', 10000, 'Chile', 'Netherlands')

#' As you see when the test is run multiple times; p-values are
#' different every time.

z_test_from_data(movies, 'country', 'imdb_score', 'Chile', 'Netherlands')
#' The p-value returned by the z test function which is always the same no 
#' matter how many times you execute it

#' As you can see, the p-value is greater than 0.05, which means that we fail
#' to reject the null hypothesis. This means that the data does not provide
#' sufficient evidence to conclude a significant relationship between the
#' country and the IMDB score. This is despite there being a 0.3 point
#' difference in the means of the two groups.

#' REMEMBER:
#' If the output is less than 0.05 (probability is less than significance level)
#' then we reject the null hypothesis.
#' Suggests that there is enough evidence in your sample data to conclude that 
#' the alternative hypothesis is more likely.
#' Else we cannot reject the null hypothesis; data does not provide sufficient evidence.

#' Just to make sure that our test is working, let's look at a different test
#' this time, we test to see if the average IMDB score of Action movies for USA
#' is significantly different from the average IMDB score of Action movies for UK

df <- movies[movies$genre == 'Action', ]
# Null Hypothesis : The average value of IMDB_SCORE is the same when COUNTRY = 'USA' and when COUNTRY = 'UK'
# Alternative Hypothesis :
mean(df[df$country == 'USA', ]$imdb_score)
mean(df[df$country == 'UK', ]$imdb_score)
permutation_test(df, 'country', 'imdb_score', 10000, 'USA', 'UK')
z_test_from_data(df, 'country', 'imdb_score', 'USA', 'UK')




#Party dataset
party <- read.csv("https://raw.githubusercontent.com/paramshah4/data101_tutorial/main/files/dataset/party2023.csv")
summary(party)

df <- party[party$DJ == 'Mski', ]
# Null Hypothesis : The average value of TICKET is the same when DAY = 'Saturday' and when DAY = 'Friday'
# Alternative Hypothesis :
mean(df[df$Day == 'Saturday', ]$Ticket)
mean(df[df$Day == 'Friday', ]$Ticket)
permutation_test(df, 'Day', 'Ticket', 10000, 'Saturday', 'Friday')
z_test_from_data(df, 'Day', 'Ticket', 'Saturday', 'Friday')
# Why is the p-value clode to 1 ??
# Hint: Reverse the variables


df <- party[party$Music == 'Jazz', ]
# Null Hypothesis : The average value of RATING is the same when DJ = 'Rohit' and when DJ = 'Mski'
# Alternative Hypothesis :
mean(df[df$DJ == 'Rohit', ]$Rating)
mean(df[df$DJ == 'Mski', ]$Rating)
permutation_test(df, 'DJ', 'Ticket', 10000, 'Rohit', 'Mski')
z_test_from_data(df, 'DJ', 'Ticket', 'Rohit', 'Mski')


