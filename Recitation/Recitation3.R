# Week-3 Recitation
# Topics Covered: Table, Subset, tapply, Box plot, Scatter plot, Bar plot and Mosaic Plot.

# Movies IMDB dataset
movie_data <- read.csv("https://raw.githubusercontent.com/dev7796/data101_tutorial/main/files/dataset/Movies2022F-4.csv")
head(movie_data)

# Summary of the dataset.
summary(movie_data)

# Finding the unique values in content, genre, gross and budget.(Categorical attributes)
unique(movie_data$content)
unique(movie_data$genre)
unique(movie_data$Gross)
unique(movie_data$Budget)

#' Table for Genre vs Budget. Family movies are all high budget movies.
#' What if I wanted to see the budget of the movie vs the gross amount?
table(movie_data$genre, movie_data$Budget)

#' Here we use the tapply function in R to calculate the 
#' mean IMDb score for movies, grouped by 
#' their budget levels. Notice that we use a filter to specify
#' only movies that performed well at the box office. Why do you 
#' think movies with a low budget performed better? Selection bias?
#' Do you think it's worth it to see the number of movies in each category?
tapply(movie_data$imdb_score, movie_data$Budget, mean)
tapply(movie_data[movie_data$Gross=="High", ]$imdb_score, movie_data[movie_data$Gross=="High", ]$Budget, mean)

# Gross-wise Max imdb score for Action movies from UK. Values range in between 8.2 to 8.5
tapply(movie_data[movie_data$country=="UK" & movie_data$genre=="Action", ]$imdb_score, movie_data[movie_data$country=="UK" & movie_data$genre=="Action", ]$Gross, max)
tapply(movie_data[movie_data$country=="USA" & movie_data$genre=="Comedy", ]$imdb_score, movie_data[movie_data$country=="USA" & movie_data$genre=="Comedy", ]$Gross, max)

#' Bar Plot
#' Bar plots are usually used for displaying the distribution of categorical data. 
#' The x-axis represents different categories, and the y-axis represents the frequency, 
#' count, or some other aggregated measure associated with each category. Here we look
#' at the counts of each genre present within our data, notice the filter!
genre_counts <- table(movie_data[movie_data$imdb_score>6.5, ]$genre)
genre_counts
barplot(genre_counts, main="Popular Movie Genres", xlab="Genre", ylab="Count", col="red")

#' Now we modify the filter to look at the number of movies in each genre
#' that performed well at the box office.
genre_counts1 <- table(movie_data[movie_data$Gross=="High", ]$genre)
genre_counts1
barplot(genre_counts1, main="High Grossing Movie Genres", xlab="Genre", ylab="Count", col="darkgreen")

#' Lastly we modify the bar chart to look at the comparision of box office 
#' performance between movies made in the states vs not. 
gross_counts <- table(movie_data$country=="USA", movie_data$Gross)
gross_counts

new_row_names <- c("Not American", "American")
rownames(gross_counts) <- new_row_names
gross_counts

barplot(gross_counts, main="Gross count for USA", xlab="Gross", ylab="Count", col = c("lightblue", "red"), beside=TRUE, legend=TRUE)

#' Box Plot
#' A boxplot, also known as a box-and-whisker plot, is a graphical representation 
#' that provides a summary of the distribution of a set of data. It displays key 
#' statistics such as the minimum, first quartile (Q1), median (Q2), third quartile (Q3), 
#' and maximum. Additionally, it helps identify any potential outliers in the dataset.
#' In this example we look at the subset of the dataframe where the movie's IMDB score
#' is greater than 7 and we only pick the third column of the data
high_imdb_movies <- subset(movie_data, movie_data$imdb_score >= 7, select = c(3))
print(high_imdb_movies)
boxplot(high_imdb_movies, main="IMDb Score Distribution for High-Rated Movies", ylab="IMDb Score", col="orange")

#' Mosaic Plot
#' A mosaic plot is a graphical method for visualizing the relationship between two or more 
#' categorical variables. It is a type of segmented bar chart that displays the relative 
#' proportions of categories within each level of one or more categorical variables. 
#' Mosaic plots are particularly useful for understanding the association and distribution 
#' of categorical variables in contingency tables.
colors<- c('red', 'blue', 'cyan')
mosaicplot(movie_data$Gross~movie_data$Budget, xlab = 'Gross', ylab ='Budget', main="Mosiac Plot of Gross vs Budget", col=colors, border="black")

# Mosaic Plot for content and genre.
colors1 <- c('red', 'blue', 'cyan', 'yellow', 'green', 'orange')
mosaicplot(movie_data$content~movie_data$genre, xlab='Content', ylab ='Genre', main="Mosiac Plot of Content vs Genre", col=colors1, border="black")

# Generate random data points
# sample() generates points randomly given the range.
x <- sample(1:100, 50) 

y <- sample(1:100, 50)

#' Scatter plot
#' A scatterplot is a graphical representation of the relationship between two continuous variables. 
#' It displays individual data points on a two-dimensional plane, with one variable on the x-axis 
#' and another on the y-axis. Each point on the plot represents a pair of values for the two variables.
#' NOTE: So far we've mainly been working with categorical data, that's why we'll have to use a different 
#' dataset for scatterplots
plot(x, y, main ="Scatter Plot of Random Numbers", xlab ="X-axis", ylab ="Y-axis", col="blue")

# Insurance Charges
insurance <- read.csv("/Users/architbansal/Desktop/Courses RU/Data101_Spring24/insurance.csv") # Change the path for the dataset.
head(insurance)
summary(insurance)

# Scatter plot for BMI and insurance charges. 
plot(insurance$bmi, insurance$charges, main ="Scatter Plot of BMI vs Insurance charges", xlab ="BMI", ylab ="Insurance charges", col="red")

# Students can explore more about the Movies IMDB dataset, possibly about the significance of each type of content,  
# or some inferences about the trends seen in the Budget, Gross categories.
