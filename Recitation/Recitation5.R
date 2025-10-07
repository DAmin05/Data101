#' Recitation 5 Data 101
#' This week we look at taking samples from data and how results can be
#' manipulated by taking different samples. We will use the Cars 2022 dataset
#' to understand how randomness can fool us and how to avoid it.
cars <- read.csv("https://raw.githubusercontent.com/dev7796/data101_tutorial/main/files/dataset/Cars2022.csv")
summary(cars)
head(cars)

#' First we take a look at the distribution of data across the different
#' categories. We can see that all the categories have about the same number
#' of samples, this is usually a good thing.
table(cars$Dealership)
table(cars$Car)
table(cars$Season)
table(cars$Buyer)

#' To understand the data's distribution even better, we can take a look at
#' average age of buyers across different categories.
tapply(cars$Buyer_Age, cars$Car, mean)
tapply(cars$Buyer_Age, cars$Dealership, mean)
tapply(cars$Buyer_Age, cars$Season, mean)

#' Again we see that the average age of buyers is about the same across all
#' categories. This is a good thing as it means that the data is not biased
#' towards any particular category.

#' Follow up questions:
#' 1. How can you get the total number cars sold in each category?

#' 2. How can you get the max age? What about the min age?
max(cars[cars$Dealership == "Austin" , ]$Buyer_Age)
min(cars[cars$Dealership == "Austin" , ]$Buyer_Age)
#' 3. What are some other aggregate functions you can use to summarize the data?

#' Now we will take a look at how the data can be manipulated by taking
#' different samples. We will take two subsets of the data and see how the
#' results of the same query can be different across the two subsets.

v1 <- sample(1:nrow(cars))[1:25000]
v2 <- sample(1:nrow(cars))[1:25000]
cars1 <- cars[v1,] # cars[1:25000, ]
head(cars1)
cars2 <- cars[v2,] # cars[25001:50000, ]

#' In these first couple of queries, we take a look at the average age of Ford
#' buyers in Chicago. Though the results are not too different, there is about
#' a 1 year difference in the average age of buyers across the two subsets.

mean(cars1[cars1$Dealership=='Chicago' & cars1$Car=='Ford', ]$Buyer_Age)
mean(cars2[cars2$Dealership=='Chicago' & cars2$Car=='Ford', ]$Buyer_Age)
mean(cars[cars$Dealership=='Chicago' & cars$Car=='Ford', ]$Buyer_Age)

#' Let's use an even more specific query to see how the results can be
#' manipulated. We look at the proportion of buyers under the age of 22 in
#' Chicago in each car category. We then round the results to 4 decimal places
round(table(cars1[cars1$Dealership=='Chicago' & cars1$Buyer_Age<22, ]$Car)/
    nrow(cars1[cars1$Dealership=='Chicago' & cars1$Buyer_Age<22, ]), 4)

#' Huh, that's weird it looks like the proportion of people under age 22 buying
#' a Chevy is double of people buying Honda or Jeep, though the question is, 
#' is this accurate? Let's take a look at the same query across the second subset

round(table(cars2[cars2$Dealership=='Chicago' & cars2$Buyer_Age<22, ]$Car)/
    nrow(cars2[cars2$Dealership=='Chicago'& cars2$Buyer_Age<22, ]), 4)

#' Here, you see the trend disappears in the second data subset and in fact
#' the proportion for chevy compared to jeep is almost neck and neck. Lastly
#' we look at the same query over the entire dataset.

round(table(cars[cars$Dealership=='Chicago' & cars$Buyer_Age<22, ]$Car)/
    nrow(cars[cars$Dealership=='Chicago' & cars$Buyer_Age<22, ]), 4)

#' Questions:
#' 1. Why do you think the results are different across the two subsets?
#' 2. What are some ways to avoid this kind of randomness?
#' 3. Does the sample size matter? Why or why not?
#' 4. If the sample size in each category does matter, how can you check
#'   if the sample size is large enough? What is a good enough sample size?


#' Here's another example of "lying with statistics" where we look at the
#' women over the age of 45 buying cars in San Antonio. What is a misleading
#' statistic that we can derive from the following queries?

round(table(cars1[cars1$Buyer_Age>45 & cars1$Buyer=='Female' & cars1$Dealership=='San Antonio', ]$Car)/
      nrow(cars1[cars1$Buyer_Age>45 & cars1$Buyer=='Female' & cars1$Dealership=='San Antonio', ]), 4)

round(table(cars2[cars2$Buyer_Age>45 & cars2$Buyer=='Female' & cars2$Dealership=='San Antonio', ]$Car)/
      nrow(cars2[cars2$Buyer_Age>45 & cars2$Buyer=='Female' & cars2$Dealership=='San Antonio',]), 4)

round(table(cars[cars$Buyer_Age>45 & cars$Buyer=='Female' & cars$Dealership=='San Antonio', ]$Car)/
        nrow(cars[cars$Buyer_Age>45 & cars$Buyer=='Female' & cars$Dealership=='San Antonio', ]), 4)

#' We see that ford is overrepresented in the first sample and underrepresented
#' in the second sample. We also see the reverse for toyota, eventually when 
#' looking at the whole dataset we see that ford and toyota cars were purchased
#' at around the same proportion.

#' Here we look at the average age of buyers in Chicago over the summer. Again
#' what is a misleading stat that we can derive from the subsets? One is the
#' relative youth of the people buying Chevys in the first subset. Another is 
#' the average age of Jeep and RAM buyers
tapply(cars1[cars1$Dealership=='Chicago' & cars1$Season == "Summer", ]$Buyer_Age,
      cars1[cars1$Dealership=='Chicago' & cars1$Season == "Summer", ]$Car, mean)

tapply(cars2[cars2$Dealership=='Chicago' & cars2$Season == "Summer", ]$Buyer_Age, 
      cars2[cars2$Dealership=='Chicago' & cars2$Season == "Summer", ]$Car, mean)

tapply(cars[cars$Dealership=='Chicago' & cars$Season == "Summer", ]$Buyer_Age, 
      cars[cars$Dealership=='Chicago' & cars$Season == "Summer", ]$Car, mean)

#' Last one, we look at the proportion of women buying Hondas in LA over the
#' seasons. Again, what is a misleading stat that we can derive from the
#' results (look at Fall and Summer)?

round(table(cars1[cars1$Dealership=='LA' & cars1$Car=='Honda' & cars1$Buyer=='Female' & cars1$Buyer_Age>30, ]$Season)/
      nrow(cars1[cars1$Dealership=='LA' & cars1$Car=='Honda' & cars1$Buyer=='Female' & cars1$Buyer_Age>30, ]), 4)

round(table(cars2[cars2$Dealership=='LA' & cars2$Car=='Honda' & cars2$Buyer=='Female' & cars2$Buyer_Age>30, ]$Season)/
      nrow(cars2[cars2$Dealership=='LA' & cars2$Car=='Honda' & cars2$Buyer=='Female' & cars2$Buyer_Age>30,]), 4)

round(table(cars[cars$Dealership=='LA' & cars$Car=='Honda' & cars$Buyer=='Female' & cars$Buyer_Age>30, ]$Season)/
      nrow(cars[cars$Dealership=='LA' & cars$Car=='Honda' & cars$Buyer=='Female' & cars$Buyer_Age>30, ]), 4)

#' Time Permitting
#' Explore some more queries that can be misleading
#' Create narrow queries which seem to discover something  (twice as many Hondas than GMC,  
#' 5 years difference in age, more cars sold in Austin over spring than in Chicago over spring etc)

#' Come up with ways that you can combat this kind of sampling? How can we take
#' smarter samples?
#' Cluster Sampling: https://online.stat.psu.edu/stat506/lesson/7/7.1
#' Stratified Sampling: https://online.stat.psu.edu/stat506/lesson/6/6.1

#' How do we figure out if the sample size is large enough?
#' Look into design of experiments: https://online.stat.psu.edu/stat503/lesson/2/2.2


#' The Law of Small Numbers (from Chat GPT)
#' The "law of small numbers" is a term coined by the psychologists Daniel
#' Kahneman and Amos Tversky to describe a cognitive bias where people tend
#' to draw broad conclusions from small data sets. This bias is a part of their
#' work on heuristics and biases in human judgment and decision-making. The
#' term is a play on the "law of large numbers," a fundamental concept in
#' statistics that describes how the average of a large number of independent
#' and identically distributed random variables tends to converge towards the
#' expected value as the sample size increases.

#' In simple terms:
#' Small samples are more susceptible to producing extreme results compared to large samples
