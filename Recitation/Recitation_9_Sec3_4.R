# Recitation Week-9
# Topic: Bayesian Reasoning

# -> Estimating odds (chances, probabilities)
# Basic terms: Observation, Belief
# -> Observation = Something we know
# -> Belief = Something we do not know
# Statement is usually of the form: If Observation, then Belief

# Basic Example

# Observation = Covid Test Result
# Belief = Having Covid

# Probability of having Covid
PriorHaveCovid <- 0.01
# before taking a Covid test, you believe there is a 1% chance of having Covid

# 1. Prior odds = odds for the belief before observation
# Prior odds of having Covid
PriorCovidOdds <- PriorHaveCovid / (1 - PriorHaveCovid)
cat("The Prior Covid Odds are equal to:", PriorCovidOdds)

# P(a|b) = The probability of event a, given that event b occurs

# 2. True positive is the conditional probability of seeing the observation given that our belief is true
# True positive: Probability of having positive Covid test when having Covid = P(PositiveCovidTest | HaveCovid)
TruePositive <- 0.99
# the test will correctly identify Covid in 99% of cases where the person has it

# 3. False positive is the probability of observation under condition that the belief is not true
# False positive = Probability of having positive Covid test when not having Covid = P(PostiveCovidTest | DoNotHaveCovid)
FalsePositive <- 0.001
# there is a 0.1% chance that the test says you have Covid when you don't

# 4. Likelihood Ratio = effect of observation on belief
LikelihoodRatio <- TruePositive / FalsePositive
cat("The Likelihood Ratio is equal to:", LikelihoodRatio)
# positive test result is 990 times more likely to occur if you have Covid than if you do not have Covid

# 5. Posterior odds = odds for the belief after taking observation into consideration
PosteriorCovidOdds <- LikelihoodRatio * PriorCovidOdds
cat("The Posterior Covid Odds are equal to:", PosteriorCovidOdds)
# 10 times more likely that you have Covid than not having it

# Posterior odds ratio
PosteriorHaveCovid <- PosteriorCovidOdds / (1 + PosteriorCovidOdds)
PosteriorHaveCovid    # to get the ratio
# there is a 90.9% chance that you have Covid

################################################################################

# Importing dataset
moody <- read.csv('https://raw.githubusercontent.com/dev7796/data101_tutorial/main/files/dataset/MoodyMarch2022b.csv')
summary(moody)

# Exercise-1
# Compute the odds that a student with ‘F’ grade is a freshman
#belief is student is freshman
#observation is student has 'F' grade

# Number of rows that contain freshman
nf <- nrow(moody[moody$Seniority == 'Freshman', ])
nf

n <- nrow(moody)
n

Prior <- nf / n
Prior

PriorOdds <- round(Prior / (1 - Prior), 2)
cat("The prior odds are equal to:", PriorOdds)

TruePositive <- round(nrow(moody[moody$Grade=='F' & moody$Seniority=='Freshman', ]) / nrow(moody[moody$Seniority=='Freshman', ]), 2)
cat("The True Positive is equal to:", TruePositive)

FalsePositive <- round(nrow(moody[moody$Grade=='F' & moody$Seniority!='Freshman', ]) / nrow(moody[moody$Seniority!='Freshman', ]), 2)
cat("The False Positive is equal to:", FalsePositive)

LikelihoodRatio <- round(TruePositive / FalsePositive, 2)
cat("The Likelihood Ratio is equal to:", LikelihoodRatio)

PosteriorOdds <- LikelihoodRatio * PriorOdds
cat("The Posterior Odds are equal to:", PosteriorOdds)

Posterior <- PosteriorOdds / (1 + PosteriorOdds)
Posterior

################################################################################

# Exercise-2
# Compute the odds that a student with ‘A’ grade and score less than 80 is a psychology major

#belief is psychology major
#observation is student has A grade and the score isi less than 80

nfPsy = nrow(moody[moody$Major == 'Psychology', ])
nfPsy

priorPsy = nfPsy / n
priorPsy

priorOddsPsy = round(priorPsy / (1 - priorPsy), 2)
cat("The prior odds are equal to:", priorOddsPsy)

TruePositivePsy = round(nrow(moody[moody$Grade=='A' & moody$Score < 80 & moody$Major=='Psychology', ]) / nrow(moody[moody$Major=='Psychology', ]), 2)
cat("The True Positive is equal to:", TruePositivePsy)

FalsePositivePsy <- round(nrow(moody[moody$Grade=='A' & moody$Score < 80 & moody$Major!='Psychology', ]) / nrow(moody[moody$Major!='Psychology', ]), 2)
cat("The False Positive is equal to:", FalsePositivePsy)

LikelihoodRatioPsy <- round(TruePositivePsy / FalsePositivePsy, 2)
cat("The Likelihood Ratio is equal to:", LikelihoodRatioPsy)

PosteriorOddsPsy <- LikelihoodRatioPsy * priorOddsPsy
cat("The Posterior Odds are equal to:", PosteriorOdds)

PosteriorPsy <- PosteriorOddsPsy / (1 + PosteriorOddsPsy)
PosteriorPsy

################################################################################

# Exercise-3

# Given a contingency table between Seniority and Grade
# The values which label the column represents the observations
# The values which label the row represents the beliefs

t <- table(moody$Seniority, moody$Grade)
cat("Contingency table of Seniority vs Grade:\n")
t



################################################################################

# Exercise-4


t <- table(moody$Grade, moody$Seniority)
cat("Contingency table of Grade vs Seniority:\n")
t


