trainData <- read.csv('MoodyTrain2024.csv')
testData <- read.csv('MoodyTestStudents24.csv')

boxplot(Score~Grade,data=trainData,xlab="Grade",ylab="Score", main="Boxplot of grade vs score")

boxplot(Attendance~Grade, data=trainData[trainData$Major=='CS' , ], xlab='Grade', ylab='Attendace' , main='Attendance vs Grades for CS Major')
boxplot(Row~Grade, data=trainData[trainData$Major=='CS' , ], xlab='Grade', ylab='Row' , main='Row vs Grades for CS Major')
boxplot(Questions~Grade, data=trainData[trainData$Major=='CS' , ], xlab='Grade', ylab='Questions' , main='Questions vs Grades for CS Major')

boxplot(Attendance~Grade, data=trainData[trainData$Major=='Math' , ], xlab='Grade', ylab='Attendace' , main='Attendance vs Grades for Math Major')
boxplot(Row~Grade, data=trainData[trainData$Major=='Math' , ], xlab='Grade', ylab='Row' , main='Row vs Grades for Math Major')
boxplot(Questions~Grade, data=trainData[trainData$Major=='Math' , ], xlab='Grade', ylab='Questions' , main='Questions vs Grades for Math Major')

boxplot(Attendance~Grade, data=trainData[trainData$Major=='Econ' , ], xlab='Grade', ylab='Attendace' , main='Attendance vs Grades for Econ Major')
boxplot(Row~Grade, data=trainData[trainData$Major=='Econ' , ], xlab='Grade', ylab='Row' , main='Row vs Grades for Econ Major')
boxplot(Questions~Grade, data=trainData[trainData$Major=='Econ' , ], xlab='Grade', ylab='Questions' , main='Questions vs Grades for Econ Major')

boxplot(Attendance~Grade, data=trainData[trainData$Major=='Stats' , ], xlab='Grade', ylab='Attendace' , main='Attendance vs Grades for Stats Major')
boxplot(Row~Grade, data=trainData[trainData$Major=='Stats' , ], xlab='Grade', ylab='Row' , main='Row vs Grades for Stats Major')
boxplot(Questions~Grade, data=trainData[trainData$Major=='Stats' , ], xlab='Grade', ylab='Questions' , main='Questions vs Grades for Stats Major')



decision <- rep('F' , nrow(trainData))

decision[trainData$Score>50] <- 'D'
decision[trainData$Score>65] <- 'C'
decision[trainData$Score>79] <- 'B'
decision[trainData$Score>89] <- 'A'

decision[trainData$Score > 86 & trainData$Row <= 4] <- 'A'

decision[trainData$Major=='Econ' & trainData$Score>90] <- 'A'
decision[trainData$Major=='Econ' & trainData$Score<=90] <- 'B'
decision[trainData$Major=='Econ' & trainData$Score<70] <- 'C'
decision[trainData$Major=='Econ' & trainData$Score>50 & trainData$Score<61 & trainData$Attendance<=0.06] <- 'D'
decision[trainData$Major=='Econ' & trainData$Score<50 & (trainData$Attendance<=0.5 | (trainData$Attendance>0.5 & trainData$Questions<5))] <- 'F'

decision[trainData$Major=='Math' & trainData$Score>90] <- 'A'
decision[trainData$Major=='Math' & trainData$Score<=90] <- 'B'
decision[trainData$Major=='Math' & trainData$Score<76] <- 'C'
decision[trainData$Major=='Math' & trainData$Score>47 & trainData$Score<58 & trainData$Questions<=1] <- 'D'
decision[trainData$Major=='Math' & trainData$Score<47 & (trainData$Attendance<=0.5 | (trainData$Attendance>0.5 & trainData$Questions<5))] <- 'F'

decision[trainData$Major=='CS' & trainData$Score>90] <- 'A'
decision[trainData$Major=='CS' & trainData$Score<=90] <- 'B'
decision[trainData$Major=='CS' & trainData$Score<76] <- 'C'
decision[trainData$Major=='CS' & trainData$Score>50 & trainData$Score<61 & trainData$Questions<=1] <- 'D'
decision[trainData$Major=='CS' & trainData$Score<50 & (trainData$Attendance<=0.5 | (trainData$Attendance>0.5 & trainData$Questions<5))] <- 'F'

decision[trainData$Major=='Stats' & trainData$Score>90] <- 'A'
decision[trainData$Major=='Stats' & trainData$Score<=90] <- 'B'
decision[trainData$Major=='Stats' & trainData$Score<76] <- 'C'
decision[trainData$Major=='Stats' & trainData$Score>50 & trainData$Score<61 & trainData$Questions<3] <- 'D'
decision[trainData$Major=='Stats' & trainData$Score<=50 & (trainData$Attendance<=0.5 | (trainData$Attendance>0.5 & trainData$Questions<5))] <- 'F'

acc <- mean(trainData$Grade == decision)



###for test

testDecision <- rep('F' , nrow(testData))

testDecision[testData$Score>50] <- 'D'
testDecision[testData$Score>65] <- 'C'
testDecision[testData$Score>79] <- 'B'
testDecision[testData$Score>89] <- 'A'

testDecision[testData$Score > 86 & testData$Row <= 4] <- 'A'

testDecision[testData$Major=='Econ' & testData$Score>90] <- 'A'
testDecision[testData$Major=='Econ' & testData$Score<=90] <- 'B'
testDecision[testData$Major=='Econ' & testData$Score<70] <- 'C'
testDecision[testData$Major=='Econ' & testData$Score>50 & testData$Score<61 & testData$Attendance<=0.06] <- 'D'
testDecision[testData$Major=='Econ' & testData$Score<50 & (testData$Attendance<=0.5 | (testData$Attendance>0.5 & testData$Questions<5))] <- 'F'

testDecision[testData$Major=='Math' & testData$Score>90] <- 'A'
testDecision[testData$Major=='Math' & testData$Score<=90] <- 'B'
testDecision[testData$Major=='Math' & testData$Score<76] <- 'C'
testDecision[testData$Major=='Math' & testData$Score>47 & testData$Score<58 & testData$Questions<=1] <- 'D'
testDecision[testData$Major=='Math' & testData$Score<47 & (testData$Attendance<=0.5 | (testData$Attendance>0.5 & testData$Questions<5))] <- 'F'

testDecision[testData$Major=='CS' & testData$Score>90] <- 'A'
testDecision[testData$Major=='CS' & testData$Score<=90] <- 'B'
testDecision[testData$Major=='CS' & testData$Score<76] <- 'C'
testDecision[testData$Major=='CS' & testData$Score>50 & testData$Score<61 & testData$Questions<=1] <- 'D'
testDecision[testData$Major=='CS' & testData$Score<50 & (testData$Attendance<=0.5 | (testData$Attendance>0.5 & testData$Questions<5))] <- 'F'

testDecision[testData$Major=='Stats' & testData$Score>90] <- 'A'
testDecision[testData$Major=='Stats' & testData$Score<=90] <- 'B'
testDecision[testData$Major=='Stats' & testData$Score<76] <- 'C'
testDecision[testData$Major=='Stats' & testData$Score>50 & testData$Score<61 & testData$Questions<3] <- 'D'
testDecision[testData$Major=='Stats' & testData$Score<=50 & (testData$Attendance<=0.5 | (testData$Attendance>0.5 & testData$Questions<5))] <- 'F'


submission <- read.csv('submission.csv')
submission$Grade <- testDecision
write.csv(submission, 'submission.csv', row.names=FALSE)
