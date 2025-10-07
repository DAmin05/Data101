moody <- read.csv('https://raw.githubusercontent.com/dev7796/data101_tutorial/main/files/dataset/moody2022.csv')

grade <- table(moody$Major , moody$GPA)
print(grade)

#Low_Score
moody$LowScore <- 'LowScore'
colnames(moody)

moody[moody$Grade=='A' & moody$Score>min(moody[moody$Grade=='A' , ]$Score) & moody$Score<mean(moody[moody$Grade=='A', ]$Score) , ]$LowScore <- 'True'
moody[moody$Grade=='A' & moody$Score>=mean(moody[moody$Grade=='A', ]$Score), ]$LowScore <- 'False'
moody[moody$Grade=='B' & moody$Score>min(moody[moody$Grade=='B' , ]$Score) & moody$Score<mean(moody[moody$Grade=='A', ]$Score) , ]$LowScore <- 'True'
moody[moody$Grade=='B' & moody$Score>=mean(moody[moody$Grade=='B', ]$Score), ]$LowScore <- 'False'
moody[moody$Grade=='C' & moody$Score>min(moody[moody$Grade=='C' , ]$Score) & moody$Score<mean(moody[moody$Grade=='A', ]$Score) , ]$LowScore <- 'True'
moody[moody$Grade=='C' & moody$Score>=mean(moody[moody$Grade=='C', ]$Score), ]$LowScore <- 'False'
moody[moody$Grade=='D' & moody$Score>min(moody[moody$Grade=='D' , ]$Score) & moody$Score<mean(moody[moody$Grade=='A', ]$Score) , ]$LowScore <- 'True'
moody[moody$Grade=='D' & moody$Score>=mean(moody[moody$Grade=='D', ]$Score), ]$LowScore <- 'False'
moody[moody$Grade=='F' & moody$Score>min(moody[moody$Grade=='F' , ]$Score) & moody$Score<mean(moody[moody$Grade=='A', ]$Score) , ]$LowScore <- 'True'
moody[moody$Grade=='F' & moody$Score>=mean(moody[moody$Grade=='F', ]$Score), ]$LowScore <- 'False'
moody


#newGrades
moody[moody$Major == 'CS']$newGrade <- 'newGrade'
