itu <- read.csv(file.choose(), header=T)
names(itu)
head(itu)
dim(itu)
complete.cases(itu)
mean(complete.cases(itu)) # No missing value, it is equals to 1.
str(itu)
summary(itu)

hist(itu$Age, col = "green")
hist(itu$IntExp, col = "yellow")
hist(itu$IntFreq, col = "red")

#check class of DV
class(itu$ITU)

#change class from integer to factor 
itu$ITU <- as.factor(itu$ITU)
itu$Gender <- as.factor(itu$Gender)
itu$Education <- as.factor(itu$Education)
itu$Income <- as.factor(itu$Income)

#check class again
str(itu)

# remove ID column 
itu$ID <- NULL 

#generate random number (80% of 358 =280)
set.seed(19)
s <- sample(358,280)
s

itu_train <- itu[s,]
itu_train

itu_test <- itu[-s,]

#Validate with Environment
nrow(itu_train)
nrow(itu_test)

install.packages("rpart") #Run only one time
library(rpart)
dtm <- rpart(ITU~., itu_train, method="class")
dtm

#export training dataset
df <- data.frame(itu_train)
df
write.csv(df, "itu_train.csv")

#Decision Tree Model
install.packages("rpart.plot") #Run only one time
library(rpart.plot)
rpart.plot(dtm)
rpart.plot(dtm, type =5, extra =8)

dtm2 <- rpart(ITU~PU+PEOU+IntFreq, itu_train,
              method="class")
dtm2

#Misclassification Table (MT)
p1 <- predict(dtm, itu_test, type="class")
p1
head(p1) #check real data compare with predict data
head(itu)

MT <- table( Actualvalue = itu_test$ITU, p1)
class(MT)
MT

Misclassification <- 1-sum(diag(MT))/sum(MT)
Misclassification 

#export p1
dfp1 <- data.frame(p1, itu_test$ITU)
dfp1
write.csv(dfp1, "p1.csv")

dfp1 <- data.frame(p1, itu_test$ITU, itu_test$PEOU, itu_test$PU)
dfp1
write.csv(dfp1, "p1.csv")








