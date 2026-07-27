
library(rpart)
load("titanic.raw.rdata")
titanic <- titanic.raw

#Build the model
cartTree <- rpart(Survived ~., data = titanic)

library(rpart.plot)
# faclen = 0: 범주형 변수의 이름을 줄이지 않고 전체 표시
# cex = 0.8: 텍스트 크기를 80%로 줄여서 트리의 노드에 표시되는 텍스트가 너무 크지 않게
# extra = 1: 각 노드에 예측된 분류 (class)와 샘플 갯수 표현한다
prp(cartTree, faclen = 0, cex = 0.8, extra = 1)

predictedSurvived <- predict(cartTree, newdata = titanic, type = "class")

actualSurvived <- as.factor(titanic$Survived == "Yes")
confMatrix <- table(predictedSurvived, actualSurvived)

accuracy <- 1- (sum(confMatrix) - sum(diag(confMatrix))) / sum(confMatrix)

################################################################################

library(caret)
library(readr)

setwd("G:/내 드라이브/온라인석사/2025 Spring/IST687")
set.seed(111)

titanic <- read.csv("titanic.csv")

## Randomly sample elements to go into a training data set
trainList <- createDataPartition(y=titanic$Survived, p=.80, list=FALSE)
#Include all of thos elements in the training set
trainSet <- titanic[trainList, ]
#Construct test set from everything that didn't go into the training
testSet <- titanic[-trainList, ]

cartTree <- train(Survived ~., data = trainSet, method = "rpart")
# faclen = 0: 범주형 변수의 이름을 줄이지 않고 전체 표시
# cex = 0.8: 텍스트 크기를 80%로 줄여서 트리의 노드에 표시되는 텍스트가 너무 크지 않게
# extra = 1: 각 노드에 예측된 분류 (class)와 샘플 갯수 표현한다
prp(cartTree$finalModel, faclen=0, cex = 0.8, extra = 1)

predictValues <- predict(cartTree, newdata = testSet, type = "raw")
confusion <- confusionMatrix(predictValues, testSet$Survived)
confusion$overall[1]
cartTree$finalModel

## variable importance
varImp(cartTree)

################################################################################

## Just grab a subset of the data for the demo
library(rpart.plot)
data("GermanCredit")
subCredit <- GermanCredit[, 1:10]
## Makes the sampling predictable
set.seed(111)
## Randomly sample elements to go into a training data set
trainList <- createDataPartition(y=subCredit$Class, p=.80, list=FALSE)
# Create train and test dataset
trainSet <- subCredit[trainList, ]
testSet <- subCredit[-trainList, ]

fit1 <- train(Class ~., data=trainSet, method = "treebag", preProc = c("center", "scale"))
varImp(fit1)
## Interpret Results: Use rpart
cartTree <- rpart(Class ~ Amount + Age + Duration, data = trainSet, method = "class")
prp(cartTree, faclen = 0, cex = 0.8, extra = 1)

predOut <- predict(fit1, newdata=testSet)
confusion <- confusionMatrix(predOut, testSet$Class)
confusion

################################################################################

data("GermanCredit")
subCredit <- GermanCredit[, 1:10]
set.seed(111)
trainList <- createDataPartition(y=subCredit$Class, p=.80, list=FALSE)
trainSet <- subCredit[trainList, ]
testSet <- subCredit[-trainList, ]

fit2 <- train(Class ~., data=trainSet, method="svmRadial", preProc=c("center", "scale"))
predOut <- predict(fit2, newdata=testSet)

confMatrix <- table(predOut, testSet$Class)
prop.table(confMatrix)

errorRate <- (sum(confMatrix) - sum(diag(confMatrix))) / sum(confMatrix)

confusion <- confusionMatrix(predOut, testSet$Class)

