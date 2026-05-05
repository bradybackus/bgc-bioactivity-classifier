migfile <- read.csv("MAYBEFINAL.csv")
migData <- migfile[,-1]
y2 <- migData[,1]
x2 <- migData[,-1]


set.seed(3)

library (caret)
library (ggplot2)
library (ggfortify)
library( randomForest)
library(pROC)

#working dataframe
mig_rfData = data.frame(Target=y2, Feature= x2)
mig_rfData$Target <- as.factor(y2)
mig_rfData <- na.omit(mig_rfData)

set.seed(3)
#training and testing
train_partition <- createDataPartition(y = mig_rfData$Target, p = 0.9, list = FALSE)
rf_training <- mig_rfData[train_partition, ]
rf_testing <- mig_rfData[-train_partition, ]

#random forest with default parameters
set.seed(3)
rf_default <- randomForest(Target ~ ., data = rf_training, importance = T)

#Testing accuracy
  #of default w/ importance
default_predict <- predict(rf_default, rf_testing,type="class")
sum (default_predict == rf_testing$Target) /nrow(rf_testing) #59.09%

#with weights:
class_counts2 <- table(mig_rfData$Target)
total_samples2 <- sum(class_counts2)
num_classes2 <- length(class_counts2)
class_weights2 <- total_samples2 / (num_classes2 * class_counts2)
set.seed(3)
rfweights <-randomForest(Target ~ ., data = rf_training, importance = T, 
                   classwt=class_weights2)
  #Another method:
class_counts2 <- table(mig_rfData$Target)
class_weights2 <- 1 / class_counts2
  #Yields the same accuracy

#accuracy check
set.seed(3)
rfweights_predict <- predict(rfweights, rf_testing,type="class")
sum (rfweights_predict == rf_testing$Target) /nrow(rf_testing) #56.49%, made it worse


#tune grid should work now the model running isn't as long
control <- trainControl(method="cv", number=10)
tuneGrid <- expand.grid(.mtry=c(1:sqrt(ncol(rf_training)-1)))
set.seed(3)
rfTuned <- train(Target~., data=rf_training, method="rf", trControl=control, tuneGrid=tuneGrid)
rfTuned #mtry of 8 had most at 55.77% accuracy, mtry of 10 had 55.71%

#ntree testing
set.seed(3)
rf_treetesting <-randomForest(Target ~ ., data = rf_training, ntree= 2000, importance = F)

#Comparing with graph
plot(rf_treetesting)
legend("topright", 
       legend = colnames(rf_treetesting$err.rate),
       col = 1:ncol(rf_treetesting$err.rate),
       lty = 1,
       cex = .6,
       bty = "n")
#Seems to stabilize around 1000 for most
which.min(rf_treetesting$err.rate[ , "OOB"])
#number of trees with the lowest OOB is 100 (theres a small spike downwards)

#Testing different tree values:
set.seed(3)
rf_100 <-randomForest(Target ~ ., data = rf_training, ntree= 100, importance = F)
set.seed(3)
rf_1000 <-randomForest(Target ~ ., data = rf_training, ntree= 1000, importance = F)
set.seed(3)
rf_1500 <-randomForest(Target ~ ., data = rf_training, ntree= 1500, importance = F)

set.seed(3)
sum(predict(rf_100,rf_testing) == rf_testing$Target) /nrow(rf_testing) #58.44
set.seed(3)
sum(predict(rf_1000,rf_testing) == rf_testing$Target) /nrow(rf_testing) #59.74
set.seed(3)
sum(predict(rf_1500,rf_testing) == rf_testing$Target) /nrow(rf_testing) #59.09
set.seed(3)
sum(predict(rf_treetesting,rf_testing) == rf_testing$Target) /nrow(rf_testing) #58.44
set.seed(3)
sum(predict(rf_default,rf_testing) == rf_testing$Target) /nrow(rf_testing) #59.09

#Trying to optimize:
set.seed(3)
rf_opt1 <- randomForest(Target ~ ., data = rf_training,mtry=8, ntree= 1000, importance = F)
set.seed(3)
rf_opt2 <- randomForest(Target ~ ., data = rf_training,mtry=10, ntree= 1000, importance = F)
set.seed(3)
rf_opt3 <- randomForest(Target ~ ., data = rf_training,mtry=8, ntree= 1500, importance = F)

set.seed(3)
sum(predict(rf_opt1,rf_testing) == rf_testing$Target) /nrow(rf_testing) #61.04
sum(predict(rf_opt2,rf_testing) == rf_testing$Target) /nrow(rf_testing) #59.74
sum(predict(rf_opt3,rf_testing) == rf_testing$Target) /nrow(rf_testing) #61.04

#Same accuracy but better at different things
rf_opt1 #Lower OOB error by .22%
rf_opt3

set.seed(3)
rf_opt4 <- randomForest(Target ~ ., data = rf_training,mtry=8, ntree= 1000, classwt=class_weights2,
                                   importance = F)
sum(predict(rf_opt4,rf_testing) == rf_testing$Target) /nrow(rf_testing) #55.84


#Creating plots
set.seed(3)
#opt1 had higher auc values for all categories
roc_curves <- list()
for (class in levels(mig_rfData$Target)) {
  bin_lab <- as.numeric(rf_testing$Target == class)
  roc_curve <- roc(bin_lab, predict(rf_opt1,rf_testing, type="prob")[, class])
  roc_curves[[class]] <- roc_curve
}

plot(roc_curves[[1]], col = "red",print.auc=TRUE,print.auc.y=0.5,print.auc.cex=.5)
plot(roc_curves[[2]], col = "blue",lwd=2, add=TRUE, print.auc=TRUE,print.auc.y=0.4,print.auc.cex=.5)
plot(roc_curves[[3]], col = "green",lwd=2, add=TRUE, print.auc=TRUE,print.auc.y=0.3,print.auc.cex=.5)
plot(roc_curves[[4]], col = "purple",lwd=2, add=TRUE, print.auc=TRUE,print.auc.y=0.2,print.auc.cex=.5)
plot(roc_curves[[5]], col = "orange",lwd=2, add=TRUE, print.auc=TRUE,print.auc.y=0.1,print.auc.cex=.5)
legend("bottomright", legend = levels(mig_rfData$Target), col = c("red", "blue", "green","purple","orange"), 
       lwd = 2,cex=.5)
