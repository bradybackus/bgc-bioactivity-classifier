mig <- read.csv("FINAL_PROJECT_DATA.csv")
mig2 <- mig[,-1]
y <- mig2[,1]
x <- mig2[,-1]


set.seed(3)
library (caret)
library (ggplot2)
library (ggfortify)
library( randomForest)

#Cleaning/organizing the data
mig_df <- data.frame(Target=y, Feature= x)
mig_df$Target <- as.factor(y)
mig_df2 <- na.omit(mig_df)

#Creating training/test sets
set.seed(3)
inTrain <- createDataPartition(y = mig_df2$Target, p = 0.9, list = FALSE)
training <- mig_df2[inTrain, ]
testing <- mig_df2[-inTrain, ]
str(training)
str(testing)

#Original default model:
set.seed(3)
rf1 = randomForest(Target ~ ., data = training, importance = T)



  #accuracy
set.seed(3)
rf_predict <- predict(rf1, testing)
sum (rf_predict == testing$Target) /nrow(testing)#74.59%


#Testing weighted vs default
class_counts <- table(mig_df2$Target)
total_samples <- sum(class_counts)
num_classes <- length(class_counts)
class_weights <- total_samples / (num_classes * class_counts)
rf3 <-randomForest(Target ~ ., data = training, mtry=120, ntree=200, importance = T, 
                   classwt=class_weights)
  #accuracy
sum (predict(rf3, testing) == testing$Target) /nrow(testing) #75.82% with weights



#Finding the optimal mtry value by comparing the OOB Error
tuneRF(x=training[,-1],y=training[,1],ntreeTry=500, improve=0.01)
# mtry tuning is computationally intensive. 
# Reducing ntreeTry to 50 to maintain efficiency.

#I'm trying to get it to search more mtry values:
#I'm decreasing the number of trees so this doesn't take a diabolical amount of time
#The OOB error with 500 trees was very similar to OOB error with 50 trees I ran initially
#starting low with mtry and a smaller step factor to try to test more values.
tuneRF(x=training[,-1],y=training[,1],mtryStart=5, stepFactor= 1.5, ntreeTry=50, improve=0.01)
#stopped at 33 (.262)
#Even smaller step factor 
tuneRF(x=training[,-1],y=training[,1],mtryStart=5, stepFactor= 1.2, ntreeTry=50, improve=0.01)
#stops if too small bc from 6 -> 7 there is no improvement
#again using the default start but small increment
tuneRF(x=training[,-1],y=training[,1], stepFactor= 1.05, ntreeTry=50, improve=0.01)
#63 had lowest at .257
tuneRF(x=training[,-1],y=training[,1], stepFactor= 1.03, ntreeTry=50, improve=0.01)
#62 has lowest at .265
#Final attempt looking from the high end:
tuneRF(x=training[,-1],y=training[,1], mtryStart=126, stepFactor= 1.03, ntreeTry=50, improve=0.01)
#120 is the lowest with .2619 OOB

#Comparing Different models:

#mtry
rf_mtry33 <-randomForest(Target ~ ., data = training, mtry= 33, importance = T)
rf_mtry62 <-randomForest(Target ~ ., data = training, mtry= 63, importance = T)
rf_mtry120 <-randomForest(Target ~ ., data = training, mtry= 120, importance = T)

plot(rf_mtry33)
plot(rf_mtry62)
plot(rf_mtry120)

ROC_mtry33 <-roc(testing$Target, (predict(rf_mtry33,testing, type="prob")[,"1"]))
ROC_mtry62 <-roc(testing$Target, (predict(rf_mtry62,testing, type="prob")[,"1"]))
ROC_mtry120 <-roc(testing$Target, (predict(rf_mtry120,testing, type="prob")[,"1"]))


plot(ROC_mtry33, col="red", lwd=2,print.auc=TRUE)
plot(ROC_mtry62, col="blue", lwd=2, add=TRUE, print.auc=TRUE,print.auc.y=0.4)
plot(ROC_mtry120, col="green", lwd=2, add=TRUE, print.auc=TRUE,print.auc.y=0.3)
#Very similar

#Testing nTree:
rf_nt200 <-randomForest(Target ~ ., data = training,ntree=200, importance = T)
rf_nt500 <-randomForest(Target ~ ., data = training,ntree=500, importance = T)
rf_nt1000 <-randomForest(Target ~ ., data = training,ntree=1000, importance = T)

ROC_nt200 <-roc(testing$Target, (predict(rf_nt200,testing, type="prob")[,"1"]))
ROC_nt500 <-roc(testing$Target, (predict(rf_nt500,testing, type="prob")[,"1"]))
ROC_nt1000 <-roc(testing$Target, (predict(rf_nt1000,testing, type="prob")[,"1"]))

plot(ROC_nt200, col="red", lwd=2,print.auc=TRUE)
plot(ROC_nt500, col="blue", lwd=2, add=TRUE, print.auc=TRUE,print.auc.y=0.4)
plot(ROC_nt1000, col="green", lwd=2, add=TRUE, print.auc=TRUE,print.auc.y=0.3)
#Very very similar

#Final model comparisons:
rf2 <-randomForest(Target ~ ., data = training,mtry=120, ntree=200, importance = T)
sum (predict(rf2,testing) == testing$Target) /nrow(testing) #75.82% accurate
sum (predict(rf_mtry120,testing) == testing$Target) /nrow(testing) #75.40% accurate
sum (predict(rf_mtry33,testing) == testing$Target) /nrow(testing) #72.95% accurate

#Note: these models took so long to run, I just used mtry120 and mtry33 models
#I already ran instead of re-running them with 200 trees each.


#rf3 with weights: adding weights to rf2 to see if it improves
class_counts <- table(mig_df2$Target)
total_samples <- sum(class_counts)
num_classes <- length(class_counts)
class_weights <- total_samples / (num_classes * class_counts)
rf3 <-randomForest(Target ~ ., data = training, mtry=120, ntree=200, importance = T, 
                   classwt=class_weights)
  #accuracy
sum (predict(rf3, testing) == testing$Target) /nrow(testing) #75.82% with weights


#Comparing with base model:
ROC_rf1 <-roc(testing$Target, (predict(rf1,testing, type="prob")[,"1"]))
ROC_rf2 <-roc(testing$Target, (predict(rf2,testing, type="prob")[,"1"]))
ROC_rf3 <-roc(testing$Target, (predict(rf3,testing, type="prob")[,"1"]))

plot(ROC_rf1, col="red", lwd=2,print.auc=TRUE)
plot(ROC_rf2, col="blue", lwd=2, add=TRUE, print.auc=TRUE,print.auc.y=0.4)
plot(ROC_rf3, col="green", lwd=2, add=TRUE, print.auc=TRUE,print.auc.y=0.3)
legend("bottomright",
       legend = c("Default", "Modified", "Weighted Modified"),
       col = c("red", "blue", "green"),
       lwd = 1,
       bty="n",
       cex= .5)