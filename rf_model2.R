migfile2 <- read.csv("TRUE_NON_BINARY_CAT_DATA.csv")
migData2 <- migfile2[,-1]
y3 <- migData2[,1]
x3 <- migData2[,-1]


library (caret)
library (ggplot2)
library (ggfortify)
library( randomForest)
library(pROC)

#Creating the working data frame
mig_rfData2 = data.frame(Target=y3, Feature= x3)
mig_rfData2$Target <- as.factor(y3)
mig_rfData2 <- na.omit(mig_rfData2)

#Creating Testing and training
set.seed(3)
train_partition2 <- createDataPartition(y = mig_rfData2$Target, p = 0.9, list = FALSE)
rf_training2 <- mig_rfData2[train_partition2, ]
rf_testing2 <- mig_rfData2[-train_partition2, ]

#Testing rf with default parameters (no weights, default mtry and ntrees)
set.seed(3)
rf_default2 <- randomForest(Target ~ ., data = rf_training2, importance = F)
#Note: I ran without importance because it reduces run time by a bit

#Accuracy Check:
sum(predict(rf_default2,rf_testing2) == rf_testing2$Target) /nrow(rf_testing2) #57.68% accurate

#Creating weights
class_counts3 <- table(mig_rfData2$Target)
total_samples3 <- sum(class_counts3)
num_classes3 <- length(class_counts3)
class_weights3 <- total_samples3 / (num_classes3 * class_counts3)
set.seed(3)
rfweights2 <-randomForest(Target ~ ., data = rf_training2, importance = F, 
                         classwt=class_weights3)
#Accuracy:
set.seed(3)
sum(predict(rfweights2,rf_testing2) == rf_testing2$Target) /nrow(rf_testing2) #42.32% accurate

#Mtry tuning
set.seed(3)
tuneRF(x=rf_training2[,-1],y=rf_training2[,1],mtryStart=63, ntreeTry=500, stepFactor= 1.2, improve=0.01)
#No improvement down to 53 or up to 75

#ntree
set.seed(3)
trees_1500<-randomForest(Target ~ ., data = rf_training2, ntree= 1500, importance = F)
plot(trees_1500) #some fluctuate a lot with n trees
which.min(trees_1500$err.rate[ , "OOB"]) #763 has min error

#testing models:
set.seed(3)
trees_763<-randomForest(Target ~ ., data = rf_training2, ntree= 763, importance = F)
trees_1250<-randomForest(Target ~ ., data = rf_training2, ntree= 1250, importance = F)

#comparing accuracy:
set.seed(3)
sum(predict(trees_763,rf_testing2) == rf_testing2$Target) /nrow(rf_testing2)#56.85%
sum(predict(trees_1250,rf_testing2) == rf_testing2$Target) /nrow(rf_testing2)#57.67%
sum(predict(trees_1500,rf_testing2) == rf_testing2$Target) /nrow(rf_testing2)#58.51%

#ROC Curve
set.seed(3)
roc_curves_list <- list()
for (class in levels(mig_rfData2$Target)) {
  bin_labs <- as.numeric(rf_testing2$Target == class)
  if (length(unique(bin_labs)) < 2){next} #had to be placed because test set had no pigments
  roc_cur <- roc(bin_labs, predict(trees_1500,rf_testing2, type="prob")[, class])
  roc_curves_list[[class]] <- roc_cur
}

plot(roc_curves_list[[1]], col = "red",print.auc=TRUE,print.auc.y=0.5,print.auc.cex=.5)
plot(roc_curves_list[[2]], col = "blue",lwd=2, add=TRUE, print.auc=TRUE,print.auc.y=0.4,print.auc.cex=.5)
plot(roc_curves_list[[3]], col = "green",lwd=2, add=TRUE, print.auc=TRUE,print.auc.y=0.3,print.auc.cex=.5)
plot(roc_curves_list[[4]], col = "purple",lwd=2, add=TRUE, print.auc=TRUE,print.auc.y=0.2,print.auc.cex=.5)
plot(roc_curves_list[[5]], col = "orange",lwd=2, add=TRUE, print.auc=TRUE,print.auc.y=0.1,print.auc.cex=.5)
plot(roc_curves_list[[6]], col = "pink",lwd=2, add=TRUE, print.auc=TRUE,print.auc.y=0.0,print.auc.cex=.5)
plot(roc_curves_list[[7]], col = "black",lwd=2, add=TRUE, print.auc=TRUE,print.auc.y=0.0,print.auc.x=.75,print.auc.cex=.5)

legend("bottomright", legend = names(roc_curves_list), col = c("red", "blue", "green","purple","orange","pink","black"), 
       lwd = 2,cex=.5)

