library(class)
library(ggplot2)
set.seed(3)

mig <- read.csv("./data/processed_bgc_data.csv")
mig2 <- mig[,-1]
mig2 <- na.omit(mig2)
#Removes the first column since its just the bgc label
antibiotics <- subset(mig2, target == "Antibiotic")
rest_of_data <- subset(mig2, target != "Antibiotic")



training_sample_size <- floor(0.9*nrow(mig2))
training_indexes <- sample(seq_len(nrow(mig2)), size = training_sample_size, replace = FALSE)

train_input <- mig2[training_indexes, -1]
train_labels <- mig2[training_indexes, 1]

test_input <- mig2[-training_indexes, -1]
test_labels <- mig2[-training_indexes, 1]

train_labels <- as.factor(train_labels)
test_labels <- as.factor(test_labels)

k_values <- 1:20
accuracy_results <- numeric(length(k_values))

for (i in k_values) {
  knn_pred <- knn(train = train_input, test = test_input, cl = train_labels, k = i)
  accuracy <- sum(knn_pred == test_labels) / length(test_labels)
  accuracy_results[i] <- accuracy
}

plot(k_values, accuracy_results, type = "b", 
     col = "darkolivegreen", 
     xlab = "Number of Neighbors (K)", 
     ylab = "Accuracy", 
     main = "KNN Accuracy vs. K Value")

best_k <- k_values[which.max(accuracy_results)]
best_accuracy <- max(accuracy_results)

print(paste("Best K:", best_k))
print(paste("Best Accuracy:", round(best_accuracy, 4)))

final_knn_pred <- knn(train = train_input, 
                      test = test_input, 
                      cl = train_labels, 
                      k = best_k)
conf_matrix <- table(Predicted = final_knn_pred, Actual = test_labels)
print(conf_matrix)
library(caret) 
print(confusionMatrix(final_knn_pred, test_labels))