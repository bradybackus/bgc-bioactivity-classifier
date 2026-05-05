library(e1071)
set.seed(3)

mig <- read.csv("FINAL_PROJECT_DATA.csv")
mig2 <- mig[,-1]
mig2 <- na.omit(mig2)

training_sample_size <- floor(0.9*nrow(mig2))
training_indexes <- sample(seq_len(nrow(mig2)), size = training_sample_size, replace = FALSE)

training_data <- mig2[training_indexes, ]
training_data[,1] <- as.factor(training_data[,1])

testing_data <- mig2[-training_indexes, ]
testing_data[,1] <- as.factor(testing_data[,1])

laplace_values <- c(0, 1, 5, 10)
accuracy_results <- numeric(length(laplace_values))

for (i in 1:length(laplace_values)) {
  nb_model <- naiveBayes(is_antibiotic ~ ., 
                         data = training_data, 
                         laplace = laplace_values[i])
  nb_pred <- predict(nb_model, testing_data, type = "class")
  accuracy <- sum(nb_pred == testing_data[,1]) / nrow(testing_data)
  accuracy_results[i] <- accuracy
}

plot(laplace_values, accuracy_results, type = "b", 
     col = "green", 
     xlab = "Laplace Smoothing Value", 
     ylab = "Accuracy", 
     main = "Naive Bayes Accuracy vs. Laplace Parameter")
best_index <- which.max(accuracy_results)
print(paste("Best Laplace Value:", laplace_values[best_index]))
print(paste("Best Accuracy:", round(max(accuracy_results) * 100, 2), "%"))




target_column <- mig2[, 1]
counts <- table(target_column)
percentages <- prop.table(counts) * 100
print(percentages)