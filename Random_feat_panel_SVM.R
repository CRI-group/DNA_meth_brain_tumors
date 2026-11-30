
# Random feature panel classification
#
# Description:
# Evaluate SVM classification accuracy using 10 randomly selected
# feature panels, each containing 1,003 features.
#
# Inputs:
# Xtrain : Training data with 32,000 most variable probes
# ytrain : Training sample labels
# Xtest  : Test data with the same 32,000 probes
# ytest  : True test sample labels

library(e1071)

set.seed(123)

# Parameters
nrandom <- 10
nfeat <- 1003

# Available features
all_features <- colnames(Xtrain)

# Store accuracy values
acc <- numeric(nrandom)

for (i in seq_len(nrandom)) {
  
  # Randomly select features
  rand_features <- sample(all_features, nfeat)
  
  Xtrain1 <- Xtrain[, rand_features, drop = FALSE]
  Xtest1 <- Xtest[, rand_features, drop = FALSE]
  
  # Standardize using training data statistics
  trainMean <- apply(Xtrain1, 2, mean)
  trainSd <- apply(Xtrain1, 2, sd)
  
  Xtrain1 <- sweep(sweep(Xtrain1, 2L, trainMean), 2, trainSd, "/")
  Xtest1 <- sweep(sweep(Xtest1, 2L, trainMean), 2, trainSd, "/")
  
  # Train linear SVM
  model1 <- svm(Xtrain1, factor(ytrain), type = "C-classification", kernel = "linear", scale = FALSE,  probability = TRUE)
  
  # Predict test samples
  pred <- as.character(predict(model1, Xtest1))
  
  # Calculate accuracy
  acc[i] <- sum(ytest == pred) / length(ytest)
}
