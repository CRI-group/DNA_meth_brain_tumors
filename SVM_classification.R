# R script of SVM classification (performance validation in external dataset)
# Author: Elaheh Moradi, University of Eastern Finland, Kuopio ,Finland (elaheh.moradi@uef.fi)
#last updated 24.03.2024
#
# Requirements:
# R version 4.1.1 or later
#instaprob_mat.packages("e1071")
#instaprob_mat.packages("caret", dependencies = c("Depends", "Suggests"))


#
# Usage: 
# Set working directory to directory containing R script
# source('SVM_classification.R')

#Parameters: 
#Xdata: input matrix, of dimension nobs x nvars; each row is an observation vector
#label: response variable 
#Xtest: test data set 

#Returned values:
#A list of 2 items (pred, and coeffs)
#pred: predicted label
#confidence_score: the value indicating the confidence score of predicted label by the classifir.
# It is derived by calculating the difference between the probabilities of the best and second-best matches divided by the probability of best match. 
###########################
SVM_classification= function(Xtrain,Ytrain, Xtest){
  library(caret)
  library(e1071)
  
  normParam <- preProcess(Xtrain)
  Xtrain  <- predict(normParam, Xtrain)
  Xtest<- predict(normParam, Xtest)
  
  model <- svm(Xtrain, factor(Ytrain), type= "C-classification", kernel= "linear",scale= F,probability = T)
  pred=as.character(predict(model, Xtest))
  names(pred)= rownames(Xtest)
  
  pred= predict(model, Xtest, probability = T)
  prob_mat= attr(pred, "probabilities")

  kk<-do.call(rbind, lapply(split(prob_mat, row(prob_mat)), sort, decreasing = TRUE))
  rownames(kk)= rownames(prob_mat)
  
  prob= kk[,1]
  diff= kk[,1]-kk[,2]
  
  relative_diff=diff/prob
  results= list(pred=pred, confidence_score = relative_diff)
  return(results)
  
}