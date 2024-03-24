# R script of cross-validated feature selection using elastic-net logistic regression (ENLR) and support vector classification (SVM)
# Author: Elaheh Moradi, University of Eastern Finland, Kuopio ,Finland (elaheh.moradi@uef.fi)
#last updated 24.03.2024
#
# Requirements:
# R version 4.1.1 or later
#install.packages("glmnet")
#install.packages("e1071")
#install.packages("caret", dependencies = c("Depends", "Suggests"))

#
# Usage: 
# Set working directory to directory containing R script
# source('ELNRfeatselection_SVMclassification.R')

#Parameters: 
#Xdata: input matrix, of dimension nobs x nvars; each row is an observation vector
#label: response variable 
#m: the selected cutoff value for feature selection based on average coefficient value derived by ENLR
#nbest: the number of features to be selected per class
#seed: seed number for reproducing the results

#Returned values:
#A list of 2 items (pred, and coeffs)
#pred: predicted label
#coeffs: a list of ENLR coefficients derived from K fold experiments
###########################
ELNRfeatselection_SVMclassification= function(Xdata, label,  mean_val, nbest,seed){
  library(glmnet)
  library(caret)
  library(e1071)
  set.seed(seed)
  folds<- createFolds(label, k = 10, list = TRUE, returnTrain = FALSE)
  allAct<- vector()
  allPred= vector()
  subjects_id= vector()
  coeffs=list()
  for (i in 1:length(folds)){
    print(i)
    ind<- folds[[i]]
    Xtrain= Xdata[-ind,]
    Ytrain=label[-ind]
    Xtest= Xdata[ind,]
    Ytest= label[ind]
    subjects_id= c(subjects_id, rownames(Xtest))
    normParam <- preProcess(Xtrain)
    Xtrain  <- predict(normParam, Xtrain)
    Xtest<- predict(normParam, Xtest)
    
    cvob=cv.glmnet(Xtrain, Ytrain, family="multinomial",type.measure="class", alpha= 0.5, standardize= FALSE)
    
    tmp <- coef(cvob, s = "lambda.min")
    coeffs[[i]]= tmp
    all_coeff<- vector()
    for ( k in 1:length(tmp)){
      tmp2<- as.vector(tmp[[k]])
      all_coeff<- cbind(all_coeff, tmp2)
    }
    rownames(all_coeff)<- rownames(tmp[[1]])
    #removing intercept
    all_coeff<- all_coeff[-1,]
    mcoeff<- rowMeans(abs(all_coeff))
    ind1<-which(mcoeff>mean_val)
    sel_feat1<- names(ind1)
    
    sel_coeffs<-vector()
    for( k in 1:dim(all_coeff)[2]){
      
      sm<-sort(abs(all_coeff[,k]), decreasing = T, index.return = T)
      nz<-length(which(sm$x> 0))
      if(nz>nbest){
        sel_coeffs<- c(sel_coeffs, rownames(all_coeff)[sm$ix[1:nbest]])
      }
      else{
        sel_coeffs<- c(sel_coeffs, rownames(all_coeff)[sm$ix[1:nz]])
      }
    }
    
    sel_feat2<- unique(sel_coeffs)
    sel_feat12<- unique(c(sel_feat2, sel_feat1))
    
    
    Xtrain<- Xtrain[,sel_feat12]
    Xtest<- Xtest[,sel_feat12]
    
    model <- svm(Xtrain, factor(Ytrain), type= "C-classification", kernel= "linear", scale= F,probability = T) 
    ypred<-as.character(predict(model, Xtest))
    
    allAct= c(allAct, Ytest)
    allPred= c(allPred,ypred)
    
    
  }
  
  ii= match(rownames(Xdata), subjects_id)
  allPred= allPred[ii]
  allAct= allAct[ii]
  results= list(pred=allPred,  coeffs=coeffs)
  return(results)
}