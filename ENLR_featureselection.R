# R script of 10 runs of 10 folds CV feature selection using elastic-net logistic regression (ENLR) 
# Author: Elaheh Moradi, University of Eastern Finland, Kuopio ,Finland (elaheh.moradi@uef.fi)
#last updated 24.03.2024
#
# Requirements:
# R version 4.1.1 or later
#install.packages("glmnet")

#
# Usage: 
# Set working directory to directory containing R script
# source('ENLR_featureselection.R')

#Input of this function is the coefficients list derived from 10 runs of 10 folds CV of ENLR
#For getting Coefficient list ELNRfeatselection_SVMclassification.R can be used, e.g.,
# source("ELNRfeatselection_SVMclassification.R")
# allcoeffs_10runs= list()
# for ( i in 1:10){
#   res= ELNRfeatselection_SVMclassification(Xdata, label, 0.001, 10, i)
#   coefs= res$coeffs
#   allcoeffs_10runs[[i]]= coefs
#   
# }

#Parameters: 
#allcoeffs_10runs: A list of coefficient lists derived by 10 runs of ENLR feature selection

#Returned values:
#selfeat1: selected featurs based on average coefficient value across all the models 
#selfeat2: selected features based on based nbest features per class
#selfeat_all: combination of selfeat1 and selfeat2
###########################
ENLR_featureselection= function(allcoeffs_10runs, mean_val, nbest){
  
  library(glmnet)
  coeff_list<- list()
  for ( i in 1:10){
    allcoeffs_10CV= allcoeffs_10runs[[i]]
    for ( j in 1:10){
      tmp= allcoeffs_10CV[[j]]
      
      for ( k in 1:length(tmp)){
        tmp2<- as.vector(tmp[[k]])
        names(tmp2)<- rownames(tmp[[k]])
        tmp2<- tmp2[-1]
        if(j == 1 & i==1){
          coeff_list[[k]]<- tmp2
        }
        else{
          mat<- cbind(coeff_list[[k]], tmp2)
          coeff_list[[k]]<- mat
        }
        
      }
    }
    
  }
  classes<-names(tmp)
  names(coeff_list)= classes
  
  #Feature selection based on average coefficient value across the 100 models 
  all_mat<- vector()
  for ( k in 1: length(coeff_list)){
    mat<- coeff_list[[k]]
    all_mat<- cbind(all_mat, rowMeans(mat))
  }
  colnames(all_mat)<- classes
  kk<- rowMeans(abs(all_mat))
  selfeat1= names(which(kk > mean_val))
  
  #Feature selection based nbest features per class
  sel_coeffs<-vector()
  for( i in 1:length(coeff_list)){
    kk<- as.matrix(coeff_list[[i]])
    mm<-rowMeans(kk)
    sm<-sort(abs(mm), decreasing = T, index.return = T)
    nz<-length(which(sm$x> 0))
    if(nz>nbest){
      sel_coeffs<- c(sel_coeffs, rownames(kk)[sm$ix[1:nbest]])
    }
    else{
      sel_coeffs<- c(sel_coeffs, rownames(kk)[sm$ix[1:nz]])
    }
  }
  
  selfeat2<- unique(sel_coeffs)
  
  selfeat_all= unique(c(selfeat1,selfeat2))
  results= list(selfeat1= selfeat1, selfeat2= selfeat2,selfeat_all= selfeat_all)
  return(results)
}