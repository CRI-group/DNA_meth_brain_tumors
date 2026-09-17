knn_reference_impute <- function(reference,
                                 test,
                                 k = 7) {
  stopifnot(is.matrix(reference))
  stopifnot(is.matrix(test))
  
  if (!identical(rownames(reference), rownames(test))) {
    stop("Row names of reference and test matrices must match.")
  }
  
  if (anyNA(reference)) {
    stop("Reference matrix must not contain missing values.")
  }
  
  imputed <- test
  
  n_test <- ncol(test)
  n_ref  <- ncol(reference)
  
  for (i in seq_len(n_test)) {
    
    x <- test[, i]
    
    observed <- !is.na(x)
    
    if (sum(observed) == 0)
      next
    
    x_obs <- x[observed]
    
    corrs <- numeric(n_ref)
    
    for (j in seq_len(n_ref)) {
      
      corrs[j] <- suppressWarnings(
        cor(
          x_obs,
          reference[observed, j],
          method = "pearson"
        )
      )
      
    }
    
    corrs[is.na(corrs)] <- 0
    
    nn <- order(corrs, decreasing = TRUE)[seq_len(min(k, n_ref))]
    
    missing <- which(is.na(x))
    
    if (length(missing) > 0) {
      
      imputed[missing, i] <-
        apply(reference[missing, nn, drop = FALSE],
              1,
              median)
      
    }
    
  }
  
  imputed
  
}