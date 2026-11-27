# =========================================================
# ROC-based analysis for selecting SVM confidence threshold
# =========================================================

# ---------------------------------------------------------
# INPUT
# ---------------------------------------------------------
# Assume you already have a dataframe containing:
#
# df$confidence_score   -> Diff12 / Prob1
# df$correct_classification -> 1 if prediction correct, 0 if incorrect
#
# Example:
# confidence_score = Diff12 / Prob1
#
# correct_classification:
#   1 = correctly classified sample
#   0 = misclassified sample
# ---------------------------------------------------------

# Example structure:
# df <- data.frame(
#   confidence_score = confidence_scores,
#   correct_classification = correctness_vector
# )

# ---------------------------------------------------------
# ROC analysis
# ---------------------------------------------------------

roc_obj <- roc( response = df$correct_classification, predictor = df$confidence_score)

# AUC
auc_value <- auc(roc_obj)
print(auc_value)

# ---------------------------------------------------------
# Optimal threshold using Youden's index
# ---------------------------------------------------------
best_thresh <- coords(
  roc_obj,
  x = "best",
  best.method = "youden",
  ret = c("threshold", "sensitivity", "specificity")
)

print(best_thresh)


# ---------------------------------------------------------
# Plot ROC curve
# ---------------------------------------------------------

plot(
  roc_obj,
  main = paste0("ROC Curve (AUC = ", round(auc_value, 3), ")")
)
