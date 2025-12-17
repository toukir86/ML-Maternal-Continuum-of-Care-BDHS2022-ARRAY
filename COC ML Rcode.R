
setwd("C:\\Users\\syed.noor\\OneDrive\\ICDDR,B\\BDHS\\COC")

library(haven)
library(foreign)
require(survey)


data <- read.dta("D:\\New folder\\COC_Data2.dta")

data2 <- read_dta("COC_Data.dta")

for (v in names(data2)) {
  attr(data2[[v]], "label") <- NULL
}

design1 <- svydesign(id=data$v021, strata=data$v022, weights=data$wt,data=data)


##Outcome
table(data$coc)

round(svytable(~coc,design=design1))
prop.table(svytable(~coc,design=design1))*100




# Load libraries
library(smotefamily)    # For SMOTE
library(Boruta)   # For feature selection
library(dplyr)    # For data manipulation


# Ensure outcome is a factor
data2$coc <- as.factor(data2$coc)

# Select relevant variables
predictors <- c("wo_age", "hus_age", "wo_edu", "hus_edu", "wo_ocu", "hus_ocu",
                "religion", "wealth_index", "media", "birth_order", "intended_pregnancy",
                "level_women_involvement", "prev_pl", "distance_facility", "area", "division")

# Subset data for SMOTE
data_smote <- data2[, c("coc", predictors)]

library(dplyr)
library(purrr)



data_smote <- data_smote %>% mutate(across(everything(), mode_impute))



# SMOTE requires the minority class to be the positive outcome ("1")
table(data_smote$coc)  # Check class distribution

# Apply SMOTE (change perc.over/perc.under as needed)
# Apply SMOTE (set K = 5 as default, adjust dup_size if you want more/less oversampling)
set.seed(123)
data_smote<- na.omit(data_smote)
smote_out <- SMOTE(X=data_smote[,-1], target =  data_smote[,1], K = 5, dup_size = 0)  # dup_size = 0 means balance the classes

# The output is a list with $data containing the new dataset
data_smote <- smote_out$data

# The last column is the new class label (named "class")



# Check new class distribution
table(data_smote$class)

colnames(data_smote)[ncol(data_smote)] <- "coc"

table(data_smote$coc)

##############boruta###########

# Ensure outcome is a factor
data_smote$coc <- as.factor(data_smote$coc)

# List of predictor variables (update as needed)
predictors <- c("wo_age", "hus_age", "wo_edu", "hus_edu", "wo_ocu", "hus_ocu",
                "religion", "wealth_index", "media", "birth_order", "intended_pregnancy",
                "level_women_involvement", "prev_pl", "distance_facility", "area", "division")

# Subset data for Boruta
data_boruta <- data_smote[, c("coc", predictors)]

set.seed(123)  # For reproducibility

# Run Boruta
boruta_result <- Boruta(coc ~ ., data = data_boruta, doTrace = 2)

# View the results
#print(boruta_result)
#pdf("boruta_result.pdf", width = 10, height = 6) # Adjust width and height as needed
plot(boruta_result, las = 2, cex.axis = 0.7)
#dev.off()


# Get confirmed important variables
confirmed_vars <- getSelectedAttributes(boruta_result, withTentative = FALSE)
print(confirmed_vars)

names(data_smote)[names(data_smote) == "decision_autonomy"] <- "level_women_involvement"


########Modelling#######


# Required packages
#install.packages(c("caret", "randomForest", "e1071", "xgboost", "lightgbm", "nnet", "class", "MLmetrics"))
library(caret)
library(randomForest)
library(e1071)
library(xgboost)
library(lightgbm)
library(nnet)
library(class)
library(MLmetrics)
library(pROC)


set.seed(123)
# Stratified split
trainIndex <- createDataPartition(data_smote$coc, p = 0.8, list = FALSE)
trainData <- data_smote[trainIndex, ]
testData  <- data_smote[-trainIndex, ]

# For binary outcome with levels "0" and "1"
levels(trainData$coc) <- c("No", "Yes")
levels(testData$coc)  <- c("No", "Yes")


# Training control (5-fold CV, ROC/AUC as metric)
ctrl <- trainControl(
  method = "cv", number = 5, 
  summaryFunction = twoClassSummary, 
  classProbs = TRUE, 
  savePredictions = "final"
)

# Random Forest
rf_grid <- expand.grid(mtry = c(2, 4, 6, 8,10))
rf_model <- train(
  coc ~ ., data = trainData, method = "rf",
  trControl = ctrl, tuneGrid = rf_grid, metric = "ROC"
)




# Decision Tree
dt_grid <- expand.grid(cp = seq(0.01, 0.5, by = 0.01))
dt_model <- train(
  coc ~ ., data = trainData, method = "rpart",
  trControl = ctrl, tuneGrid = dt_grid, metric = "ROC"
)

# Logistic Regression
logit_model <- train(
  coc ~ ., data = trainData, method = "glm",
  family = "binomial", trControl = ctrl, metric = "ROC"
)




# K-Nearest Neighbors
knn_grid <- expand.grid(k = seq(3, 15, 2))
knn_model <- train(
  coc ~ ., data = trainData, method = "knn",
  trControl = ctrl, tuneGrid = knn_grid, metric = "ROC"
)

# Support Vector Machine
svm_grid <- expand.grid(C = 2^(-1:1), sigma = 2^(-1:1))
svm_model <- train(
  coc ~ ., data = trainData, method = "svmRadial",
  trControl = ctrl, tuneGrid = svm_grid, metric = "ROC"
)

# XGBoost
xgb_grid <- expand.grid(
  nrounds = c(50, 100),
  max_depth = c(3, 6),
  eta = c(0.01, 0.1),
  gamma = 0,
  colsample_bytree = 1,
  min_child_weight = 1,
  subsample = 1
)
xgb_model <- train(
  coc ~ ., data = trainData, method = "xgbTree",
  trControl = ctrl, tuneGrid = xgb_grid, metric = "ROC"
)

# Neural Network
nn_grid <- expand.grid(size = c(3, 5, 7), decay = c(0.01, 0.1))
nn_model <- train(
  coc ~ ., data = trainData, method = "nnet",
  trControl = ctrl, tuneGrid = nn_grid, metric = "ROC", trace = FALSE
)

# Update positive_class to match your positive label (e.g., "Yes")
positive_class <- "Yes"

# Model evaluation function
evaluate_model <- function(model, testData, positive_class = "Yes") {
  pred <- predict(model, newdata = testData)
  # Get probability predictions and handle column name dynamically
  prob_df <- predict(model, newdata = testData, type = "prob")
  # Use the correct column for the positive class
  if (positive_class %in% colnames(prob_df)) {
    prob <- prob_df[, positive_class]
  } else {
    prob <- prob_df[, 1]  # fallback to first column if only one
  }
  cm <- confusionMatrix(pred, testData$coc, positive = positive_class)
  f1 <- F1_Score(pred, testData$coc, positive = positive_class)

  roc_obj <- roc(as.numeric(testData$coc == positive_class), prob)
  auc_val <- auc(roc_obj)
  list(
    Accuracy = cm$overall["Accuracy"],
    Precision = cm$byClass["Precision"],
    Sensitivity = cm$byClass["Sensitivity"],
    Specificity = cm$byClass["Specificity"],
    F1 = f1,
    AUC = auc_val
  )
}

# Evaluate all models
results <- list(
  RandomForest = evaluate_model(rf_model, testData, positive_class),
  DecisionTree = evaluate_model(dt_model, testData, positive_class),
  LogisticRegression = evaluate_model(logit_model, testData, positive_class),
  KNN = evaluate_model(knn_model, testData, positive_class),
  SVM = evaluate_model(svm_model, testData, positive_class),
  XGBoost = evaluate_model(xgb_model, testData, positive_class),
  NeuralNet = evaluate_model(nn_model, testData, positive_class)
)

# Convert results to a data frame for easy comparison
results_df <- as.data.frame(do.call(rbind, results))
print(results_df)



##########Further analysis#############



library(ggplot2)
library(caret)

# Extract and prepare variable importance
imp_df <- as.data.frame(varImp(rf_model, scale = TRUE)$importance)
imp_df$Variable <- rownames(imp_df)
imp_df <- imp_df[order(imp_df$Overall, decreasing = TRUE), ]

# Plot
pdf("varimp_RF.pdf", width = 10, height = 7) # Adjust width and height as needed
ggplot(imp_df, aes(x = reorder(Variable, Overall), y = Overall)) +
  geom_col(fill = "#00A087") +
  coord_flip() +
  labs(
    title = "Feature Importances Based on Random Forest",
    x = "Predictor",
    y = "Importance (Scaled)"
  ) +
  theme_classic(base_size = 14)
dev.off()



library(pROC)
library(ggplot2)

# Compute ROC curves for each model

library(pROC)
library(dplyr)
library(ggplot2)

# Compute ROC and AUC
models <- list(
  RF = rf_model,
  DT = dt_model,
  LR = logit_model,
  KNN = knn_model,
  SVM = svm_model,
  XGBoost = xgb_model,
  NeuralNet = nn_model
)

# Ensure positive class is correctly defined
positive_class <- "Yes"

# Store ROC objects and AUC
roc_list <- list()
auc_labels <- c()

for (model_name in names(models)) {
  probs <- predict(models[[model_name]], newdata = testData, type = "prob")[, positive_class]
  roc_obj <- roc(testData$coc, probs)
  roc_list[[model_name]] <- roc_obj
  auc_value <- round(auc(roc_obj), 3)
  auc_labels <- c(auc_labels, paste0(model_name, " (AUC = ", auc_value, ")"))
}
names(roc_list) <- auc_labels

# Convert to long format for plotting
roc_df <- do.call(rbind, lapply(names(roc_list), function(model) {
  data.frame(
    Specificity = 1 - roc_list[[model]]$specificities,
    Sensitivity = roc_list[[model]]$sensitivities,
    Model = model
  )
}))

my_colors <- c("#1f77b4", "#ff7f0e", "#2ca02c", "#d62728", "#9467bd", "#8c564b", "#e377c2")

pdf("ROC_curve.pdf", width = 10, height = 7) # Adjust width and height as needed
ggplot(roc_df, aes(x = Specificity, y = Sensitivity, color = Model)) +
  geom_line(size = 1.2) +
  geom_abline(linetype = "dashed", color = "grey60") +
  labs(
    title = "ROC Curves for All Models",
    x = "1 - Specificity (False Positive Rate)",
    y = "Sensitivity (True Positive Rate)",
    color = "Model (AUC)"
  ) +
  theme_minimal(base_size = 14) +
  scale_color_manual(values = my_colors) +
  theme(legend.position = "right")
dev.off()





###########

library(ggplot2)
library(dplyr)

# Bin predictions into quantiles (better than equal-width if probs are skewed)
testData <- testData %>%
  mutate(
    rf_probs = rf_probs,
    prob_bin = ntile(rf_probs, 10),  # 10 quantile bins
    observed = as.numeric(coc == "Yes")
  )

# Calculate mean predicted prob and observed prop in each bin
calib_df <- testData %>%
  group_by(prob_bin) %>%
  summarise(
    Mean_Predicted = mean(rf_probs),
    Observed_Proportion = mean(observed),
    n = n()
  )

# Final enhanced plot
pdf("coc_curve.pdf", width = 10, height = 7) # Adjust width and height as needed
ggplot(calib_df, aes(x = Mean_Predicted, y = Observed_Proportion)) +
  geom_point(aes(size = n), color = "#1f77b4", alpha = 0.8) +
  geom_line(color = "#1f77b4", linewidth = 1.2) +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed", color = "gray50") +
  scale_x_continuous(limits = c(0, 1), breaks = seq(0, 1, 0.1)) +
  scale_y_continuous(limits = c(0, 1), breaks = seq(0, 1, 0.1)) +
  scale_size_continuous(name = "Bin Size", range = c(3, 8)) +
  labs(
    title = "Calibration Plot for Random Forest (CoC Prediction)",
    subtitle = "Dashed line = perfect calibration. Closer points = better calibration.",
    x = "Mean Predicted Probability",
    y = "Observed Proportion"
  ) +
  theme_classic(base_size = 14) +
  theme(
    legend.position = "none",
    plot.title = element_text(face = "bold"),
    axis.title = element_text(face = "bold")
  )

dev.off()




# Install required packages if not already installed
install.packages(c("fastshap", "ggplot2", "viridis", "data.table"))
library(fastshap)
library(ggplot2)
library(viridis)
library(data.table)

# 1. Compute SHAP values for your random forest model
# Assume your training data is trainData, outcome is 'coc', and predictors are all other columns

# Prediction wrapper for positive class
p_fun <- function(object, newdata) {
  predict(object, newdata = newdata, type = "prob")[, "Yes"]
}

# Compute SHAP values (excluding outcome column)
X <- trainData[, setdiff(names(trainData), "coc")]
shap_values <- fastshap::explain(
  object = rf_model,
  X = X,
  pred_wrapper = p_fun,
  nsim = 50
)

# mean signed SHAP values
mean_signed_shap <- apply(shap_values, 2, mean)

round(mean_signed_shap, 6)



# 2. Prepare data for plotting
# Combine SHAP values and feature values for coloring
shap_long <- melt(as.data.table(shap_values), variable.name = "Feature", value.name = "SHAP")

feature_long <- melt(as.data.table(X), variable.name = "Feature", value.name = "FeatureValue")
plot_data <- cbind(shap_long, FeatureValue = feature_long$FeatureValue)

library(dplyr)
library(ggplot2)
library(viridis)

# Convert FeatureValue to a compatible type
plot_data <- plot_data %>%
  mutate(FeatureValue = as.numeric(as.character(FeatureValue)))



# Compute mean absolute SHAP value for each feature
feature_order <- shap_long %>%
  group_by(Feature) %>%
  summarize(mean_abs_shap = mean(abs(SHAP), na.rm = TRUE)) %>%
  arrange(mean_abs_shap) %>%
  pull(Feature)

# Reorder Feature as a factor based on mean absolute SHAP value
shap_long$Feature <- factor(shap_long$Feature, levels = feature_order)

# (Optional) Convert FeatureValue to numeric if needed for color scale
shap_long$FeatureValue <- as.numeric(as.character(shap_long$FeatureValue))

library(ggplot2)
library(viridis)  # For beautiful color palettes

# Plot: SHAP Summary with aesthetic color
ggplot(shap_long, aes(x = SHAP, y = Feature, color = SHAP)) +
  geom_jitter(height = 0.25, size = 1.5, alpha = 0.7) +
  scale_color_viridis(option = "C", direction = -1) +
  labs(
    title = "SHAP Summary Plot",
    x = "SHAP Value (Impact on Model Output)",
    y = "Feature",
    color = "SHAP"
  ) +
  theme_classic(base_size = 14) +
  theme(
    plot.title = element_text(face = "bold", size = 16),
    axis.title = element_text(face = "bold"),
    axis.text = element_text(size = 12),
    legend.position = "none"
  )







library(ggplot2)
library(data.table)

# 1. Compute mean absolute SHAP value per feature for ordering
shap_summary <- shap_long[, .(mean_abs_shap = mean(abs(SHAP))), by = Feature]
shap_long$Feature <- factor(shap_long$Feature,
                            levels = shap_summary[order(mean_abs_shap)]$Feature)

# 2. Plot: SHAP value distribution per feature
pdf("shap_plot_New.pdf", width = 10, height = 7) # Adjust width and height as needed

ggplot(shap_long, aes(x = SHAP, y = Feature)) +
  geom_boxplot(width = 0.7, fill = "#1f77b4", outlier.shape = NA, alpha = 0.6) +
  geom_jitter(height = 0.15, size = 0.8, alpha = 0.5, color = "#9467bd") +
  labs(
    title = "SHAP Summary Plot",
    x = "SHAP value (impact on model output)",
    y = "Feature"
  ) +
  theme_minimal(base_size = 14) +
  theme(
    plot.title = element_text(face = "bold", size = 16),
    plot.subtitle = element_text(face = "italic", size = 12),
    axis.title = element_text(face = "bold"),
    axis.text.y = element_text(size = 11)
  )
dev.off()





# Random Forest
rf_model$bestTune

# Decision Tree
dt_model$bestTune

# Logistic Regression
# (No hyperparameters to tune for standard glm)

# K-Nearest Neighbors
knn_model$bestTune

# Support Vector Machine
svm_model$bestTune

# XGBoost
xgb_model$bestTune

# Neural Network
nn_model$bestTune






