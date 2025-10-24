# model building

# function for model performance
extract_metrics <- function(conf_matrix, model_name) {
  accuracy <- conf_matrix$overall['Accuracy']
  kappa <- conf_matrix$overall['Kappa']
  sensitivity <- conf_matrix$byClass['Sensitivity']
  specificity <- conf_matrix$byClass['Specificity']
  pos_pred_val <- conf_matrix$byClass['Pos Pred Value']
  neg_pred_val <- conf_matrix$byClass['Neg Pred Value']
  
  data.frame(
    Model = model_name,
    Acc = accuracy,
    Kappa = kappa,
    Sens = sensitivity,
    Spec = specificity,
    PPV = pos_pred_val,
    NPV = neg_pred_val
  )
}

# data frame for model comparison
model_compare <- data.frame(
  Model = character(),
  Acc = numeric(),
  Kappa = numeric(),
  Sens = numeric(),
  Spec = numeric(),
  PPV = numeric(),
  NPV = numeric(),
  stringsAsFactors = FALSE
)




## Down samping
##
##
Ctrl.dwn.k5.pr <- trainControl( 
  method = "boot",
  number = 50,
  savePredictions = "final",
  classProbs = T,
  summaryFunction = prSummary,
  sampling = "down")


Ctrl.dwn.k10.pr <- trainControl( 
  method = "boot",
  number = 100,
  savePredictions = "final",
  classProbs = T,
  summaryFunction = prSummary,
  sampling = "down")


Ctrl.dwn.k5.tc <- trainControl(  
  method = "boot",
  number = 50,
  savePredictions = "final",
  classProbs = T,
  summaryFunction = twoClassSummary,
  sampling = "down")


Ctrl.dwn.k10.tc <- trainControl(  
  method = "boot",
  number = 100,
  savePredictions = "final",
  classProbs = T,
  summaryFunction = twoClassSummary,
  sampling = "down")



## Upsamping
##
##
Ctrl.up.k5.pr <- trainControl( 
  method = "boot",
  number = 50,
  savePredictions = "final",
  classProbs = T,
  summaryFunction = prSummary,
  sampling = "up")


Ctrl.up.k10.pr <- trainControl( 
  method = "boot",
  number = 100,
  savePredictions = "final",
  classProbs = T,
  summaryFunction = prSummary,
  sampling = "up")


Ctrl.up.k5.tc <- trainControl(  
  method = "boot",
  number = 50,
  savePredictions = "final",
  classProbs = T,
  summaryFunction = twoClassSummary,
  sampling = "up")


Ctrl.up.k10.tc <- trainControl(  
  method = "boot",
  number = 100,
  savePredictions = "final",
  classProbs = T,
  summaryFunction = twoClassSummary,
  sampling = "up")


## SMOTE
## Synthetic Minority Over-Sampling Technique
## Creates new synthetic samples using knn to estimate possible features of that new variable based on a random distance btwn the knn and real data point
## Example
    # Consider a simple 2D feature space where the minority class instances are represented by blue dots and the majority class instances by red dots. In SMOTE, for each blue dot (minority class instance):
        # Identify the k-nearest blue dots.
        # Randomly select one of these neighbors.
        # Generate a synthetic point along the line between the blue dot and the selected neighbor.
## Visualization
    # Imagine a minority class instance at coordinates (2, 3) and one of its neighbors at (4, 5). 
    # A synthetic sample might be generated at (3, 4) if the random number happens to be 0.5, halfway between the two points.
##
##
Ctrl.smote.k5.pr <- trainControl( 
  method = "boot",
  number = 50,
  savePredictions = "final",
  classProbs = T,
  summaryFunction = prSummary,
  sampling = "smote")


Ctrl.smote.k10.pr <- trainControl( 
  method = "boot",
  number = 100,
  savePredictions = "final",
  classProbs = T,
  summaryFunction = prSummary,
  sampling = "smote")


Ctrl.smote.k5.tc <- trainControl(  
  method = "boot",
  number = 50,
  savePredictions = "final",
  classProbs = T,
  summaryFunction = twoClassSummary,
  sampling = "smote")


Ctrl.smote.k10.tc <- trainControl(  
  method = "boot",
  number = 100,
  savePredictions = "final",
  classProbs = T,
  summaryFunction = twoClassSummary,
  sampling = "smote")





tic("up and down models")
##
##
##
##
##
## Down models

set.seed(1989)
mAll <- data.frame(mtry = 1:45)
rf.dwn.k5.pr.n128.csNone.mAll <- train(anx_or_dep_final_yn_t ~., 
                                       data = train_dat_imputed, 
                                       method = "rf",
                                       metric = "ROC",
                                       trControl = Ctrl.dwn.k5.pr,
                                       ntree = 128,
                                       tuneGrid = mAll)
rf.dwn.k5.pr.n128.csNone.mAll
fit <- predict(rf.dwn.k5.pr.n128.csNone.mAll, test_dat_imputed)
(conf_matrix <- confusionMatrix(reference = test_dat_imputed$anx_or_dep_final_yn_t, data = fit, mode = "everything", positive = "X1"))
metrics <- extract_metrics(conf_matrix, "rf.dwn.k5.pr.n128.csNone.mAll")
model_compare <- rbind(model_compare, metrics)


set.seed(1989)
rf.dwn.k5.pr.n64.csNone.mAll <- train(anx_or_dep_final_yn_t ~., 
                                      data = train_dat_imputed, 
                                      method = "rf",
                                      metric = "ROC",
                                      trControl = Ctrl.dwn.k5.pr,
                                      ntree = 64,
                                      tuneGrid = mAll)
rf.dwn.k5.pr.n64.csNone.mAll
fit <- predict(rf.dwn.k5.pr.n64.csNone.mAll, test_dat_imputed)
conf_matrix <- confusionMatrix(reference = test_dat_imputed$anx_or_dep_final_yn_t, data = fit, mode = "everything", positive = "X1")
metrics <- extract_metrics(conf_matrix, "rf.dwn.k5.pr.n64.csNone.mAll")
model_compare <- rbind(model_compare, metrics)


set.seed(1989)
rf.dwn.k10.pr.n128.csNone.mAll <- train(anx_or_dep_final_yn_t ~., 
                                       data = train_dat_imputed, 
                                       method = "rf",
                                       metric = "ROC",
                                       trControl = Ctrl.dwn.k10.pr,
                                       ntree = 128,
                                       tuneGrid = mAll)
rf.dwn.k10.pr.n128.csNone.mAll
fit <- predict(rf.dwn.k10.pr.n128.csNone.mAll, test_dat_imputed)
conf_matrix <- confusionMatrix(reference = test_dat_imputed$anx_or_dep_final_yn_t, data = fit, mode = "everything", positive = "X1")
metrics <- extract_metrics(conf_matrix, "rf.dwn.k10.pr.n128.csNone.mAll")
model_compare <- rbind(model_compare, metrics)



set.seed(1989)
rf.dwn.k10.pr.n64.csNone.mAll <- train(anx_or_dep_final_yn_t ~., 
                                      data = train_dat_imputed, 
                                      method = "rf",
                                      metric = "ROC",
                                      trControl = Ctrl.dwn.k10.pr,
                                      ntree = 64,
                                      tuneGrid = mAll)
rf.dwn.k10.pr.n64.csNone.mAll
fit <- predict(rf.dwn.k10.pr.n64.csNone.mAll, test_dat_imputed)
conf_matrix <- confusionMatrix(reference = test_dat_imputed$anx_or_dep_final_yn_t, data = fit, mode = "everything", positive = "X1")
metrics <- extract_metrics(conf_matrix, "rf.dwn.k10.pr.n64.csNone.mAll")
model_compare <- rbind(model_compare, metrics)


set.seed(1989)
rf.dwn.k5.tc.n128.csNone.mAll <- train(anx_or_dep_final_yn_t ~., 
                                       data = train_dat_imputed, 
                                       method = "rf",
                                       metric = "ROC",
                                       trControl = Ctrl.dwn.k5.tc,
                                       ntree = 128,
                                       tuneGrid = mAll)
rf.dwn.k5.tc.n128.csNone.mAll
fit <- predict(rf.dwn.k5.tc.n128.csNone.mAll, test_dat_imputed)
conf_matrix <- confusionMatrix(reference = test_dat_imputed$anx_or_dep_final_yn_t, data = fit, mode = "everything", positive = "X1")
metrics <- extract_metrics(conf_matrix, "rf.dwn.k5.tc.n128.csNone.mAll")
model_compare <- rbind(model_compare, metrics)



set.seed(1989)
rf.dwn.k5.tc.n64.csNone.mAll <- train(anx_or_dep_final_yn_t ~., 
                                      data = train_dat_imputed, 
                                      method = "rf",
                                      metric = "ROC",
                                      trControl = Ctrl.dwn.k5.tc,
                                      ntree = 64,
                                      tuneGrid = mAll)
rf.dwn.k5.tc.n64.csNone.mAll
fit <- predict(rf.dwn.k5.tc.n64.csNone.mAll, test_dat_imputed)
conf_matrix <- confusionMatrix(reference = test_dat_imputed$anx_or_dep_final_yn_t, data = fit, mode = "everything", positive = "X1")
metrics <- extract_metrics(conf_matrix, "rf.dwn.k5.tc.n64.csNone.mAll")
model_compare <- rbind(model_compare, metrics)


set.seed(1989)
rf.dwn.k10.tc.n128.csNone.mAll <- train(anx_or_dep_final_yn_t ~., 
                data = train_dat_imputed, 
                method = "rf",
                metric = "ROC",
                trControl = Ctrl.dwn.k10.tc,
                ntree = 128,
                tuneGrid = mAll)
rf.dwn.k10.tc.n128.csNone.mAll
fit <- predict(rf.dwn.k10.tc.n128.csNone.mAll, test_dat_imputed)
conf_matrix <- confusionMatrix(reference = test_dat_imputed$anx_or_dep_final_yn_t, data = fit, mode = "everything", positive = "X1")
metrics <- extract_metrics(conf_matrix, "rf.dwn.k10.tc.n128.csNone.mAll")
model_compare <- rbind(model_compare, metrics)



set.seed(1989)
rf.dwn.k10.tc.n64.csNone.mAll <- train(anx_or_dep_final_yn_t ~., 
                                       data = train_dat_imputed, 
                                       method = "rf",
                                       metric = "ROC",
                                       trControl = Ctrl.dwn.k10.tc,
                                       ntree = 64,
                                       tuneGrid = mAll)
rf.dwn.k10.tc.n64.csNone.mAll
fit <- predict(rf.dwn.k10.tc.n64.csNone.mAll, test_dat_imputed)
conf_matrix <- confusionMatrix(reference = test_dat_imputed$anx_or_dep_final_yn_t, data = fit, mode = "everything", positive = "X1")
metrics <- extract_metrics(conf_matrix, "rf.dwn.k10.tc.n64.csNone.mAll")
model_compare <- rbind(model_compare, metrics)







##
##
##
##
##
##
## Up models 
# control name


set.seed(1989)
rf.up.k5.pr.n128.csNone.mAll <- train(anx_or_dep_final_yn_t ~., 
                                       data = train_dat_imputed, 
                                       method = "rf",
                                       metric = "ROC",
                                       trControl = Ctrl.up.k5.pr,
                                       ntree = 128,
                                       tuneGrid = mAll)
rf.up.k5.pr.n128.csNone.mAll
fit <- predict(rf.up.k5.pr.n128.csNone.mAll, test_dat_imputed)
conf_matrix <- confusionMatrix(reference = test_dat_imputed$anx_or_dep_final_yn_t, data = fit, mode = "everything", positive = "X1")
metrics <- extract_metrics(conf_matrix, "rf.up.k5.pr.n128.csNone.mAll")
model_compare <- rbind(model_compare, metrics)



set.seed(1989)
rf.up.k5.pr.n64.csNone.mAll <- train(anx_or_dep_final_yn_t ~., 
                                      data = train_dat_imputed, 
                                      method = "rf",
                                      metric = "ROC",
                                      trControl = Ctrl.up.k5.pr,
                                      ntree = 64,
                                      tuneGrid = mAll)
rf.up.k5.pr.n64.csNone.mAll
fit <- predict(rf.up.k5.pr.n64.csNone.mAll, test_dat_imputed)
conf_matrix <- confusionMatrix(reference = test_dat_imputed$anx_or_dep_final_yn_t, data = fit, mode = "everything", positive = "X1")
metrics <- extract_metrics(conf_matrix, "rf.up.k5.pr.n64.csNone.mAll")
model_compare <- rbind(model_compare, metrics)



set.seed(1989)
rf.up.k10.pr.n128.csNone.mAll <- train(anx_or_dep_final_yn_t ~., 
                                        data = train_dat_imputed, 
                                        method = "rf",
                                        metric = "ROC",
                                        trControl = Ctrl.up.k10.pr,
                                        ntree = 128,
                                        tuneGrid = mAll)
rf.up.k10.pr.n128.csNone.mAll
fit <- predict(rf.up.k10.pr.n128.csNone.mAll, test_dat_imputed)
conf_matrix <- confusionMatrix(reference = test_dat_imputed$anx_or_dep_final_yn_t, data = fit, mode = "everything", positive = "X1")
metrics <- extract_metrics(conf_matrix, "rf.up.k10.pr.n128.csNone.mAll")
model_compare <- rbind(model_compare, metrics)



set.seed(1989)
rf.up.k10.pr.n64.csNone.mAll <- train(anx_or_dep_final_yn_t ~., 
                                       data = train_dat_imputed, 
                                       method = "rf",
                                       metric = "ROC",
                                       trControl = Ctrl.up.k10.pr,
                                       ntree = 64,
                                       tuneGrid = mAll)
rf.up.k10.pr.n64.csNone.mAll
fit <- predict(rf.up.k10.pr.n64.csNone.mAll, test_dat_imputed)
conf_matrix <- confusionMatrix(reference = test_dat_imputed$anx_or_dep_final_yn_t, data = fit, mode = "everything", positive = "X1")
metrics <- extract_metrics(conf_matrix, "rf.up.k10.pr.n64.csNone.mAll")
model_compare <- rbind(model_compare, metrics)



set.seed(1989)
rf.up.k5.tc.n128.csNone.mAll <- train(anx_or_dep_final_yn_t ~., 
                                       data = train_dat_imputed, 
                                       method = "rf",
                                       metric = "ROC",
                                       trControl = Ctrl.up.k5.tc,
                                       ntree = 128,
                                       tuneGrid = mAll)
rf.up.k5.tc.n128.csNone.mAll
fit <- predict(rf.up.k5.tc.n128.csNone.mAll, test_dat_imputed)
conf_matrix <- confusionMatrix(reference = test_dat_imputed$anx_or_dep_final_yn_t, data = fit, mode = "everything", positive = "X1")
metrics <- extract_metrics(conf_matrix, "rf.up.k5.tc.n128.csNone.mAll")
model_compare <- rbind(model_compare, metrics)



set.seed(1989)
rf.up.k5.tc.n64.csNone.mAll <- train(anx_or_dep_final_yn_t ~., 
                                      data = train_dat_imputed, 
                                      method = "rf",
                                      metric = "ROC",
                                      trControl = Ctrl.up.k5.tc,
                                      ntree = 64,
                                      tuneGrid = mAll)
rf.up.k5.tc.n64.csNone.mAll
fit <- predict(rf.up.k5.tc.n64.csNone.mAll, test_dat_imputed)
conf_matrix <- confusionMatrix(reference = test_dat_imputed$anx_or_dep_final_yn_t, data = fit, mode = "everything", positive = "X1")
metrics <- extract_metrics(conf_matrix, "rf.up.k5.tc.n64.csNone.mAll")
model_compare <- rbind(model_compare, metrics)



set.seed(1989)
rf.up.k10.tc.n128.csNone.mAll <- train(anx_or_dep_final_yn_t ~., 
                                        data = train_dat_imputed, 
                                        method = "rf",
                                        metric = "ROC",
                                        trControl = Ctrl.up.k10.tc,
                                        ntree = 128,
                                        tuneGrid = mAll)
rf.up.k10.tc.n128.csNone.mAll
fit <- predict(rf.up.k10.tc.n128.csNone.mAll, test_dat_imputed)
conf_matrix <- confusionMatrix(reference = test_dat_imputed$anx_or_dep_final_yn_t, data = fit, mode = "everything", positive = "X1")
metrics <- extract_metrics(conf_matrix, "rf.up.k10.tc.n128.csNone.mAll")
model_compare <- rbind(model_compare, metrics)



set.seed(1989)
rf.up.k10.tc.n64.csNone.mAll <- train(anx_or_dep_final_yn_t ~., 
                                       data = train_dat_imputed, 
                                       method = "rf",
                                       metric = "ROC",
                                       trControl = Ctrl.up.k10.tc,
                                       ntree = 64,
                                       tuneGrid = mAll)
rf.up.k10.tc.n64.csNone.mAll
fit <- predict(rf.up.k10.tc.n64.csNone.mAll, test_dat_imputed)
conf_matrix <- confusionMatrix(reference = test_dat_imputed$anx_or_dep_final_yn_t, data = fit, mode = "everything", positive = "X1")
metrics <- extract_metrics(conf_matrix, "rf.up.k10.tc.n64.csNone.mAll")
model_compare <- rbind(model_compare, metrics)


##
##
##
##
##
##
## smote models 
set.seed(1989)
rf.up.k5.pr.n64.csNone.mAll <- train(anx_or_dep_final_yn_t ~., 
                                     data = train_dat_imputed, 
                                     method = "rf",
                                     metric = "ROC",
                                     trControl = Ctrl.up.k5.pr,
                                     ntree = 64,
                                     tuneGrid = mAll)
rf.up.k5.pr.n64.csNone.mAll
fit <- predict(rf.up.k5.pr.n64.csNone.mAll, test_dat_imputed)
conf_matrix <- confusionMatrix(reference = test_dat_imputed$anx_or_dep_final_yn_t, data = fit, mode = "everything", positive = "X1")
metrics <- extract_metrics(conf_matrix, "rf.up.k5.pr.n64.csNone.mAll")
model_compare <- rbind(model_compare, metrics)



set.seed(1989)
rf.smote.k10.pr.n128.csNone.mAll <- train(anx_or_dep_final_yn_t ~., 
                                       data = train_dat_imputed, 
                                       method = "rf",
                                       metric = "ROC",
                                       trControl = Ctrl.smote.k10.pr,
                                       ntree = 128,
                                       tuneGrid = mAll)
rf.smote.k10.pr.n128.csNone.mAll
fit3 <- predict(rf.smote.k10.pr.n128.csNone.mAll, test_dat_imputed)
conf_matrix3 <- confusionMatrix(reference = test_dat_imputed$anx_or_dep_final_yn_t, data = fit3, mode = "everything", positive = "X1")
metrics <- extract_metrics(conf_matrix3, "rf.smote.k10.pr.n128.csNone.mAll")
model_compare <- rbind(model_compare, metrics)



set.seed(1989)
rf.smote.k10.pr.n64.csNone.mAll <- train(anx_or_dep_final_yn_t ~., 
                                      data = train_dat_imputed, 
                                      method = "rf",
                                      metric = "ROC",
                                      trControl = Ctrl.smote.k10.pr,
                                      ntree = 64,
                                      tuneGrid = mAll)
rf.smote.k10.pr.n64.csNone.mAll
fit <- predict(rf.smote.k10.pr.n64.csNone.mAll, test_dat_imputed)
conf_matrix <- confusionMatrix(reference = test_dat_imputed$anx_or_dep_final_yn_t, data = fit, mode = "everything", positive = "X1")
metrics <- extract_metrics(conf_matrix, "rf.smote.k10.pr.n64.csNone.mAll")
model_compare <- rbind(model_compare, metrics)



set.seed(1989)
rf.smote.k5.tc.n128.csNone.mAll <- train(anx_or_dep_final_yn_t ~., 
                                      data = train_dat_imputed, 
                                      method = "rf",
                                      metric = "ROC",
                                      trControl = Ctrl.smote.k5.tc,
                                      ntree = 128,
                                      tuneGrid = mAll)
rf.smote.k5.tc.n128.csNone.mAll
fit <- predict(rf.smote.k5.tc.n128.csNone.mAll, test_dat_imputed)
conf_matrix <- confusionMatrix(reference = test_dat_imputed$anx_or_dep_final_yn_t, data = fit, mode = "everything", positive = "X1")
metrics <- extract_metrics(conf_matrix, "rf.smote.k5.tc.n128.csNone.mAll")
model_compare <- rbind(model_compare, metrics)



set.seed(1989)
rf.smote.k5.tc.n64.csNone.mAll <- train(anx_or_dep_final_yn_t ~., 
                                     data = train_dat_imputed, 
                                     method = "rf",
                                     metric = "ROC",
                                     trControl = Ctrl.smote.k5.tc,
                                     ntree = 64,
                                     tuneGrid = mAll)
rf.smote.k5.tc.n64.csNone.mAll
fit <- predict(rf.smote.k5.tc.n64.csNone.mAll, test_dat_imputed)
conf_matrix <- confusionMatrix(reference = test_dat_imputed$anx_or_dep_final_yn_t, data = fit, mode = "everything", positive = "X1")
metrics <- extract_metrics(conf_matrix, "rf.smote.k5.tc.n64.csNone.mAll")
model_compare <- rbind(model_compare, metrics)



set.seed(1989)
rf.smote.k10.tc.n128.csNone.mAll <- train(anx_or_dep_final_yn_t ~., 
                                       data = train_dat_imputed, 
                                       method = "rf",
                                       metric = "ROC",
                                       trControl = Ctrl.smote.k10.tc,
                                       ntree = 128,
                                       tuneGrid = mAll)
rf.smote.k10.tc.n128.csNone.mAll
fit1 <- predict(rf.smote.k10.tc.n128.csNone.mAll, test_dat_imputed)
conf_matrix1 <- confusionMatrix(reference = test_dat_imputed$anx_or_dep_final_yn_t, data = fit1, mode = "everything", positive = "X1")
metrics <- extract_metrics(conf_matrix1, "rf.smote.k10.tc.n128.csNone.mAll")
model_compare <- rbind(model_compare, metrics)



set.seed(1989)
rf.smote.k10.tc.n64.csNone.mAll <- train(anx_or_dep_final_yn_t ~., 
                                      data = train_dat_imputed, 
                                      method = "rf",
                                      metric = "ROC",
                                      trControl = Ctrl.smote.k10.tc,
                                      ntree = 64,
                                      tuneGrid = mAll)
rf.smote.k10.tc.n64.csNone.mAll
fit2 <- predict(rf.smote.k10.tc.n64.csNone.mAll, test_dat_imputed)
conf_matrix2 <- confusionMatrix(reference = test_dat_imputed$anx_or_dep_final_yn_t, data = fit2, mode = "everything", positive = "X1")
metrics <- extract_metrics(conf_matrix2, "rf.smote.k10.tc.n64.csNone.mAll")
model_compare <- rbind(model_compare, metrics)

print(model_compare)
toc() # 66 minutes


# top models
recommended_model <- c("rf.smote.k5.tc.n128.csNone.mAll")
top_model <- model_compare %>% 
  filter(Model %in% recommended_model)
print(top_model)










# Load necessary libraries
library(pROC)
library(ggplot2)

# Generate predictions with probabilities
set.seed(1989)
probabilities <- predict(rf.smote.k5.tc.n128.csNone.mAll, test_dat_imputed, type = "prob")
positive_prob <- probabilities[, "X1"]

# Create the ROC object
roc_curve <- roc(
  response = test_dat_imputed$anx_or_dep_final_yn_t,
  predictor = positive_prob,
  levels = rev(levels(test_dat_imputed$anx_or_dep_final_yn_t))
)

# Extract AUC value
auc_value <- auc(roc_curve)

# Create a data frame for ggplot2
roc_data <- data.frame(
  Specificity = rev(roc_curve$specificities),
  Sensitivity = rev(roc_curve$sensitivities)
)

# Plot the ROC curve using ggplot2
ggplot(roc_data, aes(x = 1 - Specificity, y = Sensitivity)) +
  geom_line(color = "black", size = 1) +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed", color = "gray") +
  theme_minimal() +
  labs(
    title = paste("ROC Curve for Random Forest Model (AUC =", round(auc_value, 2), ")"),
    x = "1 - Specificity",
    y = "Sensitivity"
  ) +
  theme(
    plot.title = element_text(hjust = 0.5, size = 16, face = "bold"),
    axis.title = element_text(size = 14)
  )




##
##
##
##
##
##
##
##
##
##
##
##
## Inverse Frequency Adjustment 
      # Assigns higher cost to misclassifying the minority class
      # rather than 50/50 in balancing predicting 1 outcome vs the other, it will be the inverse of the proportions (80/20)
      # the weight is straight up the inverse of the frequency
counts <- table(train_dat_imputed$anx_or_dep_final_yn_t)
class_weights <- 1 / counts # 1 divided by the proportion of the outcome
class_weights <- class_weights / sum(class_weights)
print(class_weights)

# set up cs model comparisons
model_compare_cs <- data.frame(
  Model = character(),
  Acc = numeric(),
  Kappa = numeric(),
  Sens = numeric(),
  Spec = numeric(),
  PPV = numeric(),
  NPV = numeric(),
  stringsAsFactors = FALSE
)


set.seed(1989)
rf.smote.k5.tc.n128.csInv.mAll <- train(anx_or_dep_final_yn_t ~., 
                                       data = train_dat_imputed, 
                                       method = "rf",
                                       metric = "ROC",
                                       trControl = Ctrl.smote.k5.tc,
                                       classwt = as.list(class_weights),
                                       ntree = 128,
                                       tuneGrid = mAll)
rf.smote.k5.tc.n128.csInv.mAll
fitinv2 <- predict(rf.smote.k5.tc.n128.csInv.mAll, test_dat_imputed)
conf_matrixinv2 <- confusionMatrix(reference = test_dat_imputed$anx_or_dep_final_yn_t, data = fitinv2, mode = "everything", positive = "X1")
metrics <- extract_metrics(conf_matrixinv2, "rf.smote.k5.tc.n128.csInv.mAll")
model_compare_cs <- rbind(model_compare_cs, metrics)

print(model_compare_cs)
all_models <- rbind(model_compare, model_compare_cs)
print(all_models)






# top model
best_model <- c("rf.smote.k5.tc.n128.csNone.mAll")
top_model <- all_models %>% 
  filter(Model %in% best_model)
print(top_model)

model_varimp <- varImp(rf.smote.k5.tc.n128.csNone.mAll)
print(model_varimp, top = 45)
plot(model_varimp, main = "Variable Importance for Predicting Presence of Anx/Dep (Random Forest)")

names(train_dat_imputed)

##
##
##
##
##
## Format for r shiny
predictor_dat_imputed <- train_dat_imputed

str(predictor_dat_imputed)

predictor_dat_imputed$class_mostconcern <- factor(predictor_dat_imputed$class_mostconcern,
                                                  levels = c("0", "1", "2", "3","5", "6"),
                                                  labels = c("Grades dropping", "Ability to learn, remember or concentrate", "Feeling more emotional", "Amount of work or falling behind", "Returning to sports", "Other"))
predictor_dat_imputed$amnesia_yn <- factor(predictor_dat_imputed$amnesia_yn,
                                           levels = c("0", "1"),
                                           labels = c("No", "Yes"))
predictor_dat_imputed$nih_ethnicity <- factor(predictor_dat_imputed$nih_ethnicity,
                                              levels = c("0", "1", "2"),
                                              labels = c("Hispanic or Latino", "Not Hispanic or Latino", "Unknown or not reported"))
predictor_dat_imputed$class_subtroub___2 <- factor(train_dat_imputed$class_subtroub___2,
                                                   levels = c("0", "1"),
                                                   labels = c("No", "Yes"))
predictor_dat_imputed$class_affectschool <- factor(predictor_dat_imputed$class_affectschool,
                                                   levels = c("0", "1", "2", "3"),
                                                   labels = c("Not concerned", "Mildly", "Moderately", "Very concerned"))
predictor_dat_imputed$class_subtroub___4 <- factor(train_dat_imputed$class_subtroub___4,
                                                   levels = c("0", "1"),
                                                   labels = c("No", "Yes"))
predictor_dat_imputed$anx_or_dep_final_yn_t <- factor(train_dat_imputed$anx_or_dep_final_yn_t,
                                                      levels = c("X0", "X1"),
                                                      labels = c("No", "Yes"))


set.seed(1989)
final_model <- train(anx_or_dep_final_yn_t ~., 
                                      data = predictor_dat_imputed, 
                                      method = "rf",
                                      metric = "ROC",
                                      trControl = Ctrl.smote.k5.tc,
                                      ntree = 128,
                                      tuneGrid = mAll)
final_model
model_varimp2 <- varImp(final_model)
print(model_varimp2, top = 45)
plot(model_varimp2, main = "Variable Importance for Predicting Presence of Anx/Dep (Random Forest)")


model_path <- ""
save(final_model, file = model_path)

data_path <- ""
save(predictor_dat_imputed, file = data_path)


library(gtsummary)
table1 <- datFiltered %>% select(c(inj_v1, age_visit, sex, anx_t, pcsi_total_preinj, pcsi_score_current, mob_t, schl_miss_days, 
                                 amnesia_yn, b1318_emo_c, b1318_diffconc_c, inj_finalfu, b1318_irrit_c, b1318_nausea_c, class_subtroub___2, b1318_noises_c, anx_or_dep_final_yn_t)) %>%
  tbl_summary(
    by = anx_or_dep_final_yn_t,
    statistic = list(all_continuous() ~ "{mean} ({sd})", all_categorical() ~ "{n} / {N} ({p}%)"), 
    digits = all_continuous() ~ 2,
    type = c(inj_v1, age_visit, anx_t, pcsi_total_preinj, pcsi_score_current, mob_t, schl_miss_days, b1318_emo_c, b1318_diffconc_c, inj_finalfu, b1318_irrit_c, b1318_nausea_c, b1318_noises_c) ~ "continuous") %>%
  add_p() %>% add_overall() %>%
  modify_spanning_header(everything() ~ "**Anx/Dep Status**")
print(table1)





predictorNames <- names(predictor_dat_imputed)
predictorNames

datNames <- names(datFiltered)
datNames

diff_names <- setdiff(datNames, predictorNames)
diff_names

set.seed(122)
randos <- sample(diff_names, 7)
randos


library(gtsummary)
table2 <- datFiltered %>% select(c(b1318_dizzy_b, peer_t, bess_total, loc_inj, bmi, anx_or_dep_final_yn_t)) %>%
  tbl_summary(
    by = anx_or_dep_final_yn_t,
    statistic = list(all_continuous() ~ "{mean} ({sd})", all_categorical() ~ "{n} / {N} ({p}%)"), 
    digits = all_continuous() ~ 2,
    type = c(b1318_dizzy_b, peer_t, bess_total, bmi) ~ "continuous") %>%
  add_p() %>% add_overall() %>%
  modify_spanning_header(everything() ~ "**Anx/Dep Status**")
print(table2)




library(ranger)
library(kernelshap)
library(shapviz)
# Remove the target column from predictor_dat_imputed
predictor_dat_subset <- predictor_dat_imputed[, -39]
bg_X_subset <- predictor_dat_imputed[, -39]
# set the model, data set (must include all model predictors, and the list of variables you want in the SHAP plot)
s <- kernelshap(final_model, predictor_dat_subset, bg_X = bg_X_subset)
# Turn  into a shapviz object
sv <- shapviz(s)
# plot
sv_importance(sv, kind = "bee")

