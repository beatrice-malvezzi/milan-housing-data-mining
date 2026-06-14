# EXTRAS

# Tree-based models for house price prediction
# Install required packages if needed:
# install.packages(c("randomForest", "xgboost", "gbm", "ranger", "lightgbm"))

library(randomForest)
library(xgboost)
library(gbm)
library(ranger)
library(caret)

data <- read.csv("data_clean.csv", stringsAsFactors = TRUE)

# Split data
train_validation <- data[1:8000,]
test1 <- data[8001:nrow(data), ]

set.seed(111)
campione <- sample(nrow(train_validation), size = nrow(train_validation)*0.5, replace = FALSE)
train1 <- train_validation[campione, ]
validation1 <- train_validation[-campione,]

# Store actual prices
actual_price_train <- train1$selling_price
actual_price <- validation1$selling_price

# HANDLE HIGH-CARDINALITY CATEGORICAL VARIABLES

# Target encoding for 'zone' (mean selling price by zone)
zone_means <- train1 %>%
  group_by(zone) %>%
  summarise(zone_encoded = mean(selling_price, na.rm = TRUE)) %>%
  ungroup()

# Apply encoding to all datasets
train1 <- train1 %>%
  left_join(zone_means, by = "zone") %>%
  mutate(zone_encoded = ifelse(is.na(zone_encoded), mean(selling_price, na.rm = TRUE), zone_encoded))

validation1 <- validation1 %>%
  left_join(zone_means, by = "zone") %>%
  mutate(zone_encoded = ifelse(is.na(zone_encoded), mean(train1$selling_price, na.rm = TRUE), zone_encoded))

test1 <- test1 %>%
  left_join(zone_means, by = "zone") %>%
  mutate(zone_encoded = ifelse(is.na(zone_encoded), mean(train1$selling_price, na.rm = TRUE), zone_encoded))

train_validation <- train_validation %>%
  left_join(zone_means, by = "zone") %>%
  mutate(zone_encoded = ifelse(is.na(zone_encoded), mean(selling_price, na.rm = TRUE), zone_encoded))

# Remove original zone variable
train1 <- train1 %>% select(-zone)
validation1 <- validation1 %>% select(-zone)
test1 <- test1 %>% select(-zone)
train_validation <- train_validation %>% select(-zone)

# Handle 'conditions' if it exists and causes issues
if("conditions" %in% names(train1)) {
  if(nlevels(train1$conditions) > 53) {
    conditions_means <- train1 %>%
      group_by(conditions) %>%
      summarise(conditions_encoded = mean(selling_price, na.rm = TRUE)) %>%
      ungroup()
    
    train1 <- train1 %>%
      left_join(conditions_means, by = "conditions") %>%
      select(-conditions)
    
    validation1 <- validation1 %>%
      left_join(conditions_means, by = "conditions") %>%
      select(-conditions)
    
    test1 <- test1 %>%
      left_join(conditions_means, by = "conditions") %>%
      select(-conditions)
    
    train_validation <- train_validation %>%
      left_join(conditions_means, by = "conditions") %>%
      select(-conditions)
  }
}

# Remove selling_price from predictors
train1_x <- train1[, !names(train1) %in% "selling_price"]
validation1_x <- validation1[, !names(validation1) %in% "selling_price"]

# MAE function
MAE <- function(y, y_fit) {
  mean(abs(y - y_fit))
}

# 1. RANDOM FOREST

# Basic Random Forest
set.seed(123)
rf_model <- randomForest(
  selling_price ~ .,
  data = train1,
  ntree = 500,
  mtry = floor(sqrt(ncol(train1_x))),
  importance = TRUE,
  nodesize = 5
)

# Predictions
pred_rf_train <- predict(rf_model, newdata = train1)
pred_rf_val <- predict(rf_model, newdata = validation1)

mae_rf_train <- MAE(actual_price_train, pred_rf_train)
mae_rf_val <- MAE(actual_price, pred_rf_val)

cat("Random Forest - Training MAE:", mae_rf_train, "\n")
cat("Random Forest - Validation MAE:", mae_rf_val, "\n")

# Variable importance
importance_rf <- importance(rf_model)
varImpPlot(rf_model, main = "Random Forest - Variable Importance")


# 2. RANGER (Faster Random Forest)

set.seed(123)
ranger_model <- ranger(
  selling_price ~ .,
  data = train1,
  num.trees = 500,
  mtry = floor(sqrt(ncol(train1_x))),
  min.node.size = 5,
  importance = "impurity"
)

pred_ranger_train <- predict(ranger_model, data = train1)$predictions
pred_ranger_val <- predict(ranger_model, data = validation1)$predictions

mae_ranger_train <- MAE(actual_price_train, pred_ranger_train)
mae_ranger_val <- MAE(actual_price, pred_ranger_val)

cat("Ranger - Training MAE:", mae_ranger_train, "\n")
cat("Ranger - Validation MAE:", mae_ranger_val, "\n")


# 3. GRADIENT BOOSTING MACHINE (GBM)

set.seed(123)
gbm_model <- gbm(
  selling_price ~ .,
  data = train1,
  distribution = "gaussian",
  n.trees = 3000,
  interaction.depth = 5,
  shrinkage = 0.01,
  n.minobsinnode = 10,
  cv.folds = 5,
  verbose = FALSE
)

# Find optimal number of trees
best_iter <- gbm.perf(gbm_model, method = "cv", plot.it = TRUE)
cat("Optimal number of trees:", best_iter, "\n")

pred_gbm_train <- predict(gbm_model, newdata = train1, n.trees = best_iter)
pred_gbm_val <- predict(gbm_model, newdata = validation1, n.trees = best_iter)

mae_gbm_train <- MAE(actual_price_train, pred_gbm_train)
mae_gbm_val <- MAE(actual_price, pred_gbm_val)

cat("GBM - Training MAE:", mae_gbm_train, "\n")
cat("GBM - Validation MAE:", mae_gbm_val, "\n")

# Variable importance
summary(gbm_model, n.trees = best_iter, plotit = TRUE)


# 4. XGBOOST

# Prepare data for XGBoost (needs numeric matrix)
# Convert factors to numeric - one-hot encoding
train_xgb <- model.matrix(selling_price ~ . - 1, data = train1)
val_xgb <- model.matrix(selling_price ~ . - 1, data = validation1)

# Check for any issues
cat("Training matrix dimensions:", dim(train_xgb), "\n")
cat("Validation matrix dimensions:", dim(val_xgb), "\n")

dtrain <- xgb.DMatrix(data = train_xgb, label = actual_price_train)
dval <- xgb.DMatrix(data = val_xgb, label = actual_price)

# XGBoost parameters
params <- list(
  objective = "reg:squarederror",
  eval_metric = "mae",
  eta = 0.01,
  max_depth = 6,
  min_child_weight = 3,
  subsample = 0.8,
  colsample_bytree = 0.8,
  gamma = 0,
  lambda = 1,
  alpha = 0
)

# Cross-validation to find optimal number of rounds
set.seed(123)
xgb_cv <- xgb.cv(
  params = params,
  data = dtrain,
  nrounds = 3000,
  nfold = 5,
  early_stopping_rounds = 50,
  verbose = FALSE,
  print_every_n = 100
)

best_nrounds <- xgb_cv$best_iteration
cat("Optimal number of rounds:", best_nrounds, "\n")

# Train final model
set.seed(123)
xgb_model <- xgb.train(
  params = params,
  data = dtrain,
  nrounds = best_nrounds,
  watchlist = list(train = dtrain, val = dval),
  verbose = FALSE
)

pred_xgb_train <- predict(xgb_model, dtrain)
pred_xgb_val <- predict(xgb_model, dval)

mae_xgb_train <- MAE(actual_price_train, pred_xgb_train)
mae_xgb_val <- MAE(actual_price, pred_xgb_val)

cat("XGBoost - Training MAE:", mae_xgb_train, "\n")
cat("XGBoost - Validation MAE:", mae_xgb_val, "\n")

# Feature importance
importance_matrix <- xgb.importance(
  feature_names = colnames(train_xgb),
  model = xgb_model
)
xgb.plot.importance(importance_matrix[1:20,], main = "XGBoost - Top 20 Features")


# 5. TUNED XGBOOST with Grid Search

# Define hyperparameter grid

xgb_grid_small <- expand.grid(
  nrounds = 1000,
  max_depth = c(5, 7),
  eta = c(0.01, 0.03),
  gamma = 0,
  colsample_bytree = 0.8,
  min_child_weight = 3,
  subsample = 0.8
)

# Training control
train_control <- trainControl(
  method = "cv",
  number = 5,
  verboseIter = FALSE,
  allowParallel = TRUE
)

# Train with caret
set.seed(123)
xgb_tuned <- train(
  x = train_xgb,
  y = actual_price_train,
  method = "xgbTree",
  trControl = train_control,
  tuneGrid = xgb_grid_small,
  verbose = FALSE
)

cat("Best parameters:\n")
print(xgb_tuned$bestTune)

pred_xgb_tuned_train <- predict(xgb_tuned, train_xgb)
pred_xgb_tuned_val <- predict(xgb_tuned, val_xgb)

mae_xgb_tuned_train <- MAE(actual_price_train, pred_xgb_tuned_train)
mae_xgb_tuned_val <- MAE(actual_price, pred_xgb_tuned_val)

cat("Tuned XGBoost - Training MAE:", mae_xgb_tuned_train, "\n")
cat("Tuned XGBoost - Validation MAE:", mae_xgb_tuned_val, "\n")


# COMPARISON OF ALL MODELS

results <- data.frame(
  Model = c("Random Forest", "Ranger", "GBM", "XGBoost", "Tuned XGBoost"),
  Training_MAE = c(mae_rf_train, mae_ranger_train, mae_gbm_train, 
                   mae_xgb_train, mae_xgb_tuned_train),
  Validation_MAE = c(mae_rf_val, mae_ranger_val, mae_gbm_val, 
                     mae_xgb_val, mae_xgb_tuned_val)
)

results <- results[order(results$Validation_MAE), ]
print(results)


# ENSEMBLE MODEL (Average of best models)

pred_ensemble_train <- (pred_xgb_train + pred_gbm_train + pred_ranger_train) / 3
pred_ensemble_val <- (pred_xgb_val + pred_gbm_val + pred_ranger_val) / 3

mae_ensemble_train <- MAE(actual_price_train, pred_ensemble_train)
mae_ensemble_val <- MAE(actual_price, pred_ensemble_val)

cat("Ensemble - Training MAE:", mae_ensemble_train, "\n")
cat("Ensemble - Validation MAE:", mae_ensemble_val, "\n")


# FINAL SUBMISSION (using best model on full training data)

# Retrain best model on full training_validation set
train_full <- train_validation
test_submission <- test1

# Ensure we remove selling_price from test
test_submission$selling_price <- NULL

# Prepare data for XGBoost
train_full_xgb <- model.matrix(selling_price ~ . - 1, data = train_full)
test_xgb <- model.matrix( ~ . - 1, data = test_submission)

# Make sure column names match
common_cols <- intersect(colnames(train_full_xgb), colnames(test_xgb))
train_full_xgb <- train_full_xgb[, common_cols]
test_xgb <- test_xgb[, common_cols]

cat("Training matrix dimensions:", dim(train_full_xgb), "\n")
cat("Test matrix dimensions:", dim(test_xgb), "\n")

dtrain_full <- xgb.DMatrix(data = train_full_xgb, label = train_full$selling_price)
dtest <- xgb.DMatrix(data = test_xgb)

# Train final XGBoost model
set.seed(123)
xgb_final <- xgb.train(
  params = params,
  data = dtrain_full,
  nrounds = best_nrounds,
  verbose = FALSE
)

# Make predictions
predictions_final <- predict(xgb_final, dtest)

# Create submission file
submission <- data.frame(
  ID = test$ID,
  prediction = predictions_final
)

write.csv(submission, "submission_Malvezzi.csv", row.names = FALSE)
cat("Submission file created: submission_Malvezzi.csv\n")
