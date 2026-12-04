# Random Forest model for the Introverts vs. Extroverts project
# Uses the same train.csv dataset and stratified 80/20 split (seed = 42).

# Install required packages if they are not already available.
required_packages <- c("tidymodels", "ranger", "readr")
missing_packages <- required_packages[
  !vapply(required_packages, requireNamespace, logical(1), quietly = TRUE)
]
if (length(missing_packages) > 0) {
  install.packages(missing_packages)
}

library(tidymodels)
library(ranger)
library(readr)

# 1. Load the dataset
# When prompted, select the project's train.csv file.
data <- read_csv(file.choose(), show_col_types = FALSE)

# 2. Prepare the target and predictors
# The ID column is not used as a predictor.
data <- data %>%
  select(-id) %>%
  mutate(
    Personality = factor(
      Personality,
      levels = c("Introvert", "Extrovert")
    )
  )

# 3. Create a stratified train/validation split
set.seed(42)
data_split <- initial_split(data, prop = 0.80, strata = Personality)
train_data <- training(data_split)
test_data  <- testing(data_split)

# 4. Preprocess missing values.
# Random Forest (ranger) can use categorical predictors directly,
# so dummy encoding and numeric scaling are not required here.
rf_recipe <- recipe(Personality ~ ., data = train_data) %>%
  step_impute_median(all_numeric_predictors()) %>%
  step_unknown(all_nominal_predictors(), new_level = "Unknown") %>%
  step_novel(all_nominal_predictors(), new_level = "Novel")

# 5. Define the Random Forest model
rf_spec <- rand_forest(
  mtry = 3,
  trees = 500,
  min_n = 5
) %>%
  set_engine("ranger", importance = "impurity") %>%
  set_mode("classification")

rf_workflow <- workflow() %>%
  add_recipe(rf_recipe) %>%
  add_model(rf_spec)

# 6. Train the model
set.seed(42)
rf_fit <- fit(rf_workflow, data = train_data)

# 7. Predict the validation set
rf_predictions <- bind_cols(
  test_data %>% select(Personality),
  predict(rf_fit, new_data = test_data, type = "class"),
  predict(rf_fit, new_data = test_data, type = "prob")
)

# 8. Calculate validation metrics
class_metrics <- metric_set(accuracy, precision, recall, f_meas)

rf_class_results <- class_metrics(
  rf_predictions,
  truth = Personality,
  estimate = .pred_class,
  event_level = "first"
)

rf_auc_result <- roc_auc(
  rf_predictions,
  truth = Personality,
  .pred_Introvert,
  event_level = "first"
)

rf_validation_results <- bind_rows(
  rf_class_results,
  rf_auc_result
)

print(rf_validation_results)

# 9. Display the confusion matrix
rf_confusion_matrix <- conf_mat(
  rf_predictions,
  truth = Personality,
  estimate = .pred_class
)
print(rf_confusion_matrix)

# 10. Run 5-fold cross-validation on the training data
set.seed(42)
rf_folds <- vfold_cv(train_data, v = 5, strata = Personality)

rf_cv_results <- fit_resamples(
  rf_workflow,
  resamples = rf_folds,
  metrics = metric_set(accuracy, precision, recall, f_meas, roc_auc),
  control = control_resamples(save_pred = TRUE)
)

rf_cv_metrics <- collect_metrics(rf_cv_results)
print(rf_cv_metrics)

# 11. Save model and results in the current working directory
saveRDS(rf_fit, "random_forest_model.rds")
write_csv(rf_predictions, "random_forest_validation_predictions.csv")
write_csv(rf_validation_results, "random_forest_validation_metrics.csv")
write_csv(rf_cv_metrics, "random_forest_cv_metrics.csv")

# 12. Extract and display feature importance
# This is model-specific importance, not a causal explanation.
rf_engine <- extract_fit_parsnip(rf_fit)$fit
rf_importance <- enframe(
  ranger::importance(rf_engine),
  name = "Feature",
  value = "Importance"
) %>%
  arrange(desc(Importance))

print(rf_importance)
write_csv(rf_importance, "random_forest_feature_importance.csv")
