install.packages("tidymodels")
install.packages("tidyverse")
install.packages("kknn")

library(tidymodels)
library(tidyverse)

clean_train_data <- read.csv("clean_train_data.csv")

clean_train_data$Personality <- as.factor(clean_train_data$Personality)

clean_train_data$Stage_fear <- as.factor(clean_train_data$Stage_fear)

clean_train_data$Drained_after_socializing <-
  as.factor(clean_train_data$Drained_after_socializing)

clean_train_data <- clean_train_data %>%
  select(-id)

set.seed(123)

data_split <- initial_split(
  clean_train_data,
  prop = 0.80,
  strata = Personality
)

train_data <- training(data_split)

test_data <- testing(data_split)

knn_recipe <- recipe(Personality ~ ., data = train_data) %>%
   step_impute_median(all_numeric_predictors()) %>%
   step_impute_mode(all_nominal_predictors()) %>%
   step_dummy(all_nominal_predictors()) %>%
   step_normalize(all_numeric_predictors())
 
knn_model <- nearest_neighbor(
    neighbors = 17,
    weight_func = "rectangular",
    dist_power = 2
) %>%
     
    set_engine("kknn") %>%
       
    set_mode("classification")
knn_workflow <- workflow() %>%
    
    add_recipe(knn_recipe) %>%
       
    add_model(knn_model)

knn_fit <- fit(
    knn_workflow,
    data = train_data
)
predictions <- predict(
      knn_fit,
      new_data = test_data
)
results <- bind_cols(
    test_data %>% select(Personality),
    predictions
)

View(results)
metrics(
  results,
  truth = Personality,
  estimate = .pred_class
)
conf_mat(
  results,
  truth = Personality,
  estimate = .pred_class
)
#How I found the best k value was 17
knn_tune <- nearest_neighbor(
   neighbors = tune(),
   weight_func = "rectangular",
   dist_power = 2
) %>%
   set_engine("kknn") %>%
   set_mode("classification")
tune_workflow <- workflow() %>%
    add_recipe(knn_recipe) %>%
    add_model(knn_tune)
set.seed(123)

folds <- vfold_cv(
    train_data,
    v = 5,
    strata = Personality
)
k_grid <- grid_regular(
    neighbors(range = c(3, 25)),
    levels = 12
)
 
knn_results <- tune_grid(
    tune_workflow,
    resamples = folds,
    grid = k_grid,
    metrics = metric_set(accuracy)
)
collect_metrics(knn_results)

best_k <- select_best(
  knn_results,
  metric = "accuracy"
)

best_k