library(tidyverse)
library(dplyr)
library(tidymodels)
library(discrim)
library(naivebayes)
library(rpart)

test_data <- read_csv("Data/test.csv")
train_data <- read_csv("Data/train.csv")

glimpse(train_data)
colSums(is.na(train_data))

clean_train_data <- train_data %>% mutate(
  Time_spent_Alone = replace_na(Time_spent_Alone, median(Time_spent_Alone, na.rm = TRUE)),
  Social_event_attendance = replace_na(Social_event_attendance, median(Social_event_attendance, na.rm = TRUE)),
  Going_outside = replace_na(Going_outside, median(Going_outside, na.rm = TRUE)),
  Friends_circle_size = replace_na(Friends_circle_size, median(Friends_circle_size, na.rm = TRUE)),
  Post_frequency = replace_na(Post_frequency, median(Post_frequency, na.rm = TRUE)),
  
  Stage_fear = replace_na(Stage_fear, "No"),
  Stage_fear = factor(Stage_fear, levels = c("No", "Yes")),
  Drained_after_socializing = replace_na(Drained_after_socializing, "No"),
  Drained_after_socializing = factor(Drained_after_socializing, levels = c("No", "Yes"))
)

sum(is.na(clean_train_data))


# ==============================================================================
# SHARED DATA SPLIT (Keep this the same across all models for fair comparison)
# ==============================================================================

clean_train_data <- clean_train_data %>%
  mutate(Personality = as.factor(Personality))

set.seed(42)
data_split <- initial_split(clean_train_data, prop = 0.8, strata = Personality)
train_set <- training(data_split)
valid_set <- testing(data_split)


# ==============================================================================
# START MODELING LOGIC: LOGISTIC REGRESSION
# ==============================================================================

lr_recipe <- recipe(
  Personality ~ Time_spent_Alone + Social_event_attendance +
    Going_outside + Friends_circle_size + Post_frequency +
    Stage_fear + Drained_after_socializing,
  data = train_set
) %>%
  step_normalize(all_numeric_predictors()) %>%
  step_dummy(all_nominal_predictors())

lr_model <- logistic_reg() %>%
  set_engine("glm") %>%
  set_mode("classification")

lr_wf <- workflow() %>%
  add_recipe(lr_recipe) %>%
  add_model(lr_model)

lr_fit <- fit(lr_wf, data = train_set)

lr_predictions <- predict(lr_fit, new_data = valid_set, type = "class")
lr_results <- bind_cols(valid_set, lr_predictions)

lr_accuracy <- yardstick::accuracy(lr_results, truth = Personality, estimate = .pred_class)
print(lr_accuracy)

# ==============================================================================
# END MODELING LOGIC: LOGISTIC REGRESSION
# ==============================================================================


# ==============================================================================
# START MODELING LOGIC: NAIVE BAYES
# ==============================================================================

nb_recipe <- recipe(
  Personality ~ Time_spent_Alone + Social_event_attendance +
    Going_outside + Friends_circle_size + Post_frequency +
    Stage_fear + Drained_after_socializing,
  data = train_set
)

nb_model <- naive_Bayes() %>%
  set_engine("naivebayes") %>%
  set_mode("classification")

nb_wf <- workflow() %>%
  add_recipe(nb_recipe) %>%
  add_model(nb_model)

nb_fit <- fit(nb_wf, data = train_set)

nb_predictions <- predict(nb_fit, new_data = valid_set, type = "class")
nb_results <- bind_cols(valid_set, nb_predictions)

nb_accuracy <- yardstick::accuracy(nb_results, truth = Personality, estimate = .pred_class)
print(nb_accuracy)

# ==============================================================================
# END MODELING LOGIC: NAIVE BAYES
# ==============================================================================


# ==============================================================================
# START MODELING LOGIC: DECISION TREE
# ==============================================================================

dt_recipe <- recipe(
  Personality ~ Time_spent_Alone + Social_event_attendance +
    Going_outside + Friends_circle_size + Post_frequency +
    Stage_fear + Drained_after_socializing,
  data = train_set
)

dt_model <- decision_tree(cost_complexity = 0.01, tree_depth = 5, min_n = 20) %>%
  set_engine("rpart") %>%
  set_mode("classification")

dt_wf <- workflow() %>%
  add_recipe(dt_recipe) %>%
  add_model(dt_model)

set.seed(42)
dt_fit <- fit(dt_wf, data = train_set)

dt_predictions <- predict(dt_fit, new_data = valid_set, type = "class")
dt_results <- bind_cols(valid_set, dt_predictions)

dt_accuracy <- yardstick::accuracy(dt_results, truth = Personality, estimate = .pred_class)
print(dt_accuracy)

# ==============================================================================
# END MODELING LOGIC: DECISION TREE
# ==============================================================================