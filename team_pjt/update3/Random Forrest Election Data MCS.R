## Insurance claim prediction

## Load packages
require(shorty)

if(!require(sqldf)){
  install.packages("sqldf")
  require(sqldf)
}

if(!require(lubridate)){
  install.packages("lubridate")
  require(lubridate)
}

if(!require(tidyverse)){
  install.packages("tidyverse")
  require(tidyverse)
}

if(!require(readxl)){
  install.packages("readxl")
  require(readxl)
}

if(!require(Amelia)){
  install.packages("Amelia")
  require(Amelia)
}

if(!require(tidymodels)){
  install.packages("tidymodels")
  require(tidymodels)
}

if(!require(caTools)){
  install.packages("caTools")
  require(caTools)
}

if(!require(pROC)){
  install.packages("pROC")
  require(pROC)
}

if(!require(brglm2)){
  install.packages("brglm2")
  require(brglm2)
}

if(!require(randomForest)){
  install.packages("randomForest")
  require(randomForest)
}

if(!require(caret)){
  install.packages("caret")
  require(caret)
}


#please update the path

setwd("G:/내 드라이브/온라인석사/2025 Spring/IST687/team_pjt")
# setwd("~/Syracuse Homework/Intro to Data Science/Project/Datasets/County Presidential Election Returns 2000-2020")
df_countypres <- read_csv("countypres_2000-2020.csv")

# setwd("~/Syracuse Homework/Intro to Data Science/Project/Datasets/US Census and Election Results (2000-2020)")
df_census <- read_csv( "county_census_and_election_result.csv", 
                       col_types = cols(year = col_character(), 
                                        county_fips = col_character()))
## read in meta data names
meta_data <- read_csv("meta_data.csv")

## replace % with percentage
new_names <- str_replace(meta_data$Description, "%","Percent")

## Replace headers for first 37 columns
colnames(df_census)[1:37] <- new_names

## leverage janitor to normalize names with Underscores for whitespaces
df_census <- clean_names(df_census)



colSums(is.na(df_countypres))
nrow(df_countypres)

# There are no county_fips data in STATEWIDE WRITEIN, MAINE UOCAVA, FEDERAL PRECINCT
na_cols <- df_countypres %>%
  filter(is.na(county_fips)) %>%
  distinct(county_name)

# There are 52 (0.07%) null in county_fips. So, we can disregard the data
nrow(df_countypres %>%
       filter(is.na(county_fips)))

#I deleted null county-fips. The quantity is small, so we can disregard them.
df_countypres_clean <- df_countypres %>%
  filter(!county_name %in% na_cols$county_name)

# count mode per year: except 2020, there are only total data in mode column
df_countypres_clean %>%
  group_by(year) %>%
  count(mode)

# Filter only TOTAL mode
df_countypres_total <- df_countypres_clean %>% 
  filter(mode == "TOTAL")

df_census_del <-df_census %>%
  select(-state_po, -county_name, -democrat, -green, -liberitarian, -other, -republican, -winner)

colnames(df_census_del)
colnames(df_countypres_total)


merged_df <- merge(df_countypres_total, df_census_del, by.x = c("county_fips", "year"), by.y = c("county_fip_code", "year"))

merged_df <- merged_df %>%
  group_by(year, county_fips) %>%
  mutate(winner = party[which.max(candidatevotes)]) %>%
  ungroup()

# column_frame(merged_df)

merged_df_winners <- merged_df %>% 
  select(1,13:48) %>% 
  distinct_all()

## Split the data into test and train data
set.seed(123)
split_ds <- sample.split(merged_df_winners$winner, .70)
train <- subset(merged_df_winners, split_ds == TRUE)
test <- subset(merged_df_winners, split_ds == FALSE)

## Scale the predictors
train_scaled <- train %>% mutate(across(where(is.numeric), scale))
test_scaled <- test %>% mutate(across(where(is.numeric), scale))




# train_data <- merged_df %>% filter(year < 2020)
# test_data <- merged_df %>% filter(year == 2020)

set.seed(123)

## Random Forest Model
rf_model <- randomForest(as.factor(winner) ~ ., data = train_scaled, ntree = 100, mtry = 3, importance = TRUE)

## Predictions and Evaluation
predictions <- predict(rf_model, test_scaled)
conf_matrix <- confusionMatrix(as.factor(predictions), as.factor(test_scaled$winner))
print(conf_matrix)


cmt <- as.data.frame(conf_matrix$table)

og_plot <- ggplot(data = cmt, aes(x = Reference, y = Prediction, fill = Freq)) +
  geom_tile() +
  geom_text(aes(label = Freq), vjust = 1) +
  scale_fill_gradient(low = "white", high = "red") +
  labs(title = "All Data 2000-2020 Prediction Result", x = "Actual", y = "Predicted"
       ,subtitle = "Original Model") +
  theme_minimal()


## Variable Importance
importance(rf_model)
varImpPlot(rf_model)

##*****************************************************************************************************************


##cross validation

## this will help ensure the model learns generally not memorize patterns
## attempt to avoid overfitting

set.seed(123)

train_control <- trainControl(method = "cv", number = 5)  # 5-Fold Cross Validation
rf_cv <- train(as.factor(winner) ~ ., data = train_scaled, 
               method = "rf", 
               trControl = train_control, 
               importance = TRUE)


predictions_cv <- predict(rf_cv, test_scaled)
conf_matrix_cv <- confusionMatrix(as.factor(predictions_cv), as.factor(test_scaled$winner))
print(conf_matrix)


mt <- as.data.frame(conf_matrix_cv$table)

cv_plot <- ggplot(data = mt, aes(x = Reference, y = Prediction, fill = Freq)) +
  geom_tile() +
  geom_text(aes(label = Freq), vjust = 1) +
  scale_fill_gradient(low = "white", high = "red") +
  labs(title = "All Data 2000-2020 Prediction Result", x = "Actual", y = "Predicted"
       ,subtitle = "Cross Validation Model") +
  theme_minimal()



##*************************************************************************************************
## reduce rows to use only most important


set.seed(123)

importance_df <- as.data.frame(importance(rf_model)) %>% arrange(desc(MeanDecreaseGini))
least_important <- rownames(importance_df)[order(importance_df$MeanDecreaseGini)][1:10]  # Select bottom 10 features

## Remove least important features from training & testing sets
train_refined <- train_scaled %>% select(-all_of(least_important))
test_refined <- test_scaled %>% select(-all_of(least_important))

## Apply Recursive Feature Elimination (RFE)
rfe_ctrl <- rfeControl(functions = rfFuncs, method = "cv", number = 5)

rfe_result <- rfe(x = train_refined[, -which(names(train_refined) == "winner")], 
                  y = as.factor(train_refined$winner), 
                  sizes = seq(5, min(ncol(train_refined) - 1, 15), by = 5), 
                  rfeControl = rfe_ctrl)

best_vars <- predictors(rfe_result)  # Extract best predictors

## Keep only selected features
train_rfe <- train_scaled[, c(best_vars, "winner")]
test_rfe <- test_scaled[, c(best_vars, "winner")]

## Tune Hyperparameters
## mtry is the feature selection, which helps pick the best one to split on and increase diversification of branches

best_mtry <- tuneRF(train_rfe[, -which(names(train_rfe) == "winner")], as.factor(train_rfe$winner), 
                    stepFactor = 1.2, improve = 0.01)

## Train Optimized Random Forest Model
rf_final <- randomForest(as.factor(winner) ~ ., data = train_rfe, 
                         ntree = 100, 
                         mtry = 6, 
                         nodesize = 5, 
                         importance = TRUE)

## Validate Model Performance
predictions_final <- predict(rf_final, test_rfe)
conf_matrix_final <- confusionMatrix(as.factor(predictions_final), as.factor(test_rfe$winner))

# Print confusion matrix and accuracy
print(conf_matrix_final)
accuracy <- sum(diag(conf_matrix_final$table)) / sum(conf_matrix_final$table)
print(paste("Test Accuracy:", round(accuracy, 3)))

## Check Out-of-Bag (OOB) Error
print(rf_final$err.rate)

#Visualize Variable Importance
varImpPlot(rf_final)



rfe_table <- as.data.frame(conf_matrix_final$table)

rfe_plot <- ggplot(data = rfe_table, aes(x = Reference, y = Prediction, fill = Freq)) +
  geom_tile() +
  geom_text(aes(label = Freq), vjust = 1) +
  scale_fill_gradient(low = "white", high = "red") +
  labs(title = "All Data 2000-2020 Prediction Result", x = "Actual", y = "Predicted"
       ,subtitle = "Recursive Feature Elimination Plot") +
  theme_minimal()


cm_plots <- (og_plot | cv_plot | rfe_plot)

cm_plots







## other checks

# Training set accuracy
train_predictions <- predict(rf_final, train_rfe)
train_conf_matrix <- confusionMatrix(as.factor(train_predictions), as.factor(train_rfe$winner))
train_accuracy <- sum(diag(train_conf_matrix$table)) / sum(train_conf_matrix$table)
print(paste("Training Accuracy:", round(train_accuracy, 3)))

# Test set accuracy
test_predictions <- predict(rf_final, test_rfe)
test_conf_matrix <- confusionMatrix(as.factor(test_predictions), as.factor(test_rfe$winner))
test_accuracy <- sum(diag(test_conf_matrix$table)) / sum(test_conf_matrix$table)
print(paste("Test Accuracy:", round(test_accuracy, 3)))



print(rf_final$err.rate)  # Check OOB error rate over iterations


library(pROC)

# Check class levels to ensure correct mapping
print(levels(as.factor(test_rfe$winner))  )

# Convert target variable to binary (0/1)
test_rfe$winner_binary <- ifelse(test_rfe$winner == "REPUBLICAN", 1, 0)

# Extract probability for "REPUBLICAN" (or correct class label)
roc_curve <- roc(test_rfe$winner_binary, pred_probs[, "REPUBLICAN"])  
auc_score <- auc(actual = test_rfe$winner_binary, predicted =  pred_probs[, "REPUBLICAN"])

print(paste("AUC Score:", round(auc_score, 3)))
plot(roc_curve, col="blue", main="ROC Curve for Model Validation")



## Random Dropping of variables
set.seed(999)
random_features <- sample(names(train_rfe), 10)  # Randomly remove 10 columns
train_reduced <- train_rfe %>% select(-all_of(random_features))
test_reduced <- test_rfe %>% select(-all_of(random_features))

rf_test <- randomForest(as.factor(winner) ~ ., data = train_reduced, ntree = 100, mtry = 3, importance = TRUE)

# Compare test accuracy
predictions_reduced <- predict(rf_test, test_reduced)
conf_matrix_reduced <- confusionMatrix(as.factor(predictions_reduced), as.factor(test_reduced$winner))
test_acc_reduced <- sum(diag(conf_matrix_reduced$table)) / sum(conf_matrix_reduced$table)

print(paste("Test Accuracy After Feature Dropout:", round(test_acc_reduced, 3)))





