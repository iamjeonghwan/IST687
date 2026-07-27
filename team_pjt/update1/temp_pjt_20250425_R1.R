# Install and load packages
# install.packages(c("tidyverse", "randomForest", "caret"))
library(tidyverse)
library(randomForest)
library(caret)

# Load data from file
census_df <- read_csv("C:/Users/03139/Downloads/IST687/team_pjt/county_census_and_election_result.csv")
election_df <- read_csv("C:/Users/03139/Downloads/IST687/team_pjt/countypres_2000-2020.csv")

# convert county_fips to integer and delete null values
election_df <- election_df %>% filter(!is.na(county_fips))
election_df$county_fips <- as.integer(election_df$county_fips)
census_df$county_fips <- as.integer(census_df$county_fips)

# make pivot table: summation of candidatevotes by parties
votes_summary <- election_df %>%
  group_by(year, county_fips, party) %>%
  summarise(candidatevotes = sum(candidatevotes, na.rm = TRUE)) %>%
  pivot_wider(names_from = party, values_from = candidatevotes, values_fill = 0)

# winner: which is bigger between DEMOCRAT and REPULICAN
votes_summary <- votes_summary %>%
  mutate(winner = ifelse(DEMOCRAT >= REPUBLICAN, "DEMOCRAT", "REPUBLICAN"))

# summation of other parties
other_parties <- votes_summary %>%
  select(-year, -county_fips, -DEMOCRAT, -REPUBLICAN, -winner)
votes_summary$OTHER <- rowSums(other_parties)

# merge two data with year and county_fips
merged_df <- census_df %>%
  left_join(votes_summary, by = c("year", "county_fips"))

merged_df <- merged_df %>% rename(winner = winner.y)
merged_df <- merged_df %>% filter(!is.na(winner))

# data shuffle and split data to train and test
set.seed(123)
merged_shuffled <- merged_df %>% sample_frac(1)

train_n <- floor(0.8 * nrow(merged_shuffled))
train_data <- merged_shuffled[1:train_n, ]
test_data <- merged_shuffled[(train_n + 1):nrow(merged_shuffled), ]

# separate data to feature(X) and target(y)
X_train <- train_data %>% select(where(is.numeric)) %>% select(-year, -county_fips, -winner.x)
y_train <- train_data$winner

X_test <- test_data %>% select(where(is.numeric)) %>% select(-year, -county_fips, -winner.x)
y_test <- test_data$winner

# Random Forest for Classification
rf_model <- randomForest(x = X_train, y = as.factor(y_train))

# Predict
y_pred <- predict(rf_model, newdata = X_test)

# Evaluation
conf_mat <- confusionMatrix(as.factor(y_pred), as.factor(y_test))
print(conf_mat)

# F1 Score
precision <- posPredValue(as.factor(y_pred), as.factor(y_test), positive = "DEMOCRAT")
#conf_mat$byClass["Precision"]
recall <- sensitivity(as.factor(y_pred), as.factor(y_test), positive = "DEMOCRAT")
#conf_mat$byClass["Recall"]
f1_score <- 2 * (precision * recall) / (precision + recall)
#conf_mat$byClass["F1"]
print(paste("F1 Score (Democrat):", round(f1_score, 4)))

# 혼동 행렬 시각화
library(ggplot2)
conf_matrix_table <- as.data.frame(conf_mat$table)
ggplot(data = conf_matrix_table, aes(x = Reference, y = Prediction, fill = Freq)) +
  geom_tile() +
  geom_text(aes(label = Freq), vjust = 1) +
  scale_fill_gradient(low = "white", high = "blue") +
  labs(title = "Confusion Matrix", x = "Actual", y = "Predicted") +
  theme_minimal()
