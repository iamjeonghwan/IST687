# 1. Load Library
library(tidyverse)
library(randomForest)
library(caret)
library(ggplot2)
library(tigris)
library(sf)

# 2. Data Load
census_df <- read_csv("C:/Users/03139/Downloads/IST687/team_pjt/county_census_and_election_result.csv")
election_df <- read_csv("C:/Users/03139/Downloads/IST687/team_pjt/countypres_2000-2020.csv")

is.na(census_df)

# 3. delete "winner" column in census_df
census_df <- census_df %>% select(-winner)

# 4. Preprocessing election data 
election_df <- election_df %>%
  filter(!is.na(county_fips)) %>%
  mutate(county_fips = as.integer(county_fips))
census_df <- census_df %>%
  mutate(county_fips = as.integer(county_fips))

# 5. summarize candidate votes data
votes_summary <- election_df %>%
  group_by(year, county_fips, party) %>%
  summarise(candidatevotes = sum(candidatevotes, na.rm = TRUE)) %>%
  pivot_wider(names_from = party, values_from = candidatevotes, values_fill = 0)

# 6. Make winner column (DEMOCRAT vs REPUBLICAN)
votes_summary <- votes_summary %>%
  mutate(winner = ifelse(DEMOCRAT >= REPUBLICAN, "DEMOCRAT", "REPUBLICAN"))

# 7. Sum of other Parties
other_parties <- votes_summary %>%
  select(-year, -county_fips, -DEMOCRAT, -REPUBLICAN, -winner)
votes_summary$OTHER <- rowSums(other_parties)

# 8. Merge census and votes_summary
merged_df <- census_df %>%
  left_join(votes_summary, by = c("year", "county_fips")) %>%
  filter(!is.na(winner))

# 9. Split Tran and Test Data
train_data <- merged_df %>% filter(year < 2020)
test_data <- merged_df %>% filter(year == 2020)

# 10. Split Feature (X) and Target (Y)
X_train <- train_data %>% select(where(is.numeric)) %>% 
  select(-year, -county_fips, -DEMOCRAT, -REPUBLICAN, -OTHER)
y_train <- train_data$winner

X_test <- test_data %>% select(where(is.numeric)) %>% 
  select(-year, -county_fips, -DEMOCRAT, -REPUBLICAN, -OTHER)
y_test <- test_data$winner

# 11. Random Forest
set.seed(123)
rf_model <- randomForest(x = X_train, y = as.factor(y_train), importance = TRUE)

# 12. 2020 Prediction
y_pred <- predict(rf_model, newdata = X_test)

# 13. Evaluation
conf_mat <- confusionMatrix(as.factor(y_pred), as.factor(y_test))
print(conf_mat)

# 14. F1 Score (Based on Democrat)
precision <- posPredValue(as.factor(y_pred), as.factor(y_test), positive = "DEMOCRAT")
recall <- sensitivity(as.factor(y_pred), as.factor(y_test), positive = "DEMOCRAT")
f1_score <- 2 * (precision * recall) / (precision + recall)
print(paste("2020 Prediction F1 Score (Democrat base):", round(f1_score, 4)))

# 15. Confusion Matrix
conf_matrix_table <- as.data.frame(conf_mat$table)
ggplot(data = conf_matrix_table, aes(x = Reference, y = Prediction, fill = Freq)) +
  geom_tile() +
  geom_text(aes(label = Freq), vjust = 1) +
  scale_fill_gradient(low = "white", high = "red") +
  labs(title = "2020 President Election Prediction Result (Confusion Matrix)", x = "Actual", y = "Predicted") +
  theme_minimal()

# 16. Feature Importance
importance_df <- as.data.frame(importance(rf_model))
importance_df$Feature <- rownames(importance_df)

importance_df %>%
  arrange(desc(MeanDecreaseGini)) %>%
  ggplot(aes(x = reorder(Feature, MeanDecreaseGini), y = MeanDecreaseGini)) +
  geom_col() +
  coord_flip() +
  labs(title = "Feature Importance (2020 President Prediction)", x = "Feature", y = "Importance (Gini Decrease)") +
  theme_minimal()

# Paste Prediction Result to test_data
test_results <- test_data %>% mutate(predicted = y_pred)

# Sum by predict result votes
vote_totals <- test_results %>%
  group_by(predicted) %>%
  summarise(total_dem_votes = sum(DEMOCRAT, na.rm = TRUE),
            total_rep_votes = sum(REPUBLICAN, na.rm = TRUE))

# Final Winner
winner <- ifelse(sum(vote_totals$total_dem_votes) >= sum(vote_totals$total_rep_votes), "DEMOCRAT", "REPUBLICAN")
print(paste("2020 Prediction, Winner is:", winner))
