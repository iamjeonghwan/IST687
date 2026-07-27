
library(tidyverse)
library(readr)

#please update the path
path = 'G:/내 드라이브/온라인석사/2025 Spring/IST687/team_pjt'
list.files(path)

#We imported county-level presidential vote data from 2000 to 2020, and census/demographic information including historical election results.
df_countypres <- read_csv(file.path(path, "countypres_2000-2020.csv"))
df_census <- read_csv(file.path(path, "county_census_and_election_result.csv"))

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
#We removed rows with missing county_fips values, which only account for 0.07% of the data
df_countypres_clean <- df_countypres %>%
  filter(!county_name %in% na_cols$county_name)

# count mode per year: except 2020, there are only total data in mode column
df_countypres_clean %>%
  group_by(year) %>%
  count(mode)

# Filter only TOTAL mode
# We only retained rows where the vote mode is TOTAL to focus on overall county-level voting, excluding absentee or early voting breakdowns.
# Because other voting method is not in the data except 2020

df_countypres_total <- df_countypres_clean %>% 
  filter(mode == "TOTAL")

df_census_del <-df_census %>%
  select(-state_po, -county_name, -democrat, -green, -liberitarian, -other, -republican, -winner)

# We merged the cleaned election dataset with demographic features by county_fips and year.
merged_df <- merge(df_countypres_total, df_census_del, by.x = c("county_fips", "year"), by.y = c("county_fips", "year"))

# For each county and year, we computed the winning party based on the candidate with the most votes.
merged_df <- merged_df %>%
  group_by(year, county_fips) %>%
  mutate(winner = party[which.max(candidatevotes)]) %>%
  ungroup()

# We used all elections before 2020 as training data, and only the 2020 election for testing to evaluate prediction performance post-COVID.
train_data <- merged_df %>% filter(year < 2020)
test_data <- merged_df %>% filter(year == 2020)


# The features (X_train, X_test) include only numeric demographic excluding IDs and vote counts.
X_train <- train_data %>%
  select(where(is.numeric)) %>%
  select(-year, -county_fips, -candidatevotes, -totalvotes)

X_test <- test_data %>%
  select(where(is.numeric)) %>%
  select(-year, -county_fips, -candidatevotes, -totalvotes)

# The target (y_train, y_test) is the party that won each county.
y_train <- train_data$winner
y_test <- test_data$winner

library(randomForest)

# We trained a Random Forest classifier using demographic features to predict county-level winners.
set.seed(123)
rf_model <- randomForest(x = X_train, y = as.factor(y_train), importance = TRUE, ntrees = 100, mtry = 3)

# The model then predicts outcomes for the year 2020, which is used to evaluate how well the model generalizes to a pandemic-affected election.
y_pred <- predict(rf_model, newdata = X_test)

library(caret)

# We computed confusion matrix and F1 score (Democrat as positive class) to assess prediction performance in 2020.
conf_mat <- confusionMatrix(as.factor(y_pred), as.factor(y_test))
print(conf_mat)

precision <- posPredValue(as.factor(y_pred), as.factor(y_test), positive = "DEMOCRAT")
recall <- sensitivity(as.factor(y_pred), as.factor(y_test), positive = "DEMOCRAT")
f1_score <- 2 * (precision * recall) / (precision + recall)
print(paste("2020 Prediction F1 Score (Democrat base):", round(f1_score, 4)))

library(ggplot2)

conf_matrix_table <- as.data.frame(conf_mat$table)
ggplot(data = conf_matrix_table, aes(x = Reference, y = Prediction, fill = Freq)) +
  geom_tile() +
  geom_text(aes(label = Freq), vjust = 1) +
  scale_fill_gradient(low = "white", high = "red") +
  labs(title = "2020 Prediction Result", x = "Actual", y = "Predicted") +
  theme_minimal()

importance_df <- as.data.frame(importance(rf_model))
importance_df$Feature <- rownames(importance_df)

importance_df %>%
  arrange(desc(MeanDecreaseGini)) %>%
  ggplot(aes(x = reorder(Feature, MeanDecreaseGini), y = MeanDecreaseGini)) +
  geom_col() +
  coord_flip() +
  labs(title = "Feature Importance", x = "Feature", y = "Importance") +
  theme_minimal()

# F1 Score is high, so we can tell that there is no change because of pandemic.

