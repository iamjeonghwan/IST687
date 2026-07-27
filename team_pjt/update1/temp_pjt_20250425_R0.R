# R code converted from Python notebook (IST687_teamPJT1)

# 필요한 패키지 설치 및 불러오기
install.packages(c("tidyverse", "randomForest", "caret"))
library(tidyverse)
library(randomForest)
library(caret)

# 데이터 불러오기 (파일 경로 수정 필요)
census_df <- read_csv("C:/Users/03139/Downloads/IST687/team_pjt/county_census_and_election_result.csv")
election_df <- read_csv("C:/Users/03139/Downloads/IST687/team_pjt/countypres_2000-2020.csv")

# 데이터 미리보기
head(census_df)
head(election_df)

# 결측치 확인
colSums(is.na(election_df))

# county_fips를 int로 변환 (NA 제거)
election_df <- election_df %>% filter(!is.na(county_fips))
election_df$county_fips <- as.integer(election_df$county_fips)
census_df$county_fips <- as.integer(census_df$county_fips)

# 피벗 테이블 만들기: 정당별 득표 합계
votes_summary <- election_df %>%
  group_by(year, county_fips, party) %>%
  summarise(candidatevotes = sum(candidatevotes, na.rm = TRUE)) %>%
  pivot_wider(names_from = party, values_from = candidatevotes, values_fill = 0)

# winner 결정 (Democrat, Republican 중 큰 값)
votes_summary <- votes_summary %>%
  mutate(winner = ifelse(DEMOCRAT >= REPUBLICAN, "DEMOCRAT", "REPUBLICAN"))

# 기타 정당 득표수 합산
other_parties <- votes_summary %>%
  select(-year, -county_fips, -DEMOCRAT, -REPUBLICAN, -winner)
votes_summary$OTHER <- rowSums(other_parties)

# 병합하기
merged_df <- census_df %>%
  left_join(votes_summary, by = c("year", "county_fips"))

# 모델링용 데이터 준비
exclude_cols <- c("year", "county_fips", "state_po", "county_name", "winner", "democrat", "republican", "green", "liberitarian", "other")
features <- merged_df %>%
  select(-all_of(exclude_cols)) %>%
  select(where(is.numeric))

merged_df <- merged_df %>%
  rename(winner = winner.y)

merged_df <- merged_df %>% filter(!is.na(winner))

X <- features
y <- merged_df$winner


# 학습/테스트 데이터 분리
train_idx <- which(merged_df$year < 2020)
test_idx <- which(merged_df$year == 2020)

X_train <- X[train_idx, ]
y_train <- y[train_idx]
X_test <- X[test_idx, ]
y_test <- y[test_idx]

# 랜덤 포레스트 모델 학습
rf_model <- randomForest(x = X_train, y = as.factor(y_train))

# 예측하기
y_pred <- predict(rf_model, newdata = X_test)

# 평가하기
conf_mat <- confusionMatrix(as.factor(y_pred), as.factor(y_test))
print(conf_mat)

# F1 Score 계산
precision <- posPredValue(as.factor(y_pred), as.factor(y_test), positive = "DEMOCRAT")
recall <- sensitivity(as.factor(y_pred), as.factor(y_test), positive = "DEMOCRAT")
f1_score <- 2 * (precision * recall) / (precision + recall)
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
