# 라이브러리 불러오기
library(tidyverse)
library(randomForest)
library(caret)
library(ggplot2)

# 데이터 불러오기
census_df <- read_csv("C:/Users/03139/Downloads/IST687/team_pjt/county_census_and_election_result.csv")
election_df <- read_csv("C:/Users/03139/Downloads/IST687/team_pjt/countypres_2000-2020.csv")

# census_df에서 기존 winner 제거 (안쓰니까)
census_df <- census_df %>% select(-winner)

# election_df 전처리
election_df <- election_df %>%
  filter(!is.na(county_fips)) %>%   # county_fips 결측치 제거
  mutate(county_fips = as.integer(county_fips))   # 정수형 변환
census_df <- census_df %>%
  mutate(county_fips = as.integer(county_fips))   # census도 정수형 변환

# 투표수 요약 테이블 만들기
votes_summary <- election_df %>%
  group_by(year, county_fips, party) %>%
  summarise(candidatevotes = sum(candidatevotes, na.rm = TRUE)) %>%
  pivot_wider(names_from = party, values_from = candidatevotes, values_fill = 0)

# winner(승자) 컬럼 생성 (DEMOCRAT vs REPUBLICAN 비교)
votes_summary <- votes_summary %>%
  mutate(winner = ifelse(DEMOCRAT >= REPUBLICAN, "DEMOCRAT", "REPUBLICAN"))

# 기타 정당 득표수 합산
other_parties <- votes_summary %>%
  select(-year, -county_fips, -DEMOCRAT, -REPUBLICAN, -winner)
votes_summary$OTHER <- rowSums(other_parties)

# census 데이터와 votes_summary 병합
merged_df <- census_df %>%
  left_join(votes_summary, by = c("year", "county_fips"))

# 병합 후, winner가 NA인 데이터 제거 (매칭 안된 것 제거)
merged_df <- merged_df %>% filter(!is.na(winner))

# 학습용(train) 데이터: 2020년 이전 (2000~2016)
train_data <- merged_df %>% filter(year < 2020)

# 테스트용(test) 데이터: 2020년
test_data <- merged_df %>% filter(year == 2020)

# feature(X), target(y) 분리
# X에서는 선거결과 관련 변수 (DEMOCRAT, REPUBLICAN, OTHER)는 제거
X_train <- train_data %>% select(where(is.numeric)) %>%
  select(-year, -county_fips, -DEMOCRAT, -REPUBLICAN, -OTHER)
y_train <- train_data$winner

X_test <- test_data %>% select(where(is.numeric)) %>%
  select(-year, -county_fips, -DEMOCRAT, -REPUBLICAN, -OTHER)
y_test <- test_data$winner

# Random Forest 모델 학습
set.seed(123)
rf_model <- randomForest(x = X_train, y = as.factor(y_train))

# 2020년 데이터 예측
y_pred <- predict(rf_model, newdata = X_test)

# 모델 평가
conf_mat <- confusionMatrix(as.factor(y_pred), as.factor(y_test))
print(conf_mat)

# F1 Score (Democrat 기준)
precision <- posPredValue(as.factor(y_pred), as.factor(y_test), positive = "DEMOCRAT")
recall <- sensitivity(as.factor(y_pred), as.factor(y_test), positive = "DEMOCRAT")
f1_score <- 2 * (precision * recall) / (precision + recall)
print(paste("2020년 예측 F1 Score (Democrat 기준):", round(f1_score, 4)))

# 혼동 행렬 시각화
conf_matrix_table <- as.data.frame(conf_mat$table)
ggplot(data = conf_matrix_table, aes(x = Reference, y = Prediction, fill = Freq)) +
  geom_tile() +
  geom_text(aes(label = Freq), vjust = 1) +
  scale_fill_gradient(low = "white", high = "red") +
  labs(title = "2020 대선 예측 결과 (Confusion Matrix)", x = "Actual", y = "Predicted") +
  theme_minimal()
