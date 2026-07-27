## Intro to Data Science Project

## Compare US elections pre 2020 and post 2020 to determine the major voting shifts

##Pre Processing -------------------------------------------------------------------------

##****************************************************************************************


##Load Libraries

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

if(!require(neuralnet)){
  install.packages("neuralnet")
  require(neuralnet)
}


if(!require(fastDummies)){
  install.packages("fastDummies")
  require(fastDummies)
}

if(!require(Metrics)){
  install.packages("Metrics")
  require(Metrics)
}

if(!require(janitor)){
  install.packages("janitor")
  require(janitor)
}

if(!require(patchwork)){
  install.packages("patchwork")
  require(patchwork)
}

## Personal package that I have built
# install.packages("devtools")
# devtools::install_github("msuder29/shorty_package")

# require(shorty)

##*************************************************************************************

## Get and read in files


## set working directory
setwd("G:/내 드라이브/온라인석사/2025 Spring/IST687/team_pjt")


## Census Data 불러오기
county_data <- read_csv("county_census_and_election_result.csv", 
                         col_types = cols(year = col_character(), 
                                          county_fips = col_character()))

## Meta Data 불러오기
meta_data <- read_csv("meta_data.csv")

## %를 Percent로 문자 바꿔주기
new_names <- str_replace(meta_data$Description, "%","Percent")

## Replace headers for first 37 columns
colnames(county_data)[1:37] <- new_names

## leverage janitor to normalize names with Underscores for whitespaces
## janitor 패키지 사용해서 county_data의 컬럼 이름 표준화 시킨다.
county_data <- clean_names(county_data)


## countypres 2000-2020을 mit county data라는 변수에 불러와준다.
MIT_county_data <- read_csv("countypres_2000-2020.csv")

## Identify the missing total data by state
## 어떤 주 (state_po)와 연도 (year) 조합에서 mode == 'TOTAL' 데이터가 존재하지 않는가?
z_state_Total_exisits <- MIT_county_data %>% 
  select(year, state_po, mode) %>% 
  distinct_all() %>% 
  mutate(total_exists = if_else(mode == "TOTAL", 1,0)) %>% 
  group_by(year, state_po, mode) %>% 
  slice_max(order_by = total_exists, n = 1, with_ties = F) %>% 
  ungroup() %>% 
  # filter(year == 2020) %>% 
  group_by(year, state_po) %>% 
  summarize(total_exists = sum(total_exists)) %>% 
  ungroup() %>% 
  filter(total_exists <1) %>% 
  select(year, state_po) %>% 
  distinct_all()

# z_state_Total_exists <- MIT_county_data %>%
#   filter(mode == "TOTAL") %>%
#   distinct(year, state_po) %>%
#   complete(year, state_po, fill = list(mode = NA)) %>%
#   anti_join(
#     MIT_county_data %>%
#       filter(mode == "TOTAL") %>%
#       distinct(year, state_po),
#     by = c("year", "state_po")
#   )


## get vector for missing year and state (if any)
missing_total_years <- z_state_Total_exisits$year
missing_total_state <- z_state_Total_exisits$state_po

## Create append for the Total values for each year, state, county, party
## TOTAL 모드가 없는 주 (state_po)- 연도(Year) 조합에 대해, 후보별 득표수를 합산하여 mode == "TOTAL" 행을 만들어 추가할 준비
missing_total_sums_for_append <- MIT_county_data %>% 
  filter(year %in% missing_total_years
         , state_po %in% missing_total_state
  ) %>% 
  group_by(
    year
    ,state
    ,state_po
    ,county_name
    ,county_fips
    ,office
    ,candidate
    ,party
    ,totalvotes
    ,version
  ) %>% 
  summarise(candidatevotes = sum(candidatevotes)) %>% 
  ungroup() %>% 
  mutate(mode = "TOTAL") %>% 
  relocate("mode", .after = "version")

##Append the data and filter to totals only
MIT_county_data_check <- union_all(MIT_county_data, missing_total_sums_for_append) %>% 
  filter(mode == "TOTAL")

## electoral collage votes 데이터 불러오기
electoral_collage_votes <- read_csv("Electoral_College.csv")

## 2000-2020 data
## 너무 옛날 데이터 부터 있어서 2000년 이상 데이터만 가져오기
electoral_collage_votes <- electoral_collage_votes %>% filter(Year >=2000)

## Column 이름 바꿔주기
colnames(electoral_collage_votes) <- c("year", "state", "ec_votes")

##*************************************************************************************

## get distinct data for State, county Name, and FIPS
mit_county_state <- MIT_county_data %>%
  select(state_po, county_fips, county_name) %>%
  distinct_all() %>% 
  filter(is.na(county_fips) == F)


## find duplicates
dups <- mit_county_state %>% 
  group_by(county_fips) %>% 
  summarise(n = n()) %>% 
  filter(n > 1)

## determine from dups common naming convention
## city as county name looked to be a main issue
city_dups <- mit_county_state %>% 
  filter(county_fips %in% dups$county_fips
         , str_detect(county_name, " CITY"))


## update data to remove dups
## used a case statement to update the new names and keep the correct ones
## ALEXANDRIA CITY , ALEXANDRIA -> ALEXANDRIA
## 도시 이름이 CITY로 끝나면 CITY 제거
mit_county_state <- MIT_county_data %>%
  select(state_po, county_fips, county_name) %>%
  mutate(county_name = case_when(county_fips == 51510 ~ "ALEXANDRIA"
                                 , county_fips %in% city_dups$county_fips ~ str_replace(county_name, " CITY", "")
                                 , T ~ county_name)) %>% 
  distinct_all() %>% 
  filter(is.na(county_fips) == F)

## combine data from census with MIT State and county info
combined_data <- county_data %>% 
  select(-state_po, -county_name) %>% 
  left_join(mit_county_state %>% 
              mutate(county_fips = as.character(county_fips)), 
              by = c("county_fip_code" ="county_fips")) 


## determine missingness of data
## determine if we are ok with percentage of missing data

## combined_data analysis
# missmap(combined_data)
##***********************************************************************************************************************************************************


##Analysis --------------------------------------------------------------------------------
### analyze change in election voting patterns---------------------------------------------



## Using MIT Voting Data
## get data in same format as combined dataset
## add column for Percentage of Vote

MIT_county_data <- MIT_county_data %>% 
  mutate(county_name = case_when(county_fips == 51510 ~ "ALEXANDRIA"
                                 , county_fips %in% city_dups$county_fips ~ str_replace(county_name, " CITY", "")
                                 , T ~ county_name)) %>% 
  mutate(Percentage_of_Vote = round(candidatevotes / totalvotes, 2))


##**********************************************************************************************************************************************************

### electoral College Analysis -----------------
##*******************************************************************************************
### All Popular vote analysis-------------------

## 민주당, 공화당, 그 외 정당으로 분류하고 투표율 계산한다.
consolidated_party_votes <- MIT_county_data %>% 
  filter(totalvotes > 0) %>% 
  mutate(Party_curated = case_when(party == "REPUBLICAN" ~ "REPUBLICAN"
                                   ,party == "DEMOCRAT" ~ "DEMOCRAT"
                                   ,TRUE ~ "OTHER" )
  ) %>% 
  group_by(year, state, state_po, county_name, county_fips,Party_curated, totalvotes) %>% 
  summarise(candidatevotes = sum(candidatevotes)) %>% 
  ungroup() %>% 
  mutate(Percentage_of_Vote = candidatevotes / totalvotes)

## popular vote by state
## 주 별로 인기 투표
popular_vote_by_state <- consolidated_party_votes %>% 
  group_by(year, state_po,state,Party_curated) %>% 
  summarise(popular_vote_state = sum(candidatevotes))


## popular vote by party
## 정당 별로 인기 투표
party_totals <- consolidated_party_votes %>% 
  group_by(year,Party_curated) %>% 
  summarise(popular_vote = sum(candidatevotes))
##**************************************************************************************************

### electoral college vote by state ----------
## 각 주 별로 최다 득표를 얻은 정당을 찾고, 해당 정당이 확보한 선거인단 투표 수를 계산
ec_party_state <- popular_vote_by_state %>% 
  left_join(electoral_collage_votes %>% 
              mutate(state = toupper(state),
                     state = if_else(state == "D.C.", "DISTRICT OF COLUMBIA", state)), 
            by = c("year", "state")) %>% 
  group_by(year, state) %>% 
  slice_max(order_by = popular_vote_state, n = 1, with_ties = FALSE) %>% # Select the party with highest votes per state
  ungroup() %>% 
  mutate(Party_curated = if_else(year == 2000 & state == "FLORIDA", "REPUBLICAN", Party_curated)) %>%  ## consolidation and concerns of FL election hard coded to Republican to reflect actual outcome
  group_by(year, Party_curated) %>% 
  summarise(ec_votes = sum(ec_votes)) %>% 
  ungroup()
##**********************************************************************************************************************

### winning Party---------------------------------------
## create winning party by county and year
## 각 카운티에서 최다 득표한 후보의 정당 확인인
winning_party <- MIT_county_data %>% 
  filter(totalvotes > 0) %>% 
  group_by(year, state_po, county_name, county_fips, totalvotes) %>% 
  summarise(candidatevotes = max(candidatevotes)) %>% 
  left_join(MIT_county_data %>% 
              select(year, party, state_po, county_name, county_fips,candidatevotes)
            ,by = c("year", "candidatevotes", "state_po", "county_fips","county_name")) %>% 
  ungroup()


## county Power------------------------------------------

## get total votes for each state per year
statetotalvotes <- winning_party %>% 
  group_by(year, state_po) %>%
  summarise(state_totalvotes = sum(totalvotes))

## join total state votes to winners dataset
## create county power column
## 각 카운티의 선거 영향력 측정
county_power <- winning_party %>% 
  left_join(statetotalvotes, by = c("state_po", "year")) %>% 
  mutate("County_Power" = totalvotes / state_totalvotes * 100)



### in play analysis ------------------------------------

##which counties are most valuable to flip
## 각 카운티의 총 득표와 선거인단 투표 수를 결합하여 분석
ec_county <- consolidated_party_votes %>% 
  mutate(county_name_fips = paste(county_name, " - ", county_fips, sep = "")) %>% 
  left_join(electoral_collage_votes %>% mutate(state = toupper(state)
                                               ,state = if_else(state == "D.C.", "DISTRICT OF COLUMBIA", state))
            , by = c("year", "state")) %>% 
  left_join(county_power %>% 
              mutate(county_name_fips = paste(county_name, " - ", county_fips, sep = "")) %>% 
              select(year, state_po, county_name_fips, County_Power)
            , by = c("year","state_po", "county_name_fips")) 


## 카운티별 선거결과를 분석하고 in play 또는 safe로 분류하는 역할
ec_in_pay <- ec_county %>% 
  group_by(year, state_po, county_name_fips) %>% 
  slice_max(order_by = Percentage_of_Vote, n = 1) %>% 
  mutate(flippable = if_else(Percentage_of_Vote >= .55, "safe","in_play"))


ec_county <- ec_county %>% left_join(
  ec_in_pay %>% select(year, state_po,county_name_fips,flippable), by = c("year", "state_po","county_name_fips")
)


## 경합 지역(승자가 바뀔 가능성이 있는 카운티)만 포함
ec_in_play_counties <- 
  ec_county %>% 
  filter(flippable == "in_play") %>% 
  select(year,state, state_po, county_name_fips,ec_votes, County_Power,flippable) %>% 
  distinct_all() %>% 
  group_by(year,state,state_po,county_name_fips ,flippable,ec_votes) %>% 
  summarise(County_Power = sum(County_Power)) %>% 
  arrange(desc(year), desc(County_Power))

# testing for in play county correctness
# test <- ec_county %>% 
#   select(year,state, state_po, county_name_fips,ec_votes, County_Power,flippable, Percentage_of_Vote) %>% 
#   distinct_all() %>% 
#   group_by(year,state_po,county_name_fips) %>% 
#   slice_max(Percentage_of_Vote) %>% 
#   filter(state_po == "VT"
#          ,year == 2000)

## 각 주에서 선거 결과를 뒤집을 가능성이 있는 카운티 분석
ec_state_risk <- ec_county %>% 
  select(year,state,state_po,county_name_fips,ec_votes,County_Power, flippable) %>%
  distinct_all() %>% 
  group_by(year,state,state_po ,flippable,ec_votes) %>% 
  summarise(County_Power = sum(County_Power)) %>% 
  ungroup() %>% 
  group_by(year,state,state_po,ec_votes) %>% 
  slice_max(order_by = County_Power, n=1)


## 각 주에서 가장 많이 득표한 정당을 선택하여 추가
ec_party_state_at_risk <-
  ec_state_risk %>% left_join(
    popular_vote_by_state %>%
      group_by(year, state_po, state) %>%  # Group by year and state only
      summarise(
        Party_curated = Party_curated[which.max(popular_vote_state)],  # Select the party with the highest vote count
        popular_vote_state = max(popular_vote_state), .groups = "drop") %>% 
      mutate(Party_curated = if_else(state_po =="FL" & year == 2000, "REPUBLICAN", Party_curated)) %>% 
      select(year,state_po,Party_curated), 
    by = c("year","state_po") )


# 투표 변동 가능성이 있는 (in_play) 지역을 기준으로, 정당을 반대 당으로 변경하는 작업을 수행행
in_play_flipped_parties <- ec_party_state_at_risk %>% 
  mutate(what_If_in_play_flipped = case_when(Party_curated == "DEMOCRAT" & flippable == "in_play" ~ "REPUBLICAN"
                                             ,Party_curated == "REPUBLICAN" & flippable == "in_play" ~ "DEMOCRAT"
                                             , T ~ Party_curated)) %>% 
  group_by(year , what_If_in_play_flipped) %>%
  summarise(ec_votes = sum(ec_votes))


# 공화당으로 바뀔 수 있는 지역만 변경
in_play_flipped_R <- ec_party_state_at_risk %>% 
  mutate(what_If_in_play_flipped = case_when(Party_curated == "DEMOCRAT" & flippable == "in_play" ~ "REPUBLICAN"
                                             , T ~ Party_curated)) %>% 
  group_by(year , what_If_in_play_flipped) %>%
  summarise(ec_votes = sum(ec_votes))

# 민주당으로 바뀔 수 있는 지역만 변경
in_play_flipped_D <- ec_party_state_at_risk %>% 
  mutate(what_If_in_play_flipped = case_when(Party_curated == "REPUBLICAN" & flippable == "in_play" ~ "DEMOCRAT"
                                             , T ~ Party_curated)) %>% 
  group_by(year , what_If_in_play_flipped) %>%
  summarise(ec_votes = sum(ec_votes))



##Winning party analysis

# ec_winning_party_county <- ec_county %>% 
#   select(year,state,state_po,county_name_fips,ec_votes,County_Power, flippable) %>%
#   distinct_all() %>% 
#   group_by(year,state,state_po ,county_name_fips,flippable,ec_votes) %>% 
#   summarise(County_Power = sum(County_Power)) %>% 
#   ungroup() %>% 
#   group_by(year,state,state_po,county_name_fips,ec_votes) %>% 
#   slice_max(order_by = County_Power, n=1)

# 각 카운티에서 최다 득표를 한 정당의 데이터 확인
# 각 지역에서 승리한 정당의 선거인단 투표 수 및 투표력을 확인인
ec_winning_party_county <- ec_county %>% 
  select(year,state,state_po,county_name_fips,ec_votes,County_Power, flippable, candidatevotes, totalvotes, Party_curated) %>%
  distinct_all() %>% 
  group_by(year,state,state_po,county_name_fips,ec_votes,County_Power, flippable, totalvotes) %>% 
  slice_max(order_by = candidatevotes, n=1)

# 선거에서 뒤집힐 가능성이 있는 카운티를 식별하고, 투표력이 높은 지역을 우선적으로 분석
# 결과가 변동될 가능성이 높은 위험한 카운티 리스트를 확인하는 코드
ec_winning_county_risk <- ec_winning_party_county %>% 
  filter(flippable == "in_play") %>% 
  arrange(desc(year), desc(County_Power))
  
  # group_by(year,state,state_po ,county_name_fips,flippable,ec_votes) %>% 
  # summarise(County_Power = sum(County_Power)) %>% 
  # ungroup() %>% 
  # group_by(year,state,state_po,county_name_fips,ec_votes) %>% 
  # slice_max(order_by = County_Power, n=1)


# 미시간 주에서 변동 가능성이 가장 높은 카운티 중에서 투표력이 높은 카운티를 정렬
Z_sample_MI <- ec_winning_county_risk %>% 
  filter(year == 2020
         ,state_po == "MI") %>% 
  arrange(desc(County_Power))

# 2020년 선거에서 각 주의 선거인단 투표와 투표력을 분석
# 각 주에서 변동 가능성이 높은 지역과 그 정당별 투표력 변화 분석
z_explore <- ec_winning_party_county %>% 
  filter(year == 2020) %>% 
  group_by(year,state,state_po,flippable,Party_curated, ec_votes) %>% 
  summarise(County_Power = sum(County_Power)
            ,totalvotes = sum(totalvotes)) %>% 
  arrange(state,Party_curated,desc(flippable),desc(County_Power))
  
# 2020년 선거에서 가장 변동 가능성이 높은 주를 식별
# 각 주의 선거결과가 어떻게 변화할 수 있는지 예측 할 수 있음
z2020_state_at_risk <- ec_party_state_at_risk %>% 
  filter(flippable == "in_play", year == 2020)

##*************************************************************************************************************

##Visuals----------------------------------------------------------------------------

## Electoral College-----------------------------------------------------------------

## electoral Votes Risk -------------------------------------------------------------

# 변동 가능성별 선거인단 투표 수 시각화
ggplot(ec_party_state_at_risk) +
  aes(x = flippable, y = ec_votes, fill = Party_curated) +
  geom_col() +
  scale_fill_manual(
    values = c(DEMOCRAT = "#3200DC",
               REPUBLICAN = "#FF0000")
  ) +
  labs(
    title = "Electoral College Votes By Party",
    subtitle = "Safe vs In Play votes"
  ) +
  theme_linedraw() +
  facet_wrap(vars(year))

## what if in play states flipped----------------------------------------------------
## visualizing all Electoral College Votes

library(patchwork)


p1 <- ggplot(ec_party_state_at_risk) +
  aes(x = Party_curated, y = ec_votes, fill = Party_curated) +
  geom_col() +
  scale_fill_manual(
    values = c(DEMOCRAT = "#3200DC",
               REPUBLICAN = "#FF0000")
  ) +
  labs(
    title = "Electoral College Votes By Party",
    subtitle = "Actual Results"
  ) +
  theme_linedraw() +
  facet_wrap(vars(year)) 

# 모든 변동 가능성이 있는 카운티가 민주당으로 이동 했을 때 분석
p2 <- ggplot(in_play_flipped_parties) +
  aes(x = what_If_in_play_flipped, y = ec_votes, fill = what_If_in_play_flipped) +
  geom_col() +
  scale_fill_manual(
    values = c(DEMOCRAT = "#3200DC",
               REPUBLICAN = "#FF0000")
  ) +
  labs(
    title = "Electoral College Votes By Party",
    subtitle = "If all in play winners switched"
  ) +
  theme_linedraw() +
  facet_wrap(vars(year))

# 모든 변동 가능성이 있는 카운티가 공화당으로 이동했을 때 분석
p3 <- ggplot(in_play_flipped_R) +
  aes(x = what_If_in_play_flipped, y = ec_votes, fill = what_If_in_play_flipped) +
  geom_col() +
  scale_fill_manual(
    values = c(DEMOCRAT = "#3200DC",
               REPUBLICAN = "#FF0000")
  ) +
  labs(
    title = "Electoral College Votes By Party",
    subtitle = "In play all went Republican"
  ) +
  theme_linedraw() +
  facet_wrap(vars(year))

# 모든 변동 가능성이 있는 카운티가 민주당으로 이동했을 때 분석
p4 <- ggplot(in_play_flipped_D) +
  aes(x = what_If_in_play_flipped, y = ec_votes, fill = what_If_in_play_flipped) +
  geom_col() +
  scale_fill_manual(
    values = c(DEMOCRAT = "#3200DC",
               REPUBLICAN = "#FF0000")
  ) +
  labs(
    title = "Electoral College Votes By Party",
    subtitle = "In play all went Democrat"
  ) +
  theme_linedraw() +
  facet_wrap(vars(year))


# Arrange charts in a 2x2 grid
combined_plot_bar <- (p1 | p2) / (p3 | p4)

##******************************************************************************************


## Electoral College Line chart


# 기존 실제 선거인단 투표 결과 시각화
ec1 <- ggplot(ec_party_state) +
  aes(x = year, y = ec_votes, colour = Party_curated) +
  geom_line(linewidth = 1.25) +
  scale_color_manual(
    values = c(DEMOCRAT = "#0014FF",
               REPUBLICAN = "#F40000")
  ) +
  labs(
    title = "Actual Electoral College Vote",
    subtitle = "By Party*",
    caption = "*Florida is hardcoded to R for 2000 to reflect actual result"
  ) +
  theme_linedraw() +
  theme(
    plot.title = element_text(face = "bold",
                              hjust = 0.5),
    plot.subtitle = element_text(face = "italic",
                                 hjust = 0.5)
  )


# 변동 가능성이 있는 카운티가 반대 당으로 이동할 경우 시각화화
ec2 <- ggplot(in_play_flipped_parties) +
  aes(x = year, y = ec_votes, colour = what_If_in_play_flipped) +
  geom_line(linewidth = 1.25) +
  scale_color_manual(
    values = c(DEMOCRAT = "#0014FF",
               REPUBLICAN = "#F40000")
  ) +
  labs(
    title = "Electoral College Vote",
    subtitle = "By Party*",
    caption = "*All in play counties are switched to opposite winner"
  ) +
  theme_linedraw() +
  theme(
    plot.title = element_text(face = "bold",
                              hjust = 0.5),
    plot.subtitle = element_text(face = "italic",
                                 hjust = 0.5)
  )


# 변동 가능성이 있는 카운티가 공화당으로 이동할 경우 시각화
ec3 <- ggplot(in_play_flipped_R) +
  aes(x = year, y = ec_votes, colour = what_If_in_play_flipped) +
  geom_line(linewidth = 1.25) +
  scale_color_manual(
    values = c(DEMOCRAT = "#0014FF",
               REPUBLICAN = "#F40000")
  ) +
  labs(
    title = "Electoral College Vote",
    subtitle = "By Party*",
    caption = "*All in play counties are switched to republican"
  ) +
  theme_linedraw() +
  theme(
    plot.title = element_text(face = "bold",
                              hjust = 0.5),
    plot.subtitle = element_text(face = "italic",
                                 hjust = 0.5)
  )

# 변동 가능성이 있는 카운티가 민주당으로 이동할 경우 시각화
ec4 <- ggplot(in_play_flipped_D) +
  aes(x = year, y = ec_votes, colour = what_If_in_play_flipped) +
  geom_line(linewidth = 1.25) +
  scale_color_manual(
    values = c(DEMOCRAT = "#0014FF",
               REPUBLICAN = "#F40000")
  ) +
  labs(
    title = "Electoral College Vote",
    subtitle = "By Party*",
    caption = "*All in play counties are switched to democrat"
  ) +
  theme_linedraw() +
  theme(
    plot.title = element_text(face = "bold",
                              hjust = 0.5),
    plot.subtitle = element_text(face = "italic",
                                 hjust = 0.5)
  )

# Arrange charts in a 2x2 grid
combined_plot <- (ec1 | ec2) / (ec3 | ec4)



## Electoral Votes at Risk

## electoral Votes Risk
ggplot(ec_party_state_at_risk) +
  aes(x = flippable, y = ec_votes, fill = Party_curated) +
  geom_col() +
  scale_fill_manual(
    values = c(DEMOCRAT = "#3200DC",
               REPUBLICAN = "#FF0000")
  ) +
  labs(
    title = "Electoral College Votes By Party",
    subtitle = "Safe vs In Play votes"
  ) +
  # theme_linedraw() +
  facet_wrap(vars(year))


##Clean up