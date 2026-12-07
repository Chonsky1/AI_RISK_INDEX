library(readxl)
library(dplyr)
library(tidyr)
library()

setwd("C:/Users/user/Desktop/project2")

# 1) 기준 데이터: automation_data_by_state
auto <- read.csv("automation_data_by_state.csv")

# 2) Abilities 파일 불러오기
abilities_raw <- read_excel("Abilities.xlsx")

# 3) .00으로 끝나는 SOC만 사용 + SOC trim 만들기
abilities_clean <- abilities_raw %>%
  # 3-1) O*NET-SOC Code가 ".00"으로 끝나는 것만 사용
  filter(grepl("\\.00$", `O*NET-SOC Code`)) %>%
  # 3-2) 상위 SOC 코드 만들기 (예: "11-1011.00" -> "11-1011")
  mutate(
    SOC = sub("\\..*", "", `O*NET-SOC Code`)
  )

# (선택) Scale ID 값 확인해보기
unique(abilities_clean$`Scale ID`)

# 4) 사용할 스케일 선택
#   - 보통 Abilities는
#     - LV: Level (수준)
#     - IM: Importance (중요도)
#   중 하나를 골라 쓰면 돼.
#   여기서는 Level(LV) 기준으로 예시를 들게!

abilities_lv <- abilities_clean %>%
  filter(`Scale ID` == "LV") %>%   # Importance로 하고 싶으면 "IM"으로 바꾸면 됨
  select(
    SOC,
    `Element Name`,
    `Data Value`
  )

# 5) wide 형태로 변환
#   - 각 ability 항목(Element Name)을 열(feature)로 펴기
#   - SOC 하나당 한 행
abilities_wide <- abilities_lv %>%
  pivot_wider(
    names_from  = `Element Name`,   # 열 이름: 예) Oral Comprehension, Problem Sensitivity ...
    values_from = `Data Value`,     # 값: LV 점수
    values_fn   = mean              # 혹시 SOC×Ability가 중복되면 평균
  )

glimpse(abilities_wide)

# 6) automation_data_by_state와 SOC 기준으로 left join
#   - auto에 SOC라는 열이 이미 있다고 가정
auto_abilities <- auto %>%
  left_join(abilities_wide, by = "SOC")

glimpse(auto_abilities)

# 7) SOC 매칭이 안 된 경우 체크 (optional)
anti_join(auto, abilities_wide, by = "SOC") %>% head()
library(readr)
write_csv(auto_abilities, "abilities_ai_automation22.csv")

write_csv(auto_abilities, "abilities_ai_automation22.csv")

write_csv(auto_abilities, "abilities_ai_automation22.csv")
