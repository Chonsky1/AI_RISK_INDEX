library(readxl)
library(dplyr)
library(tidyr)

setwd("C:/Users/user/Desktop/project2")

# 1) 기준 데이터: automation_data_by_state
auto <- read.csv("automation_data_by_state.csv")

# 2) Knowledge 파일 불러오기
know_raw <- read_excel("Knowledge.xlsx")

# 3) .00으로 끝나는 SOC만 사용 + SOC trim 만들기
know_clean <- know_raw %>%
  # 3-1) O*NET-SOC Code가 ".00"으로 끝나는 것만 선택 (대표 detailed occupation만 사용)
  filter(grepl("\\.00$", `O*NET-SOC Code`)) %>%
  # 3-2) 상위 SOC 코드 만들기: "11-1011.00" -> "11-1011"
  mutate(
    SOC = sub("\\..*", "", `O*NET-SOC Code`)
  )

# (선택) Scale ID 값이 어떤 게 있는지 보고 싶으면:
# unique(know_clean$`Scale ID`)

# 4) Scale ID == "LV"인 행만 사용 (Level 스케일)
know_lv <- know_clean %>%
  filter(`Scale ID` == "LV") %>%     # 중요도(IM)를 쓰고 싶으면 "IM"으로 바꾸면 됨
  select(
    SOC,
    `Element Name`,
    `Data Value`
  )

# 5) wide 형태로 변환
#   - 각 Knowledge 항목(Element Name)을 열(feature)로
#   - 값은 LV 스케일의 Data Value
know_wide <- know_lv %>%
  pivot_wider(
    names_from  = `Element Name`,   # 열 이름: 예) Mathematics, English Language, Clerical, ...
    values_from = `Data Value`,     # 값: LV 점수
    values_fn   = mean              # 혹시 SOC×Element Name이 중복되면 평균
  )

glimpse(know_wide)

# 6) automation_data_by_state와 SOC 기준으로 left join
auto_knowledge <- auto %>%
  left_join(know_wide, by = "SOC")

glimpse(auto_knowledge)

# 7) SOC 매칭이 안 된 것들 확인 (optional)
anti_join(auto, know_wide, by = "SOC") %>% head()


write_csv(auto_knowledge, "knowledge_ai_automation2.csv")

