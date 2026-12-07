library(readxl)
library(dplyr)
library(tidyr)

setwd("C:/Users/user/Desktop/project2")

# 1) 기준 데이터: automation_data_by_state
auto <- read.csv("automation_data_by_state.csv")

# 2) Skills 파일 불러오기
skills_raw <- read_excel("Skills.xlsx")

# 3) .00으로 끝나는 SOC만 사용 + SOC trim 만들기
skills_clean <- skills_raw %>%
  # 대표 detailed occupation만 사용 (.00)
  filter(grepl("\\.00$", `O*NET-SOC Code`)) %>%
  mutate(
    SOC = sub("\\..*", "", `O*NET-SOC Code`)
  )

# (선택) Scale ID 확인해보기
# unique(skills_clean$`Scale ID`)

# 4) Scale ID == "LV" 또는 "IM"만 사용
#    - Element Name: feature 이름
#    - Scale ID: LV (Level), IM (Importance)
#    - Data Value: 값
skills_lv_im <- skills_clean %>%
  filter(`Scale ID` %in% c("LV", "IM")) %>%
  transmute(
    SOC,
    element = `Element Name`,
    scale   = `Scale ID`,
    value   = `Data Value`
  ) %>%
  # ex) "Active Listening_LV", "Active Listening_IM" 같은 열 이름 생성
  mutate(
    elem_scale = paste0(element, "_", scale)
  )

# 5) wide 변환: 한 SOC = 1행, 각 elem_scale이 열(feature)
skills_wide <- skills_lv_im %>%
  select(SOC, elem_scale, value) %>%
  pivot_wider(
    names_from  = elem_scale,
    values_from = value,
    values_fn   = mean   # 혹시 SOC×elem_scale이 중복이면 평균
  )

glimpse(skills_wide)

# 6) automation_data_by_state와 SOC 기준으로 left join
auto_skills <- auto %>%
  left_join(skills_wide, by = "SOC")

glimpse(auto_skills)

# 7) SOC 매칭 안 된 것들 확인 (optional)
anti_join(auto, skills_wide, by = "SOC") %>% head()

write_csv(auto_skills, "skills_ai_automation2.csv")


