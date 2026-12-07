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
  # 대표 detailed occupation만 사용 (.00)
  filter(grepl("\\.00$", `O*NET-SOC Code`)) %>%
  mutate(
    SOC = sub("\\..*", "", `O*NET-SOC Code`)
  )

# Scale ID가 어떻게 있는지 궁금하면:
# unique(know_clean$`Scale ID`)

# 4) LV + IM 둘 다 사용
#   - Element Name: feature 이름
#   - Scale ID: LV(레벨), IM(중요도)
#   - Data Value: 값
know_lv_im <- know_clean %>%
  filter(`Scale ID` %in% c("LV", "IM")) %>%
  # 나중에 pivot_wider를 위해 안전한 이름으로 한 번 정리
  transmute(
    SOC,
    element = `Element Name`,
    scale   = `Scale ID`,
    value   = `Data Value`
  ) %>%
  # "Mathematics_LV", "Mathematics_IM" 같은 열 이름 만들기
  mutate(
    elem_scale = paste0(element, "_", scale)
  )

# 5) wide 변환: 한 SOC = 1행, 각 elem_scale이 열(feature)
know_wide <- know_lv_im %>%
  select(SOC, elem_scale, value) %>%
  pivot_wider(
    names_from  = elem_scale,  # ex) "Mathematics_LV", "Mathematics_IM"
    values_from = value,
    values_fn   = mean         # 혹시 SOC × elem_scale 중복 있으면 평균
  )

glimpse(know_wide)

# 6) automation_data_by_state와 SOC 기준으로 left join
auto_knowledge_both <- auto %>%
  left_join(know_wide, by = "SOC")

glimpse(auto_knowledge_both)

# 7) SOC 매칭이 안 된 것들 확인 (optional)
anti_join(auto, know_wide, by = "SOC") %>% head()

write_csv(auto_knowledge, "knowledges_ai_automation2.csv")

