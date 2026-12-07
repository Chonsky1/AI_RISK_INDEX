library(readxl)
library(dplyr)
library(tidyr)

setwd("C:/Users/user/Desktop/project2")

auto <- read.csv("automation_data_by_state.csv")
ete_raw <- read_excel("Education, Training, and Experience.xlsx")

ete_clean_00 <- ete_raw %>%
  filter(grepl("\\.00$", `O*NET-SOC Code`)) %>%   # .00으로 끝나는 것만 선택
  mutate(
    SOC = sub("\\..*", "", `O*NET-SOC Code`)
  )


ete_clean <- ete_raw %>%
  mutate(
    SOC = sub("\\..*", "", `O*NET-SOC Code`)
  )

# Scale ID가 실제로 뭔지 한 번 확인해보면 아마 이렇게 나올 거야:
# unique(ete_clean$`Scale ID`)

# ✅ RL / RW / PT / OJ는 'Element ID'가 아니라 'Scale ID'에 들어있음
ete_sub <- ete_clean %>%
  filter(`Scale ID` %in% c("RL", "RW", "PT", "OJ")) %>%
  mutate(
    # 예: RL_1, RL_2, RW_3 이런 식으로 feature 이름 만들기
    cat_id = paste0(`Scale ID`, "_", Category)
  ) %>%
  select(SOC, cat_id, `Data Value`)

# wide 변환: 한 SOC = 1행, cat_id별 열
ete_dist <- ete_sub %>%
  pivot_wider(
    names_from  = cat_id,
    values_from = `Data Value`,
    values_fill = 0,    # 없는 카테고리는 0%
    values_fn   = mean  # 혹시 중복 있으면 평균
  )

glimpse(ete_dist)

# automation_data_by_state에 SOC 기준으로 붙이기
auto_ete_dist <- auto %>%
  left_join(ete_dist, by = "SOC")

glimpse(auto_ete_dist)


write_csv(auto_ete_dist, "edu_ai_automation2.csv")



