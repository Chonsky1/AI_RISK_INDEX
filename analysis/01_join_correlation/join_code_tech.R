library(readxl)
library(dplyr)

setwd("C:/Users/user/Desktop/project2")

# 1) 파일 불러오기
auto <- read.csv("automation_data_by_state.csv")
tech_raw <- read_excel("Technology Skills.xlsx")

tech_clean_00 <- tech_raw %>%
  filter(grepl("\\.00$", `O*NET-SOC Code`)) %>%   # .00으로 끝나는 것만 선택
  mutate(
    SOC = sub("\\..*", "", `O*NET-SOC Code`)
  )


# 2) SOC 코드 정리 ("11-1011.00" → "11-1011")
tech_clean <- tech_clean_00 %>%
  mutate(
    SOC = sub("\\..*", "", `O*NET-SOC Code`)
  )

# 3) hot tech / in demand 열만 선택 (그리고 SOC)
#    Technology Skill Name 등 다른 설명 변수는 빼거나 포함 가능
tech_subset <- tech_clean %>%
  select(
    SOC,
    `Hot Technology`,
    `In Demand`
  ) %>% 
  distinct()    # SOC당 중복 행 제거 (중복 있으면)

# 4) SOC 기준으로 left join
merged_hot <- auto %>%
  left_join(tech_subset, by = "SOC")

glimpse(merged_hot)

# 5) SOC 코드 mismatch 확인
anti_join(auto, tech_subset, by = "SOC") %>% head()
write_csv(merged_hot, "technology_skill_ai_automation2.csv")


