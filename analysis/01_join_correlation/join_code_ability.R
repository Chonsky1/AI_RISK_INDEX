library(readxl)
library(dplyr)
library(tidyr)

setwd("C:/Users/user/Desktop/project2")

# 1) 파일 불러오기
auto <- read.csv("automation_data_by_state.csv")
work_raw <- read_excel("Work Context.xlsx")

work_clean_00 <- work_raw %>%
  filter(grepl("\\.00$", `O*NET-SOC Code`)) %>%   # .00으로 끝나는 것만 선택
  mutate(
    SOC = sub("\\..*", "", `O*NET-SOC Code`)
  )


# 2) SOC 코드 정리 ("11-1011.00" -> "11-1011")
work_clean <- work_clean_00 %>%
  mutate(
    SOC = sub("\\..*", "", `O*NET-SOC Code`)
  )

# Scale ID 뭔지 확인해보기 (한번만 실행해보면 감이 잡힘)
unique(work_clean$`Scale ID`)

# 3) Work Context: Scale ID == "CX" (1~5 점 컨텍스트 값)
#    - Element Name = feature 이름
#    - Data Value   = feature 값
work_cx <- work_clean %>%
  filter(`Scale ID` == "CX") %>%
  select(SOC, `Element Name`, `Data Value`)

# (중복 있을 경우 대비해서 한 번만 남기고 싶으면)
# work_cx <- work_cx %>% distinct()

# 4) wide 형태로 변환 (각 Element Name이 열이 되도록)
work_wide <- work_cx %>%
  pivot_wider(
    names_from  = `Element Name`,   # feature 이름
    values_from = `Data Value`,     # feature 값
    values_fn   = mean              # SOC×ElementName이 여러 행이면 평균
  )

glimpse(work_wide)
# SOC 하나당 1행, 대략 50개 정도 work context feature 열

# 5) automation_data_by_state에 SOC 기준으로 left join
merged <- auto %>%
  left_join(work_wide, by = "SOC")

glimpse(merged)


write_csv(merged, "work_context_ai_automation2.csv")

