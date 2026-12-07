#newly joined frey dataset+ abilities regression

setwd("C:/Users/user/Desktop/project2")

library(readr)
library(dplyr)
library(tidyr)
library(janitor)

# 1. 데이터 불러오기 + 컬럼명 정리
frey_df <- read_csv("merged_ai_automation_dataset.csv") %>%
  clean_names()
# 여기서 probability, 각 ability 컬럼들이 들어있다고 가정

# 2. 자동화 위험 변수 이름 지정
risk_var <- "probability"   # 실제 컬럼명에 맞게 수정 가능

# 3. 상관분석에 쓸 데이터만 선택 + 결측치 제거
corr_data <- frey_df %>%
  # risk 변수 + 나머지 numeric 변수들만 사용
  select(all_of(risk_var), where(is.numeric)) %>%
  drop_na()   # 행 단위로 NA 포함된 건 전부 제거

summary(corr_data)
str(corr_data)
# 4. risk 벡터 따로 빼두기
risk <- corr_data[[risk_var]]

# 5. 나머지 numeric 변수들과 risk 간 Pearson 상관계수 계산
cor_results <- corr_data %>%
  select(-all_of(risk_var)) %>%
  summarise(
    across(
      .cols = everything(),
      .fns  = ~ cor(.x, risk, use = "pairwise.complete.obs")
    )
  ) %>%
  pivot_longer(
    cols      = everything(),
    names_to  = "variable",
    values_to = "correlation"
  ) %>%
  arrange(desc(abs(correlation)))

# 6. 확인
head(cor_results, 20)

print(cor_results, n=30)


