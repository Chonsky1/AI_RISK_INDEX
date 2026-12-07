#Cluster2

setwd("C:/Users/user/Desktop/project2/cluster2")
library(readr)
library(dplyr)
library(lubridate)
library(tidyr)

ces <- read_csv("ces_2014-2025_monthly_2025919.csv")

# 구조 확인
glimpse(ces)
head(ces)

colnames(ces)
str(ces)
head(ces)



ces_clean <- ces %>%
  mutate(
    # Date 문자열 → Date 타입
    date = mdy(Date),
    # 혹시 모를 타입 문제 방지용
    current_emp = as.numeric(`Current Employment`)
  ) %>%
  filter(
    !is.na(current_emp),
    date >= ymd("2020-01-01"),
    date <= ymd("2024-12-31")
    # 필요하면 계절조정 데이터만:
    # `Seasonally Adjusted (Y/N)` == "Y"
  )

head(ces_clean)

# (1) 전국 단위 산업별 월별 고용 합계
ces_nat <- ces_clean %>%
  group_by(`Series Code`, `Industry Title`, date) %>%
  summarise(
    emp = sum(current_emp, na.rm = TRUE),
    .groups = "drop"
  )

# (2) 연도별 평균 고용 (2020, 2024 비교용)
ces_yearly <- ces_nat %>%
  mutate(year = year(date)) %>%
  group_by(`Series Code`, `Industry Title`, year) %>%
  summarise(
    emp_avg = mean(emp, na.rm = TRUE),
    .groups = "drop"
  )

# (3) 2020 vs 2024만 뽑아서 wide 형식으로
ces_2020_2024 <- ces_yearly %>%
  filter(year %in% c(2020, 2024)) %>%
  pivot_wider(
    names_from = year,
    values_from = emp_avg,
    names_prefix = "emp_"
  ) %>%
  # 양쪽 연도가 다 있는 series만
  filter(!is.na(emp_2020), !is.na(emp_2024)) %>%
  mutate(
    growth_rate = (emp_2024 - emp_2020) / emp_2020,
    emp_risk    = -growth_rate   # 성장률 낮을수록 risk↑
  )

head(ces_2020_2024)


threshold <- quantile(ces_2020_2024$growth_rate, probs = 0.3, na.rm = TRUE)

ces_2020_2024 <- ces_2020_2024 %>%
  mutate(
    high_risk = if_else(growth_rate <= threshold, 1L, 0L)
  )

table(ces_2020_2024$high_risk)




library(readxl)
library(dplyr)
library(stringr)

# 1) 원시 데이터 읽기
occ_raw <- read_excel("occupation.xlsx", sheet = "Table 1.2")

# 2) 첫 행을 진짜 컬럼 이름으로 쓰기
header <- occ_raw[1, ]
colnames(occ_raw) <- as.character(unlist(header))

# 3) 첫 행(헤더 내용)은 제거하고, 데이터만 남기기
occ <- occ_raw[-1, ]

colnames(occ_raw)

# 4) 필요한 컬럼들만 뽑아서 이름 정리
occ <- occ %>%
  rename(
    title       = `2024 National Employment Matrix title`,
    soc_code    = `2024 National Employment Matrix code`,
    occ_type    = `Occupation type`,
    emp_2024    = `Employment, 2024`,
    emp_2034    = `Employment, 2034`,
    change_abs  = `Employment change, numeric, 2024–34`,
    change_pct  = `Employment change, percent, 2024–34`,
    median_wage = `Median annual wage, dollars, 2024[1]`  # 필요하면 나중에 추가
  )

occ <- occ %>%
  mutate(
    emp_2024   = as.numeric(emp_2024),
    emp_2034   = as.numeric(emp_2034),
    change_abs = as.numeric(change_abs),
    change_pct = as.numeric(change_pct)
  ) %>%
  # Employment 정보 없는 행 제거
  filter(!is.na(emp_2024), !is.na(emp_2034)) %>%
  # Summary가 아니라 Line item(세부 직업)만 사용
  filter(occ_type == "Line item")

occ <- occ %>%
  mutate(
    growth_rate = (emp_2034 - emp_2024) / emp_2024
  )

occ

# 성장률 하위 30%를 high_risk = 1로 정의
threshold <- quantile(occ$growth_rate, probs = 0.3, na.rm = TRUE)

occ <- occ %>%
  mutate(
    high_risk = if_else(growth_rate <= threshold, 1L, 0L)
  )

table(occ$high_risk)

skills <- readxl::read_excel("FULL_MERGED_DATA_CLEAN.xlsx")

colnames(skills)
# 'O*NET-SOC Code', 'Title', ... + 여러 skill/ability 변수들

skills <- skills %>%
  mutate(
    soc_code = `O*NET-SOC Code`  # 이미 11-1011 형식이면 그대로 사용
    # soc_code = str_sub(`O*NET-SOC Code`, 1, 7)  # 필요시 이렇게
  )
colnames(occ)
skills_joined <- skills %>%
  left_join(
    occ %>% select(soc_code, growth_rate, high_risk),
    by = "soc_code"
  )

# 타깃이 있는 직업만 남기기
model_df <- skills_joined %>%
  filter(!is.na(high_risk))

model_df

write_csv(model_df, "Joined_With_employment.csv")



str(model_df)


#Predictive Logistic Regression





#### packages ####
library(readxl)
library(dplyr)
library(MASS)   # stepAIC 사용시
library(pROC)   # AUC 보고 싶으면


#### data import ####

#### preproc: skill 데이터와 join ####

# O*NET-SOC 코드 정리
skills <- skills %>%
  mutate(
    soc_code = `O*NET-SOC Code`   # 이미 11-1011 형식이라고 가정
  )

# BLS 라벨과 join
library(dplyr)
library(tidyr)   # drop_na 쓰면 편함
library(pROC)    # AUC 계산용 (선택)

#### 1) 모델용 데이터 구성 ####

model_vars <- model_df %>%
  dplyr::select(
    high_risk,
    `Required Level of Education`,
    `Job Zone`,
    `On-Site or In-Plant Training`,
    `On-the-Job Training`,
    `Related Work Experience`,
    business_org:sens_vision  # 8번~49번 컬럼이 연속이라 이렇게 범위 선택 가능
    # ⚠ growth_rate는 high_risk 만들 때 쓴 값이라 여기선 뺐음
  ) %>%
  drop_na()   # NA 있는 행 제거

# high_risk를 factor로 (0/1 분류)
model_vars$high_risk <- factor(model_vars$high_risk, levels = c(0, 1))





set.seed(123)  # 재현성을 위해

num_rows <- round(nrow(model_vars) * 0.6)
train_index <- sample(1:nrow(model_vars), num_rows)

train <- model_vars[train_index, ]
validation <- model_vars[-train_index, ]


#### Logistic Regression Model (full) ####

fit_full <- glm(
  high_risk ~ .,
  data   = train,
  family = binomial
)

summary(fit_full)


#### prediction using regression results (full model) ####

# high_risk = 1일 확률 예측
validation$prob_full <- predict(fit_full, newdata = validation, type = "response")

# 0.5 기준으로 분류
validation$pred_full <- ifelse(validation$prob_full >= 0.5, 1, 0)

# confusion matrix
table(Predicted = validation$pred_full, Actual = validation$high_risk)

# accuracy
acc_full <- mean(validation$pred_full == validation$high_risk)
acc_full

# AUC (원하면)
roc_full <- roc(response = validation$high_risk,
                predictor = validation$prob_full)
auc_full <- auc(roc_full)
auc_full


#### Backward regression (AIC 기반 stepwise) ####

# model reduce (Toyota 예제와 동일한 느낌)
reduced_model <- step(fit_full, direction = "backward")

summary(reduced_model)

# reduced model로 다시 예측
validation$prob_reduced <- predict(reduced_model,
                                   newdata = validation,
                                   type = "response")
validation$pred_reduced <- ifelse(validation$prob_reduced >= 0.5, 1, 0)

# confusion matrix (reduced)
table(Predicted = validation$pred_reduced, Actual = validation$high_risk)

# accuracy (reduced)
acc_reduced <- mean(validation$pred_reduced == validation$high_risk)
acc_reduced

# AUC (reduced)
roc_reduced <- roc(response = validation$high_risk,
                   predictor = validation$prob_reduced)
auc_reduced <- auc(roc_reduced)
auc_reduced




# 1. high_risk = 1일 확률 예측
validation_df$prob_reduced <- predict(
  reduced_model,
  newdata = validation_df,
  type   = "response"   # 로지스틱 회귀니까 확률로 나옴
)

# 2. 0.5 기준으로 class 예측 (0/1)
validation_df$pred_reduced <- ifelse(validation_df$prob_reduced >= 0.5, 1, 0)

# 실제값을 숫자형 0/1로 변환 (factor일 수도 있으니까)
y_true  <- as.numeric(as.character(validation_df$high_risk))
y_pred  <- validation_df$pred_reduced

# 혼동행렬
tab <- table(Predicted = y_pred, Actual = y_true)
tab

# 정확도(Accuracy)
acc_reduced <- mean(y_pred == y_true)
acc_reduced

# Sensitivity(= TPR, 실제 1 중에서 1로 맞춘 비율)
sens_reduced <- tab["1", "1"] / sum(tab[, "1"])
sens_reduced

# Specificity(= TNR, 실제 0 중에서 0으로 맞춘 비율)
spec_reduced <- tab["0", "0"] / sum(tab[, "0"])
spec_reduced



