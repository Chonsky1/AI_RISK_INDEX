library(dplyr)

setwd("C:/Users/user/Desktop/project2")

# 1) 데이터 불러오기
df <- read.csv("knowledges_ai_automation2.csv")

# 2) 제외할 변수들 지정
drop_vars <- c(
  "SOC", "Occupation", "Probability",
  "Alabama","Alaska","Arizona","Arkansas","California","Colorado",
  "Connecticut","Delaware","District.of.Columbia","Florida","Georgia",
  "Hawaii","Idaho","Illinois","Indiana","Iowa","Kansas","Kentucky",
  "Louisiana","Maine","Maryland","Massachusetts","Michigan","Minnesota",
  "Mississippi","Missouri","Montana","Nebraska","Nevada","New.Hampshire",
  "New.Jersey","New.Mexico","New.York","North.Carolina","North.Dakota",
  "Ohio","Oklahoma","Oregon","Pennsylvania","Rhode.Island",
  "South.Carolina","South.Dakota","Tennessee","Texas","Utah","Vermont",
  "Virginia","Washington","West.Virginia","Wisconsin","Wyoming"
)

# 3) Probability는 남기고 나머지 drop_vars만 제거
df2 <- df %>%
  select(
    Probability,
    everything()
  ) %>%
  select(
    -all_of(setdiff(drop_vars, "Probability"))
  )

# 4) Probability를 numeric으로 변환
df2 <- df2 %>%
  mutate(Probability = as.numeric(Probability))

# 5) 숫자형 변수만 추출
df_num <- df2 %>% select(where(is.numeric))

# 6) 🔥 결측치 제거 (완전한 케이스만)
df_complete <- na.omit(df_num)

# 7) 상관행렬 계산 (Pearson)
corr_mat <- cor(df_complete, method = "pearson")

# 8) Probability vs 나머지 변수 상관만 추출
prob_corr <- corr_mat[, "Probability"]

# 9) 데이터프레임 정리 + 절댓값 기준 정렬
prob_corr_df <- data.frame(
  variable    = names(prob_corr),
  correlation = as.numeric(prob_corr)
) %>%
  filter(variable != "Probability") %>%
  mutate(abs_corr = abs(correlation)) %>%
  arrange(desc(abs_corr))

# 10) 결과 출력
prob_corr_df




library(dplyr)

setwd("C:/Users/user/Desktop/project2")

# 1) 데이터 불러오기
df <- read.csv("knowledges_ai_automation2.csv")

# 2) 제외할 변수들 지정
drop_vars <- c(
  "SOC", "Occupation", "Probability",
  "Alabama","Alaska","Arizona","Arkansas","California","Colorado",
  "Connecticut","Delaware","District.of.Columbia","Florida","Georgia",
  "Hawaii","Idaho","Illinois","Indiana","Iowa","Kansas","Kentucky",
  "Louisiana","Maine","Maryland","Massachusetts","Michigan","Minnesota",
  "Mississippi","Missouri","Montana","Nebraska","Nevada","New.Hampshire",
  "New.Jersey","New.Mexico","New.York","North.Carolina","North.Dakota",
  "Ohio","Oklahoma","Oregon","Pennsylvania","Rhode.Island",
  "South.Carolina","South.Dakota","Tennessee","Texas","Utah","Vermont",
  "Virginia","Washington","West.Virginia","Wisconsin","Wyoming"
)

# 3) Probability는 남기고 나머지 drop_vars만 제거
df2 <- df %>%
  select(
    Probability,
    everything()
  ) %>%
  select(
    -all_of(setdiff(drop_vars, "Probability"))
  )

# 4) Probability를 numeric으로 변환
df2 <- df2 %>%
  mutate(Probability = as.numeric(Probability))

# 5) 숫자형 변수만 추출
df_num <- df2 %>% select(where(is.numeric))

# 6) 🔥 결측치 제거 (완전한 케이스만)
df_complete <- na.omit(df_num)

# 7) 상관행렬 계산 (Pearson)
corr_mat <- cor(df_complete, method = "pearson")

# 8) Probability vs 나머지 변수 상관만 추출
prob_corr <- corr_mat[, "Probability"]

# 9) 데이터프레임 정리 + 절댓값 기준 정렬
prob_corr_df <- data.frame(
  variable    = names(prob_corr),
  correlation = as.numeric(prob_corr)
) %>%
  filter(variable != "Probability") %>%
  mutate(abs_corr = abs(correlation)) %>%
  arrange(desc(abs_corr))

# 🔥 10) 절댓값 0.5 이상인 변수만 출력
strong_corr <- prob_corr_df %>%
  filter(abs_corr >= 0.5) %>%
  select(variable, correlation)

strong_corr
