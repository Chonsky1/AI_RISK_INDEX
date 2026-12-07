library(dplyr)
library(readr)

# 1) 데이터 불러오기
df <- read_csv("Final_Joined_Output.csv")

# 2) capping 함수 정의 (하위 1%, 상위 99%)
cap_var <- function(x, lower = 0.01, upper = 0.99) {
  if (!is.numeric(x)) return(x)  # 숫자형만 적용
  
  q_low  <- quantile(x, lower, na.rm = TRUE)
  q_high <- quantile(x, upper, na.rm = TRUE)
  
  x[x < q_low]  <- q_low
  x[x > q_high] <- q_high
  return(x)
}

# 3) 모든 numeric 변수에 대해 capping 적용
df_capped <- df %>%
  mutate(across(where(is.numeric), ~ cap_var(.x, 0.01, 0.99)))

# 4) 결과 확인
summary(df_capped)

# 5) 파일 저장 (원하면)
write_csv(df_capped, "Final_Joined_Output_capped.csv")
