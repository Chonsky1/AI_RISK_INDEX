library(readr)
library(dplyr)
library(ggplot2)
library(reshape2)

# 1. 데이터 불러오기
tech <- read_csv("technology_skill_ai_automation2.csv")
str(tech)

# 2. Y/N → 1/0 변환
tech_binary <- tech %>%
  mutate(
    Hot_Tech_num = ifelse(`Hot Technology` == "Y", 1,
                          ifelse(`Hot Technology` == "N", 0, NA)),
    In_Demand_num = ifelse(`In Demand` == "Y", 1,
                           ifelse(`In Demand` == "N", 0, NA))
  )

# 3. 분석에 필요한 변수만 선택
cor_data <- tech_binary %>%
  select(Probability, Hot_Tech_num, In_Demand_num) %>%
  na.omit()     # 결측치 제거

# 4. Pearson 상관분석 실행 (상관계수 행렬)
cor_matrix <- cor(cor_data, use = "complete.obs", method = "pearson")
print(cor_matrix)

# 4-1. 각 상관계수에 대한 p-value 행렬 계산
vars <- colnames(cor_data)
n <- length(vars)

p_matrix <- matrix(NA, nrow = n, ncol = n,
                   dimnames = list(vars, vars))

for (i in 1:n) {
  for (j in 1:n) {
    test <- cor.test(cor_data[[i]], cor_data[[j]], method = "pearson")
    p_matrix[i, j] <- test$p.value
  }
}

print(p_matrix)

# 5. Heatmap 시각화 (상관계수 + p-value 함께 보기용 데이터)
melt_corr <- melt(cor_matrix, varnames = c("Var1", "Var2"), value.name = "corr")
melt_p    <- melt(p_matrix,   varnames = c("Var1", "Var2"), value.name = "p_value")

# 상관 + p-value 합치기
melted <- melt_corr %>%
  left_join(melt_p, by = c("Var1", "Var2"))

# p-value를 보기 좋게 포맷팅 (소수점 3자리)
melted <- melted %>%
  mutate(p_label = sprintf("p=%.3f", p_value))

# 5-1. 상관계수 heatmap만 (원래 코드와 동일)
ggplot(melted, aes(x = Var1, y = Var2, fill = corr)) +
  geom_tile(color = "white") +
  scale_fill_gradient2(low = "blue", high = "red", mid = "white",
                       midpoint = 0, limit = c(-1, 1)) +
  theme_minimal() +
  labs(title = "Correlation Heatmap: Probability vs Tech Variables",
       x = "", y = "")

# 5-2. 상관계수 heatmap + p-value 텍스트도 같이 표시하고 싶으면:
ggplot(melted, aes(x = Var1, y = Var2, fill = corr)) +
  geom_tile(color = "white") +
  geom_text(aes(label = p_label), size = 3) +  # 중앙에 p-value 표시
  scale_fill_gradient2(low = "blue", high = "red", mid = "white",
                       midpoint = 0, limit = c(-1, 1)) +
  theme_minimal() +
  labs(title = "Correlation Heatmap with p-values",
       x = "", y = "")
