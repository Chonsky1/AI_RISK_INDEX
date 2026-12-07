library(dplyr)
library(ggplot2)
library(tidyr)
library(corrplot)


# 1) 데이터 불러오기
df <- read.csv("skills_ai_automation22.csv")

# 2) SOC와 Occupation 제거
df2 <- df %>%
  select(-SOC, -Occupation)

# 3) 숫자형 변수만 선택 + 결측치 제거
df_num <- df2 %>%
  select(where(is.numeric)) %>%
  drop_na()

# 4) 상관행렬 계산 (Pearson)
corr_mat <- cor(df_num, method = "pearson")

# 5) Probability와의 상관계수만 보고 싶을 때
prob_corr <- corr_mat[ , "Probability", drop = FALSE]
prob_corr




corr_mat <- cor(df_num, method = "pearson")

prob_corr <- corr_mat[, "Probability"]

prob_corr_df <- data.frame(
  variable = names(prob_corr),
  correlation = as.numeric(prob_corr)
) %>%
  filter(variable != "Probability") %>%
  mutate(abs_corr = abs(correlation)) %>%
  arrange(desc(abs_corr))

prob_corr_df


prob_corr_df %>%
  filter(abs_corr >= 0.5)


# ---------------------------- #
# 7) ggplot2 버전의 heatmap 생성
# ---------------------------- #

# 상관행렬을 long format으로 변환
corr_df <- as.data.frame(corr_mat) %>%
  mutate(var1 = rownames(.)) %>%
  pivot_longer(
    cols = -var1,
    names_to = "var2",
    values_to = "corr"
  )

# heatmap 시각화
ggplot(corr_df, aes(x = var1, y = var2, fill = corr)) +
  geom_tile() +
  scale_fill_gradient2(low = "blue", mid = "white", high = "red",
                       midpoint = 0, limits = c(-1,1)) +
  theme_minimal() +
  theme(
    axis.text.x = element_text(angle = 90, hjust = 1, size = 7),
    axis.text.y = element_text(size = 7)
  ) +
  labs(title = "Correlation Heatmap (Pearson)",
       x = "", y = "")
