#risk index 비교

library(dplyr)
library(readr)
setwd("C:/Users/user/Desktop/project2/cluster2")
adj  <- read_csv("Adjusted_Automation_Risk2.csv")
frey <- read_csv("Final_Joined_Output.csv")

colnames(adj)
colnames(frey)
#O*NET-SOC Code
#AdjRisk
#SOC
#Probability


# 1) 우리의 Adjusted Automation Risk
adj_clean <- adj %>%
  dplyr::select(soc_code, AdjRisk)


# 2) Frey의 Automation Risk
frey_clean <- frey %>%
  dplyr::rename(
    soc_code = SOC,   # 실제 컬럼명에 맞게 수정해줘
    FreyRisk = Probability         # Frey automation risk
  ) %>%
  dplyr::select(soc_code, FreyRisk)

# 3) SOC 코드 기준으로 join
compare_df <- adj_clean %>%
  inner_join(frey_clean, by = "soc_code")

dim(compare_df)
head(compare_df)

# 상관계수
cor(compare_df$AdjRisk, compare_df$FreyRisk, use = "complete.obs")

# 차이 (우리 - Frey)
compare_df <- compare_df %>%
  dplyr::mutate(diff = AdjRisk - FreyRisk)

summary(compare_df$diff)

library(ggplot2)

ggplot(compare_df, aes(x = FreyRisk, y = AdjRisk)) +
  geom_point(alpha = 0.6) +
  geom_smooth(method = "lm", se = FALSE) +
  labs(
    x = "Frey Automation Risk",
    y = "Adjusted Automation Risk",
    title = "Comparison: Frey vs Adjusted Automation Risk"
  )
ggsave("vs.png")

geom_smooth(method = "loess")

library(ggplot2)
library(tidyr)

compare_df_long <- compare_df %>%
  pivot_longer(cols = c(AdjRisk, FreyRisk),
               names_to = "Index",
               values_to = "Value")

ggplot(compare_df_long, aes(x = Value, fill = Index)) +
  geom_histogram(alpha = 0.5, position = "identity", bins = 30) +
  facet_wrap(~ Index, ncol = 1) +
  theme_minimal()
ggsave("adjfrey.png")



cut3 <- function(x) {
  q <- quantile(x, probs = c(1/3, 2/3), na.rm = TRUE)
  cut(x,
      breaks = c(-Inf, q[1], q[2], Inf),
      labels = c("Low", "Mid", "High"),
      right  = TRUE)
}

compare_df <- compare_df %>%
  mutate(
    Adj_cat  = cut3(AdjRisk),
    Frey_cat = cut3(FreyRisk)
  )

table(compare_df$Adj_cat, compare_df$Frey_cat)
install.packages("psych")
library(psych)
cohen.kappa(table(compare_df$Adj_cat, compare_df$Frey_cat))



top_diff <- compare_df %>%
  mutate(diff = AdjRisk - FreyRisk) %>%
  arrange(desc(abs(diff))) %>%
  slice(1:30)   # 상위 30개 정도

compare_df <- compare_df %>%
  left_join(
    model_df %>% dplyr::select(soc_code, Title),
    by = "soc_code"
  )

top_diff <- compare_df %>%
  mutate(diff = AdjRisk - FreyRisk) %>%
  arrange(desc(abs(diff))) %>%
  slice(1:50)   # 상위 30개 정도
library(dplyr)
print(top_diff %>%
  dplyr::select(soc_code, Title, AdjRisk, FreyRisk, diff), n=50)




lm_adj  <- lm(growth_rate ~ AdjRisk,  data = compare_df)
lm_frey <- lm(growth_rate ~ FreyRisk, data = compare_df)

summary(lm_adj)$r.squared
summary(lm_frey)$r.squared


library(dplyr)

# threshold 설정
frey_cut  <- median(compare_df$FreyRisk, na.rm = TRUE)
adj_cut   <- median(compare_df$AdjRisk,   na.rm = TRUE)

dual_matrix <- compare_df %>%
  mutate(
    Frey_group = ifelse(FreyRisk >= frey_cut, "High_Frey", "Low_Frey"),
    Adj_group  = ifelse(AdjRisk  >= adj_cut,  "High_Adj",  "Low_Adj"),
    
    Dual_Category = case_when(
      Frey_group == "Low_Frey"  & Adj_group == "Low_Adj"  ~ "A. Resilient (Safe & Stable)",
      Frey_group == "Low_Frey"  & Adj_group == "High_Adj" ~ "B. Fragile (Structurally Declining)",
      Frey_group == "High_Frey" & Adj_group == "Low_Adj"  ~ "C. Protected (Tech-feasible but Safe)",
      Frey_group == "High_Frey" & Adj_group == "High_Adj" ~ "D. High-Risk (Tech + Economic Risk)",
      TRUE ~ NA_character_
    )
  )

dual_matrix %>% count(Dual_Category)

library(ggplot2)

ggplot(dual_matrix, aes(x = FreyRisk, y = AdjRisk, color = Dual_Category)) +
  geom_point(alpha = 0.6) +
  geom_vline(xintercept = frey_cut, linetype = "dashed") +
  geom_hline(yintercept = adj_cut,  linetype = "dashed") +
  theme_minimal() +
  labs(title = "Dual Automation Risk Matrix (Frey vs Adjusted)")



fit_alpha <- lm(AdjRisk ~ FreyRisk, data = compare_df)
summary(fit_alpha)

alpha_opt <- coef(fit_alpha)[2]
alpha_opt


compare_df <- compare_df %>%
  mutate(CompositeRisk = alpha_opt * FreyRisk + (1 - alpha_opt) * AdjRisk)


compare_df %>%
  arrange(desc(CompositeRisk)) %>% head(20)

# dual_matrix: 이미 Frey_group, Adj_group, Dual_Category까지 들어있는 상태라고 가정

dual_matrix %>% count(Dual_Category)

# 각 카테고리별 상위 몇 개 직무 예시 보기
example_jobs <- dual_matrix %>%
  group_by(Dual_Category) %>%
  slice_head(n = 10) %>%
  ungroup() %>%
  dplyr::select(Dual_Category, soc_code, Title, FreyRisk, AdjRisk)

print(example_jobs,n=40)

# 예: 내가 보고 싶은 SOC 코드
target_soc <- "43-6013"

dual_matrix %>%
  dplyr::filter(soc_code == target_soc) %>%
  dplyr::select(soc_code, Title, FreyRisk, AdjRisk, Dual_Category)



