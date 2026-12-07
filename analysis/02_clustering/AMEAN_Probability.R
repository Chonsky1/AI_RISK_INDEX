#A_MEAN vs Probabiliy

# 패키지 로드
library(dplyr)
library(ggplot2)

library(factoextra)   # 군집 시각화용 (없으면 install.packages("factoextra"))

setwd("C:/Users/user/Desktop/project2")

# 데이터 불러오기
df <- read.csv("Final_Joined_Output_with_wage.csv")




str(df[, c("Occupation", "A_MEAN", "Probability")])
summary(df[, c("A_MEAN", "Probability")])

df2 <- df %>%
  mutate(
    A_MEAN = gsub('"', '', A_MEAN),     # 문자열에서 " 제거
    A_MEAN = as.numeric(A_MEAN),
    
    Probability = gsub('"', '', Probability),
    Probability = as.numeric(Probability)
  )






df_clust <- df2 %>%
  select(Occupation, SOC, A_MEAN, Probability) %>%   # SOC 있으면 같이 보관
  filter(
    !is.na(A_MEAN),
    !is.na(Probability),
    A_MEAN > 0
  )

nrow(df_clust)
head(df_clust)

str(df$A_MEAN)
str(df$Probability)




# 클러스터링에 쓸 숫자 변수만 따로
clust_vars <- df_clust %>%
  select(A_MEAN, Probability)

# 표준화(평균 0, 표준편차 1)
clust_scaled <- scale(clust_vars)

# 클러스터링에 쓸 숫자 변수만 따로
clust_vars <- df_clust %>%
  select(A_MEAN, Probability)

# 표준화(평균 0, 표준편차 1)
clust_scaled <- scale(clust_vars)


set.seed(123)

# 2~6개 클러스터 후보

png("elbow.png")
fviz_nbclust(clust_scaled, kmeans, method = "wss") + 
  ggtitle("Elbow Method for optimal k")
dev.off()


fviz_nbclust(clust_scaled, kmeans, method = "silhouette") + 
  ggtitle("Silhouette Method for optimal k")

#k=2 or 3!

#k=2인 경우


set.seed(123)  # 재현 가능성 위해 고정

k <- 3  # 네가 바꾸고 싶으면 여기만 수정

km_res <- kmeans(clust_scaled,
                 centers = k,
                 nstart  = 25)

km_res
km_res$centers  # 표준화된 공간의 중심

df_clust <- df_clust %>%
  mutate(cluster = factor(km_res$cluster))

df_clust
write.csv(df_clust, "df_clust.csv", row.names = FALSE)

full_features <- read.csv("FULL_MERGED_DATA_CLEAN.csv")

jobs_full <- df_clust %>% 
  left_join(full_features, by = "SOC")   # SOC 기준



cor(Probability, A_MEAN, use = "jobs_full", method = "pearson")



cor.test(jobs_full$A_MEAN, jobs_full$Probability, method="pearson")

library(corrplot)
library(ggplot2)

df_clean <- d

ggplot(jobs_full, aes(x = A_MEAN, y = Probability)) +
  geom_point(alpha = 0.6) +
  geom_smooth(method = "lm", color = "blue") +
  theme_minimal() +
  labs(
    title = "Correlation between A_MEAN and Probability",
    x = "A_MEAN",
    y = "Probability"
  )
ggsave("cor.png")







df_clust %>% 
  filter(SOC == "29-7071") %>% 
  select(Occupation, SOC, A_MEAN, Probability, cluster)












library(dplyr)
library(readxl)

# 1) 특징 데이터
features_df <- read_excel("FULL_MERGED_DATA_CLEAN.xlsx")

# 2) C1/C2/C3 클러스터 매핑
cluster_map <- read.csv("df_clust.csv")  # 예: soc_code, cluster

# 3) 두 개를 SOC 기준으로 join
jobs_full <- features_df %>%
  left_join(cluster_map, by = "soc_code")

# 구조 확인
str(jobs_full)

# 1) 사용하려는 feature 컬럼 자동 추출 (SOC, Occupation, cluster 제외)
feature_cols <- jobs_full %>%
  select(where(is.numeric)) %>%
  colnames()

# 2) 표준화된 feature 행렬 생성
jobs_scaled <- jobs_full %>%
  mutate(across(all_of(feature_cols), scale))

feature_matrix <- as.matrix(jobs_scaled[, feature_cols])
rownames(feature_matrix) <- jobs_full$soc_code



# 코사인 유사도 함수
cosine_sim <- function(x, y) {
  sum(x * y) / (sqrt(sum(x^2)) * sqrt(sum(y^2)))
}

# 추천 함수
recommend_similar_c3 <- function(soc_code, jobs_full, feature_matrix, target_cluster = "C3", top_n = 10) {
  
  # 기준 직무 벡터
  v <- feature_matrix[soc_code, ]
  
  # 전체 직무와의 유사도 계산
  similarity_vector <- apply(feature_matrix, 1, cosine_sim, y = v)
  
  # 결과 조합
  out <- jobs_full %>%
    mutate(similarity = similarity_vector) %>%
    filter(cluster == target_cluster, soc_code != soc_code) %>%
    arrange(desc(similarity)) %>%
    select(soc_code, Occupation, cluster, similarity) %>%
    slice_head(n = top_n)
  
  return(out)
}

recommend_similar_c3("29-2052
", jobs_full, feature_matrix)





recommend_similar_c3(
  soc_code = "41-2031",
  jobs_full = jobs_full,
  feature_matrix = feature_matrix,
  target_cluster = "C3",
  top_n = 10
)


library(dplyr)

# jobs_full: df_clust + (필요한 feature들 + domain_cluster 붙인 최종 테이블이라고 가정)
# 아래는 예시: 이미 jobs_full 안에 soc_code, Occupation, domain_cluster, 수치형 변수들이 있다고 가정

# 1) 사용할 수치형 컬럼 자동 선택 (임금, risk, skill 등)
feature_cols <- jobs_full %>%
  select(where(is.numeric)) %>% 
  colnames()

# 2) 표준화된 feature 행렬 만들기
jobs_scaled <- jobs_full %>%
  mutate(across(all_of(feature_cols), scale))

feature_matrix <- as.matrix(jobs_scaled[, feature_cols])

# 행 이름을 soc_code로
rownames(feature_matrix) <- jobs_scaled$soc_code

cosine_sim <- function(x, y) {
  sum(x * y) / (sqrt(sum(x^2)) * sqrt(sum(y^2)))
}

recommend_similar_c3 <- function(soc_code,
                                 jobs_full,
                                 feature_matrix,
                                 target_cluster = "C3",
                                 cluster_col = "domain_cluster",
                                 top_n = 10) {
  
  # 방어 코드: soc_code가 feature_matrix 안에 있는지 확인
  if (!soc_code %in% rownames(feature_matrix)) {
    stop("지정한 soc_code가 feature_matrix의 rownames에 없습니다: ", soc_code)
  }
  
  # 기준 직무 벡터
  v <- feature_matrix[soc_code, ]
  
  # 유사도 계산
  similarity_vec <- apply(feature_matrix, 1, cosine_sim, y = v)
  
  src_soc <- soc_code  # filter에서 쓸 별도 변수
  
  out <- jobs_full %>%
    mutate(similarity = similarity_vec) %>%
    # 🔴 여기서 kmeans cluster가 아니라 domain_cluster 기준으로 필터
    filter(.data[[cluster_col]] == target_cluster,
           soc_code != src_soc) %>%
    arrange(desc(similarity)) %>%
    select(soc_code, Occupation, !!cluster_col, similarity) %>%
    slice_head(n = top_n)
  
  return(out)
}
rec_retail <- recommend_similar_c3(
  soc_code       = "29-2052",
  jobs_full      = jobs_full,
  feature_matrix = feature_matrix,
  target_cluster = "C3",
  cluster_col    = "domain_cluster",
  top_n          = 10
)

rec_retail


recommend_similar_c3 <- function(soc_code, feature_matrix, top_n = 10) {
  
  base_job <- feature_matrix %>% filter(SOC == soc_code)
  if (nrow(base_job) == 0) stop("SOC 코드 없음")
  
  base_vec <- base_job %>% select(A_MEAN, Probability)
  
  c3_jobs <- feature_matrix %>% filter(cluster == 3)
  
  result <- c3_jobs %>%
    mutate(similarity = sqrt(
      (A_MEAN - base_vec$A_MEAN)^2 +
        (Probability - base_vec$Probability)^2
    )) %>%
    arrange(similarity) %>%
    slice(1:top_n)
  
  return(result)
}
recommend_similar_c3("29-2071", df_clust)   # Medical Records Specialists가 C3에 없었음
recommend_similar_c3("31-9092", df_clust)   # Medical Assistants






















library(dplyr)
library(writexl)   # xlsx 저장용 (필요한 경우 설치)

# -----------------------------------
# 1) k-means 결과가 포함된 df_clust 예시
# df_clust에는 다음 변수가 포함되어야 함:
# SOC, Occupation, A_MEAN, Probability, cluster
# -----------------------------------

# df_clust 확인
head(df_clust)

# -----------------------------------
# 2) 도메인 기반 cluster(C1/C2/C3) 테이블과 merge
#   - domain_cluster_df: SOC + domain_cluster
# -----------------------------------

final_table <- df_clust %>%
  left_join(domain_cluster_df, by = "SOC") %>% 
  rename(
    kmeans_cluster = cluster,
    domain_cluster = comm_cluster
  ) %>%
  select(
    SOC,
    Occupation,
    A_MEAN,
    Probability,
    kmeans_cluster,
    domain_cluster
  )

# -----------------------------------
# 3) CSV 파일로 저장
# -----------------------------------

write.csv(final_table,
          "Cluster_Combined_Output.csv",
          row.names = FALSE)

# -----------------------------------
# 4) XLSX 파일로 저장 (원하면)
# -----------------------------------

write_xlsx(final_table,
           "Cluster_Combined_Output.xlsx")




# 클러스터별 요약
cluster_summary <- df_clust %>%
  group_by(cluster) %>%
  summarise(
    n              = n(),
    mean_A_MEAN    = mean(A_MEAN, na.rm = TRUE),
    sd_A_MEAN      = sd(A_MEAN, na.rm = TRUE),
    mean_Prob      = mean(Probability, na.rm = TRUE),
    sd_Prob        = sd(Probability, na.rm = TRUE),
    min_A_MEAN     = min(A_MEAN),
    max_A_MEAN     = max(A_MEAN),
    min_Prob       = min(Probability),
    max_Prob       = max(Probability)
  )

cluster_summary

#cluster 1은 평균 연봉 54428, 평균 Probability 0.809 (저연봉+고위험)
#cluster 2는 평균 연봉 98978, 평균 Probability 0.126 (고연봉 + 저위험)

ggplot(df_clust, aes(x = Probability, y = A_MEAN, color = cluster)) +
  geom_point(alpha = 0.7) +
  labs(
    x = "Automation Risk (Probability)",
    y = "Mean Annual Wage (A_MEAN)",
    color = "Cluster"
  ) +
  theme_minimal()
ggsave("cluster.png")



# 각 클러스터에서 대표 직무 5개씩 보기
set.seed(123)
df_clust %>%
  group_by(cluster) %>%
  slice_sample(n = 5) %>%
  arrange(cluster, desc(A_MEAN)) %>%
  select(cluster, SOC, Occupation, A_MEAN, Probability)

# 평균적으로 A_MEAN 높고 Probability 낮은 클러스터 확인
cluster_summary

# 예: cluster 1이 저연봉+고위험험이라면:
df_low_danger <- df_clust %>%
  filter(cluster == 1) %>%
  arrange(desc(A_MEAN))

df_low_danger %>%
  select(Occupation, SOC, A_MEAN, Probability)

# 예: cluster 2이 고연봉+저위험험이라면:
df_high_safe <- df_clust %>%
  filter(cluster == 2) %>%
  arrange(desc(A_MEAN))
df_high_safe %>%
  select(Occupation, SOC, A_MEAN, Probability)


#cluster 3: 중연봉+저위험
df_med_safe <- df_clust %>%
  filter(cluster == 3) %>%
  arrange(desc(A_MEAN))

df_med_safe %>%
  select(Occupation, SOC, A_MEAN, Probability)



#cluster별 feature 차이 계산

# df2(원 데이터) + df_clust의 cluster 정보 결합
df_full <- df2 %>%
  inner_join(
    df_clust %>% select(SOC, cluster),
    by = "SOC"
  )

str(df)


edu_summary <- df_full %>%
  group_by(cluster) %>%
  summarise(
    n               = n(),
    mean_job     = mean(Job.Zone, na.rm = TRUE),
    mean_com       = mean(communication_media, na.rm = TRUE),
    mean_verb        = mean(cog_verbal, na.rm = TRUE),
    mean_res    = mean(cog_reasoning, na.rm = TRUE),
    mean_trob = mean(complex_troubleshoot, na.rm = TRUE),
    mean_soc     = mean(social, na.rm = TRUE),
    mean_int        = mean(Social_Interaction, na.rm = TRUE),
    mean_beh     = mean(social_behavioral, na.rm = TRUE),
    mean_aut     = mean(Automation_Structure, na.rm = TRUE),
    mean_sed     = mean(Sedentary_Workload, na.rm = TRUE),
  )

edu_summary


skill_summary <- df_full %>%
  group_by(cluster) %>%
  summarise(
    across(starts_with("cog_"),    ~ mean(.x, na.rm = TRUE), .names = "mean_{.col}"),
    across(starts_with("comm_"),   ~ mean(.x, na.rm = TRUE), .names = "mean_{.col}"),
    across(starts_with("tech_"),   ~ mean(.x, na.rm = TRUE), .names = "mean_{.col}"),
    across(starts_with("manage_"), ~ mean(.x, na.rm = TRUE), .names = "mean_{.col}")
  )

skill_summary

edu_13 <- df_full %>%
  filter(cluster %in% c(1, 3)) %>%
  group_by(cluster) %>%
  summarise(
    n               = n(),
    mean_A_MEAN     = mean(A_MEAN, na.rm = TRUE),
    mean_Prob       = mean(Probability, na.rm = TRUE),
    mean_edu        = mean(Required.Level.of.Education, na.rm = TRUE),
    mean_jobzone    = mean(Job.Zone, na.rm = TRUE),
    mean_experience = mean(Related.Work.Experience, na.rm = TRUE)
  )

edu_13








library(dplyr)
library(readr)

final <- read_csv("Final_Joined_Output_with_wage.csv")
df_clust <- read_csv("df_clust.csv")   # 여기 cluster 컬럼 있음!

merged <- final %>%
  left_join(df_clust %>% select(SOC, cluster), by = "SOC")
# 수치형 변수만 선택 (cluster 제외)
num_vars <- merged %>%
  select(where(is.numeric)) %>%
  select(-cluster) %>%
  colnames()

# 수치형 매트릭스 만들기
X <- merged %>% select(all_of(num_vars))

# 결측치 평균으로 대체
for(col in num_vars){
  X[[col]][is.na(X[[col]])] <- mean(X[[col]], na.rm = TRUE)
}

# 분산 0인 컬럼 제거
X <- X %>% select(where(~ sd(.x, na.rm=TRUE) > 0))

# 표준화
X_scaled <- scale(X)


cosine_sim <- function(a, b){
  sum(a * b) / (sqrt(sum(a * a)) * sqrt(sum(b * b)))
}


recommend_similar_C3 <- function(target_soc, merged, X_scaled, top_n = 5){
  
  # 대상 직무 찾기
  target_idx <- which(merged$SOC == target_soc)[1]
  if(length(target_idx) == 0){
    stop("SOC 코드가 데이터에 없습니다: ", target_soc)
  }
  
  target_vec <- X_scaled[target_idx, ]
  
  # cluster==3인 후보 필터
  cand_idx <- which(merged$cluster == 3 & merged$SOC != target_soc)
  if(length(cand_idx) == 0){
    stop("cluster=3 후보가 없습니다.")
  }
  
  # 코사인 유사도 계산
  sims <- sapply(cand_idx, function(i){
    cosine_sim(target_vec, X_scaled[i, ])
  })
  
  # 결과 정리
  result <- tibble(
    SOC = merged$SOC[cand_idx],
    Occupation = merged$Occupation[cand_idx],
    similarity = sims
  ) %>%
    arrange(desc(similarity)) %>%
    slice(1:top_n)
  
  return(result)
}


targets <- c("41-2031", "41-2011", "41-9011",
             "29-2052", "43-3051", "43-6013")

results <- lapply(targets, function(soc){
  list(
    target = soc,
    result = recommend_similar_C3(soc, merged, X_scaled, top_n = 10)
  )
})

results





df_clust %>% 
  filter(SOC == "43-4051") %>% 
  select(Occupation, SOC, A_MEAN, Probability, cluster)

