# 1. occupation 단위로 merge 된 df라고 가정
#    (abilities + knowledges + skills + tech + work_context + automation 등 통합)

# 2. cluster별 대표 feature set 정의 (실제 컬럼명으로 교체)
comm_vars <- c("Active_Listening", "Service_Orientation", "Social_Perceptiveness")
cog_vars  <- c("Critical_Thinking", "Complex_Problem_Solving", "Math_Reasoning")
tech_vars <- c("Programming", "Technology_Design", "Engineering_Knowledge")
ops_vars  <- c("Operation_Monitoring", "Equipment_Maintenance", "Manual_Dexterity")
mgmt_vars <- c("Mgmt_of_Personnel", "Coordination", "Negotiation")

# 3. 표준화 후 평균 점수 계산
scale_cols <- function(df, cols) {
  scale(df[, cols, drop = FALSE]) |> as.data.frame()
}

df_scores <- df %>%
  bind_cols(scale_cols(., unique(c(comm_vars, cog_vars, tech_vars, ops_vars, mgmt_vars)))) %>%
  mutate(
    score_comm = rowMeans(across(all_of(comm_vars)), na.rm = TRUE),
    score_cog  = rowMeans(across(all_of(cog_vars)),  na.rm = TRUE),
    score_tech = rowMeans(across(all_of(tech_vars)), na.rm = TRUE),
    score_ops  = rowMeans(across(all_of(ops_vars)),  na.rm = TRUE),
    score_mgmt = rowMeans(across(all_of(mgmt_vars)), na.rm = TRUE)
  )

# 4. 가장 높은 score를 가진 cluster를 job_cluster로
df_scores <- df_scores %>%
  rowwise() %>%
  mutate(
    job_cluster = c("comm_service", "cognitive_anal", "tech_design", "ops_maintenance", "management")[
      which.max(c(score_comm, score_cog, score_tech, score_ops, score_mgmt))
    ]
  ) %>%
  ungroup()
