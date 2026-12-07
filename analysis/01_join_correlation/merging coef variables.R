


keep_vars <- c(
  "SOC", "Occupation", "Probability",
  "Active.Learning_LV",
  "Learning.Strategies_IM",
  "Learning.Strategies_LV",
  "Social.Perceptiveness_LV",
  "Active.Learning_IM",
  "Monitoring_LV",
  "Complex.Problem.Solving_LV",
  "Systems.Evaluation_IM",
  "Judgment.and.Decision.Making_LV",
  "Systems.Evaluation_LV",
  "Systems.Analysis_IM",
  "Instructing_LV",
  "Critical.Thinking_IM",
  "Speaking_LV",
  "Instructing_IM",
  "Judgment.and.Decision.Making_IM",
  "Persuasion_LV",
  "Critical.Thinking_LV",
  "Systems.Analysis_LV",
  "Writing_LV",
  "Speaking_IM",
  "Complex.Problem.Solving_IM",
  "Coordination_LV",
  "Active.Listening_LV",
  "Social.Perceptiveness_IM",
  "Reading.Comprehension_LV",
  "Active.Listening_IM",
  "Management.of.Personnel.Resources_LV",
  "Operations.Analysis_LV",
  "Persuasion_IM",
  "Time.Management_LV",
  "Operations.Analysis_IM",
  "Coordination_IM",
  "Writing_IM",
  "Negotiation_LV",
  "Service.Orientation_LV",
  "Management.of.Personnel.Resources_IM",
  "Reading.Comprehension_IM",
  "Negotiation_IM",
  "Monitoring_IM",
  "Service.Orientation_IM"
)

library(dplyr)

# 데이터 불러오기
df <- read.csv("skills_ai_automation22.csv")

# 남길 변수 리스트
keep_vars <- c(
  "SOC", "Occupation", "Probability",
  "Active.Learning_LV",
  "Learning.Strategies_IM",
  "Learning.Strategies_LV",
  "Social.Perceptiveness_LV",
  "Active.Learning_IM",
  "Monitoring_LV",
  "Complex.Problem.Solving_LV",
  "Systems.Evaluation_IM",
  "Judgment.and.Decision.Making_LV",
  "Systems.Evaluation_LV",
  "Systems.Analysis_IM",
  "Instructing_LV",
  "Critical.Thinking_IM",
  "Speaking_LV",
  "Instructing_IM",
  "Judgment.and.Decision.Making_IM",
  "Persuasion_LV",
  "Critical.Thinking_LV",
  "Systems.Analysis_LV",
  "Writing_LV",
  "Speaking_IM",
  "Complex.Problem.Solving_IM",
  "Coordination_LV",
  "Active.Listening_LV",
  "Social.Perceptiveness_IM",
  "Reading.Comprehension_LV",
  "Active.Listening_IM",
  "Management.of.Personnel.Resources_LV",
  "Operations.Analysis_LV",
  "Persuasion_IM",
  "Time.Management_LV",
  "Operations.Analysis_IM",
  "Coordination_IM",
  "Writing_IM",
  "Negotiation_LV",
  "Service.Orientation_LV",
  "Management.of.Personnel.Resources_IM",
  "Reading.Comprehension_IM",
  "Negotiation_IM",
  "Monitoring_IM",
  "Service.Orientation_IM"
)

# 새로운 데이터셋 생성
df_selected <- df %>%
  select(all_of(keep_vars))

# 결과 확인
glimpse(df_selected)

# 저장하고 싶다면:
write.csv(df_selected, "skills_filtered.csv", row.names = FALSE)




library(dplyr)

# 1) 데이터 불러오기
know <- read.csv("knowledges_ai_automation2.csv")

# 2) 남길 변수 목록 지정
vars_to_keep <- c(
  "SOC",
  "Sociology.and.Anthropology",
  "Education.and.Training",
  "Psychology",
  "Philosophy.and.Theology",
  "Communications.and.Media",
  "English.Language"
)

# 3) 해당 변수들만 선택
know_selected <- know %>%
  select(all_of(vars_to_keep))

# 4) 결과 확인
head(know_selected)

# 5) CSV로 저장 (원한다면)
write.csv(know_selected, "knowledges_filtered.csv", row.names = FALSE)

library(dplyr)

# 1) 데이터 불러오기
abilities <- read.csv("abilities_ai_automation22.csv")

# 2) 남길 변수 목록 지정
vars_to_keep <- c(
  "SOC",
  "Originality",
  "Fluency.of.Ideas",
  "Deductive.Reasoning",
  "Problem.Sensitivity",
  "Oral.Expression",
  "Oral.Comprehension",
  "Inductive.Reasoning",
  "Written.Expression",
  "Written.Comprehension",
  "Speech.Clarity",
  "Category.Flexibility",
  "Information.Ordering",
  "Speech.Recognition",
  "Memorization",
  "Speed.of.Closure"
)

# 3) 해당 변수만 선택
abilities_selected <- abilities %>%
  select(all_of(vars_to_keep))

# 4) 결과 미리보기
head(abilities_selected)

# 5) CSV로 저장 (원하면 저장)
write.csv(abilities_selected, "abilities_filtered.csv", row.names = FALSE)


library(dplyr)
library(readr)

# 1) 파일 불러오기
skills <- read_csv("skills_filtered.csv")
knowledges <- read_csv("knowledges_filtered.csv")
abilities <- read_csv("abilities_filtered.csv")

# 2) SOC 기준으로 join
# left_join을 사용하면 skills 기준으로 나머지 두 파일을 붙임
merged_df <- skills %>%
  left_join(knowledges, by = "SOC") %>%
  left_join(abilities,  by = "SOC")

# 3) 결과 확인
glimpse(merged_df)

# 4) csv로 저장
write_csv(merged_df, "merged_skills_knowledge_abilities.csv")

