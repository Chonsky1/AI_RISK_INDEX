#새로운 join dataset 생성

setwd("C:/Users/user/Desktop/project2")

library(readr)
library(dplyr)
library(tidyr)
library(stringr)

# 1. 데이터 불러오기
ai <- read_csv("automation_data_by_state.csv")

abilities <- read_delim("Abilities.txt", delim="\t")
work_context <- read_delim("Work Context.txt", delim="\t")

# 2. 변수 표준화: 소문자 + 언더스코어
names(ai) <- str_to_lower(names(ai))
names(ai) <- str_replace_all(names(ai), " ", "_")

names(abilities) <- str_to_lower(names(abilities))
names(work_context) <- str_to_lower(names(work_context))


# 2. 컬럼명 깨끗하게 정리
abilities <- abilities %>% clean_names()

# 정리된 컬럼명 확인
print(names(abilities))

work_context <- work_context %>% clean_names()
print(names(work_context))

str(abilities)

# 3. Abilities wide format 변환
abilities_lv <- abilities %>%
  filter(scale_id == "LV") %>%   # Level만 선택
  select(o_net_soc_code, element_name, data_value) %>%
  distinct() %>%
  pivot_wider(
    names_from = element_name,
    values_from = data_value
  )

# 4. Work Context wide format 변환
work_context_lv <- work_context %>%
  filter(scale_id == "LV") %>%   # Level만 선택
  select(o_net_soc_code, element_name, data_value) %>%
  distinct() %>%
  pivot_wider(
    names_from = element_name,
    values_from = data_value
  )
# 5. ai automation dataset과 join
# ai 데이터셋 안의 soc code 변수명을 확인하여 맞춰야 함

str(ai)


# 1. ai dataset SOC 코드 컬럼명 통일
ai <- ai %>%
  rename(o_net_soc_code = soc)

# 2. Abilities Level만 선택 + SOC 코드 형식 통일
abilities_lv <- abilities %>%
  clean_names() %>%
  filter(scale_id == "LV") %>%                                    # Level만 사용
  mutate(o_net_soc_code = str_remove(o_net_soc_code, "\\..*")) %>%# .00 제거
  group_by(o_net_soc_code, element_name) %>%                      # 직업+능력별로 묶고
  summarise(
    data_value = mean(data_value, na.rm = TRUE),                  # 평균으로 하나로 요약
    .groups = "drop"
  ) %>%
  pivot_wider(
    names_from = element_name,
    values_from = data_value
  )

# 3. Work Context도 동일 패턴으로 처리
work_context_lv <- work_context %>%
  clean_names() %>%
  filter(scale_id == "LV") %>%
  mutate(o_net_soc_code = str_remove(o_net_soc_code, "\\..*")) %>%
  group_by(o_net_soc_code, element_name) %>%
  summarise(
    data_value = mean(data_value, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  pivot_wider(
    names_from = element_name,
    values_from = data_value
  )


# 4. 최종 merge
merged <- ai %>%
  left_join(abilities_lv, by = "o_net_soc_code") %>%
  left_join(work_context_lv, by = "o_net_soc_code")
write_csv(merged, "merged_ai_automation_dataset.csv")
