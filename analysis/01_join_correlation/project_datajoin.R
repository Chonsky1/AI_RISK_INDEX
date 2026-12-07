#Kaggle의 AI 위험도 데이터와, O*NET의 직업별 skills, knowledge, abilities, work activities 등의 데이터를, 'Job title'을 기준으로 join하고자 한다.
#코드의 작성에는 ChatGPT의 도움을 받았다.

#처음에는 onet 데이터베이스에서 직접 추출을 시도하였으나, 실패하였다. 여기서부터 실패한 코드!

#job title 목록 추출
library(dplyr)
library(data.table)

setwd("C:/Users/user/Desktop/project")

ai_jobs <- fread("ai_job_trends_dataset.csv")

job_titles <- ai_jobs %>%
  distinct(`Job Title`) %>%
  arrange(`Job Title`)

# 확인용
head(job_titles, 20)
nrow(job_titles)


install.packages("usethis")
usethis::edit_r_environ()


install.packages("furrr")
library(data.table)
library(dplyr)
library(httr)
library(xml2)
library(purrr)
library(furrr)
library(tidyr)

# 1) AI 위험도 데이터 (업로드된 파일 경로)
ai_jobs <- fread("ai_job_trends_dataset.csv")

# 2) 고유 Job Title 목록 추출
job_titles <- ai_jobs %>%
  distinct(`Job Title`) %>%
  arrange(`Job Title`)

nrow(job_titles)
head(job_titles, 10)


# .Renviron에 저장해 둔 값 불러오기
onet_user <- Sys.getenv("ONET_USER")
onet_pass <- Sys.getenv("ONET_PASS")

if (onet_user == "" | onet_pass == "") {
  stop("ONET_USER / ONET_PASS 환경변수가 비어 있습니다. .Renviron 설정을 확인하세요.")
}


#job title -> soc code 자동 매칭칭

search_onet_for_title <- function(title, max_results = 3) {
  base_url <- "https://services.onetcenter.org/ws/online/search"
  
  res <- GET(
    url = base_url,
    query = list(keyword = title),
    authenticate(onet_user, onet_pass)
  )
  
  if (status_code(res) != 200) {
    warning("O*NET 요청 실패: ", title, " (status ", status_code(res), ")")
    return(tibble::tibble(
      job_title = title,
      onet_code = NA_character_,
      onet_title = NA_character_,
      relevance  = NA_real_
    ))
  }
  
  # XML 파싱
  txt <- content(res, as = "text", encoding = "UTF-8")
  doc <- read_xml(txt)
  
  # occupation 노드들 찾기 (예: <occupation> 안에 <code>, <title>, <relevance> 포함)
  occ_nodes <- xml_find_all(doc, ".//occupation")
  
  if (length(occ_nodes) == 0) {
    return(tibble::tibble(
      job_title = title,
      onet_code = NA_character_,
      onet_title = NA_character_,
      relevance  = NA_real_
    ))
  }
  
  # 상위 max_results 개만 사용
  occ_nodes <- occ_nodes[seq_len(min(max_results, length(occ_nodes)))]
  
  out <- map_dfr(occ_nodes, function(node) {
    tibble::tibble(
      job_title = title,
      onet_code = xml_text(xml_find_first(node, ".//code")),
      onet_title = xml_text(xml_find_first(node, ".//title")),
      relevance  = as.numeric(xml_text(xml_find_first(node, ".//relevance")))
    )
  })
  
  out
}


#모든 job title에 대해 자동 매칭 돌리기

plan(multisession, workers = 4)  # 코어 수에 맞게 조정

all_matches <- job_titles %>%
  pull(`Job Title`) %>%
  future_map_dfr(
    ~ search_onet_for_title(.x, max_results = 3),
    .progress = TRUE
  )

# 결과 확인
all_matches %>% head(20)

#실패.! kaggle에 있는 o*net 데이터 활용하기로 결정.
#https://www.kaggle.com/datasets/emarkhauser/onet-29-0-database


library(data.table)

# O*NET txt 파일들이 들어 있는 폴더
onet_dir <- "C:/Users/user/Desktop/project/archive/db_29_0_text"   # <- 네 환경에 맞게 수정

# 우리 AI 위험도 데이터
ai_file  <- "C:/Users/user/Desktop/project/ai_job_trends_dataset.csv"

list.files(onet_dir)

# 필요한 패키지 설치 (한 번만)
# install.packages(c("data.table", "dplyr", "tidyr", "fuzzyjoin"))

library(data.table)
library(dplyr)
library(tidyr)
library(fuzzyjoin)
install.packages("fuzzyjoin")


# 1) O*NET txt 파일들이 있는 폴더로 작업 디렉토리 설정
# 예시: "C:/Users/너이름/Downloads/onet-29-0-database"
setwd("C:/Users/user/Desktop/project/archive/db_29_0_text")

# 2) AI job dataset 불러오기
ai_jobs <- fread("C:/Users/user/Desktop/project/ai_job_trends_dataset.csv")   # 경로는 그대로!

names(ai_jobs)
head(ai_jobs$`Job Title`)


# 2-1) Occupation Data.txt 읽기 (탭 구분)
occ <- fread("Occupation Data.txt", sep = "\t", header = TRUE)

# 주요 컬럼 확인
names(occ)[1:10]

# 보통 이렇게 생김:
# "O*NET-SOC Code", "Title", "Description", ...

occ_titles <- occ %>%
  select(ONET_SOC = `O*NET-SOC Code`,
         ONET_TITLE = Title)

# 2-2) Alternate Titles.txt 읽기
alts <- fread("Alternate Titles.txt", sep = "\t", header = TRUE)

# 보통:
# "O*NET-SOC Code", "Alternate Title", "Short Title", "Source"
names(alts)[1:5]

alt_titles <- alts %>%
  select(ONET_SOC = `O*NET-SOC Code`,
         ONET_TITLE = `Alternate Title`)

# 2-3) 기본 Title + Alternate Title 합치기
onet_title_table <- bind_rows(
  occ_titles,
  alt_titles
) %>%
  distinct(ONET_SOC, ONET_TITLE)

nrow(onet_title_table)
head(onet_title_table)

# 3-1) AI 데이터의 고유 Job Title 뽑기
job_titles <- ai_jobs %>%
  distinct(`Job Title`) %>%
  rename(JobTitle_AI = `Job Title`)

nrow(job_titles)
head(job_titles, 10)

# 3-2) fuzzy join (Jaro–Winkler 거리 사용)
# max_dist는 조정 가능 (0.15~0.25 정도부터 시도)
matched_raw <- stringdist_left_join(
  job_titles,
  onet_title_table,
  by = c("JobTitle_AI" = "ONET_TITLE"),
  method = "jw",
  max_dist = 0.15 # 너무 많이 붙으면 줄이고, 너무 적게 붙으면 0.25/0.3로 늘려보기
)

head(matched_raw, 20)

names(matched_raw)
head(matched_raw)

matched_raw <- stringdist_left_join(
  job_titles,
  onet_title_table,
  by = c("JobTitle_AI" = "ONET_TITLE"),
  method = "jw",
  max_dist = 0.2,
  distance_col = ".dist"   # 강제로 이름 지정
)


# 3-3) 거리 계산 열이 ".dist"로 생김
matched_best <- matched_raw %>%
  group_by(JobTitle_AI) %>%
  slice_min(order_by = .dist, n = 1, with_ties = FALSE) %>%
  ungroup()

# 결과 확인
matched_best %>%
  arrange(.dist) %>%
  head(20)

# 예: .dist <= 0.15인 경우만 자동 신뢰
auto_match <- matched_best %>%
  mutate(auto_ok = .dist <= 0.15)

table(auto_match$auto_ok)

# 나중에 사람이 검토해야 할 목록
need_review <- auto_match %>%
  filter(!auto_ok)

# 필요하면 CSV로 내보내서 엑셀에서 수정
fwrite(need_review, "onet_title_need_review.csv")

manual_fixed <- fread("onet_title_need_review.csv")



# 자동 매칭 중에서 수동 검토 대상이 아니었던 행들만 남기기
auto_only <- matched_best %>%
  anti_join(need_review, by = "JobTitle_AI")

jobtitle_onet_final <- bind_rows(
  auto_only,
  manual_fixed
) %>%
  distinct(JobTitle_AI, .keep_all = TRUE)

library(dplyr)
ai_jobs_onet <- ai_jobs %>%
  left_join(
    jobtitle_onet_final,
    by = c("Job Title" = "JobTitle_AI")
  )

glimpse(ai_jobs_onet)


library(data.table)
library(tidyr)

# 2-1. O*NET Skills 파일 읽기 (이미 했으면 생략 가능)
skills <- fread("Skills.txt", sep = "\t", header = TRUE)
names(skills)[1:8]
# 보통:
# "O*NET-SOC Code", "Element ID", "Element Name",
# "Scale ID", "Data Value", ...

# 2-2. Importance(IM)만 쓴다고 가정
skills_im <- skills %>%
  filter(`Scale ID` == "IM") %>%
  select(
    `O*NET-SOC Code`,
    ElementName = `Element Name`,
    DataValue   = `Data Value`
  )

# 2-3. wide로 변환: 각 스킬이 하나의 열
skills_wide <- skills_im %>%
  pivot_wider(
    id_cols = `O*NET-SOC Code`,
    names_from = ElementName,
    values_from = DataValue
  )

glimpse(skills_wide)[1:20]

ai_jobs_full <- ai_jobs_onet %>%
  left_join(
    skills_wide,
    by = c("ONET_SOC" = "O*NET-SOC Code")
  )

glimpse(ai_jobs_full)

# SOC 붙은 직무 수
ai_jobs_full %>% summarise(
  total = n(),
  matched_soc = sum(!is.na(ONET_SOC)),
  matched_skill = sum(!is.na(`Critical Thinking`))   # 스킬 하나 골라서 예시
)

# 매칭이 잘 된 몇 개 직무만 보기
ai_jobs_full %>%
  select(`Job Title`, ONET_SOC, ONET_TITLE, stringdist,
         `Automation Risk (%)`, `AI Impact Level`,
         `Critical Thinking`, `Reading Comprehension`) %>%
  head(10)


ai_jobs_full %>% 
  summarise(
    total = n(),
    no_soc = sum(is.na(ONET_SOC)),
    no_skill = sum(is.na(`Critical Thinking`))  # 스킬 하나 pick
  )



#90% 이상 매칭 가능 알고리즘


fwrite(ai_jobs_full, "left_joined_ai_jobs.csv")







