library(readxl)
library(dplyr)
library(writexl)

# 1. Load all data files
edu <- read_excel("Ed,Tr,Ex_preproc.xlsx")
jobs <- read_excel("Job_Zones_preproc.xlsx")
know <- read_excel("Knowledge_preproc.xlsx")
skill <- read_excel("Skill_preproc.xlsx")
work <- read_excel("WorkContext_preproc.xlsx")
abil <- read_excel("Abilities_preproc.xlsx")


# 2. Perform sequential left joins
merged <- edu %>%
  left_join(jobs, by = c("O*NET-SOC Code", "Title")) %>%
  left_join(know, by = c("O*NET-SOC Code", "Title")) %>%
  left_join(skill, by = c("O*NET-SOC Code", "Title")) %>%
  left_join(work, by = c("O*NET-SOC Code", "Title")) %>%
  left_join(abil, by = c("O*NET-SOC Code", "Title"))


# 3. Save output
write_xlsx(merged, "FULL_MERGED_DATA.xlsx")
