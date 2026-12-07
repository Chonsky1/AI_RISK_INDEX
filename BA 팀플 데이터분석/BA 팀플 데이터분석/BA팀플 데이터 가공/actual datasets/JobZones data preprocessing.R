library(readxl)
library(dplyr)
library(writexl)

# 1. Load the file
jobz <- read_excel("Job Zones.xlsx")

# 2. Keep only the columns you want
jobz_clean <- jobz %>%
  select(`O*NET-SOC Code`, Title, `Job Zone`)

# 3. Save as new Excel file
write_xlsx(jobz_clean, "Job_Zones_Clean.xlsx")
