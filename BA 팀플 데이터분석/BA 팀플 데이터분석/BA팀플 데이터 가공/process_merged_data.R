library(readxl)
library(dplyr)
library(writexl)

# Load the merged file
df <- read_excel("FULL_MERGED_DATA.xlsx")

# 1. Keep rows where O*NET-SOC Code ends with ".00"
df_filtered <- df %>%
  filter(grepl("\\.00$", `O*NET-SOC Code`))

# 2. Remove ".00" from codes
df_filtered <- df_filtered %>%
  mutate(`O*NET-SOC Code` = gsub("\\.00$", "", `O*NET-SOC Code`))

# 3. Save as new file
write_xlsx(df_filtered, "FULL_MERGED_DATA_CLEAN.xlsx")
