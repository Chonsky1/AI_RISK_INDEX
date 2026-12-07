library(readxl)
library(dplyr)
library(writexl)

# 1. Load both datasets
df_main <- read_excel("FULL_MERGED_DATA_CLEAN.xlsx")
df_prob <- read.csv("SOC,Jobname,probability.csv")

# 2. Standardize column names if needed
names(df_main)[names(df_main) == "O*NET-SOC Code"] <- "SOC"


# 3. Left join
df_joined <-df_prob %>%
  left_join(df_main, by = "SOC")
df_joined <- df_joined %>%
  select(-Title)

# 4. Save CSV file
write.csv(df_joined, "Final_Joined_Output.csv", row.names = FALSE)
