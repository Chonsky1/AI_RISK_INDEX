library(readxl)
library(dplyr)
library(tidyr)
library(writexl)

df <- read_excel("Education, Training, and Experience.xlsx")
summary(df)
#remove useless element name
df <- df %>%
  filter(
    `Element Name` != "Job-Related Professional Certification",
    `Element Name` != "Job-related Apprenticeship"
  )

# Ensure category is numeric
df$Category <- as.numeric(df$Category)

# Compute weighted mean per job and element
weighted_scores <- df %>%
  group_by(`O*NET-SOC Code`, Title, `Element Name`) %>%
  summarise(
    weighted_mean = sum(Category * `Data Value`, na.rm = TRUE) /
      sum(`Data Value`, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  # Convert RL, RW, PT, OJ into columns
  pivot_wider(
    names_from = `Element Name`,
    values_from = weighted_mean,
    names_prefix = "",
    names_sep = "_"
  )

# Save result to Excel
write_xlsx(weighted_scores, "EducationTrainingWeightedMeans.xlsx")

