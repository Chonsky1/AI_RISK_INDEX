# Install if needed:
# install.packages(c("readxl", "dplyr", "tidyr", "writexl"))

library(readxl)
library(dplyr)
library(tidyr)
library(writexl)
library(tibble)

# 1. Load the Knowledge file
knowledge <- read_excel("Knowledge.xlsx")

# 2. Keep only Importance (IM) rows
knowledge_im <- knowledge %>%
  filter(`Scale ID` == "IM")

# 3. Mapping: Element Name -> Knowledge Group
knowledge_group <- tibble(
  `Element Name` = c(
    # Business & Organizational Knowledge
    "Administration and Management",
    "Administrative",
    "Economics and Accounting",
    "Sales and Marketing",
    "Customer and Personal Service",
    "Personnel and Human Resources",
    
    # Industry, Production & Technical Systems
    "Production and Processing",
    "Food Production",
    "Computers and Electronics",
    "Engineering and Technology",
    "Design",
    "Building and Construction",
    "Mechanical",
    "Telecommunications",
    "Transportation",
    
    # Natural, Mathematical & Physical Sciences
    "Mathematics",
    "Physics",
    "Chemistry",
    "Biology",
    
    # Social, Behavioral & Helping Sciences
    "Psychology",
    "Sociology and Anthropology",
    "Medicine and Dentistry",
    "Therapy and Counseling",
    "Education and Training",
    
    # Language, Humanities & Liberal Arts
    "English Language",
    "Foreign Language",
    "Fine Arts",
    "History and Archeology",
    "Philosophy and Theology",
    "Geography",
    
    # Public, Governmental & Safety Systems
    "Public Safety and Security",
    "Law and Government",
    
    # Communications & Media
    "Communications and Media"
  ),
  Group = c(
    # business_org (6)
    rep("business_org", 6),
    
    # industry_technical (9)
    rep("industry_technical", 9),
    
    # natural_math_science (4)
    rep("natural_math_science", 4),
    
    # social_behavioral (5)
    rep("social_behavioral", 5),
    
    # language_humanities (6)
    rep("language_humanities", 6),
    
    # public_gov_safety (2)
    rep("public_gov_safety", 2),
    
    # communication_media (1)
    rep("communication_media", 1)
  )
)

# 4. Join group info onto the IM knowledge data
knowledge_with_group <- knowledge_im %>%
  inner_join(knowledge_group, by = "Element Name")

# 5. Compute mean IM by SOC code + Title + Group
knowledge_mean_by_soc <- knowledge_with_group %>%
  group_by(`O*NET-SOC Code`, Title, Group) %>%
  summarise(
    mean_importance = mean(`Data Value`, na.rm = TRUE),
    .groups = "drop"
  )

# 6. Pivot to wide format: one column per knowledge group
knowledge_mean_by_soc_wide <- knowledge_mean_by_soc %>%
  pivot_wider(
    id_cols    = c(`O*NET-SOC Code`, Title),
    names_from  = Group,
    values_from = mean_importance
  )

# 7. Write to Excel
write_xlsx(knowledge_mean_by_soc_wide,
           "Knowledge_MeanImportance_BySOC_Groups.xlsx")
