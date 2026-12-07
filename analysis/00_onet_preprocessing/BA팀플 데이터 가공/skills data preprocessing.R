# Install if needed:
# install.packages(c("readxl", "dplyr", "tidyr", "writexl"))

library(readxl)
library(dplyr)
library(tidyr)
library(writexl)

# 1. Load Skills file (LV already removed, or not – we filter IM anyway)
skills <- read_excel("Skills.xlsx")

# 2. Keep only Importance scale (IM)
skills_im <- skills %>%
  filter(`Scale ID` == "IM")

# 3. Mapping: Skill (Element Name) -> Skill Group
skill_group <- tibble::tibble(
  `Element Name` = c(
    # Basic – Content
    "Reading Comprehension",
    "Writing",
    "Mathematics",
    "Science",
    
    # Basic – Process
    "Active Listening",
    "Speaking",
    "Critical Thinking",
    "Active Learning",
    "Learning Strategies",
    "Monitoring",
    
    # Social Skills
    "Social Perceptiveness",
    "Coordination",
    "Persuasion",
    "Negotiation",
    "Instructing",
    "Service Orientation",
    
    # Technical Skills
    "Programming",
    "Technology Design",
    "Installation",
    "Operations Monitoring",
    "Operation and Control",
    "Equipment Maintenance",
    
    # Systems Skills
    "Judgment and Decision Making",
    "Systems Analysis",
    "Systems Evaluation",
    
    # Resource Management Skills
    "Time Management",
    "Management of Financial Resources",
    "Management of Material Resources",
    "Management of Personnel Resources",
    
    # Complex Problem-Solving / Troubleshooting
    "Complex Problem Solving",
    "Troubleshooting",
    "Equipment Selection",
    "Repairing",
    "Quality Control Analysis",
    "Operations Analysis"
  ),
  Group = c(
    # Basic – Content (4)
    rep("basic_content", 4),
    # Basic – Process (6)
    rep("basic_process", 6),
    # Social (6)
    rep("social", 6),
    # Technical (6)
    rep("technical", 6),
    # Systems (3)
    rep("systems", 3),
    # Resource Management (4)
    rep("resource_mgmt", 4),
    # Complex / Troubleshooting (6)
    rep("complex_troubleshoot", 6)
  )
)

# 4. Join group info onto skills
skills_with_group <- skills_im %>%
  inner_join(skill_group, by = "Element Name")

# 5. Mean IM by SOC code + Title + Group
skill_mean_by_soc <- skills_with_group %>%
  group_by(`O*NET-SOC Code`, Title, Group) %>%
  summarise(
    mean_importance = mean(`Data Value`, na.rm = TRUE),
    .groups = "drop"
  )

# 6. Pivot to wide format: one column per skill group
skill_mean_by_soc_wide <- skill_mean_by_soc %>%
  pivot_wider(
    id_cols    = c(`O*NET-SOC Code`, Title),
    names_from  = Group,
    values_from = mean_importance
  )

# 7. Write to Excel
write_xlsx(skill_mean_by_soc_wide, "Skill_MeanImportance_BySOC_Groups.xlsx")
