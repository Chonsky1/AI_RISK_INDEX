# Install if needed:
# install.packages(c("readxl", "dplyr", "tidyr", "writexl"))

library(readxl)
library(dplyr)
library(tidyr)
library(writexl)

# 1. Load updated file (LV removed)
abilities <- read_excel("Abilities_no_LV.xlsx")

# 2. Keep only IM (importance) rows
abilities_im <- abilities %>%
  filter(`Scale ID` == "IM")

# 3. Mapping: Element Name -> More specific Group
ability_group <- tibble::tibble(
  `Element Name` = c(
    # Cog_Verbal (4)
    "Oral Comprehension","Written Comprehension","Oral Expression","Written Expression",
    # Cog_Reasoning (5)
    "Fluency of Ideas","Originality","Problem Sensitivity","Deductive Reasoning","Inductive Reasoning",
    # Cog_InfoMemory (3)
    "Information Ordering","Category Flexibility","Memorization",
    # Cog_Quantitative (2)
    "Mathematical Reasoning","Number Facility",
    # Cog_AttentionSpeed (5)
    "Speed of Closure","Flexibility of Closure","Perceptual Speed",
    "Selective Attention","Time Sharing",
    # Cog_Spatial (2)
    "Spatial Orientation","Visualization",
    
    # Psy_Dexterity (3)
    "Arm-Hand Steadiness","Manual Dexterity","Finger Dexterity",
    # Psy_ControlCoordination (2)
    "Control Precision","Multilimb Coordination",
    # Psy_TimingControl (2)
    "Response Orientation","Rate Control",
    # Psy_SpeedReaction (3)
    "Reaction Time","Wrist-Finger Speed","Speed of Limb Movement",
    
    # Phys_Strength (4)
    "Static Strength","Explosive Strength","Dynamic Strength","Trunk Strength",
    # Phys_Stamina (1)
    "Stamina",
    # Phys_Flexibility (2)
    "Extent Flexibility","Dynamic Flexibility",
    # Phys_GrossMotorCoordination (2)
    "Gross Body Coordination","Gross Body Equilibrium",
    
    # Sens_Vision (7)
    "Near Vision","Far Vision","Visual Color Discrimination","Night Vision",
    "Peripheral Vision","Depth Perception","Glare Sensitivity",
    # Sens_Hearing (5)
    "Hearing Sensitivity","Auditory Attention","Sound Localization",
    "Speech Recognition","Speech Clarity"
  ),
  Group = c(
    # Cognitive subgroups
    rep("cog_verbal",              4),
    rep("cog_reasoning",           5),
    rep("cog_info_memory",         3),
    rep("cog_quantitative",        2),
    rep("cog_attention_speed",     5),
    rep("cog_spatial",             2),
    # Psychomotor subgroups
    rep("psy_dexterity",           3),
    rep("psy_control_coordination",2),
    rep("psy_timing_control",      2),
    rep("psy_speed_reaction",      3),
    # Physical subgroups
    rep("phys_strength",           4),
    rep("phys_stamina",            1),
    rep("phys_flexibility",        2),
    rep("phys_grossmotor_coord",   2),
    # Sensory subgroups
    rep("sens_vision",             7),
    rep("sens_hearing",            5)
  )
)

# 4. Join group info onto abilities
abilities_with_group <- abilities_im %>%
  inner_join(ability_group, by = "Element Name")

# 5. Mean IM by O*NET-SOC Code + Title + Group
group_mean_by_soc <- abilities_with_group %>%
  group_by(`O*NET-SOC Code`, Title, Group) %>%
  summarise(
    mean_importance = mean(`Data Value`, na.rm = TRUE),
    .groups = "drop"
  )

# 6. Pivot to wide format: one column per group
group_mean_by_soc_wide <- group_mean_by_soc %>%
  pivot_wider(
    id_cols   = c(`O*NET-SOC Code`, Title),
    names_from  = Group,
    values_from = mean_importance
  )

# 7. Write to Excel
write_xlsx(group_mean_by_soc_wide, "MeanImportance_BySOC_Subgroups.xlsx")


