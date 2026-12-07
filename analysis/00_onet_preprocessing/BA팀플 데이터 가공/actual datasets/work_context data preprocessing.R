library(readxl)
library(dplyr)
library(tidyr)
library(writexl)

df <- read_excel("Work Context.xlsx")
df2 <- df %>%
  filter(
    `Scale Name` == "Context",
  )

df2
write_xlsx(df2, "Work Context_simplified.xlsx")

# ================================
# Work Context Grouped Indices
# ================================

# install.packages(c("readxl", "dplyr", "tidyr", "writexl", "tibble"))
library(readxl)
library(dplyr)
library(tidyr)
library(writexl)
library(tibble)

# 1. Load data ---------------------------------------------------

# Adjust file name/path if needed
wc <- read_excel("Work Context_simplified.xlsx")

# I assume columns like:
# "O*NET-SOC Code", "Title", "Element Name", "Data Value"
# If different, run names(wc) and change below accordingly.


# 2. Mapping: Element Name -> Group ------------------------------

mapping <- tribble(
  ~`Element Name`, ~Group,
  
  # --- 1) Social Interaction & Communication ---
  "Public Speaking",                                         "Social_Interaction",
  "Telephone Conversations",                                 "Social_Interaction",
  "E-Mail",                                                  "Social_Interaction",
  "Written Letters and Memos",                               "Social_Interaction",
  "Face-to-Face Discussions with Individuals and Within Teams", "Social_Interaction",
  "Contact With Others",                                     "Social_Interaction",
  "Work With or Contribute to a Work Group or Team",         "Social_Interaction",
  "Deal With External Customers or the Public in General",   "Social_Interaction",
  "Coordinate or Lead Others in Accomplishing Work Activities", "Social_Interaction",
  "Conflict Situations",                                     "Social_Interaction",
  "Dealing With Unpleasant, Angry, or Discourteous People",  "Social_Interaction",
  "Dealing with Violent or Physically Aggressive People",    "Social_Interaction",
  
  # --- 2) Responsibility, Decision, Impact ---
  "Health and Safety of Other Workers",                      "Responsibility_Impact",
  "Work Outcomes and Results of Other Workers",              "Responsibility_Impact",
  "Consequence of Error",                                    "Responsibility_Impact",
  "Impact of Decisions on Co-workers or Company Results",    "Responsibility_Impact",
  "Frequency of Decision Making",                            "Responsibility_Impact",
  "Freedom to Make Decisions",                               "Responsibility_Impact",
  "Determine Tasks, Priorities and Goals",                   "Responsibility_Impact",
  
  # --- 3) Physical: split sitting vs active engagement ---
  
  # Sedentary (own variable)
  "Spend Time Sitting",                                      "Sedentary_Workload",
  
  # Active physical engagement
  "Spend Time Standing",                                     "Physical_Engagement",
  "Spend Time Climbing Ladders, Scaffolds, or Poles",        "Physical_Engagement",
  "Spend Time Walking or Running",                           "Physical_Engagement",
  "Spend Time Kneeling, Crouching, Stooping, or Crawling",   "Physical_Engagement",
  "Spend Time Keeping or Regaining Balance",                 "Physical_Engagement",
  "Spend Time Using Your Hands to Handle, Control, or Feel Objects, Tools, or Controls", "Physical_Engagement",
  "Spend Time Bending or Twisting Your Body",                "Physical_Engagement",
  "Spend Time Making Repetitive Motions",                    "Physical_Engagement",
  
  # --- 4) Environment: Indoor / Outdoor / Mobile ---
  
  "Indoors, Environmentally Controlled",                     "Indoor_Controlled",
  "Indoors, Not Environmentally Controlled",                 "Indoor_Uncontrolled",
  "Outdoors, Exposed to All Weather Conditions",             "Outdoor_Exposed",
  "Outdoors, Under Cover",                                   "Outdoor_Covered",
  "In an Open Vehicle or Operating Equipment",               "Mobile_Work",
  "In an Enclosed Vehicle or Operate Enclosed Equipment",    "Mobile_Work",
  
  # --- 5) Hazard Exposure ---
  
  "Physical Proximity",                                      "Hazard_Exposure",
  "Exposed to Sounds, Noise Levels that are Distracting or Uncomfortable", "Hazard_Exposure",
  "Exposed to Very Hot or Cold Temperatures",                "Hazard_Exposure",
  "Exposed to Extremely Bright or Inadequate Lighting Conditions", "Hazard_Exposure",
  "Exposed to Contaminants",                                "Hazard_Exposure",
  "Exposed to Cramped Work Space, Awkward Positions",        "Hazard_Exposure",
  "Exposed to Whole Body Vibration",                         "Hazard_Exposure",
  "Exposed to Radiation",                                    "Hazard_Exposure",
  "Exposed to Disease or Infections",                        "Hazard_Exposure",
  "Exposed to High Places",                                  "Hazard_Exposure",
  "Exposed to Hazardous Conditions",                         "Hazard_Exposure",
  "Exposed to Hazardous Equipment",                          "Hazard_Exposure",
  "Exposed to Minor Burns, Cuts, Bites, or Stings",          "Hazard_Exposure",
  
  # --- 6) Safety Equipment ---
  
  "Wear Common Protective or Safety Equipment such as Safety Shoes, Glasses, Gloves, Hearing Protection, Hard Hats, or Life Jackets",
  "Safety_Equipment",
  "Wear Specialized Protective or Safety Equipment such as Breathing Apparatus, Safety Harness, Full Protection Suits, or Radiation Protection",
  "Safety_Equipment",
  
  # --- 7) Automation / Work Structuring (WITHOUT Duration here) ---
  
  "Degree of Automation",                                    "Automation_Structure",
  "Importance of Being Exact or Accurate",                   "Automation_Structure",
  "Importance of Repeating Same Tasks",                      "Automation_Structure",
  "Level of Competition",                                    "Automation_Structure",
  "Time Pressure",                                           "Automation_Structure",
  "Pace Determined by Speed of Equipment",                   "Automation_Structure",
  "Work Schedules",                                          "Automation_Structure",
  
  # --- 8) Duration as its own variable ---
  
  "Duration of Typical Work Week",                           "Duration_Week"
)

# quick check: should be 57 rows
stopifnot(nrow(mapping) == 57)


# 3. Join mapping to data ----------------------------------------

wc_joined <- wc %>%
  left_join(mapping, by = "Element Name")

# Check for any missing group assignments
missing_group <- wc_joined %>%
  filter(is.na(Group)) %>%
  distinct(`Element Name`)

if (nrow(missing_group) > 0) {
  cat("⚠ These Element Names have no group mapping:\n")
  print(missing_group)
  stop("Fix mapping for the above Element Names before continuing.")
}

# 4. Compute mean (1–5 scale) per SOC/Title/Group --------------

wc_grouped <- wc_joined %>%
  group_by(`O*NET-SOC Code`, Title, Group) %>%
  summarise(
    AvgValue = mean(`Data Value`, na.rm = TRUE),
    .groups = "drop"
  )

# 5. Pivot wider: one row per job, columns = grouped variables ---

wc_wide <- wc_grouped %>%
  pivot_wider(
    id_cols   = c(`O*NET-SOC Code`, Title),
    names_from  = Group,
    values_from = AvgValue
  )

# 6. Save to Excel ----------------------------------------------

write_xlsx(wc_wide, "WorkContext_Grouped_Indices.xlsx")

