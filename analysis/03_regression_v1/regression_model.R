setwd("C:/Users/user/Desktop/project2/1차 모델")

df <- read.csv("Final_Joined_Output.csv", check.names = TRUE)



dim(df)
str(df)
summary(df)



hist(df$Probability, breaks=30, col="skyblue", main="Automation Risk Distribution")

library(corrplot)

numeric_df <- df[, sapply(df, is.numeric)]
numeric_df <- na.omit(numeric_df)

corr_mat <- cor(numeric_df)

corrplot(corr_mat,
         method="color",
         type="upper",
         tl.cex=0.6,
         mar=c(0,0,1,0))


#model A


modelA_vars <- c(
  "Job.Zone",
  "basic_process",
  "language_humanities",
  "cog_verbal",
  "social",
  "Social_Interaction",
  "Responsibility_Impact",
  "Automation_Structure"
)

dfA <- df[, modelA_vars]
dfA <- na.omit(dfA)

corrA <- cor(dfA)

corrplot(
  corrA,
  method="color",
  type="upper",
  tl.cex=0.8,
  title="Correlation Plot - Model A Variables",
  mar=c(0,0,2,0)
)


# Model A columns
modelA_vars <- c(
  "Job.Zone",
  "basic_process",
  "language_humanities",
  "cog_verbal",
  "social",
  "Social_Interaction",
  "Responsibility_Impact",
  "Automation_Structure"
)

dfA <- df[, c("Probability", modelA_vars)]
dfA <- na.omit(dfA)

modelA <- lm(Probability ~ ., data = dfA)
summary(modelA)
vif(modelA)

#model B

modelB_vars <- c(
  "Job.Zone",
  "communication_media",
  "cog_verbal",
  "cog_reasoning",
  "complex_troubleshoot",
  "social",
  "Social_Interaction",
  "social_behavioral",
  "Automation_Structure",
  "Sedentary_Workload"
)

dfB <- df[, modelB_vars]
dfB <- na.omit(dfB)

corrB <- cor(dfB)

corrplot(
  corrB,
  method="color",
  type="upper",
  tl.cex=0.8,
  title="Correlation Plot - Model B Variables",
  mar=c(0,0,2,0)
)




dfB <- df[, c("Probability", modelB_vars)]
dfB <- na.omit(dfB)

modelB <- lm(Probability ~ ., data = dfB)
summary(modelB)
library(car)
vif(modelB)

model_backB <- step(modelB, direction = "backward")
summary(model_backB)
vif(model_backB)

#model C

modelC_vars <- c(
  "On.the.Job.Training",
  "Job.Zone",
  "business_org",
  "communication_media",
  "public_gov_safety",
  "social_behavioral",
  "complex_troubleshoot",
  "resource_mgmt",
  "social",
  "Automation_Structure",
  "Outdoor_Covered",
  "Outdoor_Exposed",
  "Safety_Equipment",
  "cog_reasoning",
  "phys_flexibility",
  "sens_hearing"
)

dfC <- df[, c("Probability", modelC_vars)]
dfC <- na.omit(dfC)

modelC_vars <- c(
  "On.the.Job.Training",
  "Job.Zone",
  "business_org",
  "communication_media",
  "public_gov_safety",
  "social_behavioral",
  "complex_troubleshoot",
  "resource_mgmt",
  "social",
  "Automation_Structure",
  "Outdoor_Covered",
  "Outdoor_Exposed",
  "Safety_Equipment",
  "cog_reasoning",
  "phys_flexibility",
  "sens_hearing"
)

modelC <- lm(Probability ~ ., data = dfC)
summary(modelC)



dfC <- df[, c("Probability", modelC_vars)]
dfC <- na.omit(dfC)

modelC <- lm(Probability ~ ., data = dfC)
summary(modelC)


#full varaiable model

# Columns to exclude
exclude_vars <- c("id", "ID", "Name", "Job.Name", "Title", "occupation_name",
                  "O.NET.SOC.Code", "Code", "Job", "SOC")


# Identify usable numeric predictors
numeric_vars <- names(df)[sapply(df, is.numeric)]

# Remove probability from predictor side
predictors <- setdiff(numeric_vars, c("Probability"))

# Also remove ID-like variables dynamically
predictors <- predictors[!predictors %in% names(df)[names(df) %in% exclude_vars]]

# Keep Probability + predictors
df_full <- df[, c("Probability", predictors)]

# Remove missing values
df_full <- na.omit(df_full)

# Build model formula automatically
full_formula <- as.formula(
  paste("Probability ~", paste(predictors, collapse=" + "))
)

# Run regression
model_full <- lm(full_formula, data=df_full)

summary(model_full)

model_back <- step(model_full, direction = "backward")
summary(model_back)

