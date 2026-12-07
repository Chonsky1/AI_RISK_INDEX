setwd("C:/Users/user/Desktop/project2/BA 팀플 데이터분석/BA 팀플 데이터분석")
df <- read.csv("Final_Joined_Output.csv", check.names = TRUE)



dim(df)
str(df)
summary(df)


png(filename = "my_plot.png")
hist(df$Probability, breaks=30, col="skyblue", main="Automation Risk Distribution")
dev.off()

library(corrplot)

numeric_df <- df[, sapply(df, is.numeric)]
numeric_df <- na.omit(numeric_df)

corr_mat <- cor(numeric_df)
corr_mat
corrplot(corr_mat,
         method="color",
         type="upper",
         tl.cex=0.6,
         mar=c(0,0,1,0))


#model A #model with few variables acquired from journals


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

#Correlation matrix
corrA <- cor(dfA)
corrA
corrplot(
  corrA,
  method="color",
  type="upper",
  tl.cex=0.8,
  title="Correlation Plot - Model A Variables",
  mar=c(0,0,2,0)
)

modelA_vars <- c(
  "Probability",
  "Job.Zone",
  "communication_media",
  "cog_reasoning",
  "social_behavioral",
  "Automation_Structure"
)

dfA <- df[, modelA_vars]
dfA <- na.omit(dfA)

# Plot
par(mfrow=c(2,3))  # 2 rows, 3 plots
for (col in modelA_vars[modelA_vars != "Probability"]) {
  boxplot(dfA[[col]],
          main = paste("Model A:", col),
          col="lightpink")
}



#Running the model
dfA <- df[, c("Probability", modelA_vars)]
dfA <- na.omit(dfA)

modelA <- lm(Probability ~ ., data = dfA)
summary(modelA)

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


#Correlation matrix
corrB <- cor(dfB)
corrB
corrplot(
  corrB,
  method="color",
  type="upper",
  tl.cex=0.8,
  title="Correlation Plot - Model B Variables",
  mar=c(0,0,2,0)
)

#boxplots
par(mfrow=c(3,4))  # 3 rows, 4 plots on screen

for (col in modelB_vars[modelB_vars != "Probability"]) {
  boxplot(dfB[[col]], main = col, col="lightblue")
}




#Running the model
dfB <- df[, c("Probability", modelB_vars)]
dfB <- na.omit(dfB)

modelB <- lm(Probability ~ ., data = dfB)
summary(modelB)
vif(modelB)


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


#Boxplot
modelC_vars <- c(
  "Probability",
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

dfC <- df[, modelC_vars]
dfC <- na.omit(dfC)


#Correlation matrix
corrC <- cor(dfC)
corrC
corrplot(
  corrC,
  method="color",
  type="upper",
  tl.cex=0.8,
  title="Correlation Plot - Model C Variables",
  mar=c(0,0,2,0)
)



#Boxplots
par(mfrow=c(4,4))  # 4 rows, 4 plots (adjustable depending on variable count)
for (col in modelC_vars[modelC_vars != "Probability"]) {
  boxplot(dfC[[col]],
          main = paste("Model C:", col),
          col="lightgreen")
}


#model C
dfC <- df[, c("Probability", modelC_vars)]
dfC <- na.omit(dfC)


modelC <- lm(Probability ~ ., data = dfC)
summary(modelC)



dfC <- df[, c("Probability", modelC_vars)]
dfC <- na.omit(dfC)

modelC <- lm(Probability ~ ., data = dfC)
summary(modelC)


#backwards elimination with all 3 models
modelA_back <- step(modelA, direction = "backward")
modelB_back <- step(modelB, direction = "backward")
modelC_back <- step(modelC, direction = "backward")

summary(modelA_back)
summary(modelB_back)
summary(modelC_back)

#no difference.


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


#NOW Predictive Model

set.seed(123)  # for reproducibility

nB <- nrow(dfB)
train_idx_B <- sample(1:nB, size = round(0.7 * nB))

trainB <- dfB[train_idx_B, ]
testB  <- dfB[-train_idx_B, ]

## For fair comparison, we’ll align Model C split by row names intersection
# (if dfB and dfC are aligned, you can reuse indices directly; otherwise do separately)

nC <- nrow(dfC)
train_idx_C <- sample(1:nC, size = round(0.7 * nC))

trainC <- dfC[train_idx_C, ]
testC  <- dfC[-train_idx_C, ]

# Fit Model B on training set
modelB <- lm(
  Probability ~ Job.Zone +
    communication_media +
    cog_verbal +
    cog_reasoning +
    complex_troubleshoot +
    social +
    Social_Interaction +
    social_behavioral +
    Automation_Structure +
    Sedentary_Workload,
  data = trainB
)

summary(modelB)

# Predict on test set
predB <- predict(modelB, newdata = testB)

# RMSE for Model B
rmseB <- sqrt(mean((testB$Probability - predB)^2))
rmseB

# Fit Model C on training set
modelC <- lm(
  Probability ~ On.the.Job.Training +
    Job.Zone +
    business_org +
    communication_media +
    public_gov_safety +
    social_behavioral +
    complex_troubleshoot +
    resource_mgmt +
    social +
    Automation_Structure +
    Outdoor_Covered +
    Outdoor_Exposed +
    Safety_Equipment +
    cog_reasoning +
    phys_flexibility +
    sens_hearing,
  data = trainC
)

summary(modelC)

# Predict on test set
predC <- predict(modelC, newdata = testC)

# RMSE for Model C
rmseC <- sqrt(mean((testC$Probability - predC)^2))
rmseC

##Best Mode1: B




