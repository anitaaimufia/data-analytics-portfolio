# Historical thesis analysis; methodology developed with guidance.
# Paths normalized for this portfolio. Not rerun or validated end-to-end.
# Run from the project folder after obtaining authorized data.

# 1. load libs and data

library(dplyr)
library(ggplot2)
library(readxl)
library(mice)
library(lme4)
library(MatchIt)
library(mgcv)
library(mediation)
library(survey)

# Load cleaned data
NLSY <- read_excel("data/renamed_nlsy79_data.xlsx")

# 1. Replace all negative numeric values with NA
NLSY_clean <- NLSY
NLSY_clean[] <- lapply(NLSY_clean, function(x) if (is.numeric(x)) replace(x, x < 0, NA) else x)

# 2. Define exposure and convert to factors within NLSY_clean
NLSY_clean <- NLSY_clean %>%
  mutate(
    Adolescent_Incarceration = ifelse(
      !is.na(Sentenced_Correctional) & Sentenced_Correctional == 1 |
        (!is.na(Age_First_Conviction) & Age_First_Conviction >= 14 & Age_First_Conviction <= 18),
      1, 0
    ),
    Incarceration_Duration = case_when(
      Times_Youth_Correctional == 0 ~ "No Incarceration",
      Times_Youth_Correctional > 0 & Times_Youth_Correctional <= 6 ~ "Short-term Incarceration",
      Times_Youth_Correctional > 6 ~ "Long-term Incarceration",
      TRUE ~ NA_character_
    ),
    # Convert to factors
    Adolescent_Incarceration = as.factor(Adolescent_Incarceration),
    Incarceration_Duration = as.factor(Incarceration_Duration),
    Race = as.factor(Race),
    Sex = as.factor(Sex),
    Poverty_Status = as.factor(Poverty_Status),
    Healthcare_Access = as.factor(Has_Healthcare_Provider)
  )


#3. Descrip stats
# Key variables
ASVAB_vars <- c("ASVAB_Arithmetic", "ASVAB_Math", "ASVAB_Word", "ASVAB_Paragraph")

# Select from NLSY_clean with dplyr explicitly and store summary data
summary_data <- NLSY_clean %>%
  dplyr::select(all_of(ASVAB_vars), Adolescent_Incarceration, Race, Sex, Family_Income)

# Get summary statistics
summary(summary_data)

# Chi-square test (categorical vs categorical)
chisq_table <- table(NLSY_clean$Adolescent_Incarceration, NLSY_clean$Race)
chisq.test(chisq_table)

# T-test (continuous vs binary categorical)
t.test(ASVAB_vars ~ Adolescent_Incarceration, data = NLSY_clean)

#4. Multivarible regression
# Drop missing values from model variables
model_data <- NLSY_clean %>%
  dplyr::select(ASVAB_vars, Adolescent_Incarceration, Family_Income,
                Highest_Grade_Completed, IQ_Score, Race, Sex, Age) %>%
  na.omit()

# Fit multivariable linear regression
model1 <- lm(ASVAB_vars ~ Adolescent_Incarceration + Family_Income +
               Highest_Grade_Completed + IQ_Score + Race + Sex + Age,
             data = model_data)

summary(model1)

#5.linear regression 
# Use regular linear regression instead
lm_model <- lm(ASVAB_vars ~ Adolescent_Incarceration * Age + Race + Sex + Family_Income,
               data = NLSY_clean)
summary(lm_model)


#6. Interaction/moderation Analysis
interaction_model <- lm(ASVAB_vars ~ Adolescent_Incarceration * Poverty_Status +
                          Adolescent_Incarceration * Highest_Grade_Completed,
                        data = NLSY_clean)
summary(interaction_model)

#7. Mediation Analysis

# Step 1: Create complete-case data for all variables involved
mediation_data <- NLSY_clean %>%
  dplyr::select(ASVAB_vars, Adolescent_Incarceration, Highest_Grade_Completed) %>%
  na.omit()

# Step 2: Fit mediator model
med_model <- lm(Highest_Grade_Completed ~ Adolescent_Incarceration, data = mediation_data)

# Step 3: Fit outcome model (same data)
out_model <- lm(ASVAB_vars ~ Highest_Grade_Completed + Adolescent_Incarceration, data = mediation_data)

# Step 4: Run mediation analysis
library(mediation)
mediation_result <- mediate(med_model, out_model,
                            treat = "Adolescent_Incarceration",
                            mediator = "Highest_Grade_Completed",
                            boot = TRUE)

summary(mediation_result)

#8. iptw
# Step 1: Get complete-case rows used in ps_model
ps_vars <- c("Adolescent_Incarceration", "Race", "Sex", "Family_Income", "Age", "Highest_Grade_Completed")
ps_data <- NLSY_clean %>% 
  dplyr::select(all_of(ps_vars), ASVAB_vars) %>%  # Add outcome var
  na.omit()

# Step 2: Fit PS model
ps_model <- glm(Adolescent_Incarceration ~ Race + Sex + Family_Income + Age + Highest_Grade_Completed,
                data = ps_data, family = binomial)

# Step 3: Create weights and attach them
ps_data$weight <- 1 / fitted(ps_model)

# Step 4: Run IPTW model on filtered data
iptw_model <- lm(ASVAB_vars ~ Adolescent_Incarceration, data = ps_data, weights = weight)
summary(iptw_model)

#9. Sensitivity 

library(mice)

imp <- mice(NLSY_clean, m = 5, method = "pmm", seed = 123)
complete_data <- complete(imp, 1)

model_imp <- lm(ASVAB_vars ~ Adolescent_Incarceration + Family_Income + Race + Sex + Age,
                data = complete_data)
summary(model_imp)



#PLOTS

#1. Boxplot for ASVAB Score by incarceration satus
library(ggplot2)
for (var in ASVAB_vars) {
  p <- ggplot(NLSY_clean, aes(x = Adolescent_Incarceration, y = .data[[var]])) +
    geom_boxplot(fill = "steelblue", alpha = 0.7, na.rm = TRUE) +
    labs(title = paste(var, "by Adolescent Incarceration"),
         x = "Adolescent Incarceration", y = var) +
    theme_minimal() +
    theme(plot.title = element_text(size = 14, face = "bold"))
  
  print(p)  # display in RStudio
  ggsave(filename = paste0("boxplot_", var, ".png"), plot = p, width = 7, height = 7)
}


#2. Interaction Plot: Age × Incarceration on ASVAB Arithmetic
ggplot(NLSY_clean, aes(x = Age, y = ASVAB_vars, color = Adolescent_Incarceration)) +
  geom_point(alpha = 0.4) +
  geom_smooth(method = "lm", se = FALSE) +
  labs(title = "Interaction: Age and Incarceration on Arithmetic Score",
       x = "Age", y = "ASVAB_vars") +
  theme_classic()

#3. Mediation effect
library(ggplot2)
# Install this dependency separately before running: 'ggpubr'
library(ggpubr)

# Using `mediation_result`
plot(mediation_result)

#4. Propensity Score Distribution Before and After Matching/Weighting
library(MatchIt)
# Add propensity scores to data
ps_data$pscore <- fitted(ps_model)

# Plot histogram of propensity scores by incarceration group
ggplot(ps_data, aes(x = pscore, fill = Adolescent_Incarceration)) +
  geom_histogram(position = "identity", bins = 30, alpha = 0.5) +
  labs(title = "Propensity Score Distribution by Incarceration Status",
       x = "Propensity Score", y = "Count") +
  theme_minimal()

#fun codes 
#1. Ridgeline Plots of ASVAB Scores by Incarceration Duration
# Install this dependency separately before running: "ggridges"
library(ggridges)

ggplot(NLSY_clean, aes(x = ASVAB_vars, y = Incarceration_Duration, fill = Incarceration_Duration)) +
  geom_density_ridges(alpha = 0.7, scale = 1.2) +
  labs(title = "ASVAB Arithmetic Score by Incarceration Duration",
       x = "ASVAB Arithmetic Score", y = "Incarceration Duration") +
  theme_minimal()

#2.Correlation Heatmap of Cognitive + Confounders
# Install this dependency separately before running: "corrplot"
library(corrplot)

corr_vars <- NLSY_clean %>%
  dplyr::select(ASVAB_Arithmetic, ASVAB_Math, ASVAB_Word, ASVAB_Paragraph,
                Family_Income, IQ_Score, Age, Highest_Grade_Completed) %>%
  na.omit()

corr_matrix <- cor(corr_vars)

corrplot(corr_matrix, method = "color", addCoef.col = "black", tl.cex = 0.8, number.cex = 0.7)

#3. Interaction Plot: Incarceration × Education Level on Cognition
ggplot(NLSY_clean, aes(x = Highest_Grade_Completed, y = ASVAB_vars,
color = Adolescent_Incarceration)) +
  geom_smooth(method = "lm", se = FALSE) +
  labs(title = "Interaction: Education and Incarceration on ASVAB Score",
       x = "Education Level", y = "ASVAB Score") +
  theme_classic()

#4. Cognitive Profile Radar Chart
# Install this dependency separately before running: "fmsb"
library(fmsb)

# Create profile dataframe
profile_data <- NLSY_clean %>%
  group_by(Adolescent_Incarceration) %>%
  summarise(across(all_of(ASVAB_vars), ~mean(.x, na.rm = TRUE)))

# Normalize and prep
df_radar <- as.data.frame(profile_data[,-1])
rownames(df_radar) <- profile_data$Adolescent_Incarceration
df_radar <- rbind(apply(df_radar, 2, max), apply(df_radar, 2, min), df_radar)

# Radar plot
radarchart(df_radar, axistype = 1, 
           pcol = c("blue", "red"), plwd = 2, plty = 1,
           title = "Cognitive Profiles by Incarceration Status")
legend("topright", legend = rownames(df_radar)[3:4], col = c("blue", "red"), lty = 1, lwd = 2)

#5. Causal Path Diagram (DAG-style)
# Install this dependency separately before running: "dagitty"
library(dagitty)

dag <- dagitty("dag {
  Adolescent_Incarceration -> Highest_Grade_Completed -> ASVAB_Arithmetic
  Adolescent_Incarceration -> ASVAB_vars
  Race -> Adolescent_Incarceration
  Race -> ASVAB_vars
  Sex -> ASVAB_vars
  Family_Income -> ASVAB_vars
}")

plot(dag)
