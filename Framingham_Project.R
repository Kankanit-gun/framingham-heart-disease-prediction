################################################################################
#### ALY 6015: Project Framingham Heart Study Dataset   ####
################################################################################
# This project aims to explain the coding process of using statistical methods
# to understand the Framingham data set and predict hypertension 
################################################################################

# Load Required Library
# install.packages("tidyr")
library(tidyr)
# install.packages("dplyr")
library(dplyr)
# install.packages("janitor")
library(janitor)
# install.packages("readr")
library(readr)
# install.packages("ggplot2")
library(ggplot2)
# install.packages("ggcorrplot")
library(ggcorrplot)
# install.packages("gt")
library(gt)
# install.packages("kableExtra")
# library(kableExtra)
# install.packages("corrplot")
library(corrplot)
# install.packages("car")
library(car)
# install.packages("RColorBrewer")
library(RColorBrewer)
# install.packages("DescTools")
library(DescTools)
# install.packages("caret")
library(caret)
# install.packages("gridExtra")
library(gridExtra)
# install.packages("pROC")
library(pROC)
# install.packages("glmnet")
library(glmnet)
# install.packages("Metrics")
library(Metrics)
#install.packages("Hmisc")
#library(Hmisc)
#install.packages("fastDummies")
#library(fastDummies)

######################################
# 1. Input Framingham Heart Study

# choose the file you downloaded onto your computer.
# select .csv file named Framingham_Heart_Study.csv
fhstudy <- read.table(file.choose(), sep = ',', header = TRUE, stringsAsFactors = FALSE)

# convert all column names to lower case with underscores for spaces
study <- fhstudy %>% clean_names()

# Look at the column types:
str(study) %>% glimpse()

# All columns are either integers or numbers, even the following categorical columns:
# male
# education
# current_smoker
# bp_meds
# prevalent_stroke
# prevalent_hyp (hypertension)
# diabetes
# ten_year_coronary_heart_disease

# create a back-up copy of study data: studyb
studyb <- study

# Rename column "male" as "sex"
study <- study %>%
  dplyr::rename(sex = male)

# Remove column "ten_year_chd"; prediction column from Kaggle Datasource
study <-  study |> subset(select = -ten_year_chd)

# count NAs in each column
colSums(is.na(study))

# Remove all 582 rows with NA values
study <- study %>%
  drop_na()

# n = 3,658
# nrow(study)

# female = 2,035
# male = 1,623)
table(study$sex)

# Dx hypertension: n = 1,140
# Not hypertensive: n = 2,518
table(study$prevalent_hyp)

# Smoker: n = 1,789
# Non Smoker: n = 1,869
table(study$current_smoker)

# summary(study)
################################################################################
#Step 1 : Data preparation
################################################################################

# convert independent variable sex to a factor
study$sex <- factor(study$sex,
                    level = c(0,1),
                    labels = c("Female", "Male"))

# convert independent variable current_smoker to a factor
study$current_smoker <- factor(study$current_smoker,
                               level = c(0,1),
                               labels = c("Nonsmoker", "Smoker"))

# convert independent variable diabetes to a factor
study$diabetes <- factor(study$diabetes,
                         level = c(0,1),
                         labels = c("Not Diabetic", "Diabetic"))

# convert independent variable prevalent_hyp to a factor
study$prevalent_hyp <- factor(study$prevalent_hyp,
                              level = c(0,1),
                              labels = c("Not Hypertensive", "Hypertensive"))

# convert independent variable prevalent_stroke to a factor
study$prevalent_stroke <- factor(study$prevalent_stroke,
                                 level = c(0,1),
                                 labels = c("No Stroke", "Previous Stroke"))

# Now create age_group as a NEW separate column 
study$age_group <- cut(study$age,
                       breaks = c(30, 45, 60, 75),
                       labels = c("Young Adults", "Middle-Aged Adults", "Seniors"))

# Changing education category to categorical labels
study$education <- cut(study$education,
                       breaks = c(0, 1, 2, 3, 4),
                       labels = c( "Less Than High School", "High School Diploma/GED", "Some College/Vocational", "College Graduate or Higher")
)

# 0 to 11 years schooling: n = 1,526
# HS_Diploma_GED: n = 1,101
# SomeCollege_VocationalSchool: n = 608
# College_&_up: n = 423
table(study$education)

# create a table of age and Male/Female as %s
# levels(study$age)
# table(study$age)
# table(study$sex)
# age_sex_table <- table(
#   Age = study$age, 
#   'sex (%)' = study$sex)
# # print the percentages from the table created above as rounded percentages
# round(prop.table(age_sex_table, margin = 1) * 100)
# 
# # Summary the descriptive statistic 

summary(study)

################################################################################
#Step 2 EDA graphs (for tables)
################################################################################

# histogram of people in the study by age
ggplot(study, aes(x = age, color=sex, fill=sex)) +
  geom_histogram(binwidth = 2, alpha = 0.5) +
  labs(title = "Age by Gender",
       x = "Age") +
  theme_minimal() 

# Box plot of of tot_chol colored by age_group
ggplot(study, aes(x = age_group, y = tot_chol, color = age_group)) +
  geom_boxplot() +
  labs(title = "Total Cholesterol by Age Group",
       x = "Age Group",
       y = "Total Cholesterol (mg/dL)") +
  theme_minimal() + geom_hline(yintercept=200, color = "black")

# # Box plot of of bmi colored by age_group
# ggplot(study, aes(x = age_group, y = bmi, color = age_group)) +
#   geom_boxplot() +
#   labs(title = "BMI by Age Group",
#        x = "Age Group",
#        y = "BMI") +
#   theme_minimal() + geom_hline(yintercept=24.99, color = "black")
# # Not included in the report

# Box plot of of tot_chol by education colored by gender; line at 200 total cholesterol - medically acceptable line between good and elevated risk
ggplot(study, aes(x = tot_chol, y = education, color = sex)) +
  geom_boxplot() +
  labs(title = "Total Cholesterol by Education Level and Gender",
       x = "Total Cholesterol (mg/dL)",
       y = "Education") +
  theme_minimal() + geom_vline(xintercept=200, color = "black")
# Not include in the presentation

# # Box plot of of total cholesterol by age group colored by gender
# ggplot(study, aes(x = tot_chol, y = age_group, color = sex)) +
#   geom_boxplot() +
#   labs(title = "Total Cholesterol by Age Group",
#        x = "Total Cholesterol (mg/dL)",
#        y = "Age Group") +
#   theme_minimal() + geom_vline(xintercept=200, color = "black")
# # Not included in the report
# # Included in the presentation

# Box plot of of heart_rate by age colored by gender
#ggplot(study, aes(x = age_group, y = heart_rate, color = sex)) +
# geom_boxplot() +
# labs(title = "Heart Rate by Age Group",
#       x = "Age Group",
#       y = "Heart Rate (bpm)") +
#  theme_minimal() + geom_hline(yintercept=60, color = "black") + geom_hline(yintercept=100, color = "black")
# Not included in the report

# Box plot of of heart_rate by education level colored by gender
#ggplot(study, aes(x = education, y = heart_rate, color = sex)) +
#  geom_boxplot() +
#  labs(title = "Heart Rate by Education Level",
#       x = "Heart Rate",
#       y = "Education Level") +
#  theme_minimal() + geom_hline(yintercept=60, color = "black") + #geom_hline(yintercept=100, color = "black")
# Not included in the report

# Box plot of of bmi by hypertensive status colored by sex
ggplot(study, aes(x = prevalent_hyp, y = bmi, color = sex)) +
  geom_boxplot() +
  labs(title = "BMI by Hypertensive Status",
       x = "Hypertensive Status",
       y = "BMI") +
  theme_minimal() + geom_hline(yintercept=24.99, color = "black")

# # Box plot of of total cholesterol by hypertensive status colored by sex
# ggplot(study, aes(x = prevalent_hyp, y = tot_chol, color = sex)) +
#   geom_boxplot() +
#   labs(title = "Total Cholesterol by Hypertensive Status",
#        x = "Hypertensive Status",
#        y = "Total Cholesterol (mg/dL)") +
#   theme_minimal() + geom_hline(yintercept=200, color = "black")
# # Not included in the report; Include in Presentation ?

# table of patients with & w/o diabetes
# diabetic: n = 99
# not diabetic: n = 3,559
table(study$diabetes)

# create a dataframe of diabetic
study_gen_diab <- study %>% filter(diabetes == "Diabetic") %>% group_by(sex)
nrow(study_gen_diab)

# table of diabetic patients with & w/o hypertension
# male diabetic: n = 48
# female diabetic: n = 51
table(study_gen_diab$sex)

# create a dataframe of hypertensive
study_gen_hyp <- study %>% filter(prevalent_hyp == "Hypertensive") %>% group_by(sex)

# table of patients with hypertension
# male & hypertensive: n = 633
# female & hypertensive: n = 507
table(study_gen_hyp$sex)

# create a dataframe of not hypertensive
study_gen_nhy <- study %>% filter(prevalent_hyp == "Not Hypertensive") %>% group_by(sex)

# table of patients w/o hypertension
# male & not hypertensive: n = 1,116
# female & not hypertensive: n = 1,402
table(study_gen_nhy$sex)

nrow(study)
################################################################################
# Step 3 : Statistical Methods and Results
################################################################################

# Research Question 1:
# How do sex and age interact to influence total cholesterol levels? 

# Perform Two-way ANOVA
# Independent Variable : Age, Sex
# Dependent Variable : Cholesterol

# Step 1: state the hypothesis
# 1. Main Effect of Sex
# H0: There is no significant difference in mean total cholesterol levels between males and females.
# H1: There is a significant difference in mean total cholesterol levels between males and females.

# 2. Main Effect of Age Group
# H0: There is no significant difference in mean total cholesterol levels across the three age groups (Young adult, Middle Aged, Senior).
# H1: At least one age group has a significantly different mean total cholesterol level than the others.

# Interaction Effect
# H0: There is no interaction between sex and age category regarding total cholesterol levels. 
# (In other words, the way age affects cholesterol is the same for both males and females).
# H1: here is a significant interaction between sex and age category. 
# (This means the "pattern" of cholesterol over the lifespan looks different for men than it does for women).


# Step 2: Perform ANOVA analysis
chol_model <- aov(tot_chol ~ sex * age_group, data = study)
summary(chol_model)
chol_summary <- summary(chol_model)
# Every variable is significant to each other


# Step 3 : Find Critical Values and Make Decision
alpha <- 0.05

# Extract degrees of freedom for each effect
# Format: [row, column] where column 1 = df
df_sex <- chol_summary[[1]][1, 1]           # df for sex
df_age <- chol_summary[[1]][2, 1]           # df for age_group  
df_interaction <- chol_summary[[1]][3, 1]   # df for sex:age_group
df_residual <- chol_summary[[1]][4, 1]      # residual df

# Step 4 : Make Decision
# Calculate critical F-values
critical_sex <- qf(1 - alpha, df_sex, df_residual)
critical_age <- qf(1 - alpha, df_age, df_residual)
critical_interaction <- qf(1 - alpha, df_interaction, df_residual)

# Extract F-statistics from your ANOVA
f_sex <- chol_summary[[1]][1, 4]
f_age <- chol_summary[[1]][2, 4]
f_interaction <- chol_summary[[1]][3, 4]

# Make decisions using ifelse
# Main effect of Sex
ifelse(f_sex > critical_sex, "Reject H₀: Sex has a significant effect on cholesterol", 
       "Fail to reject H₀")

# Main effect of Age Group
ifelse(f_age > critical_age, "Reject H₀: Age group has a significant effect on cholesterol", 
       "Fail to reject H₀")

# Interaction Effect
ifelse(f_interaction > critical_interaction, "Reject H₀: Significant interaction between sex and age", 
       "Fail to reject H₀")

#Step 5: Perform post-hoc Tukey Kramer test
# Since age_group has 3 levels and we rejected H₀, we need to determine
# which specific pairs of age groups differ from each other.
# The interaction (sex:age_group) has 6 combinations, so Tukey will help us
# understand which specific group combinations differ significantly.
tukeykramertest <- TukeyHSD(chol_model)
print(tukeykramertest)

# Step 6: Create interaction plot
ggplot(study, aes(x = age_group, y = tot_chol, color = sex, group = sex)) +
  stat_summary(fun = mean, geom = "point", size = 3) +
  stat_summary(fun = mean, geom = "line", linewidth = 1) +
  labs(title = "Interaction Plot: Sex and Age on Total Cholesterol (mg/dL)",
       subtitle = "Significant interaction (p < 0.001) shows sex-specific aging patterns",
       x = "Age Category",
       y = "Mean Total Cholesterol",
       color = "Sex") +
  theme_minimal()

# Step 7 : Make a conclusion 
# The Two-Way ANOVA revealed significant main effects for both sex (p < 0.001) 
# and age group (p < 0.001), as well as a significant interaction effect 
# (p < 0.001). This indicates that the relationship between age and cholesterol 
# differs between males and females. 
# Post-hoc Tukey tests showed that:
# 1) All age groups differ significantly from each other in cholesterol levels
# 2) Males and females show different cholesterol patterns across age groups
# 3) The interaction plot demonstrates that females experience a steeper 

################################################################################
# Research Question 2: 
# Are individuals with higher education levels at higher risk of developing
# high blood pressure compared to individuals with lower education levels?
# Perform Chi-square test
# Independent Variable: education
# Dependent Variable: sysBP & diaBP

# Step 1: State the hypothesis
# H0: There is no association between education level and high blood pressure status.
# H1: There is an association between education level and high blood pressure status.

# Step 2: Create a table to record individuals with high blood pressures
# Create new column ("High Blood Pressure") 
study$high_bp <- ifelse(study$sys_bp >= 130 | study$dia_bp >= 80, "Yes", "No")

# Create contingency table for Chi-square test
contingency_table <- table(study$education, study$high_bp)
contingency_table

# Step 3: Find critical value
alpha <- 0.05
df_chisq <- (nrow(contingency_table) - 1) * (ncol(contingency_table) - 1)
critical_chisq <- qchisq(1 - alpha, df_chisq)

# Step 4: Perform Chi-Square test
chisq_result <- chisq.test(contingency_table)
chisq_result

# Step 5: Make decision
ifelse(chisq_result$statistic > critical_chisq,
       "Reject H₀: There is a significant association between education and high blood pressure",
       "Fail to reject H₀: No significant association")

# Step 6: Create Bar Chart (Shows High BP vs. No High BP by Education)
bp_full <- study %>%
  group_by(education, high_bp) %>%
  summarize(count = n()) %>%
  ungroup()
# Using ggplot to create bar chart
ggplot(bp_full, aes(x = education, y = count, fill = high_bp)) +
  geom_bar(stat = "identity", position = "dodge") +
  labs(title = "Blood Pressure Status by Education Level",
       x = "Education Level",
       y = "Count",
       fill = "High Blood Pressure") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

#Step 7 : Make a conclusion
# The Chi-Square test revealed a significant association between education level and high blood pressure (p = [value]). 
# Highher education tend to have less high blood pressure


##########################################################################
# Research Question 3 : Generalized Linear model
##########################################################################

# Prepare data for Generalized Linear model
############################################################
# remove entire rows for: 
# prevalent_stroke = 1
# bp_meds = 1
############################################################
# remove rows where prevalent_stroke == 1
study2 <- study %>%
  filter(prevalent_stroke != "Previous Stroke")
# n = 3637 (study2)
nrow(study2)

# 105 patients are taking bp meds
study_bp_meds <- study2 %>%
  filter(bp_meds == 1)
nrow(study_bp_meds)

# of the 105 patients on bp meds, all of them are also hypertensive
nrow(filter(study2,bp_meds == 1 & prevalent_hyp == "Hypertensive"))

# remove rows where bp_meds == 1
study2 <- study2 %>%
  filter(bp_meds != 1)

# n = 3532
nrow(study2)

# hypertensive: n = 1020
# not hypertensive: n = 2512
table(study2$prevalent_hyp)

# Female   Male 
# 1949     1583
table(study2$sex)

# remove age_group; high_bp
study2 <- study2 %>% select(-c(age_group, high_bp))

# remove columns for prevalent_strokePrevious Stroke, dia_bp, sys_bp
study2 <- study2 |> select(-c(prevalent_stroke, dia_bp, sys_bp, bp_meds))
study2 <- study2 |> relocate(prevalent_hyp)

###############################################################
# Step 1 : split the data into train and test sets for the glm
################################################################
# use set.seed for reproducibility
set.seed(123)
# create the index for the train data; using 70% of the data to train and partitioning the data such that both the 70% train data and the 30% not train data have the same proportion of patients/participants with dx hypertension 
trainIndex2 <- createDataPartition(study2$prevalent_hyp, p = 0.7, list = FALSE)
# create the training data from the 70% index above
train2 <- study2[trainIndex2,]
#create the test data from the data not in trainIndex2 (30% testing data)
test2 <- study2[-trainIndex2,]

############################################################
# Step 2 : Perform glm
############################################################
# create a glm based on risk factors: 
model1 <- glm(prevalent_hyp ~ sex + age + bmi + diabetes + tot_chol + education + current_smoker, data = train2, family = binomial(link="logit"))
# no statistically significant relationship between hypertension and: diabetes; current_smoker; sex; and education.
# Difference between null deviance and residual deviance  2972.5 - 2561.2 = 411.3
summary(model1)

# no vif value above 1.145; no significant multicollinearity
vif(model1)

# age, bmi, and total cholesterol all have a statistically significant relationship to the response variable
model2 <- glm(prevalent_hyp ~ age + bmi + tot_chol, data = train2, family = binomial(link="logit"))
# Difference between null deviance (2972.5) and residual deviance (2572.8) is 399.7
# model2: AIC = 2580.8
# model1: AIC = 2581.2
summary(model2) 
# the highest variance inflation factor value is 1.036113 (age)
# vif 1.001552 (bmi)
# vif 1.034580 (tot_chol)
vif(model2)

# coefficients for model2
coef(model2)

#################################################################################

# for each one-unit increase in predictors age, bmi, and total cholesterol, the odds of hypertension increase by 7.0415% for each additional year of age;  the odds of hypertension increase by 17.9626% for each additional point on the bmi scale; the odds of hypertension increase by 0.4526% for each additional point of total cholesterol
exp(coef(model2))

# confidence intervals of model2; using a 95% confidence interval
exp(confint(model2))

# Create a data frame using the coefficients from model2 using 95% confidence intervals
or_model2 <- data.frame(
  predictor = names(coef(model2))[-1],
  OR = exp(coef(model2))[-1],
  lower = exp(confint(model2))[-1,1],
  upper = exp(confint(model2))[-1,2]
)
# plot the coefficients from model2's 95% confidence intervals
ggplot(or_model2, aes(x=predictor, y=OR)) +
  geom_point() +
  geom_errorbar(aes(ymin=lower, ymax=upper)) +
  geom_hline(yintercept=1, linetype="dashed") +
  coord_flip()

############################################################
# Step 3 : PREDICT USING glm()
############################################################
# Define the levels once to ensure consistency
hypertensive_levels <- c("Not Hypertensive", "Hypertensive")

# create train_x & train_y for training data from original train: test split (70: 30)
train_x <- model.matrix(prevalent_hyp ~ ., train2)[,-1]
train_y <- train2$prevalent_hyp

# create test_x & test_y for testing data
test_x <- model.matrix(prevalent_hyp ~ ., test2)[,-1]
test_y <- test2$prevalent_hyp

##############################################################
# TRAIN SET PREDICTIONS
##############################################################

# Make prediction probabilities on the train data
train2_probs <- predict(model2, newdata = train2, type = "response")

# apply labels to train2_probs using 0.6 as the threshold for predicting Hypertensive 
predicted.classes.min <- factor(ifelse(train2_probs >= 0.6, "Hypertensive", "Not Hypertensive"), levels = hypertensive_levels)

actual_classes_train <- train2$prevalent_hyp

# Model accuracy
confusionMatrix(predicted.classes.min, actual_classes_train, positive = "Hypertensive")

# Set up a plot for the ROC curve
ROC2_train <- roc(train2$prevalent_hyp, train2_probs)

# plot the ROC curve
plot(ROC2_train, col="blue", main="Train Data ROC Curve", ylab = "Sensitivity - TP Rate", xlab = "Specificity - FP Rate")

# calculate the area under the curve
# ensure auc is from pROC library because there is another library with auc
pROC::auc(ROC2_train)

############################################################
# TEST SET PREDICTIONS
############################################################

# Make prediction probabilities on the test data
test2_probs <- predict(model2, newdata = test2, type = "response")

# apply labels to test2_probs using 0.6 as the threshold for predicting Hypertensive 
predicted.classes.min <- factor(ifelse(test2_probs >= 0.6, "Hypertensive", "Not Hypertensive"), levels = hypertensive_levels)

actual_classes_test <- test2$prevalent_hyp

# Model accuracy
confusionMatrix(predicted.classes.min, actual_classes_test, positive = "Hypertensive")

# Set up a plot for the ROC curve
ROC2_test <- roc(test2$prevalent_hyp, test2_probs)

# plot the ROC curve
plot(ROC2_test, col="blue", main="Test Data ROC Curve", ylab = "Sensitivity - TP Rate", xlab = "Specificity - FP Rate")

# calculate the area under the curve
# ensure auc is from pROC library because there is another library with auc
pROC::auc(ROC2_test)


############################################################
# Perform LASSO for better model
############################################################

############################################################
#Step 1: Prepare data matrix for LASSO model
############################################################
# Prepare the Training data
x_train <- model.matrix(prevalent_hyp ~ ., train2)[, -1] 
y_train <- ifelse(train2$prevalent_hyp == "Hypertensive", 1, 0)
# Prepare the Test data
x_test <- model.matrix(prevalent_hyp ~ ., test2)[, -1]
y_test <- ifelse(test2$prevalent_hyp == "Hypertensive", 1, 0)

############################################################
# Step 2: Perform cross-Validation to find Optimal Lambda (λ)
############################################################
set.seed(123) 
# family = "binomial" because we are predicting a binary outcome (Hypertensive vs Not)
cv_lasso <- cv.glmnet(x_train, y_train, alpha = 1, family = "binomial")
print(cv_lasso)

# Plot the cross-validation results
#dev.off()
plot(cv_lasso)

# Fit the Lasso Regression model to see beta matrix (coefficient)
coef_min <- coef(cv_lasso, s = "lambda.min")
print(coef_min) # see the value
coef_1se <- coef(cv_lasso, s = "lambda.1se")
print(coef_1se) # see the value

# Combine into a table for lambda comparison
lasso_comparison <- data.frame(
  Predictor = rownames(coef_min),
  Min_Model = as.vector(coef_min),
  OneSE_Model = as.vector(coef_1se)
)
print(lasso_comparison)

############################################################
# Step 3 :  Check multicollinearity
###########################################################

# Check VIF on LASSO-selected variables
lasso_model_glm <- glm(prevalent_hyp ~ age + current_smoker + tot_chol + bmi + heart_rate,
                       data = test2,
                       family = binomial)
print(lasso_model_glm)
vif_after <- vif(lasso_model_glm)

############################################################
# Step 4 :  Make predictions (probabilities)
###########################################################
# FIRST prediction (using lambda.1se) 
# With 0.6 threshold
lasso_probs <- predict(cv_lasso, newx = x_test, s = "lambda.1se", type = "response")
lasso_preds <- ifelse(lasso_probs > 0.6, 1, 0)
confusionMatrix(factor(lasso_preds), factor(y_test), positive = "1")

# SECOND prediction (using lambda.min) 
# With 0.6 threshold
predicted_probs <- predict(cv_lasso, newx = x_test, s = "lambda.min", type = "response")
predicted_class <- ifelse(predicted_probs >= 0.6, 1, 0)
confusionMatrix(factor(predicted_class), factor(y_test), positive = "1")

# Third prediction (using lambda.1se) with train set
# With 0.6 threshold
lasso_probs_train <- predict(cv_lasso, newx = x_train, s = "lambda.1se", type = "response")
lasso_preds_train <- ifelse(lasso_probs_train > 0.6, 1, 0) 
confusionMatrix(factor(lasso_preds_train), factor(y_train), positive = "1")

############################################################
# Step 5: Evaluate LASSO with ROC curve
############################################################
# Calculate AUC for test set
lasso_roc <- roc(y_test, lasso_probs)
plot(lasso_roc, col="red", main="LASSO ROC Curve")
pROC::auc(lasso_roc)
# AUC : 0.7544

# Calculate AUC for training set
lasso_roc_train <- roc(y_train, lasso_probs_train)
plot(lasso_roc_train, col="pink", main="LASSO ROC Curve Train" )
pROC::auc(lasso_roc_train)
# AUC : 0.7552
# Not include in the slide


# ============================= END OF ANALYSIS ==================================

