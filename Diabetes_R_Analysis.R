library(tidyverse)
library(finalfit)
library(gtsummary)
library(ggplot2)
library(corrplot)
library(pROC)

df<- read.csv("Diabetes_Final_Data_V2.csv")
View(df)
str(df)
nrow(df)

#Filter/Clean the dataset:
df_clean <- df %>%
  distinct() %>%
  filter(systolic_bp > diastolic_bp, #Biological Logic: Systolic must be > Diastolic
         height > 0,
         weight > 0,
         age > 0,
         pulse_rate > 0,
         glucose > 0,
         bmi > 0
  )
nrow(df_clean)

#Define the columns you expect to be categorical/binary
cat_cols <- c("gender", "diabetic", "family_diabetes", "hypertensive", 
              "family_hypertension", "cardiovascular_disease", "stroke")

#Apply the unique function to just those columns
lapply(df[cat_cols], unique)

df_clean = df_clean %>%
  na.omit()

nrow(df_clean)

#No data is missing


#Convert necessary variables to factors

df <- df %>% 
  mutate(
    gender = factor(gender) %>%
      ff_label("Gender"),
      
      family_diabetes = factor(family_diabetes) %>%
      fct_recode("No" = "0", "Yes" = "1") %>%
      ff_label("Family History of Diabetes"),
  
  hypertensive = factor(hypertensive) %>%
    fct_recode("No" = "0", "Yes" = "1") %>%
  ff_label("Hypertensive"),
  
  family_hypertension = factor(family_hypertension) %>%
    fct_recode("No" = "0", "Yes" = "1") %>%
  ff_label("Family History of Hypertension"),
  
  cardiovascular_disease = factor(cardiovascular_disease) %>%
    fct_recode("No" = "0", "Yes" = "1") %>%
  ff_label("Cardiovascular Disease"),
  
  stroke = factor(stroke) %>%
    fct_recode("No" = "0", "Yes" = "1") %>%
  ff_label("Stroke"),
  
  diabetic = factor(diabetic) %>%
  ff_label("Diabetic")
  )

#Check they have been converted correctly:
str(df)

#Fox the correlation issue between diastolic and systolic by combining them:
df <- df %>%
  mutate(MAP = diastolic_bp + (1/3 * (systolic_bp - diastolic_bp)))


#Create a 'Table 1' summary statistics of the baseline characteristics in patients from both groups:

table1 <- df %>%
  tbl_summary(
    by = diabetic,
    label = list(
      age ~ "Age (Years)",
      gender ~ "Gender",
      pulse_rate ~ "Pulse Rate",
      systolic_bp ~ "Systolic Blood Pressure",
      diastolic_bp ~ "Diastolic Blood Pressure",
      glucose ~ "Glucose Level",
      height ~ "Height",
      weight ~ "Weight",
      bmi ~ "Body Mass Index",
      family_diabetes ~ "Family History of Diabetes",
      hypertensive ~ "Hypertensive",
      family_hypertension ~ "Family History of Hypertension",
      cardiovascular_disease ~ "Cardiovascular Disease",
      stroke ~ "Stroke",
      MAP ~ "Mean Arterial Pressure (mmHg)"
      )
  ) %>%
  add_p() %>%
  bold_labels()

print(table1)

#Remove redundant variables, such as height and weight (explained by the BMI) and systolic and diastolic pressure (explained by calculated MAP)
table1 <- df %>%
  select(diabetic, age, gender, pulse_rate, glucose, bmi, family_diabetes, hypertensive, family_hypertension, cardiovascular_disease, stroke, MAP) %>%
  tbl_summary(
    by = diabetic,
    label = list(
      age ~ "Age (Years)",
      gender ~ "Gender",
      pulse_rate ~ "Pulse Rate",
      glucose ~ "Glucose Level",
      bmi ~ "Body Mass Index",
      family_diabetes ~ "Family History of Diabetes",
      hypertensive ~ "Hypertensive",
      family_hypertension ~ "Family History of Hypertension",
      cardiovascular_disease ~ "Cardiovascular Disease",
      stroke ~ "Stroke",
      MAP ~ "Mean Arterial Pressure (mmHg)"
    )
  ) %>%
  add_p() %>%
  bold_labels()

print(table1)

#This table shows us that age, pulse rate, glucose level, BMI, hypertensive, cardiovascular disease, and MAP,
#appear to be significant in the outcome of diabetes status.

#Now we will summarise these strong candidates using plots.

#Boxplot for the continuous variables (age, pulse rate, glucose level, BMI, MAP):

#age:
age_plot <- ggplot(df, aes(x = diabetic, y = age, fill = diabetic)) +
  geom_boxplot() +
  labs(
    title = "Age by Diabetes Status",
    x = "Diabetes Diagnosis",
    y = "Age (Years)",
    fill = "Diabetes"
  ) +
  theme_minimal()

age_plot

#pulse rate:
pr_plot <- ggplot(df, aes(x = diabetic, y = pulse_rate , fill = diabetic)) +
  geom_boxplot() +
  labs(
    title = "Resting Pulse Rate by Diabetes Status",
    x = "Diabetes Diagnosis",
    y = "Resting Pulse Rate (beats per minute)",
    fill = "Diabetes"
  ) +
  theme_minimal()

pr_plot

#glucose level:
glucose_plot <- ggplot(df, aes(x = diabetic, y = glucose, fill = diabetic)) +
  geom_boxplot() +
  labs(
    title = "Fasting Blood Glucose by Diabetes Status",
    x = "Diabetes Diagnosis",
    y = "Glucose (mg/dL)",
    fill = "Diabetes"
  ) +
  theme_minimal()

glucose_plot

#BMI:
bmi_plot <- ggplot(df, aes(x = diabetic, y = bmi, fill = diabetic)) +
  geom_boxplot() +
  labs(
    title = "BMI by Diabetes Status",
    x = "Diabetes Diagnosis",
    y = "Body Mass Index (BMI)",
    fill = "Diabetes"
  ) +
  theme_minimal()

bmi_plot

#MAP:
map_plot <- ggplot(df, aes(x = diabetic, y = MAP, fill = diabetic)) +
  geom_boxplot() +
  labs(
    title = "MAP by Diabetes Status",
    x = "Diabetes Diagnosis",
    y = "Mean Arterial Pressure (mmHg)",
    fill = "Diabetes"
  ) +
  theme_minimal()

map_plot


#Bar chart for discrete variables (hypertensive and cardiovascular disease):

#hypertensive:
plot_hypertensive <- ggplot(df, aes(x = hypertensive, fill = diabetic)) +
  geom_bar(position = "fill") + # "fill" to shows proportions (0 to 100%)
  labs(
    title = "Proportion of Diabetes across Hypertension Status",
    x = "Hypertension Diagnosis",
    y = "Proportion",
    fill = "Diabetes"
  ) +
  theme_minimal()

plot_hypertensive

#cardiovascular disease:
plot_cd <- ggplot(df, aes(x = cardiovascular_disease, fill = diabetic)) +
  geom_bar(position = "fill") + # "fill" to shows proportions (0 to 100%)
  labs(
    title = "Proportion of Diabetes across Cardiovasuclar Disease Status",
    x = "Cardiovascular Disease",
    y = "Proportion",
    fill = "Diabetes"
  ) +
  theme_minimal()

plot_cd

names(df)


#Now we can perform the multicollinearity test to check the correlation between the continuous variables

correlation_test <- df %>%
  select(age, pulse_rate, glucose, bmi, MAP) %>%
  cor()

# Plot the correlation matrix
corrplot(correlation_test, method = "number")

#Overall, there is no significant correlation between any of these variables. The variables of highest positive
#correlations are age/MAP (0.24), pulse_rate/glucose (0.23), and BMI/MAP (0.25). The variables of highest 
#negative correlation are age/BMI (-0.15), the rest are below this, meaning they are extremely weak. 
#The fact that none of these variables are strongly correlated is a good sign, as this strong correlations
#can distort the regression model.





#Construct the Regression Model (with all variables):
model_one <- glm(diabetic ~ age + gender + pulse_rate + systolic_bp + diastolic_bp + glucose + height + weight + bmi + family_diabetes + hypertensive +
               family_hypertension + cardiovascular_disease + stroke + MAP,
             data = df, 
             family = binomial)
summary(model_one)

tbl_regression(model_one, exponentiate = TRUE)

#Diastolic and Systolic blood pressures removed as these are explained through MAP and are likely the reason 
#the model throws an NA for MAP. Height and Weight also compete for variance with BMI, making them redundant 
#variables. Family Diabetes, Family Hypertension, and Cardiovascular Disease all produce absurdly high standard 
#is is due to the very limited data for these variables, causing the model difficulty when coming to a 
#mathematical outcome.
#Diastolic, Systolic, Height, Weight, Family Diabetes, Family Hypertension, and Cardiovascular Disease, will
#all be omitted from the model.

model_two <- glm(diabetic ~ age + gender + pulse_rate + glucose + bmi + hypertensive + stroke + MAP,
             data = df, 
             family = binomial)
summary(model_two)

tbl_regression(model_two, exponentiate = TRUE)

#We can also run AIC (Akaike Information Criterion), which is a measure of model fit that penalises complexity.
#AIC=−2×Log-likelihood+2×k
AIC(model_one, model_two)
#The AIC for model_one < model_two. Typically, a lower AIC score is better. However, the output on model_one
#was returning data that suggested that the model was distorted. This means that model_two has preference, 
#regardless of AIC score. Additionally, the difference in AIC is small, meaning that the variables removed
#likely had no effect on the model's generation.



#Glucose, BMI, Hypertensive status, and MAP, are all statistically significant factors in the outcome of
#diabetes, as they all have a p-value below 0.05. 

#We can extract the odds ratios by exponentiating the coefficients produced by the model.
odds_ratios <- exp(coef(model_two))
odds_ratios

#We can also extract the corresponding confidence intervals with the same method.
conf_int = exp(confint(model_two))
conf_int

glucose_OR = odds_ratios["glucose"]
glucose_CI = conf_int["glucose", ]
glucose_OR
glucose_CI
#Glucose has an extremely small p-value (6.33e-12), and has an odds ratio of 1.31. This indicates that for
#every 1 mg/dL increase in glucose, the odds of having diabetes increase by 31%. The 95% CI is also relatively
#narrow (precise) and doesn't include 1, meaning there is a high chance of significance.

bmi_OR = odds_ratios["bmi"]
bmi_CI = conf_int["bmi", ]
bmi_OR
bmi_CI
#BMI has an odds ratio of 1.13, indicating that for every one unit increase in BMI, the odds of having 
#diabetes go up by 13%.

hypertensive_OR = odds_ratios["hypertensiveYes"]
hypertensive_CI = conf_int["hypertensiveYes", ]
hypertensive_OR
hypertensive_CI
#Hypertensive has an odd ratio of 11.56, indicating that someone is classed as having hypertension is 11.56
#times more likely to have diabetes, than someone who is not classed as having hypertension.

map_OR = odds_ratios["MAP"]
map_CI = conf_int["MAP", ]
map_OR
map_CI
#MAP has an odds ratio of 1.02, meaning that for every one unit increase in MAP (mmHb), the odds of having
#diabetes increases by 2%. The CI interval for MAP (6.2, 22.7) is extremely wide and very high above 1 but
#is more imprecise than the other variables.


#Age is no longer a significant predictor of diabetes, as it now displays a statistically insignificant p-value
#above 0.05 (0.17). The fact is was significant in our initial baseline summary is probably because confounders
#were effecting it. Factors such as BMI and blood pressure (hypertension and MAP), are usually higher in older
#people, therefore, these variables are more responsible for diabetes outcome, and not just the age of someone
#as a standalone factor.


#Construct a Forest Plot to visualise the results of the Logistic Regression:
#Create a clean data frame of the results
regression_results <- data.frame(
  Variable = c("Age", "Male Gender", "Pulse Rate", "Glucose", 
               "BMI", "Hypertension", "Stroke", "MAP"), 
  #Extract and exponentiate the log-odds from the model to obtain the odds ratios
  OR = exp(coef(model_two))[-1],
  #Extract the CI intervals also
  Lower = exp(confint(model_two))[-1, 1],
  Upper = exp(confint(model_two))[-1, 2]
)

#Plot
ggplot(regression_results, aes(x = Variable, y = OR, ymin = Lower, ymax = Upper)) +
  geom_pointrange(color = "darkblue", size = 0.8) +
  geom_hline(yintercept = 1, linetype = "dashed", color = "red") + #The "No Effect" line
  coord_flip() + #Flip to horizontal
  labs(y = "Odds Ratio (log scale)", x = "Predictor", title = "Factors Affecting Diabetes Risk") +
  theme_minimal()

#This Forest Plot shows that hypertension is the single biggest predictor of diabetes in this model, however,
#the CI is very wide, suggesting variability in effect size. MAP and glucose are very slightly to the right of 
#the null effect (n=1), but there CI's (blue lines) do not cross 1, meaning they are statistically significantly. 
#All the remaining variables cross the line of null effect, thereofre they are no significant at the 5% level.




#It's crucial to validate the model by testing how good it performs.
#One way of doing this is to split the data up and produce a confusion matrix, where the accuracy of the
#model can be determined.

#Confusion matrix:
set.seed(123) #Captures reproducibility
#We use 70% for training, 30% for testing
train_index <- sample(1:nrow(df), size = 0.7 * nrow(df))
#The training set:
train_data <- df[train_index, ]
#The testing set:
test_data  <- df[-train_index, ]
#Now we train the model (model_two) only on the training data
model_two_val <- glm(diabetic ~ age + gender + pulse_rate + glucose + bmi + 
                  hypertensive + stroke + MAP, 
                data = train_data, 
                family = binomial)
#Now we predict using the test data allocated. Predicts diabetes probability on unseen test data.
predictions <- predict(model_two_val, newdata = test_data, type = "response")
#Compares actual diabetes status vs predicted class
table(test_data$diabetic, predictions > 0.5)

#This table tells us that out of 150 people (30% of 500), the model deduced that 71 who didn't have diabetes 
#were correctly identified as not having it (true negatives). 50 people who had diabetes were also correctly identified as 
#having diabetes (true positives). However, 9 people who didn't have diabetes, were incorrectly identified as
#having it (false positives), and 20 people who did have diabetes were incorrectly identified as not having it
#(false negatives).

#From this, we can determine the accuracy of the model:
model_accuracy = ((71+50)/150)*100
model_accuracy
#The model correctly classified 80.7% of the individuals within the test portion of the data.

#Sensitivity:
model_sensitivity = (50/(20+50))*100
model_sensitivity
#The model correctly identified 71.4% of positive diabetes cases.

#Specificity:
model_specificity = (71/(71+9))*100
model_specificity
#The model correctly identified 88.8% of healthy people.

#These values are very high and a show a very good model performance. However, the model isn't perfect as it
#led to 9 false alarms (type I error) and 20 missed cases (type II error).


#Now calculate ROC using the test results
#Compare actual status (test_data$diabetic) vs predictions
model_two_roc <- roc(test_data$diabetic, predictions)

#Plot ROC curve and get the area under the graph (AUC)
plot(model_two_roc, main="ROC Curve (Test Set Validation)", col="red", lwd=2)
#The curve on a perfect model would shoot upwards from the start, towards sensitivity 1.0, showcasing 100%
#sensitivity and 100 % specificity. The red curve produced comes close to this by arching towards the top 
#left corner of the graph, indicating strong predicting power. The linear grey line represents a model of 
#random chance, and the fact that the curve produced remains above this line the entire time, is a strong 
#indicator that the model created performs significantly better that just by chance. The staircase-like 
#pattern produced from the test set being so finite (n = 150), and so each step represents the threshold 
#moving past a data point. Overall, the position of the curve suggests that the model maintains 
#high specificity (low false positive rate), while still achieving respectable sensitivity, confirming the 
#reliability of predictors like Glucose, BMI, hypertensive, and MAP.
auc(model_two_roc)
#The area underneath the curve is 0.86. 1.00 would suggest perfect predictive power, whereas 0.50 would suggest
#no predictive power (chance). A score of 0.86 indicates that this model has a high discriminatory power. We
#can say that this score signifies that there is a 86% probability that the model will assign a higher 
#predicted probability of diabetes to a randomly selected diabetic patient than to a randomly selected 
#non-diabetic patient This confirms the robustness of the chosen predictors (Glucose, BMI, hypertensive, MAP) 
#in distinguishing between the two groups.