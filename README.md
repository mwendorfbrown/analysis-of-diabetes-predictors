# Multivariate R Analysis of Risk Factors in Type 2 Diabetes

## Summary
Exploratory analysis, statistical modelling, and data visualisations in R investigating demographic, clinical, and family-history factors associated with Type 2 Diabetes using a balanced subsample (n=500, 250 diabetic and 250 non-diabetic) from the DiaHealth community health dataset (2021–2024). Covers variables including fasting glucose, blood pressure, BMI, age, gender, resting pulse rate, and family history of diabetes, hypertension, and cardiovascular disease.

## Tools and Methods
* **Programming Language:** R
* **Libraries:** `tidyverse`, `finalfit`, `gtsummary`, `ggplot2`, `corrplot`, `pROC`

## Repository Contents 
* `Diabetes_Final_Data_v2.csv`: the DiaHealth Bangladeshi Dataset for Type 2 Diabetes Prediction, sourced from https://data.mendeley.com/datasets/7m7555vgrn/1.
* `Diabetes_R_Analysis.R`: R script for the analysis of the dataset.

# Investigation Outcome
The aim of this analysis was to investigate factors associated with Type 2 Diabetes prediction using the DiaHealth dataset, which comprised a cohort of 500 adults from Bangladesh. A balanced subsample of 250 diabetic and 250 non-diabetic participants was analysed using logistic regression in R. The final model included established predictors such as fasting glucose, blood pressure, and BMI. Model performance was assessed using a 70/30 train-test split and subsequent receiver operating characteristic analysis. The results identified hypertension (OR=11.6), fasting glucose (OR=1.31), BMI (OR=1.13), and MAP (OR=1.02) as significant independent predictors (p<0.05). In contrast, age (p=0.17) and pulse rate (p=0.07) were not statistically significant in the multivariate model. The model demonstrated strong discriminatory power, with an accuracy of 80.7% on the test set. These findings reinforce the importance of physiological traits, such as blood pressure and obesity, over demographic traits like age in predicting the likelihood of Type 2 Diabetes. 

## References
* Prama, Tabia Tanzin; Zaman, Marzia; Sarker, Farhana; Mamun, Khondaker A. (2024), “DiaHealth: A Bangladeshi Dataset for Type 2 Diabetes Prediction ”, Mendeley Data, V1, doi: 10.17632/7m7555vgrn.1