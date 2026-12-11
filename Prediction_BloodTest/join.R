library(tidyverse)
library(readr)
library(naniar)
library(visdat)	
library(tidymodels)
library(pROC)


df <- read_csv("diabetes_large_dataset.csv")

glimpse(df)

df1 <- df |> 
  select(age,sex,bmi,waist_circumference_cm,family_history_diabetes,physical_activity_level,diet_quality_score,
         sleep_quality,smoking_status,alcohol_use,income_level,food_access_score,walkability_score,gestational_diabetes_history,
         pcos_status, hdl_mg_dl,triglycerides_mg_dl,alt_u_l,egfr_ml_min_1_73m2, diabetes_status) |> 
  drop_na(diabetes_status)



