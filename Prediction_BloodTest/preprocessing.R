#turn all categorical variables into factors

df1 <- df1 |>
  mutate(across(c(diabetes_status, sex, smoking_status,family_history_diabetes,
                  sleep_quality,income_level,gestational_diabetes_history,pcos_status,
                  alcohol_use, physical_activity_level), as.factor))


#split datasets

set.seed(123)
split <- initial_split(df1, prop = 0.7, strata = diabetes_status)
train <- training(split)
test  <- testing(split)


#imputate 

#based on means and medians 

rec <- recipe(diabetes_status ~ ., data = train) |>
  step_impute_median(all_numeric_predictors()) |>   # numbers → training median
  step_impute_mode(all_nominal_predictors())        # categories → most common value



#prep
rec_prep <- prep(rec, training = train)


#Bake/apply imputation
train_imp <- bake(rec_prep, new_data = train)
test_imp  <- bake(rec_prep, new_data = test)



colSums(is.na(train_imp))   # should be all 0
colSums(is.na(test_imp))    # should be all 0