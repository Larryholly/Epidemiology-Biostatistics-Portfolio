test_imp
train_imp 

levels(train_imp$diabetes_status)


#model1 

model1 <- glm(diabetes_status ~ age + sex + bmi + smoking_status +
                alcohol_use + waist_circumference_cm + physical_activity_level + diet_quality_score,
              data = train_imp, family = binomial)

summary(model1)


#model2: lab data included 
model2 <- glm(diabetes_status ~ age + sex + bmi + smoking_status +
                alcohol_use + physical_activity_level + diet_quality_score +
                waist_circumference_cm +  log(triglycerides_mg_dl) + hdl_mg_dl +
                egfr_ml_min_1_73m2 + log(alt_u_l),
              data = train_imp, family = binomial)

summary(model2)




# Predict probabilities on the test set
test_imp <- test_imp |>
  mutate(p1 = predict(model1, newdata = test_imp, type = "response"),
         p2 = predict(model2, newdata = test_imp, type = "response"),
         y  = as.integer(as.character(diabetes_status)))   # outcome as numeric 0/1

# AUC (C-statistic)
roc1 <- roc(test_imp$diabetes_status, test_imp$p1)
roc2 <- roc(test_imp$diabetes_status, test_imp$p2)
auc(roc1); ci.auc(roc1)
auc(roc2); ci.auc(roc2)
roc.test(roc1, roc2)   # is model 2 significantly better?

# ROC curves on one plot
ggroc(list(`Model 1` = roc1, `Model 2` = roc2)) +
  geom_abline(slope = 1, intercept = 1, linetype = "dashed")

# Calibration: are the probabilities accurate? (model 2)
test_imp |>
  mutate(decile = ntile(p2, 10)) |>
  group_by(decile) |>
  summarise(predicted = mean(p2), observed = mean(y)) |>
  ggplot(aes(predicted, observed)) + geom_point() +
  geom_abline(linetype = "dashed")

# Calibration (model 1)
test_imp |>
  mutate(decile = ntile(p1, 10)) |>
  group_by(decile) |>
  summarise(predicted = mean(p1), observed = mean(y)) |>
  ggplot(aes(predicted, observed)) + geom_point() +
  geom_abline(linetype = "dashed")

# Brier score (lower = better)
mean((test_imp$p1 - test_imp$y)^2)       # model 1
mean((test_imp$p2 - test_imp$y)^2)       # model 2
mean(test_imp$y) * (1 - mean(test_imp$y)) # no-skill baseline

# Sensitivity and specificity at the best threshold
coords(roc1, "best", ret = c("threshold", "sensitivity", "specificity"))
coords(roc2, "best", ret = c("threshold", "sensitivity", "specificity"))

# The screening threshold: best specificity while catching at least 80% of cases model 2
coords(roc2, x = 0.80, input = "sensitivity", ret = c("threshold", "specificity"))


#The screening threshold: best specificity while catching at least 80% of cases model 1
coords(roc1, "all", ret = c("threshold", "sensitivity", "specificity"), transpose = FALSE) |>
  filter(sensitivity >= 0.80) |> slice_max(specificity, n = 1)







