library(splines)

model1_s <- glm(diabetes_status ~ ns(age, df = 3) + ns(bmi, df = 3) + sex +
                  smoking_status + alcohol_use + waist_circumference_cm +
                  physical_activity_level + diet_quality_score,
                data = train_imp, family = binomial)

model2_s <- glm(diabetes_status ~ ns(age, df = 3) + ns(bmi, df = 3) + sex +
                  smoking_status + alcohol_use + waist_circumference_cm +
                  physical_activity_level + diet_quality_score +
                  log(triglycerides_mg_dl) + hdl_mg_dl +
                  egfr_ml_min_1_73m2 + log(alt_u_l),
                data = train_imp, family = binomial)



#evaluate on test set
test_imp <- test_imp |>
  mutate(p1s = predict(model1_s, newdata = test_imp, type = "response"),
         p2s = predict(model2_s, newdata = test_imp, type = "response"))

roc1s <- roc(test_imp$diabetes_status, test_imp$p1s)
roc2s <- roc(test_imp$diabetes_status, test_imp$p2s)
auc(roc1s); ci.auc(roc1s)
auc(roc2s); ci.auc(roc2s)

roc.test(roc2, roc2s)    # did splines improve model 2?
roc.test(roc1s, roc2s)   # with splines, do labs still add little?

mean((test_imp$p1s - test_imp$y)^2)   # Brier, model 1 with splines
mean((test_imp$p2s - test_imp$y)^2)   # Brier, model 2 with splines

#calibrate before after spine 


bind_rows(
  test_imp |> mutate(decile = ntile(p2, 10)) |> group_by(decile) |>
    summarise(predicted = mean(p2), observed = mean(y)) |> mutate(model = "Model 2 (linear)"),
  test_imp |> mutate(decile = ntile(p2s, 10)) |> group_by(decile) |>
    summarise(predicted = mean(p2s), observed = mean(y)) |> mutate(model = "Model 2 (splines)")
) |>
  ggplot(aes(predicted, observed, color = model)) +
  geom_point(size = 2) + geom_line() +
  geom_abline(linetype = "dashed") +
  coord_equal(xlim = c(0, 1), ylim = c(0, 1)) +
  labs(x = "Predicted probability", y = "Observed proportion", color = NULL)