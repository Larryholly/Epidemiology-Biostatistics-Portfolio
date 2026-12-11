#missingness prior to imputation

df1 |>	
  summarise(across(	
    everything(),	
    ~ mean(is.na(.)) * 100	
  )) |>	
  tidyr::pivot_longer(	
    cols = everything(),	
    names_to = "variable",	
    values_to = "percent_missing"	
  ) |>	
  arrange(desc(percent_missing))


# waist_circumference 5.11%, smoking_status 5.09%, triglycerides 5.05%, 
# egfl_ml_min_1_73m3 5.02%, # physical_activity_level 5.01%, alt_u_l 5.0%,
# alcohol_use 5.0%, hdl_mg_dl 4.96%,  diet_quality_score  4.94%, bmi 2.02%
# sex 2%, age 1.99%


#missingness at max is 5.12% , higher end of missinngness ~5% (5000)


# Plotting			
#barplot 

gg_miss_var(df1)			

#heatmap doesnt work due to data size!