library(lmtest)


# At time 1, greater Recovery cognitions are associated with lower depression
model_rec_t1 <-
  data_wide %>% 
  lm(PHQ9_LF_1 ~ DRDI_Recovery_1, data = .)
model_rec_t1 %>% lm.beta::lm.beta() %>% broom::tidy()
coeftest_rec_t1 <- lmtest::coeftest(model_rec_t1, sandwich::vcovHC(model_rec_t1, type = 'HC4'), save = TRUE)

# Whereas greater Dysfunction cognitions are associated with more severe depressive symptoms at time 2.
model_dys_t1 <-
  data_wide %>% 
  lm(PHQ9_LF_1 ~ DRDI_Dysfunction_1, data = .)
model_dys_t1 %>% lm.beta::lm.beta() %>% broom::tidy()
coeftest_dys_t1 <- lmtest::coeftest(model_dys_t1, sandwich::vcovHC(model_dys_t1, type = 'HC4'), save = TRUE)



# At time 2, greater Recovery cognitions are associated with lower depression
model_rec_t2 <-
  data_wide %>% 
  lm(PHQ9_LF_2 ~ DRDI_Recovery_2, data = .)
model_rec_t2 %>% lm.beta::lm.beta() %>% broom::tidy()
coeftest_rec_t2 <- lmtest::coeftest(model_rec_t2, sandwich::vcovHC(model_rec_t2, type = 'HC4'), save = TRUE)

# And also when adjusting for baseline depression
model_rec_t2_adj <-
  data_wide %>% 
  lm(PHQ9_LF_2 ~ DRDI_Recovery_2 + PHQ9_LF_1, data = .)
model_rec_t2_adj %>% lm.beta::lm.beta() %>% broom::tidy()
coeftest_rec_t2_adj <- lmtest::coeftest(model_rec_t2_adj, sandwich::vcovHC(model_rec_t2_adj, type = 'HC4'), save = TRUE)

# Whereas greater Dysfunction cognitions are associated with more severe depressive symptoms at time 2.
model_dys_t2 <-
  data_wide %>% 
  lm(PHQ9_LF_2 ~ DRDI_Dysfunction_2, data = .)
model_dys_t2 %>% lm.beta::lm.beta() %>% broom::tidy()
coeftest_dys_t2 <- lmtest::coeftest(model_dys_t2, sandwich::vcovHC(model_dys_t2, type = 'HC4'), save = TRUE)

# Which remains true when adjusting for baseline depression. 
model_dys_t2_adj <-
  data_wide %>% 
  lm(PHQ9_LF_2 ~ DRDI_Dysfunction_2 + PHQ9_LF_1, data = .)
model_dys_t2_adj %>% lm.beta::lm.beta() %>% broom::tidy()
coeftest_dys_t2_adj <- lmtest::coeftest(model_dys_t2_adj, sandwich::vcovHC(model_dys_t2_adj, type = 'HC4'), save = TRUE)



# Combined ----------------------------------------------------------------
model_combo_t1 <-
  data_wide %>% 
  lm(PHQ9_LF_1 ~ DRDI_Recovery_1 + DRDI_Dysfunction_1, data = .)
model_combo_t1 %>% lm.beta::lm.beta() %>% broom::tidy()
coeftest_combo_t1 <- lmtest::coeftest(model_combo_t1, sandwich::vcovHC(model_combo_t1, type = 'HC4'), save = TRUE)


# And when modeling both Dysfunction and Recovery cognition simultaneously,
# both are associated with depression, with greater recovery associated with lower depression scores 
# while greater dysfunction associated with worse depression scores
model_combo_t2 <-
  data_wide %>% 
  lm(PHQ9_LF_2 ~ DRDI_Recovery_2 + DRDI_Dysfunction_2, data = .)
model_combo_t2 %>% lm.beta::lm.beta() %>% broom::tidy()
coeftest_combo_t2 <- lmtest::coeftest(model_combo_t2, sandwich::vcovHC(model_combo_t2, type = 'HC4'), save = TRUE)

# When adjusting for baseline depression, only dysfunction cognitions are associated with Time 2 depression.
model_combo_t2_adj <-
  data_wide %>% 
  lm(PHQ9_LF_2 ~ DRDI_Recovery_2 + DRDI_Dysfunction_2 + PHQ9_LF_1, data = .)
model_combo_t2_adj %>% lm.beta::lm.beta() %>% broom::tidy()
coeftest_combo_t2_adj <- lmtest::coeftest(model_combo_t2_adj, sandwich::vcovHC(model_combo_t2_adj, type = 'HC4'), save = TRUE)


# Now to the predictive modelling using the longitudinal data. 
# Lower PHQ9 at time two is predicted by greater Recovery at Time 1, when adjusting for baseline PHQ9
model_rec <-
  data_wide %>% 
  lm(PHQ9_LF_2 ~ DRDI_Recovery_1 + PHQ9_LF_1 + DAYS, data = .)
model_rec %>% lm.beta::lm.beta() %>% broom::tidy()
coeftest_rec <- lmtest::coeftest(model_rec, sandwich::vcovHC(model_rec, type = 'HC4'), save = TRUE)



# The same is not true for Dysfunction at time 1
model_dys <-
  data_wide %>% 
  lm(PHQ9_LF_2 ~ DRDI_Dysfunction_1 + PHQ9_LF_1 + DAYS, data = .)
model_dys %>% lm.beta::lm.beta() %>% broom::tidy()
coeftest_dys <- lmtest::coeftest(model_dys, sandwich::vcovHC(model_dys, type = 'HC4'), save = TRUE)

# Modelling Recovery and Dysfunction simultaneously, greater Recovery still predicts
# lower PHQ at time 2, adjusting for Dysfunction and PHQ at time 1. 
model_combo <-
  data_wide %>% 
  lm(PHQ9_LF_2 ~ DRDI_Recovery_1 + DRDI_Dysfunction_1 + PHQ9_LF_1 + DAYS, data = .)
model_combo %>% lm.beta::lm.beta() %>% broom::tidy()
coeftest_combo <- lmtest::coeftest(model_combo, sandwich::vcovHC(model_combo, type = 'HC4'), save = TRUE)

# The simultaneous model explains better than the bivariate Dysfunction model...
# which makes sense because T1 dysfunction isn't predictive of T2 depression
anova(model_dys, model_combo)

# but the simultaneous model isn't better than the bivariate Recovery model. 
# Adding Dysfunction is worse than using only Recovery to predict depression. 
anova(model_rec, model_combo)

# Recovery at time 1 still predicts PHQ9 when adjusting for Test Anxiety at Time 2
model_combo_adj_ta <-
  data_wide %>% 
  lm(PHQ9_LF_2 ~ DRDI_Recovery_1 + DRDI_Dysfunction_1 + PHQ9_LF_1 + DAYS + TAI_LF_2, data = .)
model_combo_adj_ta %>% lm.beta::lm.beta() %>% broom::tidy()
coeftest_combo_adj_ta <- lmtest::coeftest(model_combo_adj_ta, sandwich::vcovHC(model_combo_adj_ta, type = 'HC4'), save = TRUE)

# And when also stratifying by demographics and semester... note the pairwise deletion for missing data
model_combo_adj <-
  data_wide %>% 
  lm(PHQ9_LF_2 ~ 
       DRDI_Recovery_1 + 
       DRDI_Dysfunction_1 +
       PHQ9_LF_1 + 
       DAYS +
       TAI_LF_2 + 
       female + # Men, non-binary, and other genders are combined reference group
       spring + # Fall is reference category
       asian + black + hispanic + white + # Other n = 1 and Native Hawaiian and Pacific Islander n = 1 are the combined reference group
       freshman + sophomore + junior +
       income_less_10k + income_10k_20k + income_20k_35k + income_35k_50k + income_50k_100k, # income over 100K is the reference group
     data = .)
model_combo_adj %>% lm.beta::lm.beta() %>% broom::tidy()
coeftest_combo_adj <-lmtest::coeftest(model_combo_adj, sandwich::vcovHC(model_combo_adj, type = 'HC4'), save = TRUE) # Calculate Hetereoskedascity-Robust Standard Errors (diagnostic plots suggested this was necessary)











# Compare models
models <-
bind_rows(
  
  ## Contemporaneous Associations at Time 1 (Beginning of Semester)
  
  ### Model 1: Depression T1 ~ Recovery T1
  broom::glance(coeftest_rec_t1) %>% 
    mutate(IV = 'Recovery', time = "T1", controls = "None", 
           beta_recovery = model_rec_t1 %>% lm.beta::lm.beta() %>% broom::tidy() %>% filter(term == "DRDI_Recovery_1") %>% pull(std_estimate), 
           p_recovery = coeftest_rec_t1 %>% broom::tidy() %>% filter(term == "DRDI_Recovery_1") %>% pull(p.value), 
           beta_dysfunction = NA, 
           p_dysfunction = NA
           ),
  
  ### Model 2: Depression T1 ~ Dysfunction T1
  broom::glance(coeftest_dys_t1) %>% 
    mutate(IV = 'Dysfunction', time = "T1", controls = "None", 
           beta_recovery = NA, 
           p_recovery = NA, 
           beta_dysfunction = model_dys_t1 %>% lm.beta::lm.beta() %>% broom::tidy() %>% filter(term == "DRDI_Dysfunction_1") %>% pull(std_estimate), 
           p_dysfunction = coeftest_dys_t1 %>% broom::tidy() %>% filter(term == "DRDI_Dysfunction_1") %>% pull(p.value)
           ), 
  
  ### Model 3: Depression T1 ~ Recovery T1 + Dysfunction T1
  broom::glance(coeftest_combo_t1) %>% 
    mutate(IV = 'Recovery & Dysfunction', time = "T1", controls = "None", 
           beta_recovery = model_combo_t1 %>% lm.beta::lm.beta() %>% broom::tidy() %>% filter(term == "DRDI_Recovery_1") %>% pull(std_estimate), 
           p_recovery = coeftest_combo_t1 %>% broom::tidy() %>% filter(term == "DRDI_Recovery_1") %>% pull(p.value), 
           beta_dysfunction = model_combo_t1 %>% lm.beta::lm.beta() %>% broom::tidy() %>% filter(term == "DRDI_Dysfunction_1") %>% pull(std_estimate), 
           p_dysfunction = coeftest_combo_t1 %>% broom::tidy() %>% filter(term == "DRDI_Dysfunction_1") %>% pull(p.value)
           ), 
  
  
  ## Contemporaneous Associations at Time 2 (End of Semester)
  
  ### Model 4: Depression T2 ~ Recovery T2
  broom::glance(coeftest_rec_t2) %>% 
    mutate(IV = 'Recovery', time = "T2", controls = "None", 
           beta_recovery = model_rec_t2 %>% lm.beta::lm.beta() %>% broom::tidy() %>% filter(term == "DRDI_Recovery_2") %>% pull(std_estimate), 
           p_recovery = coeftest_rec_t2 %>% broom::tidy() %>% filter(term == "DRDI_Recovery_2") %>% pull(p.value), 
           beta_dysfunction = NA, 
           p_dysfunction = NA
           ),
  
  ### Model 5: Depression T2 ~ Recovery T2 + Depression T1
  broom::glance(coeftest_rec_t2_adj) %>% 
    mutate(IV = 'Recovery', time = "T2", controls = "Depression (T1)", 
           beta_recovery = model_rec_t2_adj %>% lm.beta::lm.beta() %>% broom::tidy() %>% filter(term == "DRDI_Recovery_2") %>% pull(std_estimate), 
           p_recovery = coeftest_rec_t2_adj %>% broom::tidy() %>% filter(term == "DRDI_Recovery_2") %>% pull(p.value), 
           beta_dysfunction = NA, 
           p_dysfunction = NA
           ),
  
  ### Model 6: Depression T2 ~ Dysfunction T2
  broom::glance(coeftest_dys_t2) %>% 
    mutate(IV = 'Dysfunction', time = "T2", controls = "None", 
           beta_recovery = NA, 
           p_recovery = NA, 
           beta_dysfunction = model_dys_t2 %>% lm.beta::lm.beta() %>% broom::tidy() %>% filter(term == "DRDI_Dysfunction_2") %>% pull(std_estimate), 
           p_dysfunction = coeftest_dys_t2 %>% broom::tidy() %>% filter(term == "DRDI_Dysfunction_2") %>% pull(p.value)
           ),
  
  ### Model 7: Depression T2 ~ Dysfunction T2 + Depression T1
  broom::glance(coeftest_dys_t2_adj) %>% 
    mutate(IV = 'Dysfunction', time = "T2", controls = "Depression (T1)", 
           beta_recovery = NA, 
           p_recovery = NA, 
           beta_dysfunction = model_dys_t2_adj %>% lm.beta::lm.beta() %>% broom::tidy() %>% filter(term == "DRDI_Dysfunction_2") %>% pull(std_estimate), 
           p_dysfunction = coeftest_dys_t2_adj %>% broom::tidy() %>% filter(term == "DRDI_Dysfunction_2") %>% pull(p.value)
           ),
  
  ### Model 8: Depression T2 ~ Recovery T2 + Dysfunction T2
  broom::glance(coeftest_combo_t2) %>% 
    mutate(IV = 'Recovery & Dysfunction', time = "T2", controls = "None", 
           beta_recovery = model_combo_t2 %>% lm.beta::lm.beta() %>% broom::tidy() %>% filter(term == "DRDI_Recovery_2") %>% pull(std_estimate), 
           p_recovery = coeftest_combo_t2 %>% broom::tidy() %>% filter(term == "DRDI_Recovery_2") %>% pull(p.value), 
           beta_dysfunction = model_combo_t2 %>% lm.beta::lm.beta() %>% broom::tidy() %>% filter(term == "DRDI_Dysfunction_2") %>% pull(std_estimate), 
           p_dysfunction = coeftest_combo_t2 %>% broom::tidy() %>% filter(term == "DRDI_Dysfunction_2") %>% pull(p.value)
           ),
  
  ### Model 9: Depression T2 ~ Recovery T2 + Dysfunction T2 + Depression T1
  broom::glance(coeftest_combo_t2_adj) %>% 
    mutate(IV = 'Recovery & Dysfunction', time = "T2", controls = "Depression (T1)", 
           beta_recovery = model_combo_t2_adj %>% lm.beta::lm.beta() %>% broom::tidy() %>% filter(term == "DRDI_Recovery_2") %>% pull(std_estimate), 
           p_recovery = coeftest_combo_t2_adj %>% broom::tidy() %>% filter(term == "DRDI_Recovery_2") %>% pull(p.value), 
           beta_dysfunction = model_combo_t2_adj %>% lm.beta::lm.beta() %>% broom::tidy() %>% filter(term == "DRDI_Dysfunction_2") %>% pull(std_estimate), 
           p_dysfunction = coeftest_combo_t2_adj %>% broom::tidy() %>% filter(term == "DRDI_Dysfunction_2") %>% pull(p.value)
           ),
  
  ## Predictive Models
  
  ### Model 10: Depression T2 ~ Recovery T2 + Depression T1
  broom::glance(coeftest_rec) %>% 
    mutate(IV = 'Recovery', time = "T1 -> T2", controls = "Depression (T1)", 
           beta_recovery = model_rec %>% lm.beta::lm.beta() %>% broom::tidy() %>% filter(term == "DRDI_Recovery_1") %>% pull(std_estimate), 
           p_recovery = coeftest_rec %>% broom::tidy() %>% filter(term == "DRDI_Recovery_1") %>% pull(p.value),  
           beta_dysfunction = NA, 
           p_dysfunction = NA),
  
  ### Model 11: Depression T2 ~ Dysfunction T2 + Depression T1
  broom::glance(coeftest_dys) %>% 
    mutate(IV = 'Dysfunction', time = "T1 -> T2", controls = "Depression (T1)", 
           beta_recovery = NA, 
           p_recovery = NA, 
           beta_dysfunction = model_dys %>% lm.beta::lm.beta() %>% broom::tidy() %>% filter(term == "DRDI_Dysfunction_1") %>% pull(std_estimate), 
           p_dysfunction = coeftest_dys %>% broom::tidy() %>% filter(term == "DRDI_Dysfunction_1") %>% pull(p.value)
           ),
  
  ### Model 12: Depression T2 ~ Recovery T2 + Dysfunction T2 + Depression T1
  broom::glance(coeftest_combo) %>% 
    mutate(IV = 'Recovery & Dysfunction', time = "T1 -> T2", controls = "Depression (T1)", 
           beta_recovery = model_combo %>% lm.beta::lm.beta() %>% broom::tidy() %>% filter(term == "DRDI_Recovery_1") %>% pull(std_estimate), 
           p_recovery = coeftest_combo %>% broom::tidy() %>% filter(term == "DRDI_Recovery_1") %>% pull(p.value), 
           beta_dysfunction = model_combo %>% lm.beta::lm.beta() %>% broom::tidy() %>% filter(term == "DRDI_Dysfunction_1") %>% pull(std_estimate), 
           p_dysfunction = coeftest_combo %>% broom::tidy() %>% filter(term == "DRDI_Dysfunction_1") %>% pull(p.value)
           ),
  
  ### Model 13: Depression T2 ~ Recovery T2 + Dysfunction T2 + Depression T1 + Test Anxiety T2
  broom::glance(coeftest_combo_adj_ta) %>% 
    mutate(IV = 'Recovery & Dysfunction', time = "T1 -> T2", controls = "Depression (T1) + Test Anxiety (T2)", 
           beta_recovery = model_combo_adj_ta %>% lm.beta::lm.beta() %>% broom::tidy() %>% filter(term == "DRDI_Recovery_1") %>% pull(std_estimate), 
           p_recovery = coeftest_combo_adj_ta %>% broom::tidy() %>% filter(term == "DRDI_Recovery_1") %>% pull(p.value), 
           beta_dysfunction = model_combo_adj_ta %>% lm.beta::lm.beta() %>% broom::tidy() %>% filter(term == "DRDI_Dysfunction_1") %>% pull(std_estimate), 
           p_dysfunction = coeftest_combo_adj_ta %>% broom::tidy() %>% filter(term == "DRDI_Dysfunction_1") %>% pull(p.value)
           ),
  
  ### Model 14: Depression T2 ~ Recovery T2 + Dysfunction T2 + Depression T1 + Test Anxiety T2 + Demographics
  broom::glance(coeftest_combo_adj) %>% 
    mutate(IV = 'Recovery & Dysfunction', time = "T1 -> T2", controls = "Depression (T1) + Test Anxiety (T2) + Gender + Semester + Race/Ethnicity + Class + Income", 
           beta_recovery = model_combo_adj %>% lm.beta::lm.beta() %>% broom::tidy() %>% filter(term == "DRDI_Recovery_1") %>% pull(std_estimate), 
           p_recovery = coeftest_combo_adj %>% broom::tidy() %>% filter(term == "DRDI_Recovery_1") %>% pull(p.value), 
           beta_dysfunction = model_combo_adj %>% lm.beta::lm.beta() %>% broom::tidy() %>% filter(term == "DRDI_Dysfunction_1") %>% pull(std_estimate), 
           p_dysfunction = coeftest_combo_adj %>% broom::tidy() %>% filter(term == "DRDI_Dysfunction_1") %>% pull(p.value)
           )
)

### Write the model comparison to file
models %>% 
  mutate(model = c(1:nrow(.))) %>% 
  select(model, IV, time, controls, nobs,
         beta_recovery, p_recovery, beta_dysfunction, p_dysfunction, 
         r.squared, adj.r.squared) %>% 
  write_csv(here::here("output/models.csv"))


### Visualize
models %>% 
  pivot_longer(c(p_recovery, p_dysfunction)) %>% 
  ggplot(aes(IV, value, color = name)) + 
  geom_jitter() +
  facet_wrap(vars(time)) +
  theme(legend.position = 'bottom') +
  labs(y = "p value")





# PRINT REGRESSION MODELS --------------------------------------------------
## Model 3

### Use the robust SE, test statistic, p, and CI:
coeftest_combo %>% 
  broom::tidy(conf.int = TRUE,
              conf.level = 0.95) %>% 
  ### Get the standardized coefficients:
  bind_cols(model_combo %>% lm.beta::lm.beta() %>% broom::tidy() %>% select(std_estimate)) %>% 
  select(term, estimate, std_estimate, everything()) %>% 
  rename(
    Term = term,
    b = estimate, 
    beta = std_estimate, 
    SE = std.error, 
    t = statistic, 
    p = p.value,
    `99% CI Low` = conf.low,
    `99% CI High` = conf.high) %>% 
  mutate(
    Term = c(
      'Intercept',
      'Recovery (T1)',
      'Dysfunction (T1)',
      'Depression (T1)',
      'Days between measures'
      )
    ) %>% write_csv(here::here('output/model-combo-results.csv'))


  
  
## Model Full
coeftest_combo_adj %>% 
  broom::tidy(conf.int = TRUE,
              conf.level = 0.95) %>% 
  bind_cols(model_combo_adj %>% lm.beta::lm.beta() %>% broom::tidy() %>% select(std_estimate)) %>% 
  select(term, estimate, std_estimate, everything()) %>% 
  rename(
    Term = term,
    b = estimate, 
    beta = std_estimate, 
    SE = std.error, 
    t = statistic, 
    p = p.value,
    `95% CI Low` = conf.low,
    `95% CI High` = conf.high) %>% 
  mutate(
    Term = c(
      'Intercept',
      'Recovery (T1)',
      'Dysfunction (T1)',
      'Depression (T1)', 
      'Days between measures',
      'Test Anxiety (T2)',
      'Gender (Female)',
      'Semester (Spring)',
      'Race/Ethnicity (Asian)',
      'Race/Ethnicity (Black)',
      'Race/Ethnicity (Hispanic)',
      'Race/Ethnicity (White)',
      'Year (Freshman)',
      'Year (Sophomore)',
      'Year (Junior)',
      'Family Income (<$10K)',
      'Family Income ($10-20K)',
      'Family Income ($20-35K)',
      'Family Income ($35-50K)',
      'Family Income ($50-100K)'
    )
  ) %>% write_csv(here::here('output/model-combo-adj-results.csv'))



