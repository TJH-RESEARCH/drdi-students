# ANALYZE REGRESSION DIAGNOSTICS -----------------------------------------------

library(patchwork)

## Bivariate Scatter Plot
data_wide %>% 
  ggplot(aes(PHQ9_LF_2, DRDI_Recovery_1)) +
  geom_point() +
  geom_smooth(method = 'loess', span = 1) + 
  lims(x = c(0, 20))


## Check residuals of individual regressions -----------------------------------
### Interdependence as the outcome ---------------------------------------------
diagnostics <-
  tibble(
    residuals = model_6$residuals,
    fits = model_6$fitted.values
  ) %>% 
  mutate(residuals_std = residuals / sd(model_c$residuals))

#### Normality (Histogram of residuals)
(hist_diagnostics <-
  diagnostics %>% 
  ggplot(aes(residuals)) +
  geom_histogram(aes(y = after_stat(density)), 
                 bins = 20, 
                 fill = "#440154FF",
                 color = 'black',
                 linewidth = .1,
                 alpha = .25) +
  geom_density(color = 'black', linewidth = 1.5)  +
  labs(x = 'Residuals', y = 'Density') +
  lims(x = c(-10,10)) +
  theme_classic()
)

#### Linearity (Residual Dependence Plot)
(linearity_diagnostics <-
  diagnostics %>% 
  ggplot(aes(fits, residuals)) +
  geom_smooth(method = 'lm', 
              se = FALSE, 
              color = "black",
              linewidth = 1.75,
              alpha = .8) +
  geom_point(alpha = .7, size = 2.5, color = "#440154FF") +
  labs(x = 'Fitted Values', y = 'Residuals') +
  lims(y = c(-8,8)) +
  theme_classic()
)

#### Homoskedasticity (SL Plot)
(homosked_diagnostics <-
  diagnostics %>% 
  mutate(sqrt_std_residuals = sqrt(abs(residuals_std))) %>% 
  ggplot(aes(fits, sqrt_std_residuals)) +
  geom_smooth(method = 'loess', 
              span = 1, 
              se = FALSE, 
              color = "black",
              linewidth = 1.75,
              alpha = .8) +
  geom_point(alpha = .7, size = 2.5, color = "#440154FF") +
  labs(x = 'Fitted Values', y =  expression(sqrt('Stnd. Residuals'))) +
  theme_classic()
)

#### All plots combined
(
  plot_diagnostics <-
    hist_diagnostics /
    (linearity_diagnostics +
       homosked_diagnostics) +
    patchwork::plot_annotation(
      title = 'Model Diagnostics')
)

#### Save
ggsave(plot = plot_diagnostics,
       filename = 'diagnostics.jpg', 
       path = here::here('output'),
       bg = "transparent", width = 6, height = 6, dpi = 300)



# HC04
# coeftest sandwich
# vcovhc04
