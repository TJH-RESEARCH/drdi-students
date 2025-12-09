days <-
  data_wide %>% 
  summarize(mean_days = mean(DAYS, na.rm = TRUE), 
            sd = sd(DAYS, na.rm = TRUE),
            max = max(DAYS, na.rm = TRUE),
            min = min(DAYS, na.rm = TRUE)
            )

# Print to console
days %>% print()

# Write to file
days %>% write_csv(here::here("output/days.csv"))
