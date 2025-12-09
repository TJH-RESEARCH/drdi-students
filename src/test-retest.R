
data_wide %>% 
  select(DRDI_Dysfunction_1, DRDI_Dysfunction_2) %>% 
  corrr::correlate()

data_wide %>% 
  select(DRDI_Recovery_1, DRDI_Recovery_2) %>% 
  corrr::correlate()
