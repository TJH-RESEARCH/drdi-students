
data_wide %>% 
  select(DRDI_Dysfunction_1,
         DRDI_Dysfunction_2,
         DRDI_Recovery_1,
         DRDI_Recovery_2,
         TAI_LF_1,
         TAI_LF_2,
         PHQ9_LF_1,
         PHQ9_LF_2) %>% 
  corrr::correlate()
