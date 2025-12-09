data_wide %>% 
  select(PHQ9_LF_2,
       PHQ9_LF_1, 
       DRDI_Recovery_1, 
       TAI_LF_2, 
       female, 
       spring,
       asian,
       black, 
       hispanic,
       white,
       sophomore, 
       junior,
       senior) %>% 
  skimr::skim()

data %>% skimr::skim()
  