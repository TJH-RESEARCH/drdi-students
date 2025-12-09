library(tidyverse)
library(haven)

# Import the data into the R environment
data <- 
  left_join(
    read_sav(here::here('data/data-CS_Masterfile_prepared2025.sav')),
    read_csv(here::here('data/Updated_CS_Masterfile.csv')) %>% select(id, TIME, DRDI_Dysfunction, DRDI_Recovery),
    by = c('id' = 'id', 'TIME' = 'TIME')
  )
  


# Clean the data
data <-
  data %>% 
  mutate(
    # College Year
    CollegeYear = str_to_lower(CollegeYear),
    CollegeYear =
         case_when(
           CollegeYear == "freshamn" ~ "freshman",
           CollegeYear == "freshmen" ~ "freshman",
           CollegeYear == "na" ~ NA,
           CollegeYear == "" ~ NA,
           .default = CollegeYear
       ),
    freshman = ifelse(CollegeYear == 'freshman', 1, 0),
    sophomore = ifelse(CollegeYear == 'sophomore', 1, 0),
    junior = ifelse(CollegeYear == 'junior', 1, 0),
    senior = ifelse(CollegeYear == 'senior', 1, 0),
    postgrad = ifelse(CollegeYear == 'post-grad', 1, 0),
    
    # Family income
    income_less_10k = ifelse(Income == 1, 1, 0),
    income_10k_20k = ifelse(Income == 2, 1, 0),
    income_20k_35k = ifelse(Income == 3, 1, 0),
    income_35k_50k = ifelse(Income == 4, 1, 0),
    income_50k_100k = ifelse(Income == 5, 1, 0),
    income_greater_100k = ifelse(Income == 6, 1, 0),
    
    # Gender
    male = ifelse(Gender == 1, 1, 0),
    female = ifelse(Gender == 2, 1, 0),
    nonbinary = ifelse(Gender == 3, 1, 0),
    nonbinary = ifelse(Gender == 4, 1, nonbinary),
    
    # Semester
    spring = 
         case_when(
           Semester == 'Fall 2021' ~ 0,
           Semester == 'Spring 2022' ~ 1,
           Semester == 'Fall 2022' ~ 0,
         ),
    fall = ifelse(spring == 0, 1, 0),
    
    asian = as.numeric(str_detect(Race, 'Asian')),
    black = as.numeric(str_detect(Race, 'Black')),
    hispanic = as.numeric(str_detect(Race, 'Hispanic')),
    pacific = as.numeric(str_detect(Race, 'Pacific')),
    other = as.numeric(str_detect(Race, 'Other')),
    white = as.numeric(str_detect(Race, 'White'))
  )


# Widen the longitudinal data
data_wide <-
  data %>% 
  pivot_wider(id_cols =      c(id, Participant_ID, Semester, Gender, Age, CollegeYear, PastMonthHoursofSleep, Race,Traumatic_Event,PTSD,	Employment_Status,Marital_Status,Income,SPT_hrs,TST_hrs, SE_percent,	LPS_min,	 WASO_min, SPT2_hrs, TST2_hrs, SE2_percent, LPS2_min,	 WASO2_min, DeepSleepLatency_min, DeepSleep_hrs, REMLatency_min, REM_hrs,	DeepSleepLatency2_min,	REMLatency2_min,	LightSleep_hrs,	GoodNights,	TotalNights,	DAYS,	LightSleepPercent,	DeepSleepPercent,	REMSleepPercent,	REM_Fragmentation, freshman, sophomore, junior, senior, postgrad, male, female, nonbinary, spring, fall, asian, black, hispanic, pacific, other, white, income_less_10k, income_10k_20k, income_20k_35k, income_35k_50k, income_50k_100k, income_greater_100k), 
              values_from = -c(id, Participant_ID, Semester, Gender, Age, CollegeYear, PastMonthHoursofSleep, Race,Traumatic_Event,PTSD,	Employment_Status,Marital_Status,Income,SPT_hrs,TST_hrs, SE_percent,	LPS_min,	 WASO_min, SPT2_hrs, TST2_hrs, SE2_percent, LPS2_min,	 WASO2_min, DeepSleepLatency_min, DeepSleep_hrs, REMLatency_min, REM_hrs,	DeepSleepLatency2_min,	REMLatency2_min,	LightSleep_hrs,	GoodNights,	TotalNights,	DAYS,	LightSleepPercent,	DeepSleepPercent,	REMSleepPercent,	REM_Fragmentation, freshman, sophomore, junior, senior, postgrad, male, female, nonbinary, spring, fall, asian, black, hispanic, pacific, other, white, income_less_10k, income_10k_20k, income_20k_35k, income_35k_50k, income_50k_100k, income_greater_100k), 
              names_from = TIME)


# Sample size
data %>% count(TIME)
