# Create the demographic table as a .csv file for use in the manuscript

demographics <-
  bind_rows(
    
    # Semester that respondent participated in the study
    data %>% 
      filter(TIME == 1) %>% 
      count(Semester) %>% 
      rename(group = 1) %>% 
      mutate(group = as.character(group),
             category = c('Semester')),
    
    # Gender of respondent
    data %>% 
      filter(TIME == 1) %>% 
      mutate(
        Gender = 
          case_when(Gender == 1 ~ 'Male',
                    Gender == 2 ~ 'Female',
                    Gender == 3 ~ 'Non-binary',
                    Gender == 4 ~ 'Non-binary',
                    .default = NA
          )
      ) %>% 
      count(Gender) %>% 
      rename(group = 1) %>% 
      mutate(group = as.character(group),
             category = c('Gender')),
    
    # Year of college the respondent was in 
    data %>% 
      filter(TIME == 1) %>% 
      mutate(CollegeYear = factor(CollegeYear, 
                                  labels = c('freshman',
                                             'sophomore',
                                             'junior',
                                             'senior',
                                             'post-grad'),
                                  ordered = TRUE)
             ) %>% 
      count(CollegeYear) %>% 
      rename(group = 1) %>% 
      mutate(group = 
               str_to_title(as.character(group)),
             category = c('College Year')),
    
    # Racial/Ethnic categories of respondents
    data %>% 
      filter(TIME == 1) %>% 
      count(asian) %>% 
      rename(group = 1) %>% 
      filter(group == 1) %>% 
      mutate(group = c('Asian or Asian American'),
             category = c('Race/Ethnicity')),
    
    data %>% 
      filter(TIME == 1) %>% 
      count(black) %>% 
      rename(group = 1) %>% 
      filter(group == 1) %>% 
      mutate(group = c('Black or African American'),
             category = c('Race/Ethnicity')),
    
    data %>% 
      filter(TIME == 1) %>% 
      count(hispanic) %>% 
      rename(group = 1) %>%
      filter(group == 1) %>% 
      mutate(group = c('Hispanic or Latino'),
             category = c('Race/Ethnicity')),
    
    data %>% 
      filter(TIME == 1) %>% 
      count(pacific) %>% 
      rename(group = 1) %>% 
      filter(group == 1) %>% 
      mutate(group = c('Native Hawaiian or Pacific Islander'),
             category = c('Race/Ethnicity')),
    
    data %>% 
      filter(TIME == 1) %>% 
      count(white) %>% 
      rename(group = 1) %>% 
      filter(group == 1) %>% 
      mutate(group = c('White or Caucasian'),
             category = c('Race/Ethnicity')),
    
    data %>% 
      filter(TIME == 1) %>% 
      count(other) %>% 
      rename(group = 1) %>% 
      filter(group == 1) %>% 
      mutate(group = c('Other'),
             category = c('Race/Ethnicity')),
    
    # Family Income
    data %>% 
      filter(TIME == 1) %>% 
      count(Income) %>% 
      rename(group = 1) %>% 
      mutate(category = c('Family Income'), group = as.character(haven::as_factor(group))),
    
    
    # Age
    data %>% 
      summarise(n = median(Age, na.rm = TRUE)) %>% 
      mutate(
        group = c('Age'),
        category = c('Median')
      ) %>% 
      select(group, everything()),
    
    data %>% 
      summarise(n = sd(Age, na.rm = TRUE)) %>% 
      mutate(
        group = c('Age'),
        category = c('SD')
      ) %>% 
      select(group, everything())
    
  ) %>% 
  
  # Create the percentages
  group_by(category) %>% 
  mutate(perc = n / 92) %>% 
  
  # Remove the percentage calculation from median and SD of age
  ungroup() %>% 
  mutate(perc = ifelse(!is.na(group) & group == 'Age', NA, perc)) %>%
  
  # Reorder columns to have category first
  select(category, everything())


# Print Table
demographics %>% print(n = 200)

# Save Table
demographics %>% write_csv(here::here('output/demographics.csv'))


