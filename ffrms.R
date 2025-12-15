# Load Libraries
library(tidyverse)
library(tm)
library(lubridate)

pa_test_data <- read_xlsx('pa_test_data.xlsx')

# Clean dataframe
pa_test_data <- pa_test_data %>%
  filter(!is.na(project_amount)) %>%
  mutate(scope_of_work = scope_of_work %>%
           tolower() %>%
           stripWhitespace() %>%
           removePunctuation())
 
 # Add declaration year column
pa_test_data <- pa_test_data %>%
  mutate(declaration_year = year(declaration_date))

# Critical action keywords
ca_keywords <- c('fire station', 'fire department', 'hospital', 'medical center', 'police', 'sheriff', 'jail', 'prison', 
              'hazardous material', 'emergency medical', 'dispatch', 'emergency operations', 'rescue', 'power plant', 
              'sewage', 'water treatment', 'nuclear', 'correctional', 'nursing home', 'ambulance') 

critical_actions <- pa_test_data |>
  filter(str_detect(scope_of_work, str_c(ca_keywords, collapse = '|')))

# New construction/substantial damage keywords
nc_keywords <- c('substanital damage', 'significant damage', 'substantial improvement', 'significant improvement',
                 'new construction', 'new building', 'building replace', 'replacement of building', 'floodproof',
                 'flood proof', 'elevate', 'new structure', 'structure replacement', 'reconstruct', 'relocate', 'relocation',
                 '50%', '50 percent', 'fifty percent', '50-percent', 'severe damage', 'total loss')

new_construction <- pa_test_data %>%
  filter(str_detect(scope_of_work, str_c(nc_keywords, collapse = '|')))

# Find total critical actions by year
ca_by_year <- critical_actions %>%
  group_by(declaration_year) %>%
  summarize(count = n())

# Find total new construction by year
nc_by_year <- new_construction %>%
  group_by(declaration_year) %>%
  summarize(count = n())

# Estimate percentages of critical actions and new construction
ca_percent <- nrow(critical_actions) / nrow(pa_test_data) * 100
nc_percent <- nrow(new_construction) / nrow(pa_test_data) * 100

# Estimate average project amount for new construction
nc_average <- new_construction %>%
  summarize(mean(project_amount))

pa_average <- pa_test_data %>%
  summarize(mean(project_amount))

# Create new dataframe excluding new construction projects

rest_of_pa <- pa_test_data %>%
  anti_join(new_construction, by = 'id')

# Test whether new construction costs are different than all pa projects
t_test_result <- t.test(
  new_construction$project_amount,
  rest_of_pa$project_amount, 
  alternative = "two.sided", 
  var.equal = FALSE
)

  t_test_result
  