

# UN voting alignment with USA and leader ideology
# Latin America 19 countries
# Years: 2000-2020


# Step 0: Install and load packages


packages <- c(
  "tidyverse",
  "lubridate",
  "stringr",
  "fixest",
  "modelsummary"
)

installed <- rownames(installed.packages())

for (p in packages) {
  if (!(p %in% installed)) {
    install.packages(p)
  }
}

library(tidyverse)
library(lubridate)
library(stringr)
library(fixest)
library(modelsummary)


# Step 1: Load data


ideology <- read_csv("latam19_leader_ideologies_2000_2020.csv")
votes <- read_csv("2026_02_06_ga_voting.csv")


# Step 2: Define Latin America 19


latam19 <- c(
  "ARGENTINA",
  "BOLIVIA",
  "BRAZIL",
  "CHILE",
  "COLOMBIA",
  "COSTA RICA",
  "CUBA",
  "DOMINICAN REPUBLIC",
  "ECUADOR",
  "EL SALVADOR",
  "GUATEMALA",
  "HONDURAS",
  "MEXICO",
  "NICARAGUA",
  "PANAMA",
  "PARAGUAY",
  "PERU",
  "URUGUAY",
  "VENEZUELA"
)


# Step 3: Clean ideology data

ideology_clean <- ideology %>%
  mutate(
    country_upper = str_to_upper(country_name),
    year = as.integer(year)
  ) %>%
  filter(
    country_upper %in% latam19,
    year >= 2000,
    year <= 2020
  ) %>%
  select(
    country_name,
    country_upper,
    year,
    leader,
    leader_position,
    leader_ideology,
    leader_ideology_num_full,
    leader_ideology_num_redux,
    leader_right,
    leader_left,
    leader_center,
    leader_noideo,
    leader_noinfo,
    leader_ideomiss,
    leader_party,
    leader_party_abbr,
    leader_party_eng,
    democracy,
    region
  )

# Check ideology coverage
ideology_clean %>%
  distinct(country_name) %>%
  arrange(country_name)

ideology_clean %>%
  count(leader_ideology)


# Step 4: Clean UN voting data

votes_clean <- votes %>%
  mutate(
    country_upper = str_to_upper(ms_name),
    country_upper = case_when(
      country_upper == "BOLIVIA (PLURINATIONAL STATE OF)" ~ "BOLIVIA",
      country_upper == "VENEZUELA (BOLIVARIAN REPUBLIC OF)" ~ "VENEZUELA",
      TRUE ~ country_upper
    ),
    date = as.Date(date),
    year = year(date)
  ) %>%
  filter(
    year >= 2000,
    year <= 2020
  )


# Step 5: Pull out USA votes

usa_votes <- votes_clean %>%
  filter(country_upper == "UNITED STATES") %>%
  select(
    undl_id,
    resolution,
    date,
    year,
    usa_vote = ms_vote
  )


# Step 6: Pull out LatAm 19 votes and merge with USA votes

country_votes <- votes_clean %>%
  filter(country_upper %in% latam19) %>%
  select(
    undl_id,
    resolution,
    date,
    year,
    country_upper,
    country_vote = ms_vote,
    session,
    title,
    agenda_title,
    subjects,
    undl_link
  )

alignment_data <- country_votes %>%
  inner_join(
    usa_votes,
    by = c("undl_id", "resolution", "date", "year")
  )


# Step 7: Create USA alignment variables

# Vote coding:
# Y = Yes
# N = No
# A = Abstain
# X = Non-voting / absent


alignment_data <- alignment_data %>%
  filter(
    country_vote %in% c("Y", "N", "A"),
    usa_vote %in% c("Y", "N", "A")
  ) %>%
  mutate(
    align_usa = if_else(country_vote == usa_vote, 1, 0),
    both_yes = if_else(country_vote == "Y" & usa_vote == "Y", 1, 0),
    both_no = if_else(country_vote == "N" & usa_vote == "N", 1, 0),
    both_abstain = if_else(country_vote == "A" & usa_vote == "A", 1, 0)
  )


# Step 8: Merge ideology with UN vote alignment, excluding centrists and
# no-information leaders

panel_data <- alignment_data %>%
  left_join(
    ideology_clean,
    by = c("country_upper", "year")
  ) %>%
  filter(
    leader_ideology %in% c("leftist", "rightist")
  ) %>%
  mutate(
    country_name = str_to_title(country_upper),
    leader_right = as.integer(leader_right),
    leader_left = as.integer(leader_left),
    leader_ideology_factor = factor(
      leader_ideology,
      levels = c("leftist", "rightist")
    )
  )


# Step 9: Run Diagnostics

# Countries included in final panel
panel_data %>%
  distinct(country_name) %>%
  arrange(country_name)

# Country-years included in final panel
panel_data %>%
  distinct(country_name, year, leader, leader_ideology, leader_right) %>%
  arrange(country_name, year)

# Number of observations by ideology
panel_data %>%
  count(leader_ideology, leader_right)

# Alignment by ideology
panel_data %>%
  group_by(leader_ideology, leader_right) %>%
  summarise(
    n_votes = n(),
    mean_alignment = mean(align_usa, na.rm = TRUE),
    .groups = "drop"
  )

# Alignment by country and ideology
panel_data %>%
  group_by(country_name, leader_ideology, leader_right) %>%
  summarise(
    n_votes = n(),
    mean_alignment = mean(align_usa, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(country_name, leader_ideology)


# Step 10: Save merged left-right dataset


write_csv(
  panel_data,
  "latam19_un_usa_alignment_left_right_only_2000_2020.csv"
)


# Step 11: Run main panel models


# Model 1:
# Country and year fixed effects.


m1 <- feols(
  align_usa ~ leader_right | country_name + year,
  data = panel_data,
  cluster = ~ country_name
)

# Model 2:
# Country, year, and resolution fixed effects.
# Preferred model 

m2 <- feols(
  align_usa ~ leader_right | country_name + year + undl_id,
  data = panel_data,
  cluster = ~ country_name
)



# Display main results
etable(m1, m2)

modelsummary(
  list(
    "LPM: Country + Year FE" = m1,
    "LPM: Country + Year + Resolution FE" = m2,
  ),
  stars = TRUE,
  statistic = "std.error"
)


# Step 12: ISSUE-AREA ANALYSIS: Create issue categories

panel_data_issue <- panel_data %>%
  mutate(
    subjects_lc = str_to_lower(subjects),
    
    issue_category = case_when(
      
      str_detect(subjects_lc,
                 "disarmament|arms control|arms reduction|arms race|weapons|
                  conventional weapons|nuclear|nuclear weapon|nuclear disarmament|
                  nuclear non-proliferation|proliferation|wmd|weapons of mass destruction|
                  ballistic missiles|missiles|landmines|cluster munitions|
                  chemical weapons|biological|fissionable materials|uranium|
                  depleted uranium|arms transfers|military expenditures|
                  stockpile management|verification|treaty compliance|
                  outer space|militarization|autonomous weapons|
                  confidence-building|military security|international security|
                  iaea|nuclear safeguards|weapons tests") ~ "security",
      
      str_detect(subjects_lc,
                 "development|sustainable development|industrial development|
                  economic development|globalization|interdependence|trade|
                  commodities|finance|development finance|debt|external debt|
                  poverty|rural poverty|food security|investment|
                  investment promotion|taxation|financial inclusion|
                  financial flows|economic cooperation|aid|
                  development cooperation|education development|
                  science & technology|digital|it development|
                  social development|2030 agenda|agenda 21") ~ "economy_development",
      
      str_detect(subjects_lc,
                 "climate|environment|environmental protection|sustainable energy|
                  energy transition|biodiversity|marine ecosystems|oceans|
                  coastal zones|desertification|storms|disasters|nature|
                  ecological sustainability|biological diversity|
                  ecosystem|pollution|environmental risk|
                  nuclear accidents") ~ "climate_energy",
      
      str_detect(subjects_lc,
                 "human rights|humanitarian|torture|discrimination|racial discrimination|
                  minority rights|women|children|migrant|refugee|displaced|
                  indigenous|disability|right to development|right to food|
                  right to water|right of assembly|civil|political rights|
                  economic rights|social rights|human rights institutions|
                  human rights reports|unhcr|humanitarian assistance|
                  summary executions|capital punishment|religious intolerance|
                  humanitarian consequences") ~ "human_rights",
      
      str_detect(subjects_lc,
                 "decolonization|non-self-governing|occupied territories|
                  territorial disputes|sovereignty disputes|self-determination|
                  colonialism|territorial questions|dependent territories|
                  icj|territorial opinions|overseas territories") ~ "decolonization",
      
      str_detect(subjects_lc,
                 "ukraine|middle east|palestine|gaza|israel|syria|
                  afghanistan|dprk|north korea|iran|cuba|
                  mediterranean|regional conflict|instability|
                  political conditions|settlement policy|sanctions|
                  armed conflict") ~ "regional_crises",
      
      str_detect(subjects_lc,
                 "terrorism|counter-terrorism|cybercrime|organized crime|
                  narcotic|illicit trafficking|trafficking|
                  corruption|mercenaries|criminal prevention|
                  radioactive materials") ~ "crime",
      
      TRUE ~ "other"
    ),
    
    issue_category = factor(issue_category),
    issue_category = relevel(issue_category, ref = "human_rights")
  ) %>%
  select(-subjects_lc)


# Step 14: Run issue-area diagnostics

issue_counts <- panel_data_issue %>%
  count(issue_category, sort = TRUE)

print(issue_counts)

issue_ideology_counts <- panel_data_issue %>%
  count(issue_category, leader_ideology, leader_right) %>%
  arrange(issue_category, leader_ideology)

print(issue_ideology_counts, n = Inf)

issue_alignment_summary <- panel_data_issue %>%
  group_by(issue_category, leader_ideology, leader_right) %>%
  summarise(
    n_votes = n(),
    mean_alignment = mean(align_usa, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(issue_category, leader_ideology)

print(issue_alignment_summary, n = Inf)


# Step 15: Run main issue-area model


m_issue_main <- feols(
  align_usa ~ i(issue_category, leader_right) | country_name + year + undl_id,
  data = panel_data_issue,
  cluster = ~ country_name
)

etable(m_issue_main)


# Step 16: Run separate models by issue category

issue_models <- panel_data_issue %>%
  split(.$issue_category) %>%
  map(~ feols(
    align_usa ~ leader_right | country_name + year + undl_id,
    data = .x,
    cluster = ~ country_name
  ))

etable(issue_models)


# Step 17: Run interaction model using human rights as reference category


m_issue_interaction <- feols(
  align_usa ~ leader_right * issue_category | country_name + year + undl_id,
  data = panel_data_issue,
  cluster = ~ country_name
)

etable(m_issue_interaction)


# Step 18: Save issue-area dataset and results 

write_csv(
  panel_data_issue,
  "latam19_un_usa_alignment_left_right_only_2000_2020_by_issue.csv"
)

modelsummary(
  list(
    "Main model: Right vs Left" = m2,
    "Rightist effect by issue" = m_issue_main,
    "Issue interaction model" = m_issue_interaction
  ),
  stars = TRUE,
  statistic = "std.error",
  output = "left_right_issue_area_models.html"
)
