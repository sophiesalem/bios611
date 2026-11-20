library(tidyverse)
library(tidylog)
library(haven)

edu_data <- read_sas("source_data/eada_data/eada_2025.sas7bdat")

keep_sports <- c("Bskball", "Soccer", "Golf", "Tennis",
                 "Lacrsse", "Vollball", "Trckcomb", "SwimDivng")

core_pat <- "^(PARTIC|OPEXPPERPART|OPEXPPERTEAM|REV|EXP|HDCOACH|ASCOACH)_(MEN|WOMEN)_(.+)$"

eada_core <- edu_data %>%
  rename_with(~ str_replace(.x, "^MEN_TOTAL_HEADCOACH_", "HDCOACH_MEN_"),
              starts_with("MEN_TOTAL_HEADCOACH_")) %>%
  rename_with(~ str_replace(.x, "^WOMEN_TOTAL_HDCOACH_", "HDCOACH_WOMEN_"),
              starts_with("WOMEN_TOTAL_HDCOACH_")) %>%
  rename_with(~ str_replace(.x, "^MEN_TOTAL_ASSTCOACH_", "ASCOACH_MEN_"),
              starts_with("MEN_TOTAL_ASSTCOACH_")) %>% 
  rename_with(~ str_replace(.x, "^WOMEN_TOTAL_ASTCOACH_",  "ASCOACH_WOMEN_"),
            starts_with("WOMEN_TOTAL_ASTCOACH_"))

eada_long <- eada_core %>%
  select(unitid, institution_name, state_cd, sector_name, classification_name,
         ClassificationCode, EFMaleCount, EFFemaleCount, matches(core_pat)) %>%
  mutate(across(matches(core_pat), ~ readr::parse_number(as.character(.x)))) %>%
  pivot_longer(matches(core_pat),
               names_to      = c(".value", "gender", "sport"),
               names_pattern = core_pat) %>%
  filter(sport %in% keep_sports) %>% 
  filter(grepl("^NCAA Division I", classification_name)) %>% 
  filter(!sector_name %in% c("Sector Unknown", "Public, 2-year","Private for-profit, 4-year or above")) %>% 
  mutate(region = case_when(
    state_cd %in% c("ME", "NH", "VT", "MA", "RI", "CT",
                    "NY", "NJ", "PA") ~ "Northeast",
    
    state_cd %in% c("OH", "IN", "IL", "MI", "WI",
                    "IA", "KS", "MN", "MO", "NE", "ND", "SD") ~ "Midwest",
    
    state_cd %in% c("DE", "FL", "GA", "MD", "NC", "SC", "VA", "DC",
                    "WV", "AL", "KY", "MS", "TN",
                    "AR", "LA", "OK", "TX") ~ "South",
    
    state_cd %in% c("AZ", "CO", "ID", "MT", "NV", "NM", "UT", "WY",
                    "AK", "CA", "HI", "OR", "WA") ~ "West",
    TRUE ~ NA_character_))

sport_names <- c(Bskball = "Basketball", Vollball = "Volleyball",
                 Trckcomb = "Track/Field/Cross Country",
                 Lacrsse = "Lacrosse", SwimDivng = "Swimming/Diving")

eada_long <- eada_long %>%
  mutate(sport = coalesce(unname(sport_names[sport]), sport))

eada_gap <- eada_long %>%
  filter(PARTIC > 0, OPEXPPERPART > 0) %>%
  select(unitid, state_cd, region, sector_name, ClassificationCode,
         EFMaleCount, EFFemaleCount, sport, gender, OPEXPPERPART) %>%
  pivot_wider(names_from = gender, values_from = OPEXPPERPART) %>%
  filter(!is.na(MEN), !is.na(WOMEN)) %>%
  mutate(gap      = log(WOMEN / MEN),
         size_z   = as.numeric(scale(log(EFMaleCount + EFFemaleCount))),
         sport    = fct_infreq(factor(sport)),
         sector   = factor(sector_name),
         ClassificationCode = fct_infreq(factor(ClassificationCode)),
         region   = fct_infreq(factor(region))) %>%
  drop_na(gap, sport, sector, ClassificationCode, region, size_z) 

predictors <- c("sport", "ClassificationCode", "region", "state_cd", "sector", "size_z")

gap_bin <- eada_gap %>%
  filter(gap != 0) %>%                                   
  mutate(women_higher = as.integer(gap > 0),            
         state_cd = factor(state_cd)) %>%
  select(unitid, women_higher, all_of(predictors)) %>%
  drop_na()


saveRDS(eada_long, "derived_data/d01_eada_long.rds")
saveRDS(eada_gap, "derived_data/d01_eada_gap.rds")
saveRDS(gap_bin, "derived_data/d01_eada_bin.rds")

