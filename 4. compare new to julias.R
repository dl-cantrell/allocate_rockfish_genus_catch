#read in new estimates to compare to julias for black, copper and canary rockfish as a QC step
rm(list = ls())

library(dplyr)
library(tidyr)
library(ggplot2)
library(readxl)

mine <- read.csv("C:\\Users\\dcantrellholcomb\\OneDrive - California Department of Fish and Wildlife\\Desktop\\github repos\\stock assessment 2027\\new_pipeline\\results\\final\\DCgenus_allocate_wide.csv")

julia <- read.csv("C:\\Users\\dcantrellholcomb\\OneDrive - California Department of Fish and Wildlife\\Desktop\\github repos\\stock assessment 2027\\new_pipeline\\InputData\\files_to_check_my_work\\genus_allocate_20230602.csv")

#pc 2020------------------------------------------------------------------------------------------------------------------------------------------------------
mine_pc20 <- mine %>%
  filter(mode == "pc" & year == 2020) %>%
  select(mode, year, source, district, num_fish_BLACK_ROCKFISH, kg_fish_BLACK_ROCKFISH, num_fish_CANARY_ROCKFISH, kg_fish_CANARY_ROCKFISH,
         num_fish_COPPER_ROCKFISH, kg_fish_COPPER_ROCKFISH) %>%
  rename(copper_num = num_fish_COPPER_ROCKFISH, black_num = num_fish_BLACK_ROCKFISH,
         canary_num = num_fish_CANARY_ROCKFISH, copper_kg = kg_fish_COPPER_ROCKFISH,
         black_kg = kg_fish_BLACK_ROCKFISH, canary_kg = kg_fish_CANARY_ROCKFISH,
         orig_allocated = source) %>%
  mutate(across(everything(), ~ replace_na(.x, 0))) %>%
  mutate(across(where(is.numeric), ~ round(.x, 2) ))

julia_pc20 <- julia %>%
  filter(mode == "pc" & year == 2020) %>%
  mutate(across(where(is.numeric), ~ round(.x, 2) ) )

different <- anti_join(julia_pc20, mine_pc20)


#pc 2021------------------------------------------------------------------------------------------------------------------------------------------------------
mine_pc21 <- mine %>%
  filter(mode == "pc" & year == 2021) %>%
  select(mode, year, source, district, num_fish_BLACK_ROCKFISH, kg_fish_BLACK_ROCKFISH, num_fish_CANARY_ROCKFISH, kg_fish_CANARY_ROCKFISH,
         num_fish_COPPER_ROCKFISH, kg_fish_COPPER_ROCKFISH) %>%
  rename(copper_num = num_fish_COPPER_ROCKFISH, black_num = num_fish_BLACK_ROCKFISH,
         canary_num = num_fish_CANARY_ROCKFISH, copper_kg = kg_fish_COPPER_ROCKFISH,
         black_kg = kg_fish_BLACK_ROCKFISH, canary_kg = kg_fish_CANARY_ROCKFISH,
         orig_allocated = source) %>%
  mutate(across(everything(), ~ replace_na(.x, 0))) %>%
  mutate(across(where(is.numeric), ~ round(.x, 2) ))

julia_pc21 <- julia %>%
  filter(mode == "pc" & year == 2021) %>%
  mutate(across(where(is.numeric), ~ round(.x, 2) ) )

different <- anti_join(julia_pc21, mine_pc21)


#pr 2020------------------------------------------------------------------------------------------------------------------------------------------------------
#for PR mode only - this is different bc of the filtering out 0 weight values issue described in script 2b, lines 57 - 62
mine_pr20 <- mine %>%
  filter(mode == "pr" & year == 2020) %>%
  select(mode, year, source, district, num_fish_BLACK_ROCKFISH, kg_fish_BLACK_ROCKFISH, num_fish_CANARY_ROCKFISH, kg_fish_CANARY_ROCKFISH,
         num_fish_COPPER_ROCKFISH, kg_fish_COPPER_ROCKFISH) %>%
  rename(copper_num = num_fish_COPPER_ROCKFISH, black_num = num_fish_BLACK_ROCKFISH,
         canary_num = num_fish_CANARY_ROCKFISH, copper_kg = kg_fish_COPPER_ROCKFISH,
         black_kg = kg_fish_BLACK_ROCKFISH, canary_kg = kg_fish_CANARY_ROCKFISH,
         orig_allocated = source) %>%
  mutate(across(everything(), ~ replace_na(.x, 0))) %>%
  mutate(across(where(is.numeric), ~ round(.x, 2) ))

julia_pr20 <- julia %>%
  filter(mode == "pr" & year == 2020) %>%
  mutate(across(where(is.numeric), ~ round(.x, 2) ) )

different <- anti_join(julia_pr20, mine_pr20)


#slight differences for pr 2020 due to rounding. Julia rounded to 3 points for her calculations (for PR only) and I did not
#I checked this manually





