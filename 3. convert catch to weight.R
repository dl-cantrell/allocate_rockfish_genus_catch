
#Julia script converted total mortality in fish -> kg, which includes released dead. Ideally, different average weights should
#be used for released dead otherwise the kept weights would likely overestimate total mortality, bc released dead tend to be quite a bit smaller
#total mortality includes released dead -> potential big problem
rm(list = ls())

library(dplyr)
library(tidyr)
library(ggplot2)
library(readxl)

options(scipen = 999)

#read in RecFIN data ----------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------
allrock <- read.csv("C:\\Users\\dcantrellholcomb\\OneDrive - California Department of Fish and Wildlife\\Desktop\\github repos\\stock assessment 2027\\new_pipeline\\InputData\\RecFIN_rockfish_catch_18_22.csv") # Queried rockfish species, all modes and California areas.  

allrock <- allrock %>%
  mutate(districtnum = case_when(
    RECFIN_PORT_NAME == "WINE (MENDOCINO COUNTY AND SHELTER COVE AREA IN HUMBOLDT COUNTY)" ~ 5,
    RECFIN_PORT_NAME =="CHANNEL (VENTURA AND SANTA BARBARA COUNTIES)" ~ 2,
    RECFIN_PORT_NAME == "CENTRAL (SAN LUIS OBISPO, MONTEREY AND SANTA CRUZ COUNTIES)" ~ 3,
    RECFIN_PORT_NAME == "BAY AREA (SONOMA, MARIN, SOLANO, NAPA, CONTRA COSTA, ALAMEDA, SANTA CLARA, SAN MATEO, SAN FRANCISCO COUNTIES)" ~ 4,
    RECFIN_PORT_NAME == "SOUTH (SAN DIEGO, ORANGE AND LOS ANGELES COUNTIES)" ~ 1,
    RECFIN_PORT_NAME == "REDWOOD (HUMBOLDT COUNTY, EXCEPT SHELTER COVER AREA, AND DEL NORTE COUNTY)" ~ 6,
    .default = NA
  )) 

allrock <- allrock %>%
  mutate(SPECIES_NAME = gsub(" ", "_", SPECIES_NAME))

allrockpc <- filter(allrock, RECFIN_MODE_NAME=="PARTY/CHARTER BOATS")
allrockpr <- filter(allrock, RECFIN_MODE_NAME!="PARTY/CHARTER BOATS")
nrow(allrockpr) + nrow(allrockpc)

#read in redistributed catch data from script #1-----------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------
pcmat2020 <- read.csv("C:\\Users\\dcantrellholcomb\\OneDrive - California Department of Fish and Wildlife\\Desktop\\github repos\\stock assessment 2027\\new_pipeline\\results\\intermediate\\pc_keptvsdis_all_species2020.csv")
pcmat2021 <- read.csv("C:\\Users\\dcantrellholcomb\\OneDrive - California Department of Fish and Wildlife\\Desktop\\github repos\\stock assessment 2027\\new_pipeline\\results\\intermediate\\pc_keptvsdis_all_species2021.csv")
prmat2020 <- read.csv("C:\\Users\\dcantrellholcomb\\OneDrive - California Department of Fish and Wildlife\\Desktop\\github repos\\stock assessment 2027\\new_pipeline\\results\\intermediate\\pr_keptvsdis_all_species2020.csv")

#read in average weight data from scripts #2a and 2b ----------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------
pc_ave_wg_all <- read.csv("C:\\Users\\dcantrellholcomb\\OneDrive - California Department of Fish and Wildlife\\Desktop\\github repos\\stock assessment 2027\\new_pipeline\\results\\intermediate\\pc_ave_wg_kept_and_disc.csv")
pc_ave_wg_all <- pc_ave_wg_all[, -1]

pr_ave_wg_all <- read.csv("C:\\Users\\dcantrellholcomb\\OneDrive - California Department of Fish and Wildlife\\Desktop\\github repos\\stock assessment 2027\\new_pipeline\\results\\intermediate\\pr_ave_wg_kept_and_disc.csv")
pr_ave_wg_all <- pr_ave_wg_all[, -1]


#-----------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------
#i need the crfs codes so I can combine the average weight data frame with the reallocated dataframes for the final calculations
crfs_code <- read_excel("C:\\Users\\dcantrellholcomb\\OneDrive - California Department of Fish and Wildlife\\Desktop\\github repos\\stock assessment 2027\\new_pipeline\\InputData\\SpeciesLookup2026.xlsx")

crfs_code2 <- crfs_code %>%
  select(SpeciesAbbrv, CommonName) %>%
  rename(species = SpeciesAbbrv)%>%
  mutate(
    CommonName = gsub(" ", "_", toupper(CommonName))
  )

pc_ave_wg_all <- left_join(pc_ave_wg_all, crfs_code2, by = "species")

pr_ave_wg_all <- left_join(pr_ave_wg_all, crfs_code2, by = "species")

#join the ave_wg_all to the allocated catch dataframes------------------------------------------------------------------------------------------------------------------------------------------------------------------
pcmat2020_long <- pcmat2020 %>%
  pivot_longer(cols = 2:115, names_to = "CommonName") %>%
mutate(
  source = sub(" [0-9]+$", "", X),        # take text before the final number
  district = as.numeric(sub("^.* ", "", X)),
  wgt_type = case_when(
    grepl("dead", CommonName, ignore.case = TRUE) ~ "discarded_dead",
    grepl("kept", CommonName, ignore.case = TRUE) ~ "kept",
    TRUE ~ NA_character_ ),
  CommonName = sub("(_kept|_rel_dead)$", "", CommonName) #drops the kept or rel_dead part of the CommonName column
)  %>%
filter(source == "allocated")


pcmat2021_long <- pcmat2021 %>%
  pivot_longer(cols = 2:115, names_to = "CommonName") %>%
  mutate(
    source = sub(" [0-9]+$", "", X),        # take text before the final number
    district = as.numeric(sub("^.* ", "", X)),
    wgt_type = case_when(
                grepl("dead", CommonName, ignore.case = TRUE) ~ "discarded_dead",
                grepl("kept", CommonName, ignore.case = TRUE) ~ "kept",
                TRUE ~ NA_character_),
    CommonName = sub("(_kept|_rel_dead)$", "", CommonName) #drops the kept or rel_dead part of the CommonName column
    ) %>%
  filter(source == "allocated")

prmat2020_long <- prmat2020 %>%
  pivot_longer(cols = 2:115, names_to = "CommonName") %>%
  mutate(
    source = sub(" [0-9]+$", "", X),        # take text before the final number
    district = as.numeric(sub("^.* ", "", X)),
    wgt_type = case_when(
      grepl("dead", CommonName, ignore.case = TRUE) ~ "discarded_dead",
      grepl("kept", CommonName, ignore.case = TRUE) ~ "kept",
      TRUE ~ NA_character_),
    CommonName = sub("(_kept|_rel_dead)$", "", CommonName) #drops the kept or rel_dead part of the CommonName column
    ) %>%
  filter(source == "allocated")



#join average weights and then fill in discarded dead weights with kept if discarded dead is na, and vice versa---------------------------------------------------
pcmat2020_long <- pcmat2020_long %>%
  left_join(pc_ave_wg_all,
            by = c("district", "CommonName", "wgt_type")) %>%
  left_join(
    pc_ave_wg_all %>%
      filter(wgt_type == "kept") %>%
      select(district, CommonName, kept_wt = mean_wt),
    by = c("district", "CommonName")
  ) %>%
  left_join(
    pc_ave_wg_all %>%
      filter(wgt_type == "discarded_dead") %>%
      select(district, CommonName, dead_wt = mean_wt),
    by = c("district", "CommonName")
  ) %>%
  mutate(
    mean_wt = case_when(
      wgt_type == "kept" ~ coalesce(mean_wt, dead_wt),
      wgt_type == "discarded_dead" ~ coalesce(mean_wt, kept_wt),
      TRUE ~ mean_wt
    )
  ) %>%
  select(-kept_wt, -dead_wt)



pcmat2021_long <- pcmat2021_long %>%
  left_join(pc_ave_wg_all,
            by = c("district", "CommonName", "wgt_type")) %>%
  left_join(
    pc_ave_wg_all %>%
      filter(wgt_type == "kept") %>%
      select(district, CommonName, kept_wt = mean_wt),
    by = c("district", "CommonName")
  ) %>%
  left_join(
    pc_ave_wg_all %>%
      filter(wgt_type == "discarded_dead") %>%
      select(district, CommonName, dead_wt = mean_wt),
    by = c("district", "CommonName")
  ) %>%
  mutate(
    mean_wt = case_when(
      wgt_type == "kept" ~ coalesce(mean_wt, dead_wt),
      wgt_type == "discarded_dead" ~ coalesce(mean_wt, kept_wt),
      TRUE ~ mean_wt
    )
  ) %>%
  select(-kept_wt, -dead_wt)



prmat2020_long <- prmat2020_long %>%
  left_join(pc_ave_wg_all,
            by = c("district", "CommonName", "wgt_type")) %>%
  left_join(
    pr_ave_wg_all %>%
      filter(wgt_type == "kept") %>%
      select(district, CommonName, kept_wt = mean_wt),
    by = c("district", "CommonName")
  ) %>%
  left_join(
    pr_ave_wg_all %>%
      filter(wgt_type == "discarded_dead") %>%
      select(district, CommonName, dead_wt = mean_wt),
    by = c("district", "CommonName")
  ) %>%
  mutate(
    mean_wt = case_when(
      wgt_type == "kept" ~ coalesce(mean_wt, dead_wt),
      wgt_type == "discarded_dead" ~ coalesce(mean_wt, kept_wt),
      TRUE ~ mean_wt
    )
  ) %>%
  select(-kept_wt, -dead_wt)



#fish -> kg conversion for allocated data ----------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------
#so all this is doing is taking our results we have in pcmat2020/pcmat2021/prmat2020
#and then multiplying them by the average weight we calculated for the associated mode/year in scripts 2a or 2b
#note this only works for the allocated fish values
#for the original values, to go from fish -> weight we need SUM OF TOTAL_MORTALITY_KG FROM RecFIN data

#pc 2020 
pcmat2020_long <- pcmat2020_long %>%
  rename(num_fish = value) %>%
  mutate(kg_fish = num_fish * mean_wt)

#pc 2021
pcmat2021_long <- pcmat2021_long %>%
  rename(num_fish = value) %>%
  mutate(kg_fish = num_fish * mean_wt)

#pr 2020 
prmat2020_long <- prmat2020_long %>%
  rename(num_fish = value) %>%
  mutate(kg_fish = num_fish * mean_wt)


#total mortaliy in kg for original data before allocation -------------------------------------------------------------------------------------------------------------------------------------------------------------------
#pc 2020#########
pc20 <- filter(allrockpc, RECFIN_YEAR==2020)
#should already only have these species from earlier scripts but just double checking it
pc20 <- filter(pc20, SPECIES_NAME %in% crfs_code2$CommonName)
                 
pc20_district_kg <- pc20 %>% 
  group_by(SPECIES_NAME, DISTRICT_NAME, districtnum) %>% 
  summarize(sumcatchkg=sum(TOTAL_MORTALITY_KG),
            num_fish = sum(TOTAL_MORTALITY_NUM)) %>%
  ungroup()

#shouldn't be any NAs, but just as a QC step
pc20_district_kg[is.na(pc20_district_kg)] <- 0

pc20_district_kg$source <- "original"
pc20_district_kg$year <- 2020
pc20_district_kg$mode <- "pc"


#pc 2021#############
pc21 <- filter(allrockpc, RECFIN_YEAR==2021)
#should already only have these species from earlier scripts but just double checking it
pc21 <- filter(pc21, SPECIES_NAME %in% crfs_code2$CommonName)

pc21_district_kg <- pc21 %>% 
  group_by(SPECIES_NAME, DISTRICT_NAME, districtnum) %>% 
  summarize(sumcatchkg=sum(TOTAL_MORTALITY_KG),
            num_fish = sum(TOTAL_MORTALITY_NUM)) %>%
  ungroup()

#shouldn't be any NAs, but just as a QC step
pc21_district_kg[is.na(pc21_district_kg)] <- 0

pc21_district_kg$source <- "original"
pc21_district_kg$year <- 2021
pc21_district_kg$mode <- "pc"


#pr 2020#########
pr20 <- filter(allrockpr, RECFIN_YEAR==2020)
#should already only have these species from earlier scripts but just double checking it
pr20 <- filter(pr20, SPECIES_NAME %in% crfs_code2$CommonName)

pr20_district_kg <- pr20 %>% 
  group_by(SPECIES_NAME, DISTRICT_NAME, districtnum) %>% 
  summarize(sumcatchkg=sum(TOTAL_MORTALITY_KG),
            num_fish = sum(TOTAL_MORTALITY_NUM)) %>%
  ungroup()

#shouldn't be any NAs, but just as a QC step
pr20_district_kg[is.na(pr20_district_kg)] <- 0

pr20_district_kg$source <- "original"
pr20_district_kg$year <- 2020
pr20_district_kg$mode <- "pr"

#ok I checked pc2020, pc2021, and pr2020 against Julias calculations as a sanity check for black, copper, and canary rockfish and everything matches!

#add modes and years to the allocated dataframe ----------------------------------------------------------------------------------------------------
# Combine all 3 tables
pcmat2020_long$year <- 2020
pcmat2021_long$year <- 2021
prmat2020_long$year <- 2020
pcmat2020_long$mode <- "pc"
pcmat2021_long$mode <- "pc"
prmat2020_long$mode <- "pr"

#now I need to join everything together and write it to a csv-------------------------------------------------------------------------------------------------------
original_all <- rbind(pr20_district_kg, pc20_district_kg, pc21_district_kg) %>%
  ungroup() %>%
  mutate(across(where(is.numeric), ~ round(.x, 2) ))

allocated_all <- rbind(prmat2020_long, pcmat2020_long, pcmat2021_long) %>%
  mutate(across(where(is.numeric), ~ round(.x, 2) ))


#now I need to summarize the kg of fish by combining released dead and kept
allocated <- allocated_all %>%
  group_by(mode, year, district, source, CommonName) %>%
  summarize(num_fish = sum(num_fish, na.rm = T),
            kg_fish = sum(kg_fish, na.rm = T))


#now we need to combine original_all with allocated_all. The columns don't match so need to do a little data manipulation. 
#mode, year, district, source, species, ALPHA5, num_fish, kg_fish
original <- original_all %>%
  select(mode, year, districtnum, source, SPECIES_NAME, num_fish, sumcatchkg) %>%
  rename(district = districtnum,
         CommonName = SPECIES_NAME,
         kg_fish = sumcatchkg)

final_df <- rbind(allocated, original) %>%
  mutate(across(where(is.numeric), ~ replace_na(.x, 0)))


df_wide <- final_df %>%
  pivot_wider(
    id_cols = c(mode, year, district, source),
    names_from = CommonName,
    values_from = c(num_fish, kg_fish)
  )%>%
  mutate(across(where(is.numeric), ~ replace_na(.x, 0)))

dups <- final_df %>%
  group_by(mode, year, district, source, CommonName) %>%
  summarize (n = n()) %>%
  filter(n >1 )

dups

#save both long and wide formats (wide is to make it easier to compare against Julia's estimates)
write.csv(final_df, "C:\\Users\\dcantrellholcomb\\OneDrive - California Department of Fish and Wildlife\\Desktop\\github repos\\stock assessment 2027\\new_pipeline\\results\\final\\DCgenus_allocate_long.csv")
write.csv(df_wide, "C:\\Users\\dcantrellholcomb\\OneDrive - California Department of Fish and Wildlife\\Desktop\\github repos\\stock assessment 2027\\new_pipeline\\results\\final\\DCgenus_allocate_wide.csv" )

#now compare final black, copper and canary rockfish to julias results  to QC things. 

#end of code-------------------------------------------------------------------------------------------------------------------------



















#function to join average weights to the allocated in num of fish data frames, and then if there is no value 
#for mean weight for discarded dead, take the value for kept observed
fill_dead_weights <- function(df, wt_df) {
  
  df %>%
    left_join(wt_df,
              by = c("district", "CommonName", "wgt_type")) %>%
    
    # grab kept weights for each species/district
    left_join(
      wt_df %>%
        filter(wgt_type == "kept") %>%
        select(district, CommonName, kept_mean_wt = mean_wt),
      by = c("district", "CommonName")
    ) %>%
    
    mutate(
      mean_wt = case_when(
        wgt_type == "discarded_dead" & is.na(mean_wt) ~ kept_mean_wt,
        TRUE ~ mean_wt
      )
    ) %>%
    
    select(-kept_mean_wt)
}






pcmat2020_long <- fill_dead_weights(pcmat2020_long, pc_ave_wg_all)

pcmat2021_long <- fill_dead_weights(pcmat2021_long, pc_ave_wg_all)

prmat2020_long <- fill_dead_weights(prmat2020_long, pr_ave_wg_all)

#now its in long format and has the species name and ALPHA5 code












