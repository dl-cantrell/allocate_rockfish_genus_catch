# Allocation of CRFS Rockfish Genus to Rockfish Species
# Based on work by Julia Coates, May 2023
# Updated to loop through all groundfish species by Danielle Cantrell, Oct 2026
# YOU WILL NEED TO UPDATE FILE PATHWAYS THROUGHOUT ALL SCRIPTS ONCE YOU PULL THIS REPOSITORY AND TRY TO RUN IT YOURSLEF

# This script is revised from the one prepared in February 2023. The original scripts generates a table that pulls original mortality estimates for copper, black, and canary rockfish by mode and district in both numbers of fish and kg. 
#The table also shows "allocated" values by species, mode, and district.  
#These allocated values are to be ADDED to the original values to generate revised species specific mortality estimates for covid years when a high proportion of CRFS samples were in the "rockfish genus" category. 
 
rm(list = ls())
options(scipen = 999)

library(dplyr)
library(tidyr)
library(ggplot2)
library(readxl)

allrock  <- read.csv("C:\\Users\\dcantrellholcomb\\OneDrive - California Department of Fish and Wildlife\\Desktop\\github repos\\stock assessment 2027\\new_pipeline\\InputData\\RecFIN_rockfish_catch_18_22.csv") # Queried rockfish species, all modes and California areas. 

groundfish_species_list <- read_xlsx("C:\\Users\\dcantrellholcomb\\OneDrive - California Department of Fish and Wildlife\\Desktop\\github repos\\stock assessment 2027\\new_pipeline\\InputData\\Groundfish Complex Groupings_08-25-20.xlsx",
                             sheet = 1)

#filter out all of the non-rockfish species, bc they don't need to do any of this allocation stuff and shouldn't have any data in allrock anyways
groundfish_species_list <- groundfish_species_list %>%
  filter(
           `Groundfish Grouping` != "Flatfish" &
           `Groundfish Grouping` != "Skates" &
           `Groundfish Grouping` != "Sharks" &
           `Groundfish Grouping` != "Roundfish" &
           `Groundfish Grouping` != "Thornyheads" &
           `Groundfish Grouping` != "Associated Spp" &
           `Groundfish Grouping` != "Ratfish" &   #ratfish aren't rockfish and have their own grouping (there's almost no ratfish data anyways)
           `Groundfish Grouping` != "Scorpionfish" #per discussion with D1 leads, scorpionfish are almost never lumped into rf genus bc they are easy to identify and have special scorpion fish targeting trips
                 )

species_list <- toupper(groundfish_species_list$`Common Name`)

#make the names in this list match the recfin files perfectly
species_list <- dplyr::recode(
  species_list,
  "BLACK-AND-YELLOW ROCKFISH" = "BLACK AND YELLOW ROCKFISH",
  "CHILIPEPPER ROCKFISH"      = "CHILIPEPPER",
  "SILVERGREY ROCKFISH"       = "SILVERGRAY ROCKFISH" 
)

allrockpc <- filter(allrock, RECFIN_MODE_NAME=="PARTY/CHARTER BOATS")
allrockpr <- filter(allrock, RECFIN_MODE_NAME!="PARTY/CHARTER BOATS") 

#replace recfin names of districts with their corresponding CRFS district numbers
districts <- allrock %>%
  mutate(districtnum = case_when(
    RECFIN_PORT_NAME == "WINE (MENDOCINO COUNTY AND SHELTER COVE AREA IN HUMBOLDT COUNTY)" ~ 5,
    RECFIN_PORT_NAME =="CHANNEL (VENTURA AND SANTA BARBARA COUNTIES)" ~ 2,
    RECFIN_PORT_NAME == "CENTRAL (SAN LUIS OBISPO, MONTEREY AND SANTA CRUZ COUNTIES)" ~ 3,
    RECFIN_PORT_NAME == "BAY AREA (SONOMA, MARIN, SOLANO, NAPA, CONTRA COSTA, ALAMEDA, SANTA CLARA, SAN MATEO, SAN FRANCISCO COUNTIES)" ~ 4,
    RECFIN_PORT_NAME == "SOUTH (SAN DIEGO, ORANGE AND LOS ANGELES COUNTIES)" ~ 1,
    RECFIN_PORT_NAME == "REDWOOD (HUMBOLDT COUNTY, EXCEPT SHELTER COVER AREA, AND DEL NORTE COUNTY)" ~ 6,
    .default = NA
  )) %>%
  select(RECFIN_PORT_NAME, districtnum) %>%
  unique()

districts <- districts %>%
  arrange(districtnum)

#===========================================================================================================================================
#This code uses the 2018-2019 species composition within each district to redistribute excess 2020 catch reported as "ROCKFISH GENUS" 
#across rockfish species, then stores both the original and redistributed values in a district-by-species matrix for later analysis
#============================================================================================================================================

#First for PC in 2020
species_metric_names <- c(
  paste0(species_list, "_kept"),
  paste0(species_list, "_rel_dead")
)

pcmat2020 <- matrix(
  NA,
  nrow = 12,
  ncol = length(species_metric_names)
)

colnames(pcmat2020) <- species_metric_names
rownames(pcmat2020) <- c(
  "original 1", "original 2", "original 3", "original 4", "original 5", "original 6",
  "allocated 1", "allocated 2", "allocated 3", "allocated 4", "allocated 5", "allocated 6"
)

for (i in 1:nrow(districts)){ #run through every district
  temp2 <- filter(allrockpc, RECFIN_PORT_NAME==districts$RECFIN_PORT_NAME[i])
  
  temp2 <- temp2 %>% 
    group_by(RECFIN_YEAR, SPECIES_NAME) %>% 
    summarize(sum_kept = sum(RETAINED_NUM),
              sum_rel_dead = sum(RELEASED_DEAD_NUM)) #sum catch by year and species
  
  
  #Calculate the proportion of fish released dead versus retained, important for which average weight value to use later when we convert from fish -> kg
pc <- temp2 %>%
    pivot_longer(
      cols = c(sum_kept, sum_rel_dead),
      names_to = "metric",
      values_to = "value"
    ) %>%
    pivot_wider(
      names_from = RECFIN_YEAR,
      values_from = value
    ) %>%
    arrange(SPECIES_NAME, metric)

  colnames(pc) <- c("species", "metric", "x2018", "x2019", "x2020", "x2021", "x2022") 
  pc[is.na(pc)] <- 0
  pc$ave1819 <- (pc$x2018 + pc$x2019)/2 #average number of released dead fish versus retained fish
  
  pc <- pc %>%
    mutate(
      ave1819b = if_else(
        species == "ROCKFISH GENUS",
        0,
        ave1819
      ) ) %>%
    group_by(metric) %>%
    # Calculate the proportion of catch for each species (and mortality type) to the total catch
    mutate(
      prop1819 = ave1819 / sum(ave1819), #proportion of catch for each species/metric  to the total WITH rockfish genus included
      #(i.e ave # of black rockfish released dead/total released-dead mortality)
      prop1819b = ave1819b / sum(ave1819b) ) %>% #same as above but without rockfish genus included in totals
    ungroup()
  
  sumave1819 <- sum(pc$ave1819)  # The total average catch in 2018-19 with rockfish
  sumave1819b <- sum(pc$ave1819b)  # The total average catch in 2018-19 without rockfish genus 
  
  sum2020_by_metric <- pc %>%
    group_by(metric) %>%
    summarize(sum2020 = sum(x2020))
  
  #expected value for rockfish catch for 2020 for released dead and kept
  exp_rg_2020 <- pc %>%
    filter(species == "ROCKFISH GENUS") %>%
    select(metric, prop1819) %>% #proportion including rockfish genus catch (would be 0's if we used prop1819b)
    left_join(sum2020_by_metric, by = "metric") %>%
    mutate(exp_2020 = prop1819 * sum2020)
  
  
# This is the excess rockfish genus catch in 2020 for each metric (released vs kept observed) for all species
  to_allocate <- pc %>%
    filter(species == "ROCKFISH GENUS") %>%
    select(metric, x2020) %>%
    left_join(exp_rg_2020, by = "metric") %>%
    mutate(rf_to_allocate = (x2020 - exp_2020) ) %>%
    select(metric, rf_to_allocate)
    
 # Allocate the excess you calculated above to the other species
  pc <- pc %>%
    left_join(to_allocate, by = "metric") %>%
    mutate(x2020allocate = prop1819b * rf_to_allocate) #use the proportion excluding rf genus when we calculated the proportion
  
  # Replace the rockfish genus catch with the expected value
  pc <- pc %>%
    left_join(exp_rg_2020, by = c("metric", "prop1819")) %>%
    mutate(
      x2020allocate = if_else(
        species == "ROCKFISH GENUS",
        exp_2020,
        x2020allocate
      )
    )
  
#this is a built in check to show us that the original rf genus catch is the same as the allocated all summed back up  
  check <- pc %>%
    filter(species == "ROCKFISH GENUS") %>%
    select(metric, original = x2020) %>%
    left_join(
      pc %>%
        group_by(metric) %>%
        summarize(allocated = sum(x2020allocate, na.rm = TRUE)),
      by = "metric"
    )
  print(check)
 #end of check--------------------------------------------------------------------------------------------------------------------- 

#now we need to run through every species in the species list, and keep them separate for each metric (released dead vs kep)

  for (s in seq_along(species_list)) {
    
    sp <- species_list[s]
    
    kept_col <- paste0(sp, "_kept")
    dead_col <- paste0(sp, "_rel_dead")
    
    # Original retained catch
    pcmat2020[i, kept_col] <- pc %>%
      filter(species == sp,
             metric == "sum_kept") %>%
      pull(x2020) %>%
      {\(x) if(length(x) == 0) 0 else x}()
    
    # Original release-dead catch
    pcmat2020[i, dead_col] <- pc %>%
      filter(species == sp,
             metric == "sum_rel_dead") %>%
      pull(x2020) %>%
      {\(x) if(length(x) == 0) 0 else x}()
    
    # Allocated retained catch
    pcmat2020[i + nrow(districts), kept_col] <- pc %>%
      filter(species == sp,
             metric == "sum_kept") %>%
      pull(x2020allocate) %>%
      {\(x) if(length(x) == 0) 0 else x}()
    
    # Allocated release-dead catch
    pcmat2020[i + nrow(districts), dead_col] <- pc %>%
      filter(species == sp,
             metric == "sum_rel_dead") %>%
      pull(x2020allocate) %>%
      {\(x) if(length(x) == 0) 0 else x}()
    
  }
  
}

pcmat2020 <- as.data.frame(round(pcmat2020, 2))

#get rid of spaces in column names
pcmat2020 <- pcmat2020 %>%
  rename_with(~ gsub(" ", "_", .x))

write.csv(pcmat2020, "C:\\Users\\dcantrellholcomb\\OneDrive - California Department of Fish and Wildlife\\Desktop\\github repos\\stock assessment 2027\\new_pipeline\\results\\intermediate\\pc_keptvsdis_all_species2020.csv")

#========================================================================================================================================================================================================================================
# Now for PC in 2021
species_metric_names <- c(
  paste0(species_list, "_kept"),
  paste0(species_list, "_rel_dead")
)

pcmat2021 <- matrix(
  NA,
  nrow = 12,
  ncol = length(species_metric_names)
)

colnames(pcmat2021) <- species_metric_names
rownames(pcmat2021) <- c(
  "original 1", "original 2", "original 3", "original 4", "original 5", "original 6",
  "allocated 1", "allocated 2", "allocated 3", "allocated 4", "allocated 5", "allocated 6"
)


for (i in 1:nrow(districts)){ #run through every district
  temp2 <- filter(allrockpc, RECFIN_PORT_NAME==districts$RECFIN_PORT_NAME[i])
  
  temp2 <- temp2 %>% 
    group_by(RECFIN_YEAR, SPECIES_NAME) %>% 
    summarize(sum_kept = sum(RETAINED_NUM),
              sum_rel_dead = sum(RELEASED_DEAD_NUM)) #sum catch by year and species
  
  
  #Calculate the proportion of fish released dead versus retained, important for which average weight value to use later when we convert from fish -> kg
  pc <- temp2 %>%
    pivot_longer(
      cols = c(sum_kept, sum_rel_dead),
      names_to = "metric",
      values_to = "value"
    ) %>%
    pivot_wider(
      names_from = RECFIN_YEAR,
      values_from = value
    ) %>%
    arrange(SPECIES_NAME, metric)
  
  colnames(pc) <- c("species", "metric", "x2018", "x2019", "x2020", "x2021", "x2022") 
  pc[is.na(pc)] <- 0
  pc$ave1819 <- (pc$x2018 + pc$x2019)/2 #average number of released dead fish versus retained fish
  
  pc <- pc %>%
    mutate(
      ave1819b = if_else(
        species == "ROCKFISH GENUS",
        0,
        ave1819
      ) ) %>%
    group_by(metric) %>%
    # Calculate the proportion of catch for each species (and mortality type) to the total catch
    mutate(
      prop1819 = ave1819 / sum(ave1819), #proportion of catch for each species/metric  to the total WITH rockfish genus included
      #(i.e ave # of black rockfish released dead/total released-dead mortality)
      prop1819b = ave1819b / sum(ave1819b) ) %>% #same as above but without rockfish genus included in totals
    ungroup()
  
  sumave1819 <- sum(pc$ave1819)  # The total average catch in 2018-19 with rockfish
  sumave1819b <- sum(pc$ave1819b)  # The total average catch in 2018-19 without rockfish genus 
  
  sum2021_by_metric <- pc %>%
    group_by(metric) %>%
    summarize(sum2021 = sum(x2021))
  
  #expected value for rockfish catch for 2020 for released dead and kept
  exp_rg_2021 <- pc %>%
    filter(species == "ROCKFISH GENUS") %>%
    select(metric, prop1819) %>% #proportion including rockfish genus catch (would be 0's if we used prop1819b)
    left_join(sum2021_by_metric, by = "metric") %>%
    mutate(exp_2021 = prop1819 * sum2021)
  
  # This is the excess rockfish genus catch in 2020 for each metric (released vs kept observed) for all species
  to_allocate <- pc %>%
    filter(species == "ROCKFISH GENUS") %>%
    select(metric, x2021) %>%
    left_join(exp_rg_2021, by = "metric") %>%
    mutate(rf_to_allocate = (x2021 - exp_2021) ) %>%
    select(metric, rf_to_allocate)
  
  # Allocate the excess you calculated above to the other species
  pc <- pc %>%
    left_join(to_allocate, by = "metric") %>%
    mutate(x2021allocate = prop1819b * rf_to_allocate) #use the proportion excluding rf genus when we calculated the proportion
  
  # Replace the rockfish genus catch with the expected value
  pc <- pc %>%
    left_join(exp_rg_2021, by = c("metric", "prop1819")) %>%
    mutate(
      x2021allocate = if_else(
        species == "ROCKFISH GENUS",
        exp_2021,
        x2021allocate
      )
    )
  
  #this is a built in check to show us that the original rf genus catch is the same as the allocated all summed back up  
  check <- pc %>%
    filter(species == "ROCKFISH GENUS") %>%
    select(metric, original = x2021) %>%
    left_join(
      pc %>%
        group_by(metric) %>%
        summarize(allocated = sum(x2021allocate, na.rm = TRUE)),
      by = "metric"
    )
  print(check)
  #end of check--------------------------------------------------------------------------------------------------------------------- 
  
  #now we need to run through every species in the species list, and keep them separate for each metric (released dead vs kep)
  
  for (s in seq_along(species_list)) {
    
    sp <- species_list[s]
    
    kept_col <- paste0(sp, "_kept")
    dead_col <- paste0(sp, "_rel_dead")
    
    # Original retained catch
    pcmat2021[i, kept_col] <- pc %>%
      filter(species == sp,
             metric == "sum_kept") %>%
      pull(x2021) %>%
      {\(x) if(length(x) == 0) 0 else x}()
    
    # Original release-dead catch
    pcmat2021[i, dead_col] <- pc %>%
      filter(species == sp,
             metric == "sum_rel_dead") %>%
      pull(x2021) %>%
      {\(x) if(length(x) == 0) 0 else x}()
    
    # Allocated retained catch
    pcmat2021[i + nrow(districts), kept_col] <- pc %>%
      filter(species == sp,
             metric == "sum_kept") %>%
      pull(x2021allocate) %>%
      {\(x) if(length(x) == 0) 0 else x}()
    
    # Allocated release-dead catch
    pcmat2021[i + nrow(districts), dead_col] <- pc %>%
      filter(species == sp,
             metric == "sum_rel_dead") %>%
      pull(x2021allocate) %>%
      {\(x) if(length(x) == 0) 0 else x}()
    
  }
  
}

pcmat2021 <- as.data.frame(round(pcmat2021, 2))

#get rid of spaces in column names
pcmat2021 <- pcmat2021 %>%
  rename_with(~ gsub(" ", "_", .x))

write.csv(pcmat2021, "C:\\Users\\dcantrellholcomb\\OneDrive - California Department of Fish and Wildlife\\Desktop\\github repos\\stock assessment 2027\\new_pipeline\\results\\intermediate\\pc_keptvsdis_all_species2021.csv")

#=======================================================================================================================================================================================================================================
# Now for PR in 2020

species_metric_names <- c(
  paste0(species_list, "_kept"),
  paste0(species_list, "_rel_dead")
)

prmat2020 <- matrix(
  NA,
  nrow = 12,
  ncol = length(species_metric_names)
)

colnames(prmat2020) <- species_metric_names
rownames(prmat2020) <- c(
  "original 1", "original 2", "original 3", "original 4", "original 5", "original 6",
  "allocated 1", "allocated 2", "allocated 3", "allocated 4", "allocated 5", "allocated 6"
)


for (i in 1:nrow(districts)){ #run through every district
  temp2 <- filter(allrockpr, RECFIN_PORT_NAME==districts$RECFIN_PORT_NAME[i])
  
  temp2 <- temp2 %>% 
    group_by(RECFIN_YEAR, SPECIES_NAME) %>% 
    summarize(sum_kept = sum(RETAINED_NUM),
              sum_rel_dead = sum(RELEASED_DEAD_NUM)) #sum catch by year and species
  
  
  #Calculate the proportion of fish released dead versus retained, important for which average weight value to use later when we convert from fish -> kg
  pr <- temp2 %>%
    pivot_longer(
      cols = c(sum_kept, sum_rel_dead),
      names_to = "metric",
      values_to = "value"
    ) %>%
    pivot_wider(
      names_from = RECFIN_YEAR,
      values_from = value
    ) %>%
    arrange(SPECIES_NAME, metric)
  
  colnames(pr) <- c("species", "metric", "x2018", "x2019", "x2020", "x2021", "x2022") 
  pr[is.na(pr)] <- 0
  pr$ave1819 <- (pr$x2018 + pr$x2019)/2 #average number of released dead fish versus retained fish
  
  pr <- pr %>%
    mutate(
      ave1819b = if_else(
        species == "ROCKFISH GENUS",
        0,
        ave1819
      ) ) %>%
    group_by(metric) %>%
    # Calculate the proportion of catch for each species (and mortality type) to the total catch
    mutate(
      prop1819 = ave1819 / sum(ave1819), #proportion of catch for each species/metric  to the total WITH rockfish genus included
      #(i.e ave # of black rockfish released dead/total released-dead mortality)
      prop1819b = ave1819b / sum(ave1819b) ) %>% #same as above but without rockfish genus included in totals
    ungroup()
  
  sumave1819 <- sum(pr$ave1819)  # The total average catch in 2018-19 with rockfish
  sumave1819b <- sum(pr$ave1819b)  # The total average catch in 2018-19 without rockfish genus 
  
  sum2020_by_metric <- pr %>%
    group_by(metric) %>%
    summarize(sum2020 = sum(x2020))
  
  #expected value for rockfish catch for 2020 for released dead and kept
  exp_rg_2020 <- pr %>%
    filter(species == "ROCKFISH GENUS") %>%
    select(metric, prop1819) %>% #proportion including rockfish genus catch (would be 0's if we used prop1819b)
    left_join(sum2020_by_metric, by = "metric") %>%
    mutate(exp_2020 = prop1819 * sum2020)
  
  
  # This is the excess rockfish genus catch in 2020 for each metric (released vs kept observed) for all species
  to_allocate <- pr %>%
    filter(species == "ROCKFISH GENUS") %>%
    select(metric, x2020) %>%
    left_join(exp_rg_2020, by = "metric") %>%
    mutate(rf_to_allocate = (x2020 - exp_2020) ) %>%
    select(metric, rf_to_allocate)
  
  # Allocate the excess you calculated above to the other species
  pr <- pr %>%
    left_join(to_allocate, by = "metric") %>%
    mutate(x2020allocate = prop1819b * rf_to_allocate) #use the proportion excluding rf genus when we calculated the proportion
  
  # Replace the rockfish genus catch with the expected value
  pr <- pr %>%
    left_join(exp_rg_2020, by = c("metric", "prop1819")) %>%
    mutate(
      x2020allocate = if_else(
        species == "ROCKFISH GENUS",
        exp_2020,
        x2020allocate
      )
    )
  
  #this is a built in check to show us that the original rf genus catch is the same as the allocated all summed back up  
  check <- pr %>%
    filter(species == "ROCKFISH GENUS") %>%
    select(metric, original = x2020) %>%
    left_join(
      pr %>%
        group_by(metric) %>%
        summarize(allocated = sum(x2020allocate, na.rm = TRUE)),
      by = "metric"
    )
  print(check)
  #end of check--------------------------------------------------------------------------------------------------------------------- 
  
  #now we need to run through every species in the species list, and keep them separate for each metric (released dead vs kep)
  
  for (s in seq_along(species_list)) {
    
    sp <- species_list[s]
    
    kept_col <- paste0(sp, "_kept")
    dead_col <- paste0(sp, "_rel_dead")
    
    # Original retained catch
    prmat2020[i, kept_col] <- pr %>%
      filter(species == sp,
             metric == "sum_kept") %>%
      pull(x2020) %>%
      {\(x) if(length(x) == 0) 0 else x}()
    
    # Original release-dead catch
    prmat2020[i, dead_col] <- pr %>%
      filter(species == sp,
             metric == "sum_rel_dead") %>%
      pull(x2020) %>%
      {\(x) if(length(x) == 0) 0 else x}()
    
    # Allocated retained catch
    prmat2020[i + nrow(districts), kept_col] <- pr %>%
      filter(species == sp,
             metric == "sum_kept") %>%
      pull(x2020allocate) %>%
      {\(x) if(length(x) == 0) 0 else x}()
    
    # Allocated release-dead catch
    prmat2020[i + nrow(districts), dead_col] <- pr %>%
      filter(species == sp,
             metric == "sum_rel_dead") %>%
      pull(x2020allocate) %>%
      {\(x) if(length(x) == 0) 0 else x}()
    
  }
  
}

prmat2020 <- as.data.frame(round(prmat2020, 2))

#get rid of spaces in column names
prmat2020 <- prmat2020 %>%
  rename_with(~ gsub(" ", "_", .x))

write.csv(prmat2020, "C:\\Users\\dcantrellholcomb\\OneDrive - California Department of Fish and Wildlife\\Desktop\\github repos\\stock assessment 2027\\new_pipeline\\results\\intermediate\\pr_keptvsdis_all_species2020.csv")


###########################################################################################################################################################################################################
#end of code
##########################################################################################################################################################################################################