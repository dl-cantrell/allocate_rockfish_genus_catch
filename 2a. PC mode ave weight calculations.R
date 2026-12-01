#=========================================================================================================================================================================================================
# Scripts 2a, 2b and 2c are to calculate average weights for each species to convert matrices of allocated fish to weight.
# These average weight tables are created from 2019 CRFS estimate output files. For PC average weights we use the file CRFS PC Catch and Effort Estimates DDM (RecFIN format)_All_2019 (06-03-2020).xlsx 
#For PR mode we use PRTotalMortalityAnnualEstimage_2019_(6_3_2020)_H-Factor.xlsx. 
#Inputs used for calculation of average weight are from 2019 when CRFS samples were collected using regular protocols instead of COVID modified protocols
#Julia used pivot tables to calculate the average weight within a district. 
#Here, I am duplicating this work in R for reproducibility reasons in the 2a, 2b, and 2c scripts.

#I need to do the average weight calculations in R so that I can have them for every species and not just the 3 Julia already did (read into PcAveWt2019 above)
#looking at what Julia did in the pivot tables, it looks like she took an average of wqtam, which is the average weight of observed catch in each domain
#average of an average is a statistical no-no, however we have decided to continue with this approach bc otherwise we'd have to go back to the raw data which 
#would be a herculean level of effort, for probably a small payoff
rm(list = ls())

library(dplyr)
library(tidyr)
library(ggplot2)
library(readxl)

#this is what Julia calculated manually in excel for the three species of interest
#I want to use it to check my work below
PcAveWt2019 <- read.csv("C:\\Users\\dcantrellholcomb\\OneDrive - California Department of Fish and Wildlife\\Desktop\\github repos\\stock assessment 2027\\new_pipeline\\InputData\\files_to_check_my_work_against_julias\\pc ave wt 2019.csv")

#After chatting with Laura on 10/14/2026, we decided to continue using only 2019 data----------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------
#read in raw data to use for calculating average weight values
pc_data_2019 <- read_excel("C:\\Users\\dcantrellholcomb\\OneDrive - California Department of Fish and Wildlife\\Desktop\\github repos\\stock assessment 2027\\new_pipeline\\InputData\\AvgWeightCalculations\\CRFS PC Catch and Effort Estimates DDM (RecFIN format)_All_2019 (06-03-2020).xlsx",
                           sheet = 2, guess = 1000)

groundfish_species_list <- read_xlsx("C:\\Users\\dcantrellholcomb\\OneDrive - California Department of Fish and Wildlife\\Desktop\\github repos\\stock assessment 2027\\new_pipeline\\InputData\\Groundfish Complex Groupings_08-25-20.xlsx",
                             sheet = 1)


species_list <- toupper(groundfish_species_list$`CRFS Code`)

#----------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------
#now filter out data for only species that match the species list
pc_data <- pc_data_2019 %>%
  filter(ALPHA5 %in% species_list)

#which species do we not have data for?
pc_species <- pc_data%>%
  select(ALPHA5, COMMON) %>%
  rename(`CRFS Code` = ALPHA5,
         `Common Name` = COMMON) %>%
  unique()

missing <- anti_join(groundfish_species_list, pc_species, by = "CRFS Code")

#write to a csv to make sure it makes sense that we don't have data for these species, and it does
#write.csv(missing, "C:\\Users\\dcantrellholcomb\\OneDrive - California Department of Fish and Wildlife\\SME stock assessment 2027 cycle\\no_data_pc_2019.csv" )

n_full_state <- pc_data %>% #number of species we have data for
  group_by(COMMON) %>%
  summarize(n = n())

#now calculate average weight for each district across all months----------------------------------------------------------------------------------------------------------
#do this once for wgtam, which is kept observed and kept unobserved fish, will do it again for discarded dead weights
#exclude weights of 0, bc that is going to artificially bring down the average weight
av_wgt_kept <- pc_data %>%
  filter(wgtam > 0) %>% 
  group_by(district, ALPHA5, COMMON) %>%
  summarize (mean_wt = mean(wgtam)) 

#ok there's a lot of species that don't have weights for every district
#I need a function that runs through all species and will borrow weights from nearby districts if necessary
#and if we have no data available for a species, then fill it in with an NA


#here is a function which does the following:-----------------------------------------------------------------------------------------------------
#Check the current district for a mean_wt value
#If missing → check two nearest districts
#If still missing → keep expanding outward until
      #a value is found, or
      #all districts exhausted
#If two neighbors have values, take the average of those values
#If nothing exists anywhere → return NA
#this is called an "expanding search" function and this is my first time using one.
#I used AI help to get to the final function. 

get_weight <- function(sp, i, df) {
  
  n_dist <- 6
  districts_checked <- c()
  
  for (ring in 0:(n_dist - 1)) {
    
    # districts to check in THIS ring
    candidates <- (i - ring):(i + ring)
    candidates <- candidates[candidates >= 1 & candidates <= n_dist]
    
    # update full history of districts examined
    districts_checked <- unique(c(districts_checked, candidates))
    
    # pull weights for this species in all districts in the ring
    vals <- df %>%
      filter(ALPHA5 == sp, district %in% candidates) %>%
      pull(mean_wt)
    
    # keep only non‑NA values
    vals <- vals[!is.na(vals)]
    
    # If we found at least one value in this ring → average them
    if (length(vals) > 0) {
      return(list(
        value = mean(vals),   # <-- NEW: take the average of all available candidates
        districts_used = candidates
      ))
    }
  }
  
  # If absolutely no weights exist anywhere:
  return(list(
    value = NA,
    districts_used = districts_checked
  ))
}


#sanity check: run function for species Julia hand calculated average weights for and compare
get_weight("RFBLK", 6, av_wgt_kept) #try for every district
get_weight("RFCAN", 6, av_wgt_kept)
get_weight("RFCOP", 6, av_wgt_kept)

#ok its working
#now we need to wrap it in a for loop to run through for each species and save into a data frame ----------------------------------------------------------------------------------

d1 <- data.frame(
  species = character(),
  mean_wt_kept = numeric(),
  districts_used = character(),
  stringsAsFactors = FALSE
)

for (s in seq_along(species_list)) {
  sp <- species_list[s]
  #  sp <- "RFBLK"
  result <- get_weight(sp, 1, av_wgt_kept)
  # print(result)
  new_row <- data.frame(
    species = sp,
    mean_wt_kept = result$value,
    districts_used = paste(result$districts_used, collapse = ",")
  )
  #new_row
  d1 <- rbind(d1, new_row)
  
}

d1$district <- 1

#I am over nested for loops so I'm doing this 6 times, once for each district

#D2----------------------------------------------------------------------------------------------------------------

d2 <- data.frame(
  species = character(),
  mean_wt_kept = numeric(),
  districts_used = character(),
  stringsAsFactors = FALSE
)

for (s in seq_along(species_list)) {
  sp <- species_list[s]
  #  sp <- "RFBLK"
  result <- get_weight(sp, 2, av_wgt_kept)
  # print(result)
  new_row <- data.frame(
    species = sp,
    mean_wt_kept = result$value,
    districts_used = paste(result$districts_used, collapse = ",")
  )
  #new_row
  d2 <- rbind(d2, new_row)
  
}
d2$district <- 2

#D3----------------------------------------------------------------------------------------------------------------

d3 <- data.frame(
  species = character(),
  mean_wt_kept = numeric(),
  districts_used = character(),
  stringsAsFactors = FALSE
)

for (s in seq_along(species_list)) {
  sp <- species_list[s]
  #  sp <- "RFBLK"
  result <- get_weight(sp, 3, av_wgt_kept)
  # print(result)
  new_row <- data.frame(
    species = sp,
    mean_wt_kept = result$value,
    districts_used = paste(result$districts_used, collapse = ",")
  )
  #new_row
  d3 <- rbind(d3, new_row)
  
}

d3$district <- 3

#D4----------------------------------------------------------------------------------------------------------------

d4 <- data.frame(
  species = character(),
  mean_wt_kept = numeric(),
  districts_used = character(),
  stringsAsFactors = FALSE
)

for (s in seq_along(species_list)) {
  sp <- species_list[s]
  #  sp <- "RFBLK"
  result <- get_weight(sp, 4, av_wgt_kept)
  # print(result)
  new_row <- data.frame(
    species = sp,
    mean_wt_kept = result$value,
    districts_used = paste(result$districts_used, collapse = ",")
  )
  #new_row
  d4 <- rbind(d4, new_row)
  
}

d4$district <- 4

#D5----------------------------------------------------------------------------------------------------------------

d5 <- data.frame(
  species = character(),
  mean_wt_kept = numeric(),
  districts_used = character(),
  stringsAsFactors = FALSE
)

for (s in seq_along(species_list)) {
  sp <- species_list[s]
  #  sp <- "RFBLK"
  result <- get_weight(sp, 5, av_wgt_kept)
  # print(result)
  new_row <- data.frame(
    species = sp,
    mean_wt_kept = result$value,
    districts_used = paste(result$districts_used, collapse = ",")
  )
  #new_row
  d5 <- rbind(d5, new_row)
  
}

d5$district <- 5

#D6----------------------------------------------------------------------------------------------------------------

d6 <- data.frame(
  species = character(),
  mean_wt_kept = numeric(),
  districts_used = character(),
  stringsAsFactors = FALSE
)

for (s in seq_along(species_list)) {
  sp <- species_list[s]
  #  sp <- "RFBLK"
  result <- get_weight(sp, 6, av_wgt_kept)
  # print(result)
  new_row <- data.frame(
    species = sp,
    mean_wt_kept = result$value,
    districts_used = paste(result$districts_used, collapse = ",")
  )
  #new_row
  d6 <- rbind(d6, new_row)
  
}
d6$district <- 6


#now combine them all 
ave_wg_kept_all <- rbind(d1, d2, d3, d4, d5, d6)

#check ave_wg_all against all of the species Julia handcalculated for again, to QA/QC
#looks good
#write.csv(ave_wg_all, "C:\\Users\\dcantrellholcomb\\OneDrive - California Department of Fish and Wildlife\\Desktop\\github repos\\stock assessment 2027\\new_pipeline\\results\\intermediate\\pc_av_wgt_all_sp_all_dist.csv")

#############################################################################################################################################################################################################################################
#need to do the whole thing again now to calculate weight of discarded dead==================================================================================================================================================================
#############################################################################################################################################################################################################################################

av_wgt_disc <- pc_data %>%
  filter(wgtb3m > 0) %>% 
  group_by(district, ALPHA5, COMMON) %>%
  summarize (mean_wt = mean(wgtb3m))

 
# I can use the expanding search function defined above again on the average weight discarded dead values --------------------------------------------------------------------------------------------------
#now we need to wrap it in a for loop to run through for each species and save into a data frame ----------------------------------------------------------------------------------

d1 <- data.frame(
  species = character(),
  mean_wt_disc = numeric(),
  districts_used = character(),
  stringsAsFactors = FALSE
)

for (s in seq_along(species_list)) {
  sp <- species_list[s]
  #  sp <- "RFBLK"
  result <- get_weight(sp, 1, av_wgt_disc)
  # print(result)
  new_row <- data.frame(
    species = sp,
    mean_wt_disc = result$value,
    districts_used = paste(result$districts_used, collapse = ",")
  )
  #new_row
  d1 <- rbind(d1, new_row)
  
}

d1$district <- 1

#I am over nested for loops so I'm doing this 6 times, once for each district

#D2----------------------------------------------------------------------------------------------------------------

d2 <- data.frame(
  species = character(),
  mean_wt_disc = numeric(),
  districts_used = character(),
  stringsAsFactors = FALSE
)

for (s in seq_along(species_list)) {
  sp <- species_list[s]
  #  sp <- "RFBLK"
  result <- get_weight(sp, 2, av_wgt_disc)
  # print(result)
  new_row <- data.frame(
    species = sp,
    mean_wt_disc = result$value,
    districts_used = paste(result$districts_used, collapse = ",")
  )
  #new_row
  d2 <- rbind(d2, new_row)
  
}
d2$district <- 2

#D3----------------------------------------------------------------------------------------------------------------

d3 <- data.frame(
  species = character(),
  mean_wt_disc = numeric(),
  districts_used = character(),
  stringsAsFactors = FALSE
)

for (s in seq_along(species_list)) {
  sp <- species_list[s]
  #  sp <- "RFBLK"
  result <- get_weight(sp, 3, av_wgt_disc)
  # print(result)
  new_row <- data.frame(
    species = sp,
    mean_wt_disc = result$value,
    districts_used = paste(result$districts_used, collapse = ",")
  )
  #new_row
  d3 <- rbind(d3, new_row)
  
}

d3$district <- 3

#D4----------------------------------------------------------------------------------------------------------------

d4 <- data.frame(
  species = character(),
  mean_wt_disc = numeric(),
  districts_used = character(),
  stringsAsFactors = FALSE
)

for (s in seq_along(species_list)) {
  sp <- species_list[s]
  #  sp <- "RFBLK"
  result <- get_weight(sp, 4, av_wgt_disc)
  # print(result)
  new_row <- data.frame(
    species = sp,
    mean_wt_disc = result$value,
    districts_used = paste(result$districts_used, collapse = ",")
  )
  #new_row
  d4 <- rbind(d4, new_row)
  
}

d4$district <- 4

#D5----------------------------------------------------------------------------------------------------------------

d5 <- data.frame(
  species = character(),
  mean_wt_disc = numeric(),
  districts_used = character(),
  stringsAsFactors = FALSE
)

for (s in seq_along(species_list)) {
  sp <- species_list[s]
  #  sp <- "RFBLK"
  result <- get_weight(sp, 5, av_wgt_disc)
  # print(result)
  new_row <- data.frame(
    species = sp,
    mean_wt_disc = result$value,
    districts_used = paste(result$districts_used, collapse = ",")
  )
  #new_row
  d5 <- rbind(d5, new_row)
  
}

d5$district <- 5

#D6----------------------------------------------------------------------------------------------------------------

d6 <- data.frame(
  species = character(),
  mean_wt_disc = numeric(),
  districts_used = character(),
  stringsAsFactors = FALSE
)

for (s in seq_along(species_list)) {
  sp <- species_list[s]
  #  sp <- "RFBLK"
  result <- get_weight(sp, 6, av_wgt_disc)
  # print(result)
  new_row <- data.frame(
    species = sp,
    mean_wt_disc = result$value,
    districts_used = paste(result$districts_used, collapse = ",")
  )
  #new_row
  d6 <- rbind(d6, new_row)
  
}
d6$district <- 6


#now combine them all 
ave_wg_disc_all <- rbind(d1, d2, d3, d4, d5, d6)

#some manipulation to combine the two different weight dataframes
ave_wg_kept_all$wgt_type <- "kept"
ave_wg_disc_all$wgt_type <- "discarded_dead"

ave_wg_disc_all <- ave_wg_disc_all %>%
  rename(mean_wt = mean_wt_disc)

ave_wg_kept_all <- ave_wg_kept_all %>%
  rename(mean_wt = mean_wt_kept)

ave_wg_all <- rbind(ave_wg_disc_all, ave_wg_kept_all)

write.csv(ave_wg_all, "C:\\Users\\dcantrellholcomb\\OneDrive - California Department of Fish and Wildlife\\Desktop\\github repos\\stock assessment 2027\\new_pipeline\\results\\intermediate\\pc_ave_wg_kept_and_disc.csv")


######################################################################################################################################################################################################################################
#end of code
#####################################################################################################################################################################################################################################

