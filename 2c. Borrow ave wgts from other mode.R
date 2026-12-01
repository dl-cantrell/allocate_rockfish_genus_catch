
#if there is no data in the pr mode to use for average weight calculations but there is for pc mode, then borrow those values
# and vice versa

rm(list = ls())

library(dplyr)
library(tidyr)
library(ggplot2)
library(readxl)

#read in average weight data calculated in scripts 2a and 2b------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------
pc_with_weight <- read.csv("C:\\Users\\dcantrellholcomb\\OneDrive - California Department of Fish and Wildlife\\Desktop\\github repos\\stock assessment 2027\\new_pipeline\\results\\intermediate\\pc_ave_wg_kept_and_disc.csv")
pr_with_weight <- read.csv("C:\\Users\\dcantrellholcomb\\OneDrive - California Department of Fish and Wildlife\\Desktop\\github repos\\stock assessment 2027\\new_pipeline\\results\\intermediate\\pr_ave_wg_kept_and_disc.csv")

#what species have no average weight values available in each mode?-------------------------------------------------------------------------------------------------------------------------------------------
pc_with_wt <- pc_with_weight %>%
  filter(!is.na(mean_wt)) %>%
  select(species, wgt_type) %>%
  rename(CRFS.Code = species) %>%
  unique()


pr_with_wt <- pr_with_weight %>%
  filter(!is.na(mean_wt)) %>%
  select(species, wgt_type) %>%
  rename(CRFS.Code = species) %>%
  unique()


pc_missing_wt <- pc_with_weight %>%
  filter(is.na(mean_wt)) %>%
  select(species, wgt_type) %>%
  rename(CRFS.Code = species) %>%
  unique()


pr_missing_wt <- pr_with_weight %>%
  filter(is.na(mean_wt)) %>%
  select(species, wgt_type) %>%
  rename(CRFS.Code = species) %>%
  unique()


#species with no average weight in PC but YES has average weights in PR?
missing_pc_but_present_pr <- semi_join(pc_missing_wt, pr_with_wt, by = c("CRFS.Code", "wgt_type"))
#ok there's 3

#species with no average weight in PC but YES has average weights in PR?
missing_pr_but_present_pc <- semi_join(pr_missing_wt, pc_with_wt, by = c("CRFS.Code", "wgt_type"))
#ok there's none

#so lets borrow the average weight values from PR mode for RFCOW, RFYEY, and SHSDG for PC mode

pr2borrow <- pr_with_weight %>%
  filter( species %in% c("RFCOW", "RFYEY", "SHSDG"))

pr2borrow_clean <- pr2borrow %>%
  select(species, district, districts_used, mean_wt, wgt_type) %>%
  rename(pr_mean_wt = mean_wt,
         pr_districts_used = districts_used)

pc_updated <- pc_with_weight %>%
  left_join(pr2borrow_clean, by = c("species", "district", "wgt_type"))

pc_updated2 <- pc_updated %>%
  mutate(
    mean_wt = coalesce(mean_wt, pr_mean_wt),
    districts_used = coalesce(districts_used, pr_districts_used)
  ) %>%
  select(-pr_mean_wt, -pr_districts_used, -X)

#write the updated average weight dataframe with the values for RFCOW, RFYEY and SHSDG over the old one
write.csv(pc_updated2, 
          "C:\\Users\\dcantrellholcomb\\OneDrive - California Department of Fish and Wildlife\\Desktop\\github repos\\stock assessment 2027\\new_pipeline\\results\\intermediate\\pc_av_wgt_all_sp_all_dist.csv")

