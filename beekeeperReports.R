# Cornell Pesticide Data Reports to Beekeepers
# P. Alexander Burnham and Samantha A. Alger
# 24 January 2023


library(tidyverse)
library(dplyr)
library(ggplot2)
library(reshape2)

setwd("~/Documents/GitHub/pesticide_data")

# Read in Cornell Results 2021-2023
pollen23 <- read.csv("data/clean_data/vbl_pesticide_results_2023_pollen.csv", header = TRUE, 
                     stringsAsFactors = FALSE)

plant23 <- read.csv("data/clean_data/vbl_pesticide_results_2023_plant.csv", header = TRUE, 
                    stringsAsFactors = FALSE)



################################################################################################
# POLLEN
################################################################################################
# move columns to front
pollen23 <- pollen23 %>% relocate(Sample_Type, Year_collected, , Beekeeper, Yard_name, 
                      Vt_township, Latitude, Longitude, Weight.g., X..hives, Plant.Species, Notes,Row_crop_site, .before = X)

# split beekeeper string and extract unique last name
lastNames <- unique(str_split_i(string = pollen23$Beekeeper, pattern = " +", i = -1))
lastNames[lastNames == "Jr."] <- "Putnam"


for(i in 1:length(lastNames)){
  
  # filter data by beekeeper
  temp <- pollen23[grep(lastNames[i], x = pollen23$Beekeeper),]
  
  # make file name
  fileName <- paste0(lastNames[i], "_pesticide_pollen_2023.csv")
  
  # write csv
  write.csv(temp, fileName)
  
}





################################################################################################
# FLOWERS
################################################################################################


# move columns to front
plant23 <- plant23 %>% relocate(Sample_Type, Year_collected, , Beekeeper, Yard_name, 
                                  Vt_township, Latitude, Longitude, Weight.g., X..hives, Plant.Species, Notes,Row_crop_site, scale, Date_collected, .before = X)

# split beekeeper string and extract unique last name
lastNames <- unique(str_split_i(string = plant23$Beekeeper, pattern = " +", i = -1))


for(i in 1:length(lastNames)){
  
  # filter data by beekeeper
  temp <- plant23[grep(lastNames[i], x = plant23$Beekeeper),]
  
  # make file name
  fileName <- paste0(lastNames[i], "_pesticide_plant_2023.csv")
  
  # write csv
  write.csv(temp, fileName)
  
}




