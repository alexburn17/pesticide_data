# Cornell Pesticide Data Analysis 2021-2023
# P. Alexander Burnham and Samantha A. Alger
# 19 January 2023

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

pest21 <- read.csv("data/clean_data/vbl_pesticide_results_2021.csv", header = TRUE, 
                  stringsAsFactors = FALSE)

pest22 <- read.csv("data/clean_data/vbl_pesticide_results_2022.csv", header = TRUE, 
                  stringsAsFactors = FALSE)



#################################################################
###### Makes character strings in data into numeric values ######
#################################################################
return_to_numeric <- function(data){
  
  # find columns where LOQ and ULOQ are found
  loqCols <- sapply("<LOQ.*", function(y) grep(y, data))
  uloqCols <- sapply(">ULOQ.*", function(y) grep(y, data))
  
  uloqVet <- c()
  # loop through and replace ULOQ values for numeric limit
  if(length(uloqCols) > 0 & !"integer(0)" %in% as.character(uloqCols)){
    for (i in 1:length(uloqCols)){
      x <- grep(">ULOQ.*", data[, uloqCols[i]])
      out <- gsub("[^0-9.-]", "", data[x, uloqCols[i]])
      data[x,uloqCols[i]] <- out
    uloqVet <- uloqCols
      
    }
  }
  loqVet <- c()
  # loop though and replace LOQ with lower limit (lod)  
  if(length(loqCols) > 0 & !"integer(0)" %in% as.character(loqCols)){
    for (i in 1:length(loqCols)){
      x <- grep("<LOQ.*", data[,loqCols[i]])
      out <- gsub(".*,([^-]*)-.*", "\\1", data[x, loqCols[i]])
      data[x,loqCols[i]] <- out
    loqVet <- loqCols
    }
  }
  
  # convert to numeric data type
  columns <- unique(c(loqVet, uloqVet))
  data[columns] <- sapply(data[columns], as.numeric)
  
  return(data)
}


# run function to make LOQ and ULOQ values numeric
pest21_numeric <- return_to_numeric(pest21)
pest22_numeric <- return_to_numeric(pest22)
plant23_numeric <- return_to_numeric(plant23)
pollen23_numeric <- return_to_numeric(pollen23)


# Begin figures and analyses here...
#############################################################################
#fullData <- dplyr::bind_rows(pest21_numeric, pest22_numeric, pollen23_numeric, plant23_numeric)


# Cornell Results to long form 
pest_df_long22 <- melt(pest22_numeric, 
                     id.vars = c("Sample.ID.1", "Sample.ID.2", "Notebook.ID", "Mass..g.", "date_collected", "year_collected", 
                                 "beekeeper", "yard_name", "vt_township", "latitude", "longitude"))

#remove column with confusing date
pollen23_numeric <- select(pollen23_numeric, -X, -Sample.ID.3)
plant23_numeric <- select(plant23_numeric, -X, -Sample.ID.3)

pollen_df_long23 <- melt(pollen23_numeric, 
                       id.vars = c("Sample.ID.1", "Raw.File.Name", "Batch.ID", "Sample.ID.2", "Sample.Weight..g.", "Date_collected", "Year_collected", 
                                   "Beekeeper", "Yard_name", "Vt_township", "Latitude", "Longitude", "Sample_Type", "X..hives", "Weight.g.", "Notes", "Row_crop_site"))

plant_df_long23 <- melt(plant23_numeric, 
                         id.vars = c("Sample.ID.1", "Raw.File.Name", "Batch.ID", "Sample.ID.2", "Sample.Weight..g.", "Date_collected", "Year_collected", 
                                     "Beekeeper", "Yard_name", "Vt_township", "Latitude", "Longitude", "Sample_Type", "X..hives", "Weight.g.", "Notes", "Row_crop_site", "scale"))

# rename columns
names(pollen_df_long23)[names(pollen_df_long23) == 'variable'] <- 'pesticide'
names(pollen_df_long23)[names(pollen_df_long23) == 'value'] <- 'pest_amount'
names(plant_df_long23)[names(plant_df_long23) == 'variable'] <- 'pesticide'
names(plant_df_long23)[names(plant_df_long23) == 'value'] <- 'pest_amount'



# show positive samples
#detections2022 <- pest_df_long22[!is.na(pest_df_long22$value), ]

# remove Dunn
pollen_df_long23 <- pollen_df_long23[!pollen_df_long23$Beekeeper == "Frederick Dunn", ]
plant_df_long23 <- plant_df_long23[!plant_df_long23$Sample_Type == "Frederick Dunn", ]

# make sure only plant and pollen data are used
pollen2023 <- pollen_df_long23[pollen_df_long23$Sample_Type == "Pollen", ]
plants2023 <- plant_df_long23[plant_df_long23$Sample_Type == "Plant", ]

# show positive samples
detections2023pollen <- pollen2023[!is.na(pollen2023$pest_amount), ]
detections2023plants <- plants2023[!is.na(plants2023$pest_amount), ]

# number of detections in pollen by chemical
pollen_count <- detections2023pollen %>% # operate on the dataframe (ds_2021) and assign to new object (pltN)
  group_by(pesticide) %>% # pick variables to group by
  summarise(
    n = length(pest_amount),
  ) 

# number of detections in plants by chemical
plant_count <- detections2023plants %>% # operate on the dataframe (ds_2021) and assign to new object (pltN)
  group_by(pesticide) %>% # pick variables to group by
  summarise(
    n = length(pest_amount),
  ) 




########################################################################################################
###############################  Create A Table  #######################################################
########################################################################################################

# remove value as NAs
pest_df_long_Clean <- detections2022[!is.na(detections2022$value),]

# select based on "Plant Tissue", "Pollen (trap)"
pest2022 <- pest_df_long_Clean[pest_df_long_Clean$Sample.ID.2 %in% c("Plant Tissue", "Pollen (trap)"),]


pest_summary <- pest2022 %>% # operate on the dataframe (ds_2021) and assign to new object (pltN)
  group_by(Sample.ID.2, variable) %>% # pick variables to group by
  summarise(
    
    n = length(value),
    
  ) 



pest_summary_DF <- pest2022 %>% # operate on the dataframe (ds_2021) and assign to new object (pltN)
  group_by(Sample.ID.2, Sample.ID.1) %>% # pick variables to group by
  summarise(
    
    n = length(value),
    
  ) 



pest_summary_DF %>%
  group_by(Sample.ID.2) %>%
  summarise(
    mean = mean(n),
  )

















