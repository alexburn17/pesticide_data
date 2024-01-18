
# Cornell Pesticide Data Analysis 

library(tidyverse)
library(dplyr)
library(ggplot2)
library(reshape2)

setwd("~/Documents/GitHub/pesticide_data")


# Read in Cornell Results Dataset 2022
pest_Results <- read.csv("data/2022_pest_data.csv", header = TRUE, stringsAsFactors = FALSE)


field_data <- read.csv("data/2021_2022_pesticide_fieldData.csv", header = TRUE, 
                       stringsAsFactors = FALSE)


###############################################################################
# Cleaning Cornell Results Dataset
###############################################################################

# replace n.d. with NA
pest_Results[pest_Results == "n.d."] <- NA

# find our cut points
LS_row <- which(pest_Results == "Large Scale", arr.ind=TRUE)[1]
bottom_row <- which(pest_Results == "Results are in ppb.", arr.ind=TRUE)[1] #find regex solution Results are in *


# cut out our data frames
LS_df <- pest_Results[1:(LS_row-1),]
LS_lookup <- pest_Results[LS_row:(LS_row+3),]



#######################################################
# LIMIT FINDER FUNCTION
#######################################################
limit_finder <- function(df, search, lookup, scale){
  
  # find where samples say <loq
  loqVals <- data.frame(which(df == search, arr.ind=TRUE))
  
  if(length(loqVals$row>0)){
    
    # pull out mass and lod and do out the division
    mass <- as.numeric(df$Mass..g.[loqVals$row])
    scaleNum <- ifelse(search==">ULOQ", 3, 1) # convert scale into row index

    lod <- as.numeric(lookup[scaleNum,loqVals$col])
    loq <- as.numeric(lookup[2,loqVals$col])
    
    # calculate loq for each chem
    lod_scale <- round(lod/mass, digits = 2)
    loq_scale <- round(loq/mass, digits = 2)
    
    # IF ULOQ  
    if (search == ">ULOQ"){
      
      # assign lod_scale to index where lod_scale was found
      for(i in 1:length(lod_scale)){
        val <- paste0(search, ", >", lod_scale[i])
        df[loqVals$row[i], loqVals$col[i]] <- val
      }
    }
    
    # IF LOQ
    if (search == "<LOQ"){
      
      # assign loq to index where loq was found
      for(i in 1:length(lod_scale)){
        val <- paste0(search, ", ", lod_scale[i], " - ", loq_scale[i])
        df[loqVals$row[i], loqVals$col[i]] <- val
      }
    }
    
  }
  return(df)
}
#######################################################

LS_df <- limit_finder(df = LS_df, search = "<LOQ", lookup = LS_lookup)
LS_df <- limit_finder(df = LS_df, search = ">ULOQ", lookup = LS_lookup)

pest_df <- dplyr::select(LS_df, -Raw.File.Name, -Beekeeper, -Vt_township, -Yard_name, -Vt_township, -Latitude, -Longitude, -Date.collected)


df_out <- merge(x = pest_df, y = field_data, all.x = T, by = c("Sample.ID.1", "Sample.ID.2"))

write.csv(df_out, "vbl_pesticide_results_2022.csv")

#ifelse(pest_df$Sample.ID.2 == field_data[17:64,]$Sample.ID.2, T, F)















# Cornell Results to long form 
pest_df_long <- melt(pest_df, 
                     id.vars = c("Date.collected", "Beekeeper","Sample.ID.1", "Sample.ID.2", "Mass..g."))

# changing column names 
pest_df_long_colnames <- c("date", "beekeeper", "sample" ,"sample_type", "mass", "pesticide_name", "value")

# add column names
colnames(pest_df_long) <- pest_df_long_colnames

# show positive samples
detections2022 <- pest_df_long[!is.na(pest_df_long$value), ]












########################################################################################################
###############################  Create A Table  #######################################################
########################################################################################################

# remove value as NAs
pest_df_long_Clean <- pest_df_long[!is.na(pest_df_long$value),]

# select based on "Plant Tissue", "Pollen (trap)"
pest2022 <- pest_df_long_Clean[pest_df_long_Clean$sample_type %in% c("Plant Tissue", "Pollen (trap)"),]


pest_summary <- pest2022 %>% # operate on the dataframe (ds_2021) and assign to new object (pltN)
  group_by(sample_type, pesticide_name) %>% # pick variables to group by
  summarise(

    n = length(value),
    
  ) 



pest_summary_DF <- pest2022 %>% # operate on the dataframe (ds_2021) and assign to new object (pltN)
  group_by(sample_type, sample) %>% # pick variables to group by
  summarise(
    
    n = length(value),
    
  ) 



pest_summary_DF %>%
  group_by(sample_type) %>%
  summarise(
    mean = mean(n),
  )
  



# END CORNELL DATA CLEANING 2022


