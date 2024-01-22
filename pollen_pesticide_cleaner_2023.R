
# Cornell Pesticide Data Analysis 

library(tidyverse)
library(dplyr)
library(ggplot2)
library(reshape2)
library(lubridate)

setwd("~/Documents/GitHub/pesticide_data")


# Read in Cornell Results Dataset 2022
pest_Results <- read.csv("data/2023_pesticide_pollen.csv", header = TRUE, 
                         skip = 2, stringsAsFactors = FALSE)


field_data <- read.csv("data/2023_pesticide_field_data.csv", header = TRUE, 
                       stringsAsFactors = FALSE)


###############################################################################
# Cleaning Cornell Results Dataset
###############################################################################

# replace n.d. with NA
pest_Results[pest_Results == "n.d."] <- NA

# find our cut points
LS_row <- which(pest_Results == "Large Scale", arr.ind=TRUE)[1]
bottom_row <- which(pest_Results == "n.d. = not detected (<LOD)", arr.ind=TRUE)[1] #find regex solution Results are in *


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
    mass <- as.numeric(df$Sample.Weight..g.[loqVals$row])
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



# make date object
field_data$Date_collected <- as.Date(x = field_data$Date_collected, format = "%d-%b")
year(field_data$Date_collected) <- 2023
LS_df$Sample.ID.3 <- as.Date(x = LS_df$Sample.ID.3, format = "%m/%d/%y")

# change column name before merge
names(LS_df)[names(LS_df) == 'Sample.ID.3'] <- 'Date_collected'




df_out <- merge(x = LS_df, y = field_data, all.x = T, by = c("Sample.ID.1", "Date_collected"))

write.csv(df_out, "data/clean_data/vbl_pesticide_results_2023_pollen.csv")














# END CORNELL DATA CLEANING 2022


