
# Cornell Pesticide Data Analysis 

library(tidyverse)
library(dplyr)
library(ggplot2)
library(reshape2)

setwd("~/Documents/GitHub/pesticide_data")


## Reading in datasets 


# Read in Cornell Results Dataset 2021
pest_Results <- read.csv("data/PesticideResults2021.csv", header = TRUE, 
                         stringsAsFactors = FALSE)

field_data <- read.csv("data/2021_2022_pesticide_fieldData.csv", header = TRUE, 
                         stringsAsFactors = FALSE)





###############################################################################
# Cleaning Cornell Results Dataset
###############################################################################

# replace n.d. with NA
pest_Results[pest_Results == "n.d."] <- NA

# find our cut points
LS_row <- which(pest_Results == "Large Scale", arr.ind=TRUE)[1]
SS_row <- which(pest_Results == "Small Scale", arr.ind=TRUE)[1]
SS_filename_row <- which(pest_Results == "File Name", arr.ind=TRUE)[1]
bottom_row <- which(pest_Results == "Results are in ppb.", arr.ind=TRUE)[1] #find regex solution Results are in *

# cut out our data frames
LS_df <- pest_Results[1:(LS_row-1),]
SS_df <- pest_Results[(SS_filename_row+1):(SS_row-1),]

# cut out look up tables
LS_lookup <- pest_Results[LS_row:(LS_row+3),]
SS_lookup <- pest_Results[SS_row:(SS_row+3),]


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
SS_df <- limit_finder(df = SS_df, search = "<LOQ", lookup = SS_lookup)
LS_df <- limit_finder(df = LS_df, search = ">ULOQ", lookup = LS_lookup)
SS_df <- limit_finder(df = SS_df, search = ">ULOQ", lookup = SS_lookup)

# append dataframes
pest_df <- rbind(LS_df, SS_df)

# create small scale/large scale column
pest_df$scale <- ifelse(pest_df$Mass..g. < 1, "small", "large")

#getting rid of column "X'
pest_df$X <- NULL

pest_df <- dplyr::select(pest_df, -File.Name)



df_out <- merge(x = pest_df, y = field_data, all.x = T, by = c("Sample.ID.1"))

write.csv(df_out, "vbl_pesticide_results_2021.csv")















# Cornell Results to long form 
pest_df_long <- melt(pest_df, 
                     id.vars = c("File.Name", "Client.ID1", "Client.ID2", "Mass..g.", "scale"))

# changing column names for coding clarity
colnames(pest_df_long) # original column names
pest_df_long_colnames <- c("file_name", "client_ID1", "client_ID2", "mass_g", "scale", "pesticide_name", "value")

colnames(pest_df_long) <- pest_df_long_colnames

# show positive samples
detections2021 <- pest_df_long[!is.na(pest_df_long$value), ]





# END CORNELL DATA CLEANING 2021












