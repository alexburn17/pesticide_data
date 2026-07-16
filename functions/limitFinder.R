library(tidyverse)
library(dplyr)
library(ggplot2)
library(reshape2)
library(lubridate)

#######################################################
# LIMIT FINDER FUNCTION
#######################################################
limit_finder <- function(df, search, lookup, scale){
  
  # find where samples say <loq
  loqVals <- data.frame(which(df == search, arr.ind=TRUE))

  
  if(length(loqVals$row>0)){
    
    # pull out mass and lod and do out the division
    mass <- as.numeric(df$Weight..g.[loqVals$row])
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

