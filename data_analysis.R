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

