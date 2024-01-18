
# Cornell Pesticide Data Analysis 

library(tidyverse)
library(dplyr)
library(ggplot2)
library(reshape2)

setwd("~/Documents/GitHub/pesticide_data")


## Reading in datasets 


# Read in Cornell Results Dataset 2023
pollen <- read.csv("vbl_pesticide_results_2023_pollen.csv", header = TRUE, 
                         stringsAsFactors = FALSE)

plant <- read.csv("vbl_pesticide_results_2023_plant.csv", header = TRUE, 
                       stringsAsFactors = FALSE)




#bind_rows(pollen, plant)
#pollen$X2.4.DMPF
