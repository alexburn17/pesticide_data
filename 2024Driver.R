
# Cornell Pesticide Data Analysis 

library(tidyverse)
library(dplyr)
library(ggplot2)
library(reshape2)
library(lubridate)
library(upscaler)

setwd("~/Documents/GitHub/pesticide_data")


# Read in Cornell Results Dataset 2024
pest_Results <- read.csv("data/Pest_2024/2024_Pest_Pollen.csv", header = TRUE, 
                         skip = 2, stringsAsFactors = FALSE)

field_data <- read.csv("data/Pest_2024/2024_field_data_pest.csv", header = TRUE, 
                        stringsAsFactors = FALSE)

field_data25 <- read.csv("data/Pest_2024/2025_field_data_pest.csv", header = TRUE, 
                        stringsAsFactors = FALSE)


field_data <- rbind(field_data, field_data25)



###############################################################################
# Cleaning Cornell Results Dataset
###############################################################################

source_batch("functions") # source functions

# replace n.d. with NA
pest_Results[pest_Results == "n.d."] <- NA

# find our cut points
LS_row <- which(pest_Results == "LOD (ng per sample)", arr.ind=TRUE)[1]
bottom_row <- which(pest_Results == "n.d. = not detected (<LOD)", arr.ind=TRUE)[1] #find regex solution Results are in *

# cut out our data frames
LS_df <- pest_Results[1:(LS_row-1),]
LS_lookup <- pest_Results[LS_row:(LS_row+3),]


LS_df <- limit_finder(df = LS_df, search = "<LOQ", lookup = LS_lookup)
LS_df <- limit_finder(df = LS_df, search = ">ULOQ", lookup = LS_lookup)


# change column name before merge
names(LS_df)[names(LS_df) == 'Sample_ID.3'] <- 'Sample.ID'

# merge field data and pesticide results
df_out <- merge(x = LS_df, y = field_data, all.x = T, by = c("Sample.ID"))

# write out clean data
#write.csv(df_out, "data/clean_data/vbl_pesticide_results_2024_pollen.csv")

pollen24_numeric <- return_to_numeric(df_out)

table(pollen24_numeric$Year_collected)

vars <- c(
  "Weight.g.",
  "Sample_Type",
  "brand",
  "Year_collected",
  "Month_assigned",
  "Beekeeper",
  "Email",
  "Phone.number",
  "Yard_name",
  "County",
  "Address",
  "Latitude",
  "Longitude",
  "Trap.Start.Date",
  "Trap.End.Date",
  "Notes",
  "Sample.ID",
  "Raw.File.Name",
  "Batch.ID",
  "Sample_ID.1",
  "Sample_ID.2",
  "Sample_ID.4",
  "Sample_ID.5",
  "Weight..g."
)

# make long form
pollen_df_long24 <- melt(pollen24_numeric, 
                       id.vars = vars)

# change var names
names(pollen_df_long24)[names(pollen_df_long24) == 'variable'] <- 'pesticide'
names(pollen_df_long24)[names(pollen_df_long24) == 'value'] <- 'pest_amount'

# only pos
detections2024pollen <- pollen_df_long24[!is.na(pollen_df_long24$pest_amount), ]

# simplify data set
detections2024pollen <- dplyr::select(detections2024pollen, Sample.ID, Year_collected, Beekeeper, pesticide, pest_amount)

# remove 2023s
detections2024pollen <- detections2024pollen[!detections2024pollen$Year_collected == 2023,]

detections2024pollen$pest_amount <- as.numeric(detections2024pollen$pest_amount)



# seperate years
detections2024 <- detections2024pollen[detections2024pollen$Year_collected == 2024,]
detections2025 <- detections2024pollen[detections2024pollen$Year_collected == 2025,]

pesticide_lookup <- tribble(
  ~pesticide, ~pesticide_group,
  "Acetamiprid", "Neonicotinoid",
  "Clothianidin", "Neonicotinoid",
  "Imidacloprid", "Neonicotinoid",
  
  "Carbaryl", "Insecticide",
  "Chlorantraniliprole", "Insecticide",
  "Phosmet", "Insecticide",
  
  "Atrazine", "Herbicide",
  "Diuron", "Herbicide",
  "Metolachlor", "Herbicide",
  "Prometryn", "Herbicide",
  "Propazine", "Herbicide",
  "Tebuthiuron", "Herbicide",
  
  "Azoxystrobin", "Fungicide",
  "Boscalid", "Fungicide",
  "Difenoconazole", "Fungicide",
  "Fenamidone", "Fungicide",
  "Fluopyram", "Fungicide",
  "Fluoxastrobin", "Fungicide",
  "Metalaxyl", "Fungicide",
  "Myclobutanil", "Fungicide",
  "Penthiopyrad", "Fungicide",
  "Picoxystrobin", "Fungicide",
  "Propiconazole", "Fungicide",
  "Pyraclostrobin", "Fungicide",
  "Thiabendazole", "Fungicide",
  "Thiophanate.methyl", "Fungicide",
  "Trifloxystrobin", "Fungicide",
  
  "Coumaphos.oxon", "Miticide",
  "X.E..Fenpyroximate", "Miticide",
  "X2.4.Dimethylaniline", "Miticide",
  "N...2.4.Dimethylphenyl..N.methylformamidine", "Miticide",
  
  "Piperonyl.butoxide", "Synergist"
)



group_summary24 <- summarize_pesticide_groups(
  data = detections2024,
  lookup = pesticide_lookup
)

group_summary24


group_summary25 <- summarize_pesticide_groups(
  data = detections2025,
  lookup = pesticide_lookup
)

group_summary25

write.csv(group_summary24, "group_summary24.csv")
write.csv(group_summary25, "group_summary25.csv")


sum(group_summary24$n_detections)
