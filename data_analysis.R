# Cornell Pesticide Data Analysis 2021-2023
# P. Alexander Burnham and Samantha A. Alger
# 19 January 2023


library(tidyverse)
library(dplyr)
library(ggplot2)
library(reshape2)
library(car)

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

crops <- read.csv("data/vbl_crop_properties_2021_2023.csv", header = TRUE, 
                   stringsAsFactors = FALSE)

codes <- read.csv("data/CDL_codes_names_colors.csv", header = TRUE, 
                   stringsAsFactors = FALSE)

# complete cases for codes
codes <- codes[!codes$Class_Names== " ",]

codes$Class_Names

# remove Dunn (not in VT)
pollen23 <- pollen23[!pollen23$Beekeeper == "Frederick Dunn", ]
plant23 <- plant23[!plant23$Sample_Type == "Frederick Dunn", ]


# remove unneeded cols
crops <- dplyr::select(crops, -result_id, -original_id, -sample_id_2, -sample_id_3, -sample_mass_g, 
       -other_mass_g, -sample_type, -date_collected, -year_collected, 
       -result_date, -hive_count, -yard_name, -vt_township)

# create crop dataframe
totalCrops <- crops
totalCrops <- totalCrops[, colSums(totalCrops != 0, na.rm = TRUE) > 0]

crops$row_crop_cont <- crops$Corn + crops$Soybeans

crops <- dplyr::select(crops, Batch.ID, row_crop_cont, Corn)

pollen23 <- merge(x = pollen23, y = crops, all.x = T, by = "Batch.ID")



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
pollen23_numeric <- dplyr::select(pollen23_numeric, -X)
plant23_numeric <- dplyr::select(plant23_numeric, -X)

pollen_df_long23 <- melt(pollen23_numeric, 
                       id.vars = c("Sample.ID.1", "Raw.File.Name", "Batch.ID", "Sample.ID.2", "Sample.Weight..g.", "Date_collected", "Year_collected", 
                                   "Beekeeper", "Yard_name", "Vt_township", "Latitude", "Longitude", "Sample_Type", "X..hives", "Weight.g.", "Plant.Species", "Notes", "Row_crop_site", "row_crop_cont", "Corn"))

plant_df_long23 <- melt(plant23_numeric, 
                         id.vars = c("Sample.ID.1", "Raw.File.Name", "Batch.ID", "Sample.ID.2", "Sample.ID.3", "Sample.Weight..g.", "Date_collected", "Year_collected", 
                                     "Beekeeper", "Yard_name", "Vt_township", "Latitude", "Longitude", "Sample_Type", "X..hives", "Weight.g.", "Plant.Species", "Notes", "Row_crop_site", "scale"))


#x <- plant_df_long23[plant_df_long23$variable == "Clothianidin",]
#x[!is.na(x$value),]

# rename columns
names(pollen_df_long23)[names(pollen_df_long23) == 'variable'] <- 'pesticide'
names(pollen_df_long23)[names(pollen_df_long23) == 'value'] <- 'pest_amount'
names(plant_df_long23)[names(plant_df_long23) == 'variable'] <- 'pesticide'
names(plant_df_long23)[names(plant_df_long23) == 'value'] <- 'pest_amount'



# show positive samples
#detections2022 <- pest_df_long22[!is.na(pest_df_long22$value), ]


length(table(plant_df_long23$Batch.ID))



# make sure only plant and pollen data are used
pollen2023 <- pollen_df_long23[pollen_df_long23$Sample_Type == "Pollen", ]
plants2023 <- plant_df_long23[plant_df_long23$Sample_Type == "Plant", ]



# create planting window var
pollen2023$Date_collected <- as.Date(pollen2023$Date_collected, "%m/%d/%y")
pollen2023$plantingWindow <- ifelse(month(pollen2023$Date_collected) == 5, "Planting Window", "After Planting")


pollen23_numeric

# make numeric
pollen2023$pest_amount <- as.numeric(pollen2023$pest_amount)
plants2023$pest_amount <- as.numeric(plants2023$pest_amount)

# show positive samples
detections2023pollen <- pollen2023[!is.na(pollen2023$pest_amount), ]
detections2023plants <- plants2023[!is.na(plants2023$pest_amount), ]






# number of detections in pollen by chemical
pollen_count <- detections2023pollen %>% # operate on the dataframe (ds_2021) and assign to new object (pltN)
  group_by(pesticide) %>% # pick variables to group by
  summarise(
    n = length(pest_amount),
    mean = mean(pest_amount, na.rm = T),
    min = min(pest_amount, na.rm = T),
    max = max(pest_amount, na.rm = T)
  ) 

sum(pollen_count$n) #number of detections
length(pollen_count$n) #number of pesticides


length(unique(detections2023pollen$Sample.ID.1)) # number of samples



# make wide form for nmds:




library(dplyr)
library(tidyr)


# make dataset wide form for multivar
pest_wide_pollen <- detections2023pollen %>%
  pivot_wider(
    names_from = pesticide,
    values_from = pest_amount,
    values_fill = list(pest_amount = 0)
  )
pest_wide_pollen


# names of pesticides
pest_cols <- unique(detections2023pollen$pesticide)

# create new vars
pest_wide <- pest_wide_pollen %>%
  mutate(
    pesticide_richness = rowSums(select(., all_of(pest_cols)) > 0, na.rm = TRUE),
    pesticide_load = rowSums(select(., all_of(pest_cols)), na.rm = TRUE)
  )



# NMDS
library(dplyr)
library(vegan)
library(ggplot2)
library(grid)

pest_mat <- pest_wide %>%
  select(all_of(pest_cols)) %>%
  mutate(across(everything(), as.numeric)) %>%
  mutate(across(everything(), log1p))

set.seed(123)
nmds <- metaMDS(
  pest_mat,
  distance = "bray",
  k = 2,
  trymax = 100,
  autotransform = FALSE
)

site_scores <- as.data.frame(scores(nmds, display = "sites"))

plot_dat <- bind_cols(
  pest_wide %>% select(Sample.ID.1, Row_crop_site),
  site_scores
)

vec_fit <- envfit(nmds, pest_mat, permutations = 999)

vec_scores <- as.data.frame(scores(vec_fit, display = "vectors"))
vec_scores$variable <- rownames(vec_scores)
vec_scores$pval <- vec_fit$vectors$pvals
vec_scores_sig <- vec_scores %>%
  filter(pval <= 0.05)


arrow_mult <- 1.5

ggplot(plot_dat, aes(x = NMDS1, y = NMDS2, color = Row_crop_site)) +
  geom_point(size = 3) +
  stat_ellipse(linewidth = 1) +
  geom_segment(
    data = vec_scores_sig,
    aes(
      x = 0, y = 0,
      xend = NMDS1 * arrow_mult,
      yend = NMDS2 * arrow_mult
    ),
    arrow = arrow(length = unit(0.2, "cm")),
    inherit.aes = FALSE
  ) +
  geom_text(
    data = vec_scores_sig,
    aes(
      x = NMDS1 * arrow_mult,
      y = NMDS2 * arrow_mult,
      label = variable
    ),
    inherit.aes = FALSE,
    size = 4
  ) +
  theme_bw()

adonis2(pest_mat ~ Row_crop_site, data = pest_wide, method = "bray")


tosi <- read.csv("data/TosiLethal.csv", header = TRUE, 
                  stringsAsFactors = FALSE, skip = 1)
class <- dplyr::select(tosi, Pesticide.name, Pesticide.type)
names(class)[1] <- "pesticide"


# merge land use data in
pest_wide$Corn <- NULL
pestCrop <- merge(x = pest_wide, y = totalCrops, all.x = T, by = "Batch.ID")



mod <- glm(data = pestCrop, pesticide_richness ~ Open.Water + Developed.High.Intensity + Grassland.Pasture + Developed.High.Intensity + Corn + Deciduous.Forest + Herbaceous.Wetlands, family = "poisson")
Anova(mod)


mod2 <- lm(data = pestCrop, log10(pesticide_load+1) ~ Open.Water + Developed.High.Intensity + Grassland.Pasture + Developed.High.Intensity + Corn + Deciduous.Forest + Herbaceous.Wetlands)
Anova(mod2)
summary(mod2)

colSums(totalCrops[-1])


#PCA
cropNames <- names(totalCrops[-1])

land_mat <- pestCrop %>%
  select(all_of(cropNames)) %>%
  na.omit()

land_pca <- prcomp(land_mat, center = TRUE, scale. = F)
summary(land_pca)


sort(land_pca$rotation[,2])

pc_scores <- as.data.frame(land_pca$x)

dat_pca <- pestCrop %>%
  filter(complete.cases(select(., all_of(cropNames)))) %>%
  bind_cols(pc_scores)


mod <- glm(data = dat_pca, pesticide_richness ~ PC1 + PC2 + PC3, family = "poisson")
Anova(mod)
summary(mod)


mod2 <- lm(data = dat_pca, log10(pesticide_load+1) ~ PC1 + PC2 + PC3)
Anova(mod2)
summary(mod2)



#

library(terra)

cdl <- rast("data/2023_30m_cdls/2023_30m_cdls.tif")
vt  <- vect("data/2023_30m_cdls/FS_VCGI_OPENDATA_Boundary_BNDHASH_poly_vtbnd_SP_v1.shp")

# project boundary to match raster
vt_5070 <- project(vt, crs(cdl))

# 2 miles in meters
radius_m <- 3218.69

# buffer Vermont so border windows are computed correctly
vt_buf <- buffer(vt_5070, width = radius_m)

# crop first for speed
cdl_crop <- crop(cdl, vt_buf)

# make naming codes
lut2 <- codes %>%
  mutate(model_name = make.names(Class_Names, unique = TRUE))

# naming descrpencies fixed
lut2[lut2$model_name == "Barren.1",]$model_name <- "Barren_1"
lut2[lut2$model_name == "Shrubland.1",]$model_name <- "Shrubland_1"
lut2[lut2$model_name == "Grass.Pasture",]$model_name <- "Grassland.Pasture"

# filter only used var names
lut_use <- lut2 %>%
  filter(model_name %in% cropNames)

# clean it up
crop_codes <- lut_use
crop_codes$Class_Names <- NULL
names(crop_codes)[2] <- "Use"



w <- focalMat(cdl_crop, d = radius_m, type = "circle")







# remove value as NAs
#pollen2023_Pos <- pollen2023[!is.na(pollen2023$pest_amount),]




# add sample to count
pest_summary23 <- merge(x = pollen_count, y = class, all.x = T, by = "pesticide")
pest_summary23





# detection and load of pesticides on flowers
ggplot(pest_summary23) +
  geom_bar(aes(x=pesticide, y=n, fill = Pesticide.type),  stat="identity") +
  theme_classic(base_size = 18) +
  ylab("# Pesticide Detections/Sample") + # y axis label
  xlab(NULL) + # x axis label
  scale_x_discrete(guide = guide_axis(angle = 45)) +  
  theme(legend.position = "top",
        legend.text = element_text(size=18)) +
  scale_y_continuous(
    sec.axis = sec_axis(~.*17, name = "Average Detected (ppb)")) +  expand_limits(y = c(0, 50))



  annotate(geom = "point", x=c(1:7), y=(nums$max/17), color="#9E519F", shape = 18, size = 9) +
  theme( axis.line.y.right = element_line(color = "#9E519F"), 
         axis.ticks.y.right = element_line(color = "#9E519F"),
         axis.text.y.right = element_text(color = "#9E519F"),
         axis.title.y.right = element_text(color = "#9E519F"))



# create date structure
detections2023pollen$date <- as.Date(x = detections2023pollen$Date_collected, format = c("%Y-%m-%d"))

# marke neonics
detections2023pollen$type <- ifelse(detections2023pollen$pesticide == "Clothianidin"| detections2023pollen$pesticide == 'Imidacloprid' | detections2023pollen$pesticide == "Acetamiprid" | detections2023pollen$pesticide == "Thiamethoxam", "Neonic.", "Other")


ggplot(detections2023pollen, aes(x=date, y=pest_amount, color=type)) +
  geom_point(size=3.5) +
  ylab("Neonic Detections (ppb)") + # y axis label
  xlab("Date") + # x axis label
  labs(color = "Pesticide Type:") +
  theme_minimal(base_size = 17) +
  theme(legend.position = "top",
        legend.text = element_text(size=17)) +
  geom_smooth(method='lm') +
  scale_color_manual(values = c("#5071A0", "#E77624"))+
  scale_y_log10()






#remove 'Soy bloom' and 'Corn tassel' from plant data
plants2023NoCrops <- detections2023plants[!detections2023plants$Plant.Species == "corn tassel", ]
plants2023NoCrops <- plants2023NoCrops[!plants2023NoCrops$Plant.Species == "soy bloom", ]

# number of detections in plants by chemical (soy and corn excluded)
plant_count <- plants2023NoCrops %>% # operate on the dataframe (ds_2021) and assign to new object (pltN)
  group_by(pesticide) %>% # pick variables to group by
  summarise(
    n = length(pest_amount),
    mean = mean(pest_amount, na.rm = T),
    min = min(pest_amount, na.rm = T),
    max = max(pest_amount, na.rm = T)
  ) 

plant_count # add table here

length(unique(plants2023NoCrops$Sample.ID.1))

# percentage of plants with neonics, excluding soy and corn (I think only CLOTH was found on plants)

# only neonics
neonic <- filter(pollen2023, pesticide == "Clothianidin"| pesticide == 'Imidacloprid' | pesticide == "Acetamiprid" | pesticide == "Thiamethoxam")

#only neonics for plants
neonicplants <- filter(plants2023, pesticide == "Clothianidin"| pesticide == 'Imidacloprid' | pesticide == "Acetamiprid" | pesticide == "Thiamethoxam")

#remove 'Soy bloom' and 'Corn tassel' from plant data
neonicPlants2023NoCrops <- neonicplants[!neonicplants$Plant.Species == "corn tassel", ]
neonicPlants2023NoCrops <- neonicPlants2023NoCrops[!neonicPlants2023NoCrops$Plant.Species == "soy bloom", ]

# factor and change factor level order
neonic$plantingWindow <- factor(neonic$plantingWindow, levels = c("Planting Window", "After Planting"))
neonic$Row_crop_site <- factor(neonic$Row_crop_site, levels = c("Y", "N"))

# replace NA with 0
neonic$pest_amount[is.na(neonic$pest_amount)] <- 0


# find samples with neonics
neo_sum <- neonic %>% # operate on the dataframe (ds_2021) and assign to new object (pltN)
  group_by(Batch.ID, Row_crop_site) %>% # pick variables to group by
  summarise(
    n = sum(pest_amount, na.rm = T),
  ) 

neo_sumPlants <- neonicPlants2023NoCrops %>% # operate on the dataframe (ds_2021) and assign to new object (pltN)
  group_by(Batch.ID, Row_crop_site) %>% # pick variables to group by
  summarise(
    n = sum(pest_amount, na.rm = T),
  ) 

posNic <- neonic[neonic$pest_amount > 0,]

# find samples with neonics
neo_yrd <- posNic %>% # operate on the dataframe (ds_2021) and assign to new object (pltN)
  group_by(Yard_name) %>% # pick variables to group by
  summarise(
    n = length(pest_amount),
  ) 

# neonic stats
sum(neo_yrd$n) # positive for neonics
min(posNic$pest_amount)
max(posNic$pest_amount)


# calculate neonic presence absence for pollen samples
neo_sum$neoPres <- ifelse(neo_sum$n > 0, 1, 0)
percentSamplesNeo <- sum(neo_sum$neoPres)/length(neo_sum$neoPres) * 100
percentSamplesNeo
neo_sum_Y <- neo_sum[neo_sum$Row_crop_site == "Y",]
percentInRowCropNeo <- sum(neo_sum_Y$neoPres)/length(neo_sum_Y$neoPres) * 100
sum(neo_sum_Y$neoPres)
length(neo_sum_Y$neoPres)
percentInRowCropNeo

# calculate neonic presence absence for plant samples
neo_sumPlants$neoPres <- ifelse(neo_sumPlants$n > 0, 1, 0)
percentSamplesNeoPlants <- sum(neo_sumPlants$neoPres)/length(neo_sumPlants$neoPres) * 100
percentSamplesNeoPlants
sum(neo_sumPlants$neoPres)
length(neo_sumPlants$neoPres)
neo_sum_Yplants <- neo_sumPlants[neo_sumPlants$Row_crop_site == "Y",]
percentInRowCropNeoPlants <- sum(neo_sum_Yplants$neoPres)/length(neo_sum_Yplants$neoPres) * 100
percentInRowCropNeoPlants

pollen23 %>% # operate on the dataframe (ds_2021) and assign to new object (pltN)
  group_by(Beekeeper) %>% # pick variables to group by
  summarise(
    n = length(unique(Yard_name)),
  ) 


length(table(pollen23$Beekeeper)) # beekeepers
length(table(pollen23$Yard_name)) # Apiaries


##############################################################################
# Pollen Figures
##############################################################################

neonic$cornPres <- ifelse(neonic$row_crop_cont > 0.05, "High Crop", "Low Crop")
pollen23$cornPres <- ifelse(pollen23$row_crop_cont > 0.05, "High Crop", "Low Crop")
CloThi <- filter(neonic, pesticide == "Clothianidin"| pesticide == "Thiamethoxam")


# find samples with neonics
cloThi_sum <- CloThi %>% # operate on the dataframe (ds_2021) and assign to new object (pltN)
  group_by(Batch.ID, Row_crop_site, plantingWindow) %>% # pick variables to group by
  summarise(
    ppb = sum(pest_amount, na.rm = T),
  ) 


# grouped boxplot
ggplot(cloThi_sum, aes(x=plantingWindow, y=ppb, fill=Row_crop_site)) + 
  geom_boxplot(size=1, outlier.shape = NA) +
  geom_point(aes(fill = Row_crop_site), size = 5, shape = 21, position = position_jitterdodge()) +
  ylab("THIX + CLO (ppb)") + # y axis label
  xlab("Sampling Period") + # x axis label
  labs(fill = "Row Crop Present:")+
  theme_minimal(base_size = 17) + # size of the text and label ticks
  theme(legend.position = c(.85,.8), legend.key.size = unit(1.3, 'cm'),
        legend.text = element_text(size=17)) + # place the legend at the top
  scale_fill_manual(values = c("#9E519F","#519E9A"))


# grouped boxplot
ggplot(neonic, aes(x=plantingWindow, y=pest_amount, fill=Row_crop_site)) + 
  geom_boxplot(size=1, outlier.shape = NA) +
  geom_point(aes(fill = Row_crop_site), size = 5, shape = 21, position = position_jitterdodge()) +
  ylab("Neonic Detections (ppb)") + # y axis label
  xlab("Sampling Period") + # x axis label
  labs(fill = "Row Crop Present:")+
  theme_minimal(base_size = 17) + # size of the text and label ticks
  theme(legend.position = c(.85,.8), legend.key.size = unit(1.3, 'cm'),
        legend.text = element_text(size=17)) + # place the legend at the top
  scale_fill_manual(values = c("#9E519F","#519E9A")) 



# grouped boxplot
ggplot(neonic, aes(x=Row_crop_site, y=pest_amount, fill=pesticide)) + 
  geom_boxplot(size=1, outlier.shape = NA) +
  geom_point(aes(fill = pesticide), size = 5, shape = 21, position = position_jitterdodge(jitter.width = 4, jitter.height = .1)) +
  ylab("Neonic Detections (ppb)") + # y axis label
  xlab("Row Crop Present") + # x axis label
  labs(fill = "Neonicotinoids:")+
  theme_minimal(base_size = 17) + # size of the text and label ticks
  theme(legend.position = c(.85,.8), legend.key.size = unit(1.3, 'cm'),
        legend.text = element_text(size=17)) + # place the legend at the top
  scale_fill_manual(values = c("#9E519F","#519E9A", "#E77624","#5071A0"))


clrs <- c("#5071A0", "#E77624", "#EE2E27", "#9E519F","#519E9A")



neonic_tc <- neonic[neonic$pesticide == "Thiamethoxam" | neonic$pesticide == "Clothianidin",]

ggplot(neonic_tc, aes(x=row_crop_cont, y=pest_amount, color=pesticide)) +
  geom_point(size=4) +
  ylab("Neonic Detections (ppb)") + # y axis label
  xlab("% Corn Cover") + # x axis label
  labs(color = "Neonicotinoids:") +
  theme_minimal(base_size = 17) +
  theme(legend.position = c(.85,.8),
      legend.text = element_text(size=17)) +
  geom_smooth(method='lm') +
  scale_color_manual(values = c("#5071A0", "#E77624")) +
  scale_x_continuous(labels = scales::percent)



# Clothianidin by corn
x <- lm(data = neonic[neonic$pesticide == "Clothianidin",], log10(pest_amount+1) ~ row_crop_cont)
Anova(x)

# Thiamethoxam by Corn
x <- lm(data = neonic[neonic$pesticide == "Thiamethoxam",], log10(pest_amount+1) ~ row_crop_cont)
Anova(x)

# both pesticides by corn
x <- lm(data = neonic_tc, log10(pest_amount+1) ~ row_crop_cont)
Anova(x)


# were sites high or low crop
colSums(table(pollen23$Yard_name,pollen23$cornPres)==0)


#####################################################################################################
# REPEAT ABOVE FIGURE WITH ANALYTICAL CORN VALUES


# find samples with neonics
cloThi_sum <- CloThi %>% # operate on the dataframe (ds_2021) and assign to new object (pltN)
  group_by(Batch.ID, cornPres, plantingWindow) %>% # pick variables to group by
  summarise(
    ppb = sum(pest_amount, na.rm = T),
  ) 


# grouped boxplot
ggplot(cloThi_sum, aes(x=plantingWindow, y=ppb, fill=cornPres)) + 
  geom_boxplot(size=1, outlier.shape = NA) +
  geom_point(aes(fill = cornPres), size = 5, shape = 21, position = position_jitterdodge()) +
  ylab("THIX + CLO (ppb)") + # y axis label
  xlab("Sampling Period") + # x axis label
  labs(fill = " ")+
  theme_minimal(base_size = 17) + # size of the text and label ticks
  theme(legend.position = c(.83,.9), legend.key.size = unit(1.3, 'cm'),
        legend.text = element_text(size=17)) + # place the legend at the top
  scale_fill_manual(values = c("#9E519F","#519E9A"))


# grouped boxplot
ggplot(neonic, aes(x=plantingWindow, y=pest_amount, fill=cornPres)) + 
  geom_boxplot(size=1, outlier.shape = NA) +
  geom_point(aes(fill = cornPres), size = 5, shape = 21, position = position_jitterdodge()) +
  ylab("Neonic Detections (ppb)") + # y axis label
  xlab("Sampling Period") + # x axis label
  labs(fill = " ")+
  theme_minimal(base_size = 17) + # size of the text and label ticks
  theme(legend.position = c(.85,.9), legend.key.size = unit(1.3, 'cm'),
        legend.text = element_text(size=17)) + # place the legend at the top
  scale_fill_manual(values = c("#9E519F","#519E9A")) 


# grouped boxplot
ggplot(neonic, aes(x=cornPres, y=pest_amount, fill=pesticide)) + 
  geom_boxplot(size=1, outlier.shape = NA) +
  geom_point(aes(fill = pesticide), size = 5, shape = 21, position = position_jitterdodge(jitter.width = 4, jitter.height = .1)) +
  ylab("Neonic Detections (ppb)") + # y axis label
  xlab(" ") + # x axis label
  labs(fill = "Neonicotinoids:")+
  theme_minimal(base_size = 17) + # size of the text and label ticks
  theme(legend.position = c(.85,.76), legend.key.size = unit(1.3, 'cm'),
        legend.text = element_text(size=17)) + # place the legend at the top
  scale_fill_manual(values = c("#9E519F","#519E9A", "#E77624","#5071A0"))

mean(pollen23$row_crop_cont, na.rm=T)

# beekeeper vs corn data
ggplot(pollen23[!pollen23$Row_crop_site=="?",], aes(x=Row_crop_site, y=row_crop_cont)) + 
  geom_boxplot(size=1, outlier.shape = NA) +
  geom_point(aes(color = Row_crop_site), size = 5, shape = 21, position = position_jitterdodge()) +
  ylab("% Row Crop Cover") + # y axis label
  xlab("Beekeeper Row Crop Classification") + # x axis label
  theme_minimal(base_size = 17) +
  theme(legend.position = c(8,8)) +
  scale_color_manual(values = c("black", "black")) +
  scale_y_continuous(labels = scales::percent)


# chemical richness
pollen_richness <- detections2023pollen %>% # operate on the dataframe (ds_2021) and assign to new object (pltN)
  group_by(Sample.ID.1, plantingWindow) %>% # pick variables to group by
  summarise(
    n = length(pest_amount),
    row_crop= mean(row_crop_cont, na.rm = T),
    min = min(pest_amount, na.rm = T),
    max = max(pest_amount, na.rm = T)
  ) 

m <- glm(data = pollen_richness, n ~ row_crop + plantingWindow, family = poisson())
summary(m)


ggplot(pollen_richness, aes(x=row_crop, y=n, color=plantingWindow)) +
  geom_point(size=4) +
  ylab("# Pesticide Detections") + # y axis label
  xlab("% Row Crop Cover") + # x axis label
  labs(color = NULL) +
  theme_minimal(base_size = 17) +
  theme(legend.position = "top",
        legend.text = element_text(size=17)) +
  geom_smooth(method='lm') +
  scale_color_manual(values = c("#5071A0", "#E77624")) +
  scale_x_continuous(labels = scales::percent)




########################################################################################################
###############################  Plants Figures  #######################################################
########################################################################################################

# factor and change factor level order
detections2023plants$date <- as.Date(detections2023plants$Date_collected, format = "%d-%b")
detections2023plants$plantingWindow <- ifelse(month(detections2023plants$date) == 5, "Planting Window", "After Planting")
detections2023plants$plantingWindow <- factor(detections2023plants$plantingWindow, levels = c("Planting Window", "After Planting"))

# mark neonics
detections2023plants$type <- ifelse(detections2023plants$pesticide == "Clothianidin"| detections2023plants$pesticide == 'Imidacloprid' | detections2023plants$pesticide == "Acetamiprid" | detections2023plants$pesticide == "Thiamethoxam", "Neonic.", "Other")

# remove corn and soy
detections2023plants_noCrop <- detections2023plants[!detections2023plants$Plant.Species=="corn tassel",]
detections2023plants_noCrop <- detections2023plants_noCrop[!detections2023plants_noCrop$Plant.Species=="soy bloom",]

# chemical richness
plant_richness <- detections2023plants_noCrop %>% # operate on the dataframe (ds_2021) 
  group_by(Plant.Species, type) %>% # pick variables to group by
  summarise(
    n = length(pest_amount),
    sample_n = length(unique(Sample.ID.1)),
    mean = mean(pest_amount, na.rm = T),
    min = min(pest_amount, na.rm = T),
    max = max(pest_amount, na.rm = T),
    out = n/sample_n
  ) 



nums <- detections2023plants_noCrop %>% # operate on the dataframe (ds_2021) 
  group_by(Plant.Species) %>% # pick variables to group by
  summarise(
    max = max(pest_amount),
  ) 


# detection and load of pesticides on flowers
ggplot(plant_richness) +
  geom_bar( aes(x=Plant.Species, y=out, fill=type), stat="identity") +
  theme_classic(base_size = 18) +
  ylab("# Pesticide Detections/Sample") + # y axis label
  xlab(NULL) + # x axis label
  labs(fill = NULL) +
  theme(legend.position = c(.8,.85),
        legend.text = element_text(size=18)) +
  scale_y_continuous(
    sec.axis = sec_axis(~.*17, name = "Average Detected (ppb)")) +
  scale_fill_manual(values = c("#E77624", "#519E9A")) +
  scale_x_discrete(guide = guide_axis(angle = 45)) +
  expand_limits(y = c(0, 10)) +
  annotate(geom = "point", x=c(1:7), y=(nums$max/17), color="#9E519F", shape = 18, size = 9) +
  theme( axis.line.y.right = element_line(color = "#9E519F"), 
         axis.ticks.y.right = element_line(color = "#9E519F"),
         axis.text.y.right = element_text(color = "#9E519F"),
         axis.title.y.right = element_text(color = "#9E519F"))



# mark neonics
detections2023plants$type <- ifelse(detections2023plants$pesticide == "Clothianidin"| detections2023plants$pesticide == 'Imidacloprid' | detections2023plants$pesticide == "Acetamiprid" | detections2023plants$pesticide == "Thiamethoxam", "Neonic.", "Other")

detections2023plants[detections2023plants$pest_amount > 0 & detections2023plants$type == "Neonic.",]

# number of detections in plants by chemical
detections2023plants %>% # operate on the dataframe (ds_2021) and assign to new object (pltN)
  group_by(Plant.Species, type) %>% # pick variables to group by
  summarise(
    n = length(pest_amount),
    n_sample = length(unique(Sample.ID.1)),
    mean = mean(pest_amount, na.rm = T),
    min = min(pest_amount, na.rm = T),
    max = max(pest_amount, na.rm = T)
  ) 



# apple (100%) N = 1, (mean = 7.88, min = 7.88, max = 7.88) (Clothianidin)
# corn (100%) N = 8, (mean = 3.13, min = 1.78, max = 7.53) (Clothianidin)
# dandelion (100%), N = 4, (mean = 4.22, min = 1.02, max = 8.23) (Clothianidin)

########################################################################################################
###############################  Create A Table  #######################################################
########################################################################################################



tosi <- read.csv("data/TosiLethal.csv", header = TRUE, 
                  stringsAsFactors = FALSE, skip = 1)
class <- dplyr::select(tosi, Pesticide.name, Pesticide.type)
names(class)[1] <- "pesticide"


# remove value as NAs
pollen2023_Pos <- pollen2023[!is.na(pollen2023$pest_amount),]


pest_summary23 <- pollen2023_Pos %>% # operate on the dataframe (ds_2021) and assign to new object (pltN)
  group_by(pesticide, ) %>% # pick variables to group by
  summarise(
    
    detections = length(pest_amount),
    max_ppb = max(pest_amount),
  ) 

# add sample to count
pest_summary23 <- merge(x = pest_summary23, y = class, all.x = T, by = "pesticide")

pest_summary23

count <- rbind(plant_count, pollen_count)



count$rounded <- round(count$mean, 3)
count$sample <- c(rep("Plant", length(plant_count$n)), rep("Pollen", length(pollen_count$n)))

countMerge <- merge(x = count, y = class, all.x = T, by = "pesticide")

# detections of chemcials for plants and pollen
paste("For Plants:", sum(plant_count$n), "detections of", length(plant_count$n), "chemicals")
paste("For Pollen:", sum(pollen_count$n), "detections of", length(pollen_count$n), "chemicals")

pollen_count

#write.csv(pest_summary23, "pest_summary23.csv")
#write.csv(countMerge, "pest_summary23.csv")



#########################
# Soil


soil <- plant23[plant23$Sample.ID.2 =="Soil ",]

soilDet <- soil[!is.na(soil$pest_amount),]
soilDet$type <- ifelse(soilDet$pesticide == "Clothianidin"| soilDet$pesticide == 'Imidacloprid' | soilDet$pesticide == "Acetamiprid" | soilDet$pesticide == "Thiamethoxam", "Neonic.", "Other")


soilNic <- soilDet[soilDet$type=="Neonic.",]

table(soilNic$Sample.ID.1)

min(soilNic$pest_amount)


setwd("/Users/pburnham/Documents/GitHub")
# Read in Cornell Results 2021-2023
social <- read.csv("NAPPC datasheet - Social Immunity Mark-recapture data.csv", header = TRUE, 
                     stringsAsFactors = FALSE)
library(dplyr)
social <- select(social, UBO_status, bee_survival_ratio_b.g)[complete.cases(select(social, UBO_status, bee_survival_ratio_b.g)),]

kruskal.test(social$bee_survival_ratio_b.g~social$UBO_status)


