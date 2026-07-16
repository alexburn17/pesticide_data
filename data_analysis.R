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


Colloss <- read.csv("data/2023Loss.csv", header = TRUE, 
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

# colony loss:
loss <- read.csv("data/2018_col_Loss.csv", header = TRUE, 
                  stringsAsFactors = FALSE)

# only active apiaries 
loss <- loss[loss$ColonyCount>0,]
loss <- loss[!is.na(loss$ColonyCount),]

# make numeric
loss$PerTotLoss <- as.numeric(loss$PerTotLoss)
loss$PerWintLoss <- as.numeric(loss$PerWintLoss)

# remove loss na:
loss <- loss[!is.na(loss$PerTotLoss),]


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


detections2023pollenMites <- detections2023pollen

detections2023pollen <- detections2023pollen[!detections2023pollen$pesticide == "X2.4.DMPF",]



detections2023pollen <- merge(x = detections2023pollen, y = Colloss, all.x = TRUE, by = "Yard_name")





# make dataset wide form for multivar
pest_wide_pollen <- detections2023pollen %>%
  pivot_wider(
    names_from = pesticide,
    values_from = pest_amount,
    values_fill = list(pest_amount = 0)
  )

# names of pesticides
pest_cols <- unique(detections2023pollen$pesticide)



# create new vars
pest_wide <- pest_wide_pollen %>%
  mutate(
    pesticide_richness = rowSums(select(., all_of(pest_cols)) > 0, na.rm = TRUE),
    pesticide_load = rowSums(select(., all_of(pest_cols)), na.rm = TRUE)
  )

# add loss to pest data wide
pest_wide_loss <- pest_wide[!is.na(pest_wide$percentLoss),]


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
  filter(pval <= 0.0001)



arrow_mult <- 1.5

ggplot(plot_dat, aes(x = NMDS1, y = NMDS2, color = Row_crop_site)) +
  geom_point(size = 3) +
  stat_ellipse(linewidth = 2) +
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
    size = 6
  ) +
  theme_minimal(base_size = 20) + 
  theme(legend.position = "top") +
  labs(color = "Row Crop Site:") +
  scale_color_manual(
    values = c("#9E519F", "#519E9A"),
    labels = c("N" = "No", "Y" = "Yes")
  )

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



sort(land_pca$rotation[,3])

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

plot_df <- dat_pca %>%
  select(PC1, PC3, pesticide_load, pesticide_richness) %>%
  mutate(pesticide_load = log10(pesticide_load)) %>%
  pivot_longer(
    cols = c(PC1, PC3),
    names_to = "PC",
    values_to = "score"
  ) %>%
  pivot_longer(
    cols = c(pesticide_load, pesticide_richness),
    names_to = "response",
    values_to = "value"
  ) %>%
  filter(
    (response == "pesticide_richness" & PC == "PC1") |
      (response == "pesticide_load" & PC %in% c("PC1", "PC3"))
  ) %>%
  mutate(
    response = dplyr::recode(
      response,
      pesticide_load = "Log10 pesticide load",
      pesticide_richness = "Pesticide richness"
    )
  )

ggplot(plot_df, aes(x = score, y = value, color = PC)) +
  geom_point(alpha = 1) +
  geom_smooth(method = "lm", se = FALSE) +
  facet_wrap(~response, ncol = 2, scales = "free_y") +
  labs(
    x = "PC score",
    y = "Response",
    color = NULL
  ) +
  theme_minimal() +
  theme(legend.position = "top") + 
  scale_color_manual(values = c("#9E519F","#519E9A"))



#Here
library(dplyr)
library(tidyr)
library(ggplot2)
library(cowplot)

plot_df <- pestCrop %>%
  filter(
    !is.na(Row_crop_site),
    !is.na(plantingWindow),
    !is.na(pesticide_richness),
    !is.na(pesticide_load)
  ) %>%
  mutate(
    Row_crop_site = dplyr::recode(Row_crop_site, Y = "Yes", N = "No"),
    Row_crop_site = factor(Row_crop_site, levels = c("No", "Yes")),
    plantingWindow = factor(plantingWindow),
    log_pesticide_load = log10(pesticide_load + 1)
  ) %>%
  select(Row_crop_site, plantingWindow, pesticide_richness, log_pesticide_load) %>%
  pivot_longer(
    cols = c(pesticide_richness, log_pesticide_load),
    names_to = "metric",
    values_to = "value"
  ) %>%
  group_by(Row_crop_site, plantingWindow, metric) %>%
  summarise(
    mean = mean(value, na.rm = TRUE),
    se = sd(value, na.rm = TRUE) / sqrt(dplyr::n()),
    .groups = "drop"
  )

p_load <- plot_df %>%
  filter(metric == "log_pesticide_load") %>%
  ggplot(aes(x = Row_crop_site, y = mean, fill = plantingWindow)) +
  geom_col(
    position = position_dodge(width = 0.8),
    width = 0.7,
    alpha = 1
  ) +
  geom_errorbar(
    aes(ymin = mean - se, ymax = mean + se),
    position = position_dodge(width = 0.8),
    width = 0.2
  ) +
  labs(
    x = "Row crop site",
    y = "Log10 pesticide load",
    fill = "Planting window"
  ) +
  theme_minimal() +
  scale_fill_manual(values = c("#9E519F", "#519E9A")) +
  theme(
    legend.position = "top",
    legend.box = "horizontal"
  )

p_rich <- plot_df %>%
  filter(metric == "pesticide_richness") %>%
  ggplot(aes(x = Row_crop_site, y = mean, fill = plantingWindow)) +
  geom_col(
    position = position_dodge(width = 0.8),
    width = 0.7,
    alpha = 1
  ) +
  geom_errorbar(
    aes(ymin = mean - se, ymax = mean + se),
    position = position_dodge(width = 0.8),
    width = 0.2
  ) +
  labs(
    x = "Row crop site",
    y = "Pesticide richness"
  ) +
  theme_minimal() +
  scale_fill_manual(values = c("#9E519F", "#519E9A")) +
  theme(legend.position = "none")

cowplot::plot_grid(
  p_load,
  p_rich,
  ncol = 2,
  align = "h"
)







plot_df <- pestCrop %>%
  filter(
    !is.na(Row_crop_site),
    !is.na(pesticide_richness),
    !is.na(pesticide_load)
  ) %>%
  mutate(
    Row_crop_site = dplyr::recode(Row_crop_site, Y = "Yes", N = "No"),
    Row_crop_site = factor(Row_crop_site, levels = c("No", "Yes")),
    log_pesticide_load = log10(pesticide_load + 1)
  ) %>%
  select(Row_crop_site, pesticide_richness, log_pesticide_load) %>%
  pivot_longer(
    cols = c(pesticide_richness, log_pesticide_load),
    names_to = "metric",
    values_to = "value"
  ) %>%
  group_by(Row_crop_site, metric) %>%
  summarise(
    mean = mean(value, na.rm = TRUE),
    se = sd(value, na.rm = TRUE) / sqrt(dplyr::n()),
    .groups = "drop"
  )

p_load <- plot_df %>%
  filter(metric == "log_pesticide_load") %>%
  ggplot(aes(x = Row_crop_site, y = mean, fill = Row_crop_site)) +
  geom_col(width = 0.7, alpha = 1) +
  geom_errorbar(
    aes(ymin = mean - se, ymax = mean + se),
    width = 0.2
  ) +
  labs(
    x = "Row crop site",
    y = "Log10 pesticide load"
  ) +
  theme_minimal() +
  scale_fill_manual(values = c("#9E519F", "#519E9A")) +
  theme(legend.position = "none")

p_rich <- plot_df %>%
  filter(metric == "pesticide_richness") %>%
  ggplot(aes(x = Row_crop_site, y = mean, fill = Row_crop_site)) +
  geom_col(width = 0.7, alpha = 1) +
  geom_errorbar(
    aes(ymin = mean - se, ymax = mean + se),
    width = 0.2
  ) +
  labs(
    x = "Row crop site",
    y = "Pesticide richness"
  ) +
  theme_minimal() +
  scale_fill_manual(values = c("#9E519F", "#519E9A")) +
  theme(legend.position = "none")

cowplot::plot_grid(
  p_load,
  p_rich,
  ncol = 2,
  align = "h"
)






library(emmeans)

dat_glm <- pestCrop %>%
  filter(
    !is.na(Row_crop_site),
    !is.na(plantingWindow),
    !is.na(pesticide_richness),
    !is.na(pesticide_load)
  ) %>%
  mutate(
    Row_crop_site = dplyr::recode(Row_crop_site, Y = "Yes", N = "No"),
    Row_crop_site = factor(Row_crop_site, levels = c("No", "Yes")),
    plantingWindow = factor(plantingWindow),
    log_pesticide_load = log10(pesticide_load + 1)
  )

# -----------------------------------
# 1. Pesticide richness
# -----------------------------------
mod_rich <- glm(
  pesticide_richness ~ Row_crop_site,
  data = dat_glm,
  family = poisson
)


car::Anova(mod_rich)
summary(mod_rich)



# -----------------------------------
# 2. Log10 pesticide load
# -----------------------------------
mod_load <- lm(
  log_pesticide_load ~ Row_crop_site,
  data = dat_glm
)

car::Anova(mod_load, type = 3)
summary(mod_load)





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










############## MAKE MAP #######################
#######################################################################

library(terra)
library(dplyr)
library(tidyr)
library(randomForest)

# ============================================================
# 0. INPUTS
# ============================================================
# Assumes the following objects already exist in the session:
#   loss      : colony loss data.frame
#   pestCrop  : pesticide + land-use data.frame
#   codes     : CDL lookup table with columns including Codes and Class_Names
#   cropNames : character vector of selected land-use predictor names

# CDL raster and Vermont boundary paths
cdl <- terra::rast("data/2023_30m_cdls/2023_30m_cdls.tif")
vt  <- terra::vect("data/2023_30m_cdls/FS_VCGI_OPENDATA_Boundary_BNDHASH_poly_vtbnd_SP_v1.shp")

# ============================================================
# 1. BASIC CHECKS AND CLEANUP
# ============================================================
stopifnot(all(c("Latitude", "Longitude", "PerWintLoss") %in% names(loss)))
stopifnot(all(c("Latitude", "Longitude", "pesticide_richness", "pesticide_load") %in% names(pestCrop)))

# Predictor set in pestCrop = all columns after pesticide_load
pred_start <- match("pesticide_load", names(pestCrop)) + 1
landuse_vars <- names(pestCrop)[pred_start:ncol(pestCrop)]

# Keep only rows with complete pesticide outcomes for RF training
pest_model <- pestCrop %>%
  filter(
    !is.na(Latitude),
    !is.na(Longitude),
    !is.na(pesticide_richness),
    !is.na(pesticide_load)
  )

# ============================================================
# 2. BUILD CDL LOOKUP FOR THE SELECTED LAND-USE VARIABLES
# ============================================================
lut2 <- codes %>%
  mutate(model_name = make.names(Class_Names, unique = TRUE))

lut2[lut2$model_name == "Barren.1", "model_name"] <- "Barren_1"
lut2[lut2$model_name == "Shrubland.1", "model_name"] <- "Shrubland_1"
lut2[lut2$model_name == "Grass.Pasture", "model_name"] <- "Grassland.Pasture"

crop_codes <- lut2 %>%
  filter(model_name %in% cropNames) %>%
  select(Codes, model_name) %>%
  rename(Use = model_name)

missing_predictors <- setdiff(landuse_vars, crop_codes$Use)
if (length(missing_predictors) > 0) {
  warning(
    "These predictor columns from pestCrop were not found in the lookup table and will be skipped: ",
    paste(missing_predictors, collapse = ", ")
  )
}

landuse_vars <- intersect(landuse_vars, crop_codes$Use)

# ============================================================
# 3. CREATE 2-MILE BUFFERS AROUND UNIQUE LOSS APIARY LOCATIONS
# ============================================================
vt_5070 <- terra::project(vt, terra::crs(cdl))
radius_m <- 3218.69
vt_buf <- terra::buffer(vt_5070, width = radius_m)
cdl_crop <- terra::crop(cdl, vt_buf)

# one row ID for every original row in loss
loss_sites <- loss %>%
  mutate(loss_row_id = dplyr::row_number()) %>%
  select(loss_row_id, Latitude, Longitude,PerWintLoss, ColonyCount, CountyName, City, ZipCode)

# one unique coordinate ID for extraction
loss_coords <- loss_sites %>%
  distinct(Latitude, Longitude) %>%
  mutate(coord_id = dplyr::row_number())

# attach coord_id back to every original loss row
loss_sites <- loss_sites %>%
  left_join(loss_coords, by = c("Latitude", "Longitude"))

# build spatial points from unique coordinates only
loss_points <- terra::vect(loss_coords, geom = c("Longitude", "Latitude"), crs = "EPSG:4326")
loss_points <- terra::project(loss_points, terra::crs(cdl_crop))
loss_points$coord_id <- loss_coords$coord_id

# 2 mile buffers around unique apiary coordinates
loss_buf <- terra::buffer(loss_points, width = radius_m)
loss_buf$coord_id <- loss_points$coord_id

# ============================================================
# 4. EXTRACT CDL VALUES IN CHUNKS AND CALCULATE LAND-USE RATIOS
# ============================================================
dir.create("loss_buffer_chunks", showWarnings = FALSE)

n_buf <- nrow(loss_buf)
chunk_size <- 100
chunk_starts <- seq(1, n_buf, by = chunk_size)

for (s in chunk_starts) {
  e_idx <- min(s + chunk_size - 1, n_buf)
  out_file <- file.path("loss_buffer_chunks", paste0("chunk_", s, "_", e_idx, ".csv"))
  if (file.exists(out_file)) next

  message("Processing apiary buffers ", s, " to ", e_idx, " of ", n_buf)

  buf_chunk <- loss_buf[s:e_idx, ]
  e <- terra::extract(cdl_crop, buf_chunk)

  # first column is local row index within buf_chunk, not a global ID
  names(e)[1:2] <- c("chunk_row", "label")

  # map chunk-local row index back to true coord_id
  e$coord_id <- buf_chunk$coord_id[e$chunk_row]

  # clean extracted class labels to match predictor naming convention
  e <- e %>%
    mutate(Use = make.names(as.character(label), unique = FALSE))

  # fix known naming discrepancies
  e$Use[e$Use == "Barren.1"] <- "Barren_1"
  e$Use[e$Use == "Shrubland.1"] <- "Shrubland_1"
  e$Use[e$Use == "Grass.Pasture"] <- "Grassland.Pasture"
  e$Use[e$Use == "Developed.Medium.Intensity"] <- "Developed.Med.Intensity"

  chunk_summary <- e %>%
    filter(!is.na(Use), !is.na(coord_id)) %>%
    count(coord_id, Use, name = "n") %>%
    group_by(coord_id) %>%
    mutate(prop = n / sum(n)) %>%
    ungroup() %>%
    semi_join(crop_codes, by = "Use") %>%
    mutate(varname = paste0("prop_", Use)) %>%
    select(coord_id, varname, prop) %>%
    tidyr::pivot_wider(
      names_from = varname,
      values_from = prop,
      values_fill = 0
    )

  write.csv(chunk_summary, out_file, row.names = FALSE)
  message("Wrote: ", out_file)

  rm(buf_chunk, e, chunk_summary)
  gc()
}

# ============================================================
# 5. COMBINE CHUNKS
# ============================================================
chunk_files <- list.files("loss_buffer_chunks", pattern = "\\.csv$", full.names = TRUE)
loss_landuse <- dplyr::bind_rows(lapply(chunk_files, read.csv))

# ensure one row per coord_id
loss_landuse <- loss_landuse %>%
  group_by(coord_id) %>%
  summarise(across(everything(), ~ dplyr::first(.x)), .groups = "drop")

# ensure all expected predictor columns exist
missing_cols <- setdiff(paste0("prop_", landuse_vars), names(loss_landuse))
for (nm in missing_cols) {
  loss_landuse[[nm]] <- 0
}

loss_landuse <- loss_landuse %>%
  select(coord_id, all_of(paste0("prop_", landuse_vars)))

# ============================================================
# 6. BUILD FINAL MODELING TABLE
# ============================================================
# attach land use to unique coordinate table
loss_coords_landuse <- loss_coords %>%
  left_join(loss_landuse, by = "coord_id")

# attach coordinate-level land use back to every original loss row
loss_model <- loss_sites %>%
  left_join(loss_coords_landuse, by = c("coord_id", "Latitude", "Longitude"))

expected_landuse_cols <- paste0("prop_", landuse_vars)

# add any missing predictor columns as zeros
missing_loss_cols <- setdiff(expected_landuse_cols, names(loss_model))
for (nm in missing_loss_cols) {
  loss_model[[nm]] <- 0
}

loss_model <- loss_model %>%
  select(
    loss_row_id, coord_id, Latitude, Longitude, PerWintLoss,
    ColonyCount, CountyName, City, ZipCode,
    all_of(expected_landuse_cols)
  )

# replace NA predictor values with 0
for (nm in expected_landuse_cols) {
  loss_model[[nm]][is.na(loss_model[[nm]])] <- 0
}

# ============================================================
# 7. FIT RANDOM FOREST MODELS FOR PESTICIDE RICHNESS AND LOAD
# ============================================================
# In pest_model, the real predictor columns are the original landuse_vars
# In loss_model, the extracted predictors are named prop_<landuse_var>

pest_rf_vars <- intersect(landuse_vars, names(pest_model))
loss_rf_vars <- paste0("prop_", pest_rf_vars)

# make sure corresponding extracted columns exist in loss_model
missing_loss_cols <- setdiff(loss_rf_vars, names(loss_model))
for (nm in missing_loss_cols) {
  loss_model[[nm]] <- 0
}

# coerce pesticide training predictors to numeric
pest_model[pest_rf_vars] <- lapply(
  pest_model[pest_rf_vars],
  function(x) as.numeric(as.character(x))
)

# coerce extracted loss predictors to numeric
loss_model[loss_rf_vars] <- lapply(
  loss_model[loss_rf_vars],
  function(x) {
    x <- as.numeric(as.character(x))
    x[is.na(x)] <- 0
    x
  }
)

# coerce responses to numeric
pest_model$pesticide_richness <- as.numeric(as.character(pest_model$pesticide_richness))
pest_model$pesticide_load <- as.numeric(as.character(pest_model$pesticide_load))
loss_model$PerWintLoss <- as.numeric(as.character(loss_model$PerWintLoss))

# keep only pesticide-model predictors with non-zero variance
var_vals <- sapply(
  pest_model[pest_rf_vars],
  function(x) var(x, na.rm = TRUE)
)

pest_rf_vars <- names(var_vals)[!is.na(var_vals) & var_vals > 0]

if (length(pest_rf_vars) == 0) {
  stop("No non-zero-variance land-use predictors found in pest_model after numeric conversion.")
}


# matching predictor names in loss_model
loss_rf_vars <- paste0("prop_", pest_rf_vars)

rf_formula_rich <- as.formula(
  paste("pesticide_richness ~", paste(pest_rf_vars, collapse = " + "))
)

rf_formula_load <- as.formula(
  paste("pesticide_load ~", paste(pest_rf_vars, collapse = " + "))
)

set.seed(123)

rich_rf <- randomForest(
  formula = rf_formula_rich,
  data = pest_model,
  importance = TRUE,
  na.action = na.omit
)



load_rf <- randomForest(
  formula = rf_formula_load,
  data = pest_model,
  importance = TRUE,
  na.action = na.omit
)

# ============================================================
# 8. PREDICT PESTICIDE METRICS FOR ALL LOSS SITES
# ============================================================
# Build newdata with predictor names matching the RF training data
loss_pred_data <- loss_model[, loss_rf_vars, drop = FALSE]
names(loss_pred_data) <- pest_rf_vars

loss_model$pred_richness <- predict(rich_rf, newdata = loss_pred_data)
loss_model$pred_load <- predict(load_rf, newdata = loss_pred_data)



# in-sample fitted values on the pesticide data
pest_model$pred_richness_rf <- predict(rich_rf, newdata = pest_model)
pest_model$pred_load_rf <- predict(load_rf, newdata = pest_model)


ggplot(pest_model, aes(x = pesticide_richness, y = pred_richness_rf)) +
  geom_point() +
  geom_abline(slope = 1, intercept = 0, color = "red") +
  labs(
    title = "Observed vs Predicted Pesticide Richness",
    x = "Observed richness",
    y = "RF predicted richness"
  ) +
  theme_minimal()

ggplot(pest_model, aes(x = pesticide_load, y = pred_load_rf)) +
  geom_point() +
  geom_abline(slope = 1, intercept = 0, color = "red") +
  labs(
    title = "Observed vs Predicted Pesticide Load",
    x = "Observed load",
    y = "RF predicted load"
  ) +
  theme_minimal()

# quick fit summaries
cor(pest_model$pesticide_richness, pest_model$pred_richness_rf, use = "complete.obs")
cor(pest_model$pesticide_load, pest_model$pred_load_rf, use = "complete.obs")

summary(lm(pred_richness_rf ~ pesticide_richness, data = pest_model))
summary(lm(pred_load_rf ~ pesticide_load, data = pest_model))



min_colonies <- 5

loss_model_filt <- loss_model %>%
  filter(!is.na(ColonyCount), ColonyCount >= min_colonies)

# ============================================================
# 9. REGRESS COLONY LOSS ON PREDICTED PESTICIDE EXPOSURE
# ============================================================
loss_fit_rich <- lm(PerWintLoss ~ pred_richness, data = loss_model_filt, weights = ColonyCount)
loss_fit_load <- lm(PerWintLoss ~ pred_load, data = loss_model_filt, weights = ColonyCount)
loss_fit_both <- lm(PerWintLoss ~ pred_richness * pred_load, data = loss_model_filt)
library(car)

print(summary(loss_fit_rich))
print(summary(loss_fit_load))
print(Anova(loss_fit_both))


loss_model_filt$loss_prop <- loss_model_filt$PerWintLoss / 100

loss_fit_rich_wt <- glm(
  loss_prop ~ pred_richness,
  data = loss_model_filt,
  family = quasibinomial,
  weights = ColonyCount
)

loss_fit_load_wt <- glm(
  loss_prop ~ pred_load,
  data = loss_model_filt,
  family = quasibinomial,
  weights = ColonyCount
)

loss_fit_both_wt <- glm(
  loss_prop ~ pred_richness + pred_load,
  data = loss_model_filt,
  family = quasibinomial,
  weights = ColonyCount
)

summary(loss_fit_rich_wt)
Anova(loss_fit_load_wt)
Anova(loss_fit_both_wt)


# 1. Colony loss vs predicted richness
p_rich <- ggplot(loss_model_filt, aes(x = pred_richness, y = PerWintLoss)) +
  geom_point(alpha = 0.7) +
  geom_smooth(method = "lm", se = TRUE) +
  labs(
    title = "Colony Loss vs Predicted Pesticide Richness",
    x = "Predicted pesticide richness",
    y = "Total colony loss (%)"
  ) +
  theme_minimal()

# 2. Colony loss vs predicted load
p_load <- ggplot(loss_model_filt, aes(x = pred_load, y = PerWintLoss)) +
  geom_point(alpha = 0.7) +
  geom_smooth(method = "lm", se = TRUE) +
  labs(
    title = "Colony Loss vs Predicted Pesticide Load",
    x = "Predicted pesticide load",
    y = "Total colony loss (%)"
  ) +
  theme_minimal()

# 3. Predicted richness vs predicted load
p_rich_load <- ggplot(loss_model_filt, aes(x = pred_richness, y = pred_load)) +
  geom_point(alpha = 0.7) +
  geom_smooth(method = "lm", se = TRUE) +
  labs(
    title = "Predicted Richness vs Predicted Load",
    x = "Predicted pesticide richness",
    y = "Predicted pesticide load"
  ) +
  theme_minimal()

p_rich
p_load
p_rich_load




library(dplyr)
library(plotly)
library(sf)
library(terra)

# ---------------------------------------------------
# 1. Unique site-level table
# ---------------------------------------------------
map_df <- loss_model %>%
  filter(
    !is.na(Longitude),
    !is.na(Latitude),
    !is.na(pred_richness),
    !is.na(pred_load)
  ) %>%
  group_by(coord_id) %>%
  summarise(
    Longitude = first(Longitude),
    Latitude = first(Latitude),
    pred_richness = first(pred_richness),
    pred_load = first(pred_load),
    PerWintLoss = first(PerWintLoss),
    ColonyCount = first(ColonyCount),
    CountyName = first(CountyName),
    City = first(City),
    .groups = "drop"
  ) %>%
  mutate(
    hover_text = paste0(
      "Coord ID: ", coord_id,
      "<br>County: ", CountyName,
      "<br>City: ", City,
      "<br>Colonies: ", ColonyCount,
      "<br>Colony loss (%): ", round(PerWintLoss, 1),
      "<br>Predicted richness: ", round(pred_richness, 2),
      "<br>Predicted load: ", round(pred_load, 2)
    )
  )

# ---------------------------------------------------
# 2. Vermont boundary -> coordinates for line traces
# ---------------------------------------------------
vt_map <- terra::project(vt, "EPSG:4326")
vt_sf  <- sf::st_as_sf(vt_map)

vt_coords <- sf::st_coordinates(vt_sf)

id_cols <- intersect(colnames(vt_coords), c("L1", "L2", "L3"))
vt_outline <- data.frame(
  lon = vt_coords[, "X"],
  lat = vt_coords[, "Y"],
  group = apply(vt_coords[, id_cols, drop = FALSE], 1, paste, collapse = "_")
)

# ---------------------------------------------------
# 3. Helper to add Vermont outline
# ---------------------------------------------------
add_vt_outline <- function(p, outline_df) {
  for (g in unique(outline_df$group)) {
    seg <- outline_df[outline_df$group == g, ]
    p <- p %>%
      add_trace(
        data = seg,
        type = "scattermapbox",
        mode = "lines",
        lon = ~lon,
        lat = ~lat,
        line = list(color = "black", width = 1),
        hoverinfo = "none",
        showlegend = FALSE,
        inherit = FALSE
      )
  }
  p
}

# ---------------------------------------------------
# 4. Common map center
# ---------------------------------------------------
map_center <- list(
  lon = mean(map_df$Longitude, na.rm = TRUE),
  lat = mean(map_df$Latitude, na.rm = TRUE)
)

# ---------------------------------------------------
# 5. Richness map
# ---------------------------------------------------
p_rich <- plot_ly() %>%
  add_trace(
    data = map_df,
    type = "scattermapbox",
    mode = "markers",
    lon = ~Longitude,
    lat = ~Latitude,
    text = ~hover_text,
    hoverinfo = "text",
    marker = list(
      size = 9,
      opacity = 0.85,
      color = map_df$pred_richness,
      colorscale = "Viridis",
      showscale = TRUE,
      colorbar = list(
        title = "Predicted<br>richness",
        x = 0.46,
        y = 0.5,
        len = 0.75,
        thickness = 12
      )
    ),
    showlegend = FALSE
  )

p_rich <- add_vt_outline(p_rich, vt_outline)

p_rich <- p_rich %>%
  layout(
    title = "Predicted Pesticide Richness",
    mapbox = list(
      style = "carto-positron",
      center = map_center,
      zoom = 6.5
    ),
    margin = list(l = 0, r = 0, t = 40, b = 0)
  )

# ---------------------------------------------------
# 6. Load map
# ---------------------------------------------------
p_load <- plot_ly() %>%
  add_trace(
    data = map_df,
    type = "scattermapbox",
    mode = "markers",
    lon = ~Longitude,
    lat = ~Latitude,
    text = ~hover_text,
    hoverinfo = "text",
    marker = list(
      size = 9,
      opacity = 0.85,
      color = map_df$pred_load,
      colorscale = "Viridis",
      showscale = TRUE,
      colorbar = list(
        title = "Predicted<br>load",
        x = 1.02,
        y = 0.5,
        len = 0.75,
        thickness = 12
      )
    ),
    showlegend = FALSE
  )

p_load <- add_vt_outline(p_load, vt_outline)

p_load <- p_load %>%
  layout(
    title = "Predicted Pesticide Load",
    mapbox = list(
      style = "carto-positron",
      center = map_center,
      zoom = 6.5
    ),
    margin = list(l = 0, r = 0, t = 40, b = 0)
  )

# ---------------------------------------------------
# 7. Two-panel figure
# ---------------------------------------------------
subplot(
  p_rich, p_load,
  nrows = 1,
  shareX = TRUE,
  shareY = TRUE,
  titleX = FALSE,
  titleY = FALSE,
  margin = 0.03
)





#################################################################################################################
# colony loss anlyses
################################################################################################################

pest_wide_loss$lossBin <- ifelse(pest_wide_loss$percentLoss < 20, "Low", "High")

library(vegan)
library(grid)
library(ape)


# ============================================================
# 1. Identify pesticide columns
# ============================================================
pest_cols <- names(pest_wide_loss)[
  match("Thiabendazole", names(pest_wide_loss)):
    match("Mandipropamid", names(pest_wide_loss))
]

# ============================================================
# 2. Prepare data
# ============================================================
dat <- pest_wide_loss %>%
  mutate(
    across(all_of(pest_cols), as.numeric),
    percentLoss = as.numeric(percentLoss)
  )

# ============================================================
# 3. Aggregate to one row per site
#    Site is defined here by Latitude + Longitude
# ============================================================
site_level <- dat %>%
  group_by(Latitude, Longitude) %>%
  summarise(
    # keep one colony-loss value per site
    percentLoss = first(na.omit(percentLoss)),
    lossBin = first(na.omit(lossBin)),
    ColonyCount = if ("ColonyCount" %in% names(dat)) first(na.omit(ColonyCount)) else NA_real_,
    Yard_name = if ("Yard_name" %in% names(dat)) first(na.omit(Yard_name)) else NA_character_,
    CountyName = if ("CountyName" %in% names(dat)) first(na.omit(CountyName)) else NA_character_,

    # cumulative pesticide burden across repeated samples
    across(all_of(pest_cols), ~ sum(.x, na.rm = TRUE)),
    .groups = "drop"
  )

# ============================================================
# 4. Derive site-level pesticide metrics
# ============================================================
site_level <- site_level %>%
  mutate(
    pesticide_load_site = rowSums(across(all_of(pest_cols)), na.rm = TRUE),
    pesticide_richness_site = rowSums(across(all_of(pest_cols), ~ .x > 0), na.rm = TRUE),
    clean_status = ifelse(pesticide_richness_site == 0, "Clean", "Not clean"),
    clean_status = factor(clean_status, levels = c("Clean", "Not clean")),
    lossBin = factor(lossBin)
  )

# optional check
table(site_level$clean_status, useNA = "ifany")
summary(site_level$pesticide_load_site)
summary(site_level$pesticide_richness_site)

# ============================================================
# 5. Continuous colony loss models
# ============================================================
# unweighted
mod_clean_lm <- lm(percentLoss ~ clean_status, data = site_level)
mod_rich_lm  <- lm(percentLoss ~ pesticide_richness_site, data = site_level)
mod_load_lm  <- lm(percentLoss ~ log10(pesticide_load_site + 1), data = site_level)

summary(mod_clean_lm)
summary(mod_rich_lm)
summary(mod_load_lm)

car::Anova(mod_clean_lm)
car::Anova(mod_rich_lm)
car::Anova(mod_load_lm)

# weighted versions if ColonyCount exists and is not all NA
if ("ColonyCount" %in% names(site_level) && !all(is.na(site_level$ColonyCount))) {
  
  mod_clean_lm_wt <- lm(
    percentLoss ~ clean_status,
    data = site_level,
    weights = ColonyCount
  )
  
  mod_rich_lm_wt <- lm(
    percentLoss ~ pesticide_richness_site,
    data = site_level,
    weights = ColonyCount
  )
  
  mod_load_lm_wt <- lm(
    percentLoss ~ log10(pesticide_load_site + 1),
    data = site_level,
    weights = ColonyCount
  )
  
  summary(mod_clean_lm_wt)
  summary(mod_rich_lm_wt)
  summary(mod_load_lm_wt)
  
  car::Anova(mod_clean_lm_wt)
  car::Anova(mod_rich_lm_wt)
  car::Anova(mod_load_lm_wt)
}

# ============================================================
# 6. Binary colony loss models
# ============================================================
# If lossBin is coded as text (e.g. "Low"/"High"), this will work as a factor model.
mod_clean_glm <- glm(lossBin ~ clean_status, data = site_level, family = binomial)
mod_rich_glm  <- glm(lossBin ~ pesticide_richness_site, data = site_level, family = binomial)
mod_load_glm  <- glm(lossBin ~ log10(pesticide_load_site + 1), data = site_level, family = binomial)

summary(mod_clean_glm)
summary(mod_rich_glm)
summary(mod_load_glm)

car::Anova(mod_clean_glm)
car::Anova(mod_rich_glm)
car::Anova(mod_load_glm)

# ============================================================
# 7. Simple plots
# ============================================================
library(ggplot2)

p1 <- ggplot(site_level, aes(x = clean_status, y = percentLoss)) +
  geom_boxplot() +
  geom_jitter(width = 0.1, alpha = 0.7) +
  theme_minimal() +
  labs(x = "Pesticide status", y = "Percent colony loss")

p2 <- ggplot(site_level, aes(x = pesticide_richness_site, y = percentLoss)) +
  geom_point() +
  geom_smooth(method = "lm", se = FALSE) +
  theme_minimal() +
  labs(x = "Site-level pesticide richness", y = "Percent colony loss")

p3 <- ggplot(site_level, aes(x = log10(pesticide_load_site + 1), y = percentLoss)) +
  geom_point() +
  geom_smooth(method = "lm", se = FALSE) +
  theme_minimal() +
  labs(x = "Log10 site-level pesticide load", y = "Percent colony loss")

p1
p2
p3
