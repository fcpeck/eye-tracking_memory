# Author: Fleming Peck

rm(list=ls()) 

library("lme4")
library("sjPlot")
library("emmeans")
library("interactions")
library("ggplot2")
library("dplyr")

cent_function <- function(x) x - mean(x, na.rm = TRUE)
mean_function <- function(x) mean(x, na.rm = TRUE)

df<-read.csv("/Users/flemingpeck/Desktop/Projects/DaveET/SUBMISSION/Data/EncodingRetrievalMerge_Clean.csv", header=TRUE, na.strings=c("",".","NaN","NA"))

# Encoding conditions
df <- df %>%
  filter(Buffer_px == 0)

# Remove trials that do not have audiospatial encoding bias
df <- df[!is.na(df$AudiospatialEncodingBias), ]

# Center  variables
df <- df  %>% group_by(Subject) %>% dplyr::mutate(across(starts_with("ContextReinstatementBias"), cent_function,.names = "Cent_{.col}"))
df <- df  %>% group_by(Subject) %>% dplyr::mutate(across(starts_with("MemoryStrength"), cent_function,.names = "Cent_{.col}"))
df <- df  %>% group_by(Subject) %>% dplyr::mutate(across(starts_with("SelectedChoice"), cent_function,.names = "Cent_{.col}"))
df <- df  %>% group_by(Subject) %>% dplyr::mutate(across(starts_with("LeftSide"), cent_function,.names = "Cent_{.col}"))
df <- df  %>% group_by(Subject) %>% dplyr::mutate(across(starts_with("AudiospatialEncodingBias"), cent_function,.names = "Cent_{.col}"))
df <- df  %>% group_by(Subject) %>% dplyr::mutate(across(starts_with("LeftEncodingBias"), cent_function,.names = "Cent_{.col}"))

# Scale variables
df$ContextReinstatementBias_CentScale <- scale(df$Cent_ContextReinstatementBias)
df$MemoryStrength_CentScale <- scale(df$Cent_MemoryStrength)
df$SelectedChoice_CentScale <- scale(df$Cent_SelectedChoice)
df$LeftSide_CentScale <- scale(df$Cent_LeftSide)
df$AudiospatialEncodingBias_CentScale <- scale(df$Cent_AudiospatialEncodingBias)
df$LeftEncodingBias_CentScale <- scale(df$Cent_LeftEncodingBias)

# Convert variable from "Right" and "Left" to 1 and 0
df$AccurateSide <- ifelse(df$AccurateSide == "Right", 1, 0)


# Fit model
fit1 <- glmer(RecencyAcc ~ AudiospatialEncodingBias_CentScale*ContextReinstatementBias_CentScale*MemoryStrength_CentScale + SelectedChoice_CentScale + AccurateSide + LeftSide_CentScale + (0+AudiospatialEncodingBias_CentScale|Subject), family = binomial(link = "logit"), data = df)

# Evaluate model fit
summary(fit1)
tab_model(fit1)

# Simple slopes analysis of significant three-way interaction
sim_slopes(fit1, pred = ContextReinstatementBias_CentScale, modx = AudiospatialEncodingBias_CentScale, mod2 = MemoryStrength_CentScale)


