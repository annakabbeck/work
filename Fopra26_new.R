#Skript Fopra

# clear workspace
rm( list=ls( all=TRUE ) ) 

# set path
# enter your own path here with / instead of \
dataPath <- "C:/Datenauswertung/Fopra/SS26" 
setwd(dataPath)

#install.packages("readxl")
library(readxl)

#Windows:
# Read the Excel file ohne die 2. Zeile 
data <- read_excel("data_fopra_dpp_2026-06-02_10-28.xlsx",  col_names = TRUE)
#ohne die ersten Zeilen mit Beschreibungen der Variablen &ungültige Fälle
data <- data[-(1:18),]

#MAC: Datei auswählen, dann:
#data <- data_fopra_dpp_2026_06_02_10_28 [-(1:18),]

#Variablen sollen numerisch sein 
data[, 7:56] <- lapply(data[, 7:56], as.numeric)

#hilfreich: https://ia800902.us.archive.org/31/items/discoveringstatisticsusingr/Discovering%20Statistics%20Using%20R.pdf

#Beschreibung Versuchspersonen 
table(data$IN05) # 1=männlich, 2=weiblich, 3=divers
summary(data$IN06_01)

#Auswertung Fragebögen 
#FAHW12
data$wohl <- rowSums(data[, 7:18], na.rm = TRUE)
data$wohl <- rowSums(data[, c("FH01_01", "FH01_02")], na.rm = TRUE)

#LOT-R
#data$pess <- 
  
#GRAD-D
#data$dank <-
  
#Inferenzstatistik 
inf_data <- data[, c("CASE", "wohl")]

#alle Variablen z-standartisieren
#install.packages("dplyr")
library(dplyr)

inf_data <- inf_data %>%mutate(wohl_z = (wohl - mean(wohl, na.rm = TRUE)) / sd(wohl, na.rm = TRUE))

#Modell z.B. multiple lin. Regression, Linear Mixed Model mit Interaktion und random intercept…

mod_lm <- lm(wohl_z ~ LOT_z + grad_z, data = inf_data)
summary(mod_lm)

#das Sternchen signalisiert R, dass eine Interaktion gemacht werden soll
mod_int <- lm(wohl_z ~ LOT_z * grad_z, data = inf_data)
summary(mod_int)

mod_mixed <- lmer(wohl_z ~ LOT_z + grad_z + (1 | CASE), data = inf_data)
summary(mod_mixed)



#Voraussetzungen des Modells testen
