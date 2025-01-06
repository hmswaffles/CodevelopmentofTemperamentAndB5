###### TEMPERAMENT AND NEIGHBORHOOD PROJECT ####################################################################

# load libraries
library("tidyr")
library("psych")
library("plyr")
library("lavaan")
library("semTools")
library("here")
library("tidyverse")
library("Hmisc")
library("reshape2")
library("dplyr")
library("ggplot2")
library("lm.beta")
library("apaTables")
library("corrplot")
library("cocor")

options(max.print = 10000)
options(scipen=999)

# read in data file
dat = read.csv("Neighborhood_Temperament_6.14.23.csv")
dat = haven::read_sav("~/Dropbox/Academia/Projects/ParentChildCoDevelopment/CoDevOfTemperament/Analyses_CodeAndData/Data/Evan Temperament and Big Five Codevelopment (11-23-24).sav")

# make all names in data file lowercase
names(dat) <- tolower(names(dat))


names(dat)
head(dat)
dim(dat)
#View(dat)

###### CLEAN DATA ================================================================================================

### EATQ-R ###

### Effortful Control ###
# Activational control - 7R, 18R, 30, 39, 49R
# Attentional control - 1, 34R, 38R, 41, 59, 61R
# Inhibitory control - 10R, 14, 26R, 43, 63

### Negative Emotionality ###
# Fear - 32, 35, 40, 46, 51, 57
# Frustration - 25, 36, 47, 56, 60, 62, 64
# Aggression - 5, 9, 13, 22, 50, 58
# Depressed mood - 2R, 11, 20, 29, 37, 55
# Shyness - 8, 15, 45, 53R

### Positive Emotionality ###
# Surgency (age 10) - 3, 19R, 28R, 42, 48, 52
# Surgency (age 12-16) - 3, 19R, 28R, 42, 48, 52, 65, 66, 67, 68R, 69, 70, 71, 72
# Affiliation - 17, 27, 31, 44, 54

### Make all 8's, 9's, 98's, and 99's (indicating missing data) into NA's

dim(dat)
names(subset(dat, select=c01eatq01:m07eatc72))
dim(subset(dat, select=c01eatq01:m07eatc72))

for (row in 1:nrow(subset(dat, select=c01eatq01:m07eatc72))) {
  for (col in names(subset(dat, select=c01eatq01:m07eatc72))) {
      if (!is.na(dat[row, col]) && dat[row, col] %in% c(8, 9, 98, 99)) {
        dat[row, col] <- NA
      }
  }
}

psych::describe(subset(dat, select=c01eatq01:m07eatc72))

### Reverse-score items
# These items need to be reverse-scored: 
# 2, 7, 10, 18, 19, 26, 28, 34, 38, 49, 61, 68 (ages 12-16)

#****EW Edit: and #53?
#*

### Reverse score child items

dat$c01eatq02r <- 5-dat$c01eatq02
dat$c01eatq07r <- 5-dat$c01eatq07
dat$c01eatq10r <- 5-dat$c01eatq10
dat$c01eatq18r <- 5-dat$c01eatq18
dat$c01eatq19r <- 5-dat$c01eatq19
dat$c01eatq26r <- 5-dat$c01eatq26
dat$c01eatq28r <- 5-dat$c01eatq28
dat$c01eatq34r <- 5-dat$c01eatq34
dat$c01eatq38r <- 5-dat$c01eatq38
dat$c01eatq49r <- 5-dat$c01eatq49
dat$c01eatq53r <- 5-dat$c01eatq53
dat$c01eatq61r <- 5-dat$c01eatq61

dat$c03eatq02r <- 5-dat$c03eatq02
dat$c03eatq07r <- 5-dat$c03eatq07
dat$c03eatq10r <- 5-dat$c03eatq10
dat$c03eatq18r <- 5-dat$c03eatq18
dat$c03eatq19r <- 5-dat$c03eatq19
dat$c03eatq26r <- 5-dat$c03eatq26
dat$c03eatq28r <- 5-dat$c03eatq28
dat$c03eatq34r <- 5-dat$c03eatq34
dat$c03eatq38r <- 5-dat$c03eatq38
dat$c03eatq49r <- 5-dat$c03eatq49
dat$c03eatq53r <- 5-dat$c03eatq53
dat$c03eatq61r <- 5-dat$c03eatq61
dat$c03eatq68r <- 5-dat$c03eatq68

dat$c05eatq02r <- 5-dat$c05eatq02
dat$c05eatq07r <- 5-dat$c05eatq07
dat$c05eatq10r <- 5-dat$c05eatq10
dat$c05eatq18r <- 5-dat$c05eatq18
dat$c05eatq19r <- 5-dat$c05eatq19
dat$c05eatq26r <- 5-dat$c05eatq26
dat$c05eatq28r <- 5-dat$c05eatq28
dat$c05eatq34r <- 5-dat$c05eatq34
dat$c05eatq38r <- 5-dat$c05eatq38
dat$c05eatq49r <- 5-dat$c05eatq49
dat$c05eatq53r <- 5-dat$c05eatq53
dat$c05eatq61r <- 5-dat$c05eatq61
dat$c05eatq68r <- 5-dat$c05eatq68

dat$c07eatq02r <- 5-dat$c07eatq02
dat$c07eatq07r <- 5-dat$c07eatq07
dat$c07eatq10r <- 5-dat$c07eatq10
dat$c07eatq18r <- 5-dat$c07eatq18
dat$c07eatq19r <- 5-dat$c07eatq19
dat$c07eatq26r <- 5-dat$c07eatq26
dat$c07eatq28r <- 5-dat$c07eatq28
dat$c07eatq34r <- 5-dat$c07eatq34
dat$c07eatq38r <- 5-dat$c07eatq38
dat$c07eatq49r <- 5-dat$c07eatq49
dat$c07eatq53r <- 5-dat$c07eatq53
dat$c07eatq61r <- 5-dat$c07eatq61
dat$c07eatq68r <- 5-dat$c07eatq68

### Reverse score mom items

dat$m01eatc02r <- 5-dat$m01eatc02
dat$m01eatc07r <- 5-dat$m01eatc07
dat$m01eatc10r <- 5-dat$m01eatc10
dat$m01eatc18r <- 5-dat$m01eatc18
dat$m01eatc19r <- 5-dat$m01eatc19
dat$m01eatc26r <- 5-dat$m01eatc26
dat$m01eatc28r <- 5-dat$m01eatc28
dat$m01eatc34r <- 5-dat$m01eatc34
dat$m01eatc38r <- 5-dat$m01eatc38
dat$m01eatc49r <- 5-dat$m01eatc49
dat$m01eatc53r <- 5-dat$m01eatc53
dat$m01eatc61r <- 5-dat$m01eatc61

dat$m03eatc02r <- 5-dat$m03eatc02
dat$m03eatc07r <- 5-dat$m03eatc07
dat$m03eatc10r <- 5-dat$m03eatc10
dat$m03eatc18r <- 5-dat$m03eatc18
dat$m03eatc19r <- 5-dat$m03eatc19
dat$m03eatc26r <- 5-dat$m03eatc26
dat$m03eatc28r <- 5-dat$m03eatc28
dat$m03eatc34r <- 5-dat$m03eatc34
dat$m03eatc38r <- 5-dat$m03eatc38
dat$m03eatc49r <- 5-dat$m03eatc49
dat$m03eatc53r <- 5-dat$m03eatc53
dat$m03eatc61r <- 5-dat$m03eatc61
dat$m03eatc68r <- 5-dat$m03eatc68

dat$m05eatc02r <- 5-dat$m05eatc02
dat$m05eatc07r <- 5-dat$m05eatc07
dat$m05eatc10r <- 5-dat$m05eatc10
dat$m05eatc18r <- 5-dat$m05eatc18
dat$m05eatc19r <- 5-dat$m05eatc19
dat$m05eatc26r <- 5-dat$m05eatc26
dat$m05eatc28r <- 5-dat$m05eatc28
dat$m05eatc34r <- 5-dat$m05eatc34
dat$m05eatc38r <- 5-dat$m05eatc38
dat$m05eatc49r <- 5-dat$m05eatc49
dat$m05eatc53r <- 5-dat$m05eatc53
dat$m05eatc61r <- 5-dat$m05eatc61
dat$m05eatc68r <- 5-dat$m05eatc68

dat$m07eatc02r <- 5-dat$m07eatc02
dat$m07eatc07r <- 5-dat$m07eatc07
dat$m07eatc10r <- 5-dat$m07eatc10
dat$m07eatc18r <- 5-dat$m07eatc18
dat$m07eatc19r <- 5-dat$m07eatc19
dat$m07eatc26r <- 5-dat$m07eatc26
dat$m07eatc28r <- 5-dat$m07eatc28
dat$m07eatc34r <- 5-dat$m07eatc34
dat$m07eatc38r <- 5-dat$m07eatc38
dat$m07eatc49r <- 5-dat$m07eatc49
dat$m07eatc53r <- 5-dat$m07eatc53
dat$m07eatc61r <- 5-dat$m07eatc61
dat$m07eatc68r <- 5-dat$m07eatc68

### NCSC Item 15 ###

names(subset(dat, select=m01ncsc15:d07ncsc15))

for (row in 1:nrow(subset(dat, select=m01ncsc15:d07ncsc15))) {
  for (col in names(subset(dat, select=m01ncsc15:d07ncsc15))) {
    if (!is.na(dat[row, col]) && dat[row, col] %in% c(98, 99)) {
      dat[row, col] <- NA
    }
  }
}

psych::describe(subset(dat, select=m01ncsc15:d07ncsc15))

### CLEF, NCSC, NCEV, NQUA, NREX, PACT, PRFF ###

names(subset(dat, select=m01clef01:d07prff05)) # 8, 9, 98, 99

for (row in 1:nrow(subset(dat, select=m01clef01:d07prff05))) {
  for (col in names(subset(dat, select=m01clef01:d07prff05))) {
    if (!is.na(dat[row, col]) && dat[row, col] %in% c(8, 9, 98, 99)) {
      dat[row, col] <- NA
    }
  }
}

psych::describe(subset(dat, select=m01clef01:d07prff05))

### FIN

names(subset(dat, select=c01v1fin2:d07v2fin6)) # 1, 8, 9

for (row in 1:nrow(subset(dat, select=c01v1fin2:d07v2fin6))) {
  for (col in names(subset(dat, select=c01v1fin2:d07v2fin6))) {
    if (!is.na(dat[row, col]) && dat[row, col] %in% c(1, 8, 9)) {
      dat[row, col] <- NA
    }
  }
}

psych::describe(subset(dat, select=c01v1fin2:d07v2fin6))

##### TEMPERAMENT DESCRIPTIVE STATISTICS ======================================================================================

### Effortful Control
  
  cm01ec <- dat[c("c01eatq01", "c01eatq18r","c01eatq38r","c01eatq49r", 
                  "c01eatq07r","c01eatq26r","c01eatq39", "c01eatq59",
                  "c01eatq10r","c01eatq30", "c01eatq41", "c01eatq61r",
                  "c01eatq14", "c01eatq34r","c01eatq43", "c01eatq63",
                  "m01eatc01", "m01eatc18r","m01eatc38r","m01eatc49r", 
                  "m01eatc07r","m01eatc26r","m01eatc39", "m01eatc59",
                  "m01eatc10r","m01eatc30", "m01eatc41", "m01eatc61r",
                  "m01eatc14", "m01eatc34r","m01eatc43", "m01eatc63")]
  dat$cm01ec <- rowMeans(cm01ec, na.rm=TRUE)

  cm03ec <- dat[c("c03eatq01", "c03eatq18r","c03eatq38r","c03eatq49r", 
                  "c03eatq07r","c03eatq26r","c03eatq39", "c03eatq59",
                  "c03eatq10r","c03eatq30", "c03eatq41", "c03eatq61r",
                  "c03eatq14", "c03eatq34r","c03eatq43", "c03eatq63",
                  "m03eatc01", "m03eatc18r","m03eatc38r","m03eatc49r", 
                  "m03eatc07r","m03eatc26r","m03eatc39", "m03eatc59",
                  "m03eatc10r","m03eatc30", "m03eatc41", "m03eatc61r",
                  "m03eatc14", "m03eatc34r","m03eatc43", "m03eatc63")]
  dat$cm03ec <- rowMeans(cm03ec, na.rm=TRUE)
  
  cm05ec <- dat[c("c05eatq01", "c05eatq18r","c05eatq38r","c05eatq49r", 
                  "c05eatq07r","c05eatq26r","c05eatq39", "c05eatq59",
                  "c05eatq10r","c05eatq30", "c05eatq41", "c05eatq61r",
                  "c05eatq14", "c05eatq34r","c05eatq43", "c05eatq63",
                  "m05eatc01", "m05eatc18r","m05eatc38r","m05eatc49r", 
                  "m05eatc07r","m05eatc26r","m05eatc39", "m05eatc59",
                  "m05eatc10r","m05eatc30", "m05eatc41", "m05eatc61r",
                  "m05eatc14", "m05eatc34r","m05eatc43", "m05eatc63")]
  dat$cm05ec <- rowMeans(cm05ec, na.rm=TRUE)
  
  cm07ec <- dat[c("c07eatq01", "c07eatq18r","c07eatq38r","c07eatq49r", 
                  "c07eatq07r","c07eatq26r","c07eatq39", "c07eatq59",
                  "c07eatq10r","c07eatq30", "c07eatq41", "c07eatq61r",
                  "c07eatq14", "c07eatq34r","c07eatq43", "c07eatq63",
                  "m07eatc01", "m07eatc18r","m07eatc38r","m07eatc49r", 
                  "m07eatc07r","m07eatc26r","m07eatc39", "m07eatc59",
                  "m07eatc10r","m07eatc30", "m07eatc41", "m07eatc61r",
                  "m07eatc14", "m07eatc34r","m07eatc43", "m07eatc63")]
  dat$cm07ec <- rowMeans(cm07ec, na.rm=TRUE)
  
  # Activation control - 7R, 18R, 30, 39, 49R
  
  cm01act <- dat[c("c01eatq07r", "c01eatq18r",
                  "c01eatq30",  "c01eatq39", "c01eatq49r",
                  "m01eatc07r", "m01eatc18r",
                  "m01eatc30",  "m01eatc39", "m01eatc49r")]
  dat$cm01act <- rowMeans(cm01act, na.rm=TRUE)
  
  cm03act <- dat[c("c03eatq07r", "c03eatq18r",
                  "c03eatq30",  "c03eatq39", "c03eatq49r",
                  "m03eatc07r", "m03eatc18r",
                  "m03eatc30",  "m03eatc39", "m03eatc49r")]
  dat$cm03act <- rowMeans(cm03act, na.rm=TRUE)
  
  cm05act <- dat[c("c05eatq07r", "c05eatq18r",
                  "c05eatq30",  "c05eatq39", "c05eatq49r",
                  "m05eatc07r", "m05eatc18r",
                  "m05eatc30",  "m05eatc39", "m05eatc49r")]
  dat$cm05act <- rowMeans(cm05act, na.rm=TRUE)
  
  cm07act <- dat[c("c07eatq07r", "c07eatq18r",
                  "c07eatq30",  "c07eatq39", "c07eatq49r",
                  "m07eatc07r", "m07eatc18r",
                  "m07eatc30",  "m07eatc39", "m07eatc49r")]
  dat$cm07act <- rowMeans(cm07act, na.rm=TRUE)
  
  # Attention control - 1, 34R, 38R, 41, 59, 61R
  
  cm01att <- dat[c("c01eatq01", "c01eatq34r",
                  "c01eatq38r","c01eatq41", 
                  "c01eatq59", "c01eatq61r",
                  "m01eatc01", "m01eatc34r",
                  "m01eatc38r","m01eatc41", 
                  "m01eatc59", "m01eatc61r")]
  dat$cm01att <- rowMeans(cm01att, na.rm=TRUE)
  
  cm03att <- dat[c("c03eatq01", "c03eatq34r",
                  "c03eatq38r","c03eatq41", 
                  "c03eatq59", "c03eatq61r",
                  "m03eatc01", "m03eatc34r",
                  "m03eatc38r","m03eatc41", 
                  "m03eatc59", "m03eatc61r")]
  dat$cm03att <- rowMeans(cm03att, na.rm=TRUE)
  
  cm05att <- dat[c("c05eatq01", "c05eatq34r",
                  "c05eatq38r","c05eatq41", 
                  "c05eatq59", "c05eatq61r",
                  "m05eatc01", "m05eatc34r",
                  "m05eatc38r","m05eatc41", 
                  "m05eatc59", "m05eatc61r")]
  dat$cm05att <- rowMeans(cm05att, na.rm=TRUE)
  
  cm07att <- dat[c("c07eatq01", "c07eatq34r",
                  "c07eatq38r","c07eatq41", 
                  "c07eatq59", "c07eatq61r",
                  "m07eatc01", "m07eatc34r",
                  "m07eatc38r","m07eatc41", 
                  "m07eatc59", "m07eatc61r")]
  dat$cm07att <- rowMeans(cm07att, na.rm=TRUE)
  
  # Inhibitory control - 10R, 14, 26R, 43, 63
  
  cm01inh <- dat[c("c01eatq10r", "c01eatq14",
                  "c01eatq26r","c01eatq43", "c01eatq63",
                  "m01eatc10r", "m01eatc14",
                  "m01eatc26r","m01eatc43", "m01eatc63")]
  dat$cm01inh <- rowMeans(cm01inh, na.rm=TRUE)
  
  cm03inh <- dat[c("c03eatq10r", "c03eatq14",
                  "c03eatq26r","c03eatq43", "c03eatq63",
                  "m03eatc10r", "m03eatc14",
                  "m03eatc26r","m03eatc43", "m03eatc63")]
  dat$cm03inh <- rowMeans(cm03inh, na.rm=TRUE)
  
  cm05inh <- dat[c("c05eatq10r", "c05eatq14",
                  "c05eatq26r", "c05eatq43", "c05eatq63",
                  "m05eatc10r", "m05eatc14",
                  "m05eatc26r", "m05eatc43", "m05eatc63")]
  dat$cm05inh <- rowMeans(cm05inh, na.rm=TRUE)
  
  cm07inh <- dat[c("c07eatq10r", "c07eatq14",
                  "c07eatq26r", "c07eatq43", "c07eatq63",
                  "m07eatc10r", "m07eatc14",
                  "m07eatc26r", "m07eatc43", "m07eatc63")]
  dat$cm07inh <- rowMeans(cm07inh, na.rm=TRUE)

### Negative emotionality

  # nebeh has all negative emotionality items (fear, frustration, depressed mood, aggression, shyness)
  
  cm01nebeh <-  dat[c("c01eatq02r","c01eatq13","c01eatq29","c01eatq40", "c01eatq51",  "c01eatq58",
                      "c01eatq05", "c01eatq32","c01eatq60",
                      "c01eatq20", "c01eatq35","c01eatq46", "c01eatq55",  "c01eatq62",
                      "c01eatq09", "c01eatq22","c01eatq36","c01eatq47", "c01eatq56",  "c01eatq64",
                      "c01eatq11", "c01eatq25","c01eatq37","c01eatq50", "c01eatq57",
                      "c01eatq08", "c01eatq15", "c01eatq45", "c01eatq53r",
                      "m01eatc02r","m01eatc13","m01eatc29","m01eatc40", "m01eatc51", "m01eatc58",
                      "m01eatc05", "m01eatc32","m01eatc60",
                      "m01eatc20","m01eatc35","m01eatc46", "m01eatc55", "m01eatc62",
                      "m01eatc09", "m01eatc22","m01eatc36","m01eatc47", "m01eatc56", "m01eatc64",
                      "m01eatc11", "m01eatc25","m01eatc37","m01eatc50", "m01eatc57",
                      "m01eatc08", "m01eatc15", "m01eatc45", "m01eatc53r")]
  dat$cm01nebeh <- rowMeans(cm01nebeh, na.rm=TRUE)
  
  cm03nebeh <- dat[c("c03eatq02r","c03eatq13","c03eatq29","c03eatq40", "c03eatq51",  "c03eatq58",
                      "c03eatq05", "c03eatq32","c03eatq60",
                      "c03eatq20", "c03eatq35","c03eatq46", "c03eatq55",  "c03eatq62",
                      "c03eatq09", "c03eatq22","c03eatq36","c03eatq47", "c03eatq56",  "c03eatq64",
                      "c03eatq11", "c03eatq25","c03eatq37","c03eatq50", "c03eatq57",
                      "c03eatq08", "c03eatq15", "c03eatq45", "c03eatq53r",
                      "m03eatc02r","m03eatc13","m03eatc29","m03eatc40", "m03eatc51", "m03eatc58",
                      "m03eatc05", "m03eatc32","m03eatc60",
                      "m03eatc20","m03eatc35","m03eatc46", "m03eatc55", "m03eatc62",
                      "m03eatc09", "m03eatc22","m03eatc36","m03eatc47", "m03eatc56", "m03eatc64",
                      "m03eatc11", "m03eatc25","m03eatc37","m03eatc50", "m03eatc57",
                      "m03eatc08", "m03eatc15", "m03eatc45", "m03eatc53r")]
  dat$cm03nebeh <- rowMeans(cm03nebeh, na.rm=TRUE)
  
  cm05nebeh <- dat[c("c05eatq02r","c05eatq13","c05eatq29","c05eatq40", "c05eatq51",  "c05eatq58",
                      "c05eatq05", "c05eatq32","c05eatq60",
                      "c05eatq20", "c05eatq35","c05eatq46", "c05eatq55",  "c05eatq62",
                      "c05eatq09", "c05eatq22","c05eatq36","c05eatq47", "c05eatq56",  "c05eatq64",
                      "c05eatq11", "c05eatq25","c05eatq37","c05eatq50", "c05eatq57",
                      "c05eatq08", "c05eatq15", "c05eatq45", "c05eatq53r",
                      "m05eatc02r","m05eatc13","m05eatc29","m05eatc40", "m05eatc51", "m05eatc58",
                      "m05eatc05", "m05eatc32","m05eatc60",
                      "m05eatc20","m05eatc35","m05eatc46", "m05eatc55", "m05eatc62",
                      "m05eatc09", "m05eatc22","m05eatc36","m05eatc47", "m05eatc56", "m05eatc64",
                      "m05eatc11", "m05eatc25","m05eatc37","m05eatc50", "m05eatc57",
                      "m05eatc08", "m05eatc15", "m05eatc45", "m05eatc53r")]
  dat$cm05nebeh <- rowMeans(cm05nebeh, na.rm=TRUE)
  
  cm07nebeh <- dat[c("c07eatq02r","c07eatq13","c07eatq29","c07eatq40", "c07eatq51",  "c07eatq58",
                      "c07eatq05", "c07eatq32","c07eatq60",
                      "c07eatq20", "c07eatq35","c07eatq46", "c07eatq55",  "c07eatq62",
                      "c07eatq09", "c07eatq22","c07eatq36","c07eatq47", "c07eatq56",  "c07eatq64",
                      "c07eatq11", "c07eatq25","c07eatq37","c07eatq50", "c07eatq57",
                      "c07eatq08", "c07eatq15", "c07eatq45", "c07eatq53r",
                      "m07eatc02r","m07eatc13","m07eatc29","m07eatc40", "m07eatc51", "m07eatc58",
                      "m07eatc05", "m07eatc32","m07eatc60",
                      "m07eatc20","m07eatc35","m07eatc46", "m07eatc55", "m07eatc62",
                      "m07eatc09", "m07eatc22","m07eatc36","m07eatc47", "m07eatc56", "m07eatc64",
                      "m07eatc11", "m07eatc25","m07eatc37","m07eatc50", "m07eatc57",
                      "m07eatc08", "m07eatc15", "m07eatc45", "m07eatc53r")]
  dat$cm07nebeh <- rowMeans(cm07nebeh, na.rm=TRUE)
  
  # ne has only fear, frustration, and shyness
  
  cm01ne <- dat[c("c01eatq40", "c01eatq51", "c01eatq32",
                  "c01eatq60", 
                  "c01eatq35", "c01eatq46", "c01eatq62", "c01eatq36",
                  "c01eatq47", "c01eatq56", "c01eatq64", "c01eatq25", "c01eatq57",
                  "m01eatc40", "m01eatc51", "m01eatc32",
                  "m01eatc60", 
                  "m01eatc35", "m01eatc46", "m01eatc62", "m01eatc36",
                  "m01eatc47", "m01eatc56", "m01eatc64", "m01eatc25", "m01eatc57")]
  dat$cm01ne <- rowMeans(cm01ne, na.rm=TRUE)
  
  cm03ne <- dat[c("c03eatq40", "c03eatq51", "c03eatq32",
                  "c03eatq60",
                  "c03eatq35", "c03eatq46", "c03eatq62", "c03eatq36",
                  "c03eatq47", "c03eatq56", "c03eatq64", "c03eatq25", "c03eatq57",
                  "m03eatc40", "m03eatc51", "m03eatc32",
                  "m03eatc60",
                  "m03eatc35", "m03eatc46", "m03eatc62", "m03eatc36",
                  "m03eatc47", "m03eatc56", "m03eatc64", "m03eatc25", "m03eatc57")]
  dat$cm03ne <- rowMeans(cm03ne, na.rm=TRUE)
  
  cm05ne <- dat[c("c05eatq40", "c05eatq51", "c05eatq32",
                  "c05eatq60",
                  "c05eatq35", "c05eatq46", "c05eatq62", "c05eatq36",
                  "c05eatq47", "c05eatq56", "c05eatq64", "c05eatq25", "c05eatq57",
                  "m05eatc40", "m05eatc51", "m05eatc32",
                  "m05eatc60", 
                  "m05eatc35", "m05eatc46", "m05eatc62", "m05eatc36",
                  "m05eatc47", "m05eatc56", "m05eatc64", "m05eatc25", "m05eatc57")]
  dat$cm05ne <- rowMeans(cm05ne, na.rm=TRUE)
  
  cm07ne <- dat[c("c07eatq40", "c07eatq51", "c07eatq32",
                  "c07eatq60", 
                  "c07eatq35", "c07eatq46", "c07eatq62", "c07eatq36",
                  "c07eatq47", "c07eatq56", "c07eatq64", "c07eatq25", "c07eatq57",
                  "m07eatc40", "m07eatc51", "m07eatc32",
                  "m07eatc60", 
                  "m07eatc35", "m07eatc46", "m07eatc62", "m07eatc36",
                  "m07eatc47", "m07eatc56", "m07eatc64", "m07eatc25", "m07eatc57")]
  dat$cm07ne <- rowMeans(cm07ne, na.rm=TRUE)
  
  # Fear - 32, 35, 40, 46, 51, 57
  
  cm01fea <- dat[c("c01eatq32", "c01eatq35", 
                  "c01eatq40", "c01eatq46",
                  "c01eatq51", "c01eatq57",
                  "m01eatc32", "m01eatc35", 
                  "m01eatc40", "m01eatc46",
                  "m01eatc51", "m01eatc57")]
  dat$cm01fea <- rowMeans(cm01fea, na.rm=TRUE)
  
  cm03fea <- dat[c("c03eatq32", "c03eatq35", 
                  "c03eatq40", "c03eatq46",
                  "c03eatq51", "c03eatq57",
                  "m03eatc32", "m03eatc35", 
                  "m03eatc40", "m03eatc46",
                  "m03eatc51", "m03eatc57")]
  dat$cm03fea <- rowMeans(cm03fea, na.rm=TRUE)
  
  cm05fea <- dat[c("c05eatq32", "c05eatq35", 
                  "c05eatq40", "c05eatq46",
                  "c05eatq51", "c05eatq57",
                  "m05eatc32", "m05eatc35", 
                  "m05eatc40", "m05eatc46",
                  "m05eatc51", "m05eatc57")]
  dat$cm05fea <- rowMeans(cm05fea, na.rm=TRUE)
  
  cm07fea <- dat[c("c07eatq32", "c07eatq35", 
                  "c07eatq40", "c07eatq46",
                  "c07eatq51", "c07eatq57",
                  "m07eatc32", "m07eatc35", 
                  "m07eatc40", "m07eatc46",
                  "m07eatc51", "m07eatc57")]
  dat$cm07fea <- rowMeans(cm07fea, na.rm=TRUE)
  
  # Frustration - 25, 36, 47, 56, 60, 62, 64
  
  cm01fru <- dat[c("c01eatq25", "c01eatq36", 
                  "c01eatq47", "c01eatq56",
                  "c01eatq60", "c01eatq62", "c01eatq64",
                  "m01eatc25", "m01eatc36", 
                  "m01eatc47", "m01eatc56",
                  "m01eatc60", "m01eatc62", "m01eatc64")]
  dat$cm01fru <- rowMeans(cm01fru, na.rm=TRUE)
  
  cm03fru <- dat[c("c03eatq25", "c03eatq36", 
                  "c03eatq47", "c03eatq56",
                  "c03eatq60", "c03eatq62", "c03eatq64",
                  "m03eatc25", "m03eatc36", 
                  "m03eatc47", "m03eatc56",
                  "m03eatc60", "m03eatc62", "m03eatc64")]
  dat$cm03fru <- rowMeans(cm03fru, na.rm=TRUE)
  
  cm05fru <- dat[c("c05eatq25", "c05eatq36", 
                  "c05eatq47", "c05eatq56",
                  "c05eatq60", "c05eatq62", "c05eatq64",
                  "m05eatc25", "m05eatc36", 
                  "m05eatc47", "m05eatc56",
                  "m05eatc60", "m05eatc62", "m05eatc64")]
  dat$cm05fru <- rowMeans(cm05fru, na.rm=TRUE)
  
  cm07fru <- dat[c("c07eatq25", "c07eatq36", 
                  "c07eatq47", "c07eatq56",
                  "c07eatq60", "c07eatq62", "c07eatq64",
                  "m07eatc25", "m07eatc36", 
                  "m07eatc47", "m07eatc56",
                  "m07eatc60", "m07eatc62", "m07eatc64")]
  dat$cm07fru <- rowMeans(cm07fru, na.rm=TRUE)
  
  # Aggression - 5, 9, 13, 22, 50, 58
  
  cm01agg <- dat[c("c01eatq05", "c01eatq09", 
                  "c01eatq13", "c01eatq22",
                  "c01eatq50", "c01eatq58",
                  "m01eatc05", "m01eatc09", 
                  "m01eatc13", "m01eatc22",
                  "m01eatc50", "m01eatc58")]
  dat$cm01agg <- rowMeans(cm01agg, na.rm=TRUE)
  
  cm03agg <- dat[c("c03eatq05", "c03eatq09", 
                  "c03eatq13", "c03eatq22",
                  "c03eatq50", "c03eatq58",
                  "m03eatc05", "m03eatc09", 
                  "m03eatc13", "m03eatc22",
                  "m03eatc50", "m03eatc58")]
  dat$cm03agg <- rowMeans(cm03agg, na.rm=TRUE)
  
  cm05agg <- dat[c("c05eatq05", "c05eatq09", 
                  "c05eatq13", "c05eatq22",
                  "c05eatq50", "c05eatq58",
                  "m05eatc05", "m05eatc09", 
                  "m05eatc13", "m05eatc22",
                  "m05eatc50", "m05eatc58")]
  dat$cm05agg <- rowMeans(cm05agg, na.rm=TRUE)
  
  cm07agg <- dat[c("c07eatq05", "c07eatq09", 
                  "c07eatq13", "c07eatq22",
                  "c07eatq50", "c07eatq58",
                  "m07eatc05", "m07eatc09", 
                  "m07eatc13", "m07eatc22",
                  "m07eatc50", "m07eatc58")]
  dat$cm07agg <- rowMeans(cm07agg, na.rm=TRUE)
  
  # Depressed mood - 2R, 11, 20, 29, 37, 55
  
  cm01dep <- dat[c("c01eatq02r", "c01eatq11", 
                  "c01eatq20",  "c01eatq29",
                  "c01eatq37",  "c01eatq55",
                  "m01eatc02r", "m01eatc11", 
                  "m01eatc20",  "m01eatc29",
                  "m01eatc37",  "m01eatc55")]
  dat$cm01dep <- rowMeans(cm01dep, na.rm=TRUE)
  
  cm03dep <- dat[c("c03eatq02r", "c03eatq11", 
                  "c03eatq20",  "c03eatq29",
                  "c03eatq37",  "c03eatq55",
                  "m03eatc02r", "m03eatc11", 
                  "m03eatc20",  "m03eatc29",
                  "m03eatc37",  "m03eatc55")]
  dat$cm03dep <- rowMeans(cm03dep, na.rm=TRUE)
  
  cm05dep <- dat[c("c05eatq02r", "c05eatq11", 
                  "c05eatq20",  "c05eatq29",
                  "c05eatq37",  "c05eatq55",
                  "m05eatc02r", "m05eatc11", 
                  "m05eatc20",  "m05eatc29",
                  "m05eatc37",  "m05eatc55")]
  dat$cm05dep <- rowMeans(cm05dep, na.rm=TRUE)
  
  cm07dep <- dat[c("c07eatq02r", "c07eatq11", 
                  "c07eatq20",  "c07eatq29",
                  "c07eatq37",  "c07eatq55",
                  "m07eatc02r", "m07eatc11", 
                  "m07eatc20",  "m07eatc29",
                  "m07eatc37",  "m07eatc55")]
  dat$cm07dep <- rowMeans(cm07dep, na.rm=TRUE)

  # Shyness - 8, 15, 45, 53R
  
  cm01shy <- dat[c("c01eatq08", "c01eatq15", 
                   "c01eatq45", "c01eatq53r",
                   "m01eatc08", "m01eatc15", 
                   "m01eatc45", "m01eatc53r")]
  dat$cm01shy <- rowMeans(cm01shy, na.rm=TRUE)
  
  cm03shy <- dat[c("c03eatq08", "c03eatq15", 
                   "c03eatq45", "c03eatq53r",
                   "m03eatc08", "m03eatc15", 
                   "m03eatc45", "m03eatc53r")]
  dat$cm03shy <- rowMeans(cm03shy, na.rm=TRUE)
  
  cm05shy <- dat[c("c05eatq08", "c05eatq15", 
                   "c05eatq45", "c05eatq53r",
                   "m05eatc08", "m05eatc15", 
                   "m05eatc45", "m05eatc53r")]
  dat$cm05shy <- rowMeans(cm05shy, na.rm=TRUE)
  
  cm07shy <- dat[c("c07eatq08", "c07eatq15", 
                   "c07eatq45", "c07eatq53r",
                   "m07eatc08", "m07eatc15", 
                   "m07eatc45", "m07eatc53r")]
  dat$cm07shy <- rowMeans(cm07shy, na.rm=TRUE)
  
### Positive emotionality
  
  cm03sur <- dat[c("c03eatq03", "c03eatq19r","c03eatq28r","c03eatq42",
                  "c03eatq48", "c03eatq52", "c03eatq65", "c03eatq66",
                  "c03eatq67", "c03eatq68r","c03eatq69", "c03eatq70",
                  "c03eatq71", "c03eatq72", "m03eatc03", "m03eatc19r", 
                  "m03eatc28r","m03eatc42", "m03eatc48", "m03eatc52", 
                  "m03eatc65", "m03eatc66", "m03eatc67", "m03eatc68r", 
                  "m03eatc69", "m03eatc70", "m03eatc71", "m03eatc72")]
  dat$cm03sur <- rowMeans(cm03sur, na.rm=TRUE)
  
  cm05sur <- dat[c("c05eatq03", "c05eatq19r", "c05eatq28r", "c05eatq42",
                  "c05eatq48", "c05eatq52",  "c05eatq65", "c05eatq66",
                  "c05eatq67", "c05eatq68r", "c05eatq69", "c05eatq70",
                  "c05eatq71", "c05eatq72",  "m05eatc03", "m05eatc19r", 
                  "m05eatc28r", "m05eatc42", "m05eatc48", "m05eatc52", 
                  "m05eatc65", "m05eatc66",  "m05eatc67", "m05eatc68r", 
                  "m05eatc69", "m05eatc70",  "m05eatc71", "m05eatc72")]
  dat$cm05sur <- rowMeans(cm05sur, na.rm=TRUE)
  
  cm07sur <- dat[c("c07eatq03", "c07eatq19r", "c07eatq28r", "c07eatq42", 
                   "c07eatq48", "c07eatq52", "c07eatq65", "c07eatq66",
                   "c07eatq67", "c07eatq68r","c07eatq69", "c07eatq70",
                   "c07eatq71", "c07eatq72", "m07eatc03","m07eatc19r",
                   "m07eatc28r", "m07eatc42", "m07eatc48", "m07eatc52",
                   "m07eatc65", "m07eatc66", "m07eatc67", "m07eatc68r",
                   "m07eatc69", "m07eatc70","m07eatc71", "m07eatc72")]
  dat$cm07sur <- rowMeans(cm07sur, na.rm=TRUE)
  
  # Affiliation
  
  cm01aff <- dat[c("c01eatq17", "c01eatq27","c01eatq31","c01eatq44",
                  "c01eatq54", "m01eatc17", "m01eatc27","m01eatc31",
                  "m01eatc44", "m01eatc54")]
  dat$cm01aff <- rowMeans(cm01aff, na.rm=TRUE)
  
  cm03aff <- dat[c("c03eatq17", "c03eatq27","c03eatq31","c03eatq44",
                  "c03eatq54", "m03eatc17", "m03eatc27","m03eatc31",
                  "m03eatc44", "m03eatc54")]
  dat$cm03aff <- rowMeans(cm03aff, na.rm=TRUE)

  cm05aff <- dat[c("c05eatq17", "c05eatq27","c05eatq31","c05eatq44",
                  "c05eatq54", "m05eatc17", "m05eatc27","m05eatc31",
                  "m05eatc44", "m05eatc54")]
  dat$cm05aff <- rowMeans(cm05aff, na.rm=TRUE)

  cm07aff <- dat[c("c07eatq17", "c07eatq27","c07eatq31","c07eatq44",
                  "c07eatq54", "m07eatc17", "m07eatc27","m07eatc31",
                  "m07eatc44", "m07eatc54")]
  dat$cm07aff <- rowMeans(cm07aff, na.rm=TRUE)

### Descriptive Statistics    

psych::describe(dat$cm01ec)
psych::describe(dat$cm03ec)
psych::describe(dat$cm05ec)
psych::describe(dat$cm07ec)

omega(cm01ec)
omega(cm03ec)
omega(cm05ec)
omega(cm07ec)

psych::describe(dat$cm01act)
psych::describe(dat$cm03act)
psych::describe(dat$cm05act)
psych::describe(dat$cm07act)

omega(cm01act)
omega(cm03act)
omega(cm05act)
omega(cm07act)

psych::describe(dat$cm01att)
psych::describe(dat$cm03att)
psych::describe(dat$cm05att)
psych::describe(dat$cm07att)

omega(cm01att)
omega(cm03att)
omega(cm05att)
omega(cm07att)

psych::describe(dat$cm01inh)
psych::describe(dat$cm03inh)
psych::describe(dat$cm05inh)
psych::describe(dat$cm07inh)

omega(cm01inh)
omega(cm03inh)
omega(cm05inh)
omega(cm07inh)

psych::describe(dat$cm01nebeh)
psych::describe(dat$cm03nebeh)
psych::describe(dat$cm05nebeh)
psych::describe(dat$cm07nebeh)

omega(cm01nebeh)
omega(cm03nebeh)
omega(cm05nebeh)
omega(cm07nebeh)

psych::describe(dat$cm01ne)
psych::describe(dat$cm03ne)
psych::describe(dat$cm05ne)
psych::describe(dat$cm07ne)

omega(cm01ne)
omega(cm03ne)
omega(cm05ne)
omega(cm07ne)

psych::describe(dat$cm01fea)
psych::describe(dat$cm03fea)
psych::describe(dat$cm05fea)
psych::describe(dat$cm07fea)

omega(cm01fea)
omega(cm03fea)
omega(cm05fea)
omega(cm07fea)

psych::describe(dat$cm01fru)
psych::describe(dat$cm03fru)
psych::describe(dat$cm05fru)
psych::describe(dat$cm07fru)

omega(cm01fru)
omega(cm03fru)
omega(cm05fru)
omega(cm07fru)

psych::describe(dat$cm01agg)
psych::describe(dat$cm03agg)
psych::describe(dat$cm05agg)
psych::describe(dat$cm07agg)

omega(cm01agg)
omega(cm03agg)
omega(cm05agg)
omega(cm07agg)

psych::describe(dat$cm01dep)
psych::describe(dat$cm03dep)
psych::describe(dat$cm05dep)
psych::describe(dat$cm07dep)

omega(cm01dep)
omega(cm03dep)
omega(cm05dep)
omega(cm07dep)

psych::describe(dat$cm01shy)
psych::describe(dat$cm03shy)
psych::describe(dat$cm05shy)
psych::describe(dat$cm07shy)

omega(cm01shy)
omega(cm03shy)
omega(cm05shy)
omega(cm07shy)

#psych::describe(dat$cm01sur)
psych::describe(dat$cm03sur)
psych::describe(dat$cm05sur)
psych::describe(dat$cm07sur)

#omega(cm01sur)
omega(cm03sur)
omega(cm05sur)
omega(cm07sur)

psych::describe(dat$cm01aff)
psych::describe(dat$cm03aff)
psych::describe(dat$cm05aff)
psych::describe(dat$cm07aff)

omega(cm01aff)
omega(cm03aff)
omega(cm05aff)
omega(cm07aff)

##### NEIGHBORHOOD DESCRIPTIVE STATISTICS ===========================================================================

### COLLECTIVE EFFICACY (CLEF)
# Higher scores = more collective efficacy
# No reverse-keyed items

m01clef <- dat[c("m01clef01", "m01clef02","m01clef03","m01clef04","m01clef05")]
dat$m01clef <- rowMeans(m01clef, na.rm=TRUE)
psych::describe(dat$m01clef)
omega(m01clef)

m03clef <- dat[c("m03clef01", "m03clef02","m03clef03","m03clef04","m03clef05")]
dat$m03clef <- rowMeans(m03clef, na.rm=TRUE)
psych::describe(dat$m03clef)
omega(m03clef)

m05clef <- dat[c("m05clef01", "m05clef02","m05clef03","m05clef04","m05clef05")]
dat$m05clef <- rowMeans(m05clef, na.rm=TRUE)
psych::describe(dat$m05clef)
omega(m05clef)

m07clef <- dat[c("m07clef01", "m07clef02","m07clef03","m07clef04","m07clef05")]
dat$m07clef <- rowMeans(m07clef, na.rm=TRUE)
psych::describe(dat$m07clef)
omega(m07clef)

d05clef <- dat[c("d05clef01", "d05clef02","d05clef03","d05clef04","d05clef05")]
dat$d05clef <- rowMeans(d05clef, na.rm=TRUE)
psych::describe(dat$d05clef)
omega(d05clef)

d07clef <- dat[c("d07clef01", "d07clef02","d07clef03","d07clef04","d07clef05")]
dat$d07clef <- rowMeans(d07clef, na.rm=TRUE)
psych::describe(dat$d07clef)
omega(d07clef)

### NEIGHBORHOOD CULTURAL/SOCIAL COHESION (NCSC)
# Higher scores = more neighborhood/cultural cohesion
# 4 reverse-keyed items - 9, 10, 11, 13

# Reverse-score
dat$m01ncsc09r <- 5-dat$m01ncsc09
dat$m01ncsc10r <- 5-dat$m01ncsc10
dat$m01ncsc11r <- 5-dat$m01ncsc11
dat$m01ncsc13r <- 5-dat$m01ncsc13

dat$m03ncsc09r <- 5-dat$m03ncsc09
dat$m03ncsc10r <- 5-dat$m03ncsc10
dat$m03ncsc11r <- 5-dat$m03ncsc11
dat$m03ncsc13r <- 5-dat$m03ncsc13

dat$m05ncsc09r <- 5-dat$m05ncsc09
dat$m05ncsc10r <- 5-dat$m05ncsc10
dat$m05ncsc11r <- 5-dat$m05ncsc11
dat$m05ncsc13r <- 5-dat$m05ncsc13

dat$d05ncsc09r <- 5-dat$d05ncsc09
dat$d05ncsc10r <- 5-dat$d05ncsc10
dat$d05ncsc11r <- 5-dat$d05ncsc11
dat$d05ncsc13r <- 5-dat$d05ncsc13

m01cohesion <- dat[c("m01ncsc04", "m01ncsc06","m01ncsc08","m01ncsc10r","m01ncsc11r",
                     "m01ncsc05", "m01ncsc07","m01ncsc09r","m01ncsc12","m01ncsc13r")]
dat$m01cohesion <- rowMeans(m01cohesion, na.rm=TRUE)
psych::describe(dat$m01cohesion)
omega(m01cohesion)

m03cohesion <- dat[c("m03ncsc04", "m03ncsc06","m03ncsc08","m03ncsc10r","m03ncsc11r",
                     "m03ncsc05", "m03ncsc07","m03ncsc09r","m03ncsc12","m03ncsc13r")]
dat$m03cohesion <- rowMeans(m03cohesion, na.rm=TRUE)
psych::describe(dat$m03cohesion)
omega(m03cohesion)

m05cohesion <- dat[c("m05ncsc04", "m05ncsc06","m05ncsc08","m05ncsc10r","m05ncsc11r",
                     "m05ncsc05", "m05ncsc07","m05ncsc09r","m05ncsc12","m05ncsc13r")]
dat$m05cohesion <- rowMeans(m05cohesion, na.rm=TRUE)
psych::describe(dat$m05cohesion)
omega(m05cohesion)

d05cohesion <- dat[c("d05ncsc04", "d05ncsc06","d05ncsc08","d05ncsc10r","d05ncsc11r",
                      "d05ncsc05", "d05ncsc07","d05ncsc09r","d05ncsc12","d05ncsc13r")]
dat$d05cohesion <- rowMeans(d05cohesion, na.rm=TRUE)
psych::describe(dat$d05cohesion)
omega(d05cohesion)

### NEIGHBORHOOD CRIMINAL EVENTS (NCEV)
# Higher scores = more neighborhood criminal events
# No reverse-keyed items

# Child
c01ncev <- dat[c("c01ncev01", "c01ncev02", "c01ncev03", "c01ncev04", "c01ncev05",
                 "c01ncev06", "c01ncev07", "c01ncev08", "c01ncev09", "c01ncev10")]
dat$c01ncev <- rowMeans(c01ncev, na.rm=TRUE)
psych::describe(dat$c01ncev)
omega(c01ncev)

c03ncev <- dat[c("c03ncev01", "c03ncev02", "c03ncev03", "c03ncev04", "c03ncev05",
                 "c03ncev06", "c03ncev07", "c03ncev08", "c03ncev09", "c03ncev10")]
dat$c03ncev <- rowMeans(c03ncev, na.rm=TRUE)
psych::describe(dat$c03ncev)
omega(c03ncev)

c05ncev <- dat[c("c05ncev01", "c05ncev02", "c05ncev03", "c05ncev04", "c05ncev05",
                 "c05ncev06", "c05ncev07", "c05ncev08", "c05ncev09", "c05ncev10")]
dat$c05ncev <- rowMeans(c05ncev, na.rm=TRUE)
psych::describe(dat$c05ncev)
omega(c05ncev)

c07ncev <- dat[c("c07ncev01", "c07ncev02", "c07ncev03", "c07ncev04", "c07ncev05",
                 "c07ncev06", "c07ncev07", "c07ncev08", "c07ncev09", "c07ncev10")]
dat$c07ncev <- rowMeans(c07ncev, na.rm=TRUE)
psych::describe(dat$c07ncev)
omega(c07ncev)
hist(dat$c07ncev)

# Mom
m01ncev <- dat[c("m01ncev01", "m01ncev02", "m01ncev03", "m01ncev04", "m01ncev05",
                 "m01ncev06", "m01ncev07", "m01ncev08", "m01ncev09", "m01ncev10")]
dat$m01ncev <- rowMeans(m01ncev, na.rm=TRUE)
psych::describe(dat$m01ncev)
omega(m01ncev)

m03ncev <- dat[c("m03ncev01", "m03ncev02", "m03ncev03", "m03ncev04", "m03ncev05",
                 "m03ncev06", "m03ncev07", "m03ncev08", "m03ncev09", "m03ncev10")]
dat$m03ncev <- rowMeans(m03ncev, na.rm=TRUE)
psych::describe(dat$m03ncev)
omega(m03ncev)

m05ncev <- dat[c("m05ncev01", "m05ncev02", "m05ncev03", "m05ncev04", "m05ncev05",
                 "m05ncev06", "m05ncev07", "m05ncev08", "m05ncev09", "m05ncev10")]
dat$m05ncev <- rowMeans(m05ncev, na.rm=TRUE)
psych::describe(dat$m05ncev)
omega(m05ncev)

m07ncev <- dat[c("m07ncev01", "m07ncev02", "m07ncev03", "m07ncev04", "m07ncev05",
                 "m07ncev06", "m07ncev07", "m07ncev08", "m07ncev09", "m07ncev10")]
dat$m07ncev <- rowMeans(m07ncev, na.rm=TRUE)
psych::describe(dat$m07ncev)
omega(m07ncev)

# Dad
d07ncev <- dat[c("d07ncev01", "d07ncev02", "d07ncev03", "d07ncev04", "d07ncev05",
                 "d07ncev06", "d07ncev07", "d07ncev08", "d07ncev09", "d07ncev10")]
dat$d07ncev <- rowMeans(d07ncev, na.rm=TRUE)
psych::describe(dat$d07ncev)
omega(d07ncev)

### NEIGHBORHOOD QUALITY (NQUA)
# Higher scores = better neighborhood quality
# No reverse-keyed items

# Child
c01nqua <- dat[c("c01nqua01", "c01nqua03", "c01nqua06", "c01nqua07", "c01nqua11", "c01nqua12")]
dat$c01nqua <- rowMeans(c01nqua, na.rm=TRUE)
psych::describe(dat$c01nqua)
omega(c01nqua)

c03nqua <- dat[c("c03nqua01", "c03nqua03", "c03nqua06", "c03nqua07", "c03nqua11", "c03nqua12")]
dat$c03nqua <- rowMeans(c03nqua, na.rm=TRUE)
psych::describe(dat$c03nqua)
omega(c03nqua)

c05nqua <- dat[c("c05nqua01", "c05nqua03", "c05nqua06", "c05nqua07", "c05nqua11", "c05nqua12")]
dat$c05nqua <- rowMeans(c05nqua, na.rm=TRUE)
psych::describe(dat$c05nqua)
omega(c05nqua)

c07nqua <- dat[c("c07nqua01", "c07nqua03", "c07nqua06", "c07nqua07", "c07nqua11", "c07nqua12")]
dat$c07nqua <- rowMeans(c07nqua, na.rm=TRUE)
psych::describe(dat$c07nqua)
omega(c07nqua)

# Mom
m01nqua <- dat[c("m01nqua01", "m01nqua03", "m01nqua06", "m01nqua07", "m01nqua11", "m01nqua12")]
dat$m01nqua <- rowMeans(m01nqua, na.rm=TRUE)
psych::describe(dat$m01nqua)
omega(m01nqua)

m03nqua <- dat[c("m03nqua01", "m03nqua03", "m03nqua06", "m03nqua07", "m03nqua11", "m03nqua12")]
dat$m03nqua <- rowMeans(m03nqua, na.rm=TRUE)
psych::describe(dat$m03nqua)
omega(m03nqua)

m05nqua <- dat[c("m05nqua01", "m05nqua03", "m05nqua06", "m05nqua07", "m05nqua11", "m05nqua12")]
dat$m05nqua <- rowMeans(m05nqua, na.rm=TRUE)
psych::describe(dat$m05nqua)
omega(m05nqua)

m07nqua <- dat[c("m07nqua01", "m07nqua03", "m07nqua06", "m07nqua07", "m07nqua11", "m07nqua12")]
dat$m07nqua <- rowMeans(m07nqua, na.rm=TRUE)
psych::describe(dat$m07nqua)
omega(m07nqua)

# Dad
d07nqua <- dat[c("d07nqua01", "d07nqua03", "d07nqua06", "d07nqua07", "d07nqua11", "d07nqua12")]
dat$d07nqua <- rowMeans(d07nqua, na.rm=TRUE)
psych::describe(dat$d07nqua)
omega(d07nqua)

### NEIGHBORHOOD RECIPROCATED EXCHANGE (NREX)
# Higher scores = more reciprocated exchange
# No reverse-keyed items

# Mom
m01nrex <- dat[c("m01nrex01", "m01nrex02", "m01nrex03", "m01nrex04", "m01nrex05")]
dat$m01nrex <- rowMeans(m01nrex, na.rm=TRUE)
psych::describe(dat$m01nrex)
omega(m01nrex)

m03nrex <- dat[c("m03nrex01", "m03nrex02", "m03nrex03", "m03nrex04", "m03nrex05")]
dat$m03nrex <- rowMeans(m03nrex, na.rm=TRUE)
psych::describe(dat$m03nrex)
omega(m03nrex)

m05nrex <- dat[c("m05nrex01", "m05nrex02", "m05nrex03", "m05nrex04", "m05nrex05")]
dat$m05nrex <- rowMeans(m05nrex, na.rm=TRUE)
psych::describe(dat$m05nrex)
omega(m05nrex)

### NEIGHBORHOOD SAFETY (PARENTS ACTIONS WITH CHILDREN CONCERNING NEIGHBORHOOD)
# Higher scores = less safety
# No reverse-scored items

# Mom
m01pact <- dat[c("m01pact01", "m01pact02", "m01pact03", "m01pact04", "m01pact05")]
dat$m01pact <- rowMeans(m01pact, na.rm=TRUE)
psych::describe(dat$m01pact)
omega(m01pact)

m03pact <- dat[c("m03pact01", "m03pact02", "m03pact03", "m03pact04", "m03pact05")]
dat$m03pact <- rowMeans(m03pact, na.rm=TRUE)
psych::describe(dat$m03pact)
omega(m03pact)

m05pact <- dat[c("m05pact01", "m05pact02", "m05pact03", "m05pact04", "m05pact05")]
dat$m05pact <- rowMeans(m05pact, na.rm=TRUE)
psych::describe(dat$m05pact)
omega(m05pact)

# Dad
d03pact <- dat[c("d03pact01", "d03pact02", "d03pact03", "d03pact04", "d03pact05")]
dat$d03pact <- rowMeans(d03pact, na.rm=TRUE)
psych::describe(dat$d03pact)
omega(d03pact)

length(which(dat$d03pact>0)) # only 10 dad PACT at wave 3

d05pact <- dat[c("d05pact01", "d05pact02", "d05pact03", "d05pact04", "d05pact05")]
dat$d05pact <- rowMeans(d05pact, na.rm=TRUE)
psych::describe(dat$d05pact)
omega(d05pact)

### PROXIMITY OF FAMILY AND FRIENDS
# Higher scores = more friends/fam in neighborhood
# No reverse-keyed items

# Mom
m01prff <- dat[c("m01prff01", "m01prff02")]
dat$m01prff <- rowMeans(m01prff, na.rm=TRUE)
psych::describe(dat$m01prff)
cor.test(dat$m01prff01, dat$m01prff02)

m03prff <- dat[c("m03prff01", "m03prff02")]
dat$m03prff <- rowMeans(m03prff, na.rm=TRUE)
psych::describe(dat$m03prff)
cor.test(dat$m03prff01, dat$m03prff02)

m05prff <- dat[c("m05prff01", "m05prff02")]
dat$m05prff <- rowMeans(m05prff, na.rm=TRUE)
psych::describe(dat$m05prff)
cor.test(dat$m05prff01, dat$m05prff02)

# Dad
d01prff <- dat[c("d01prff01", "d01prff02")]
dat$d01prff <- rowMeans(d01prff, na.rm=TRUE)
psych::describe(dat$d01prff)
cor.test(dat$d01prff01, dat$d01prff02)

d03prff <- dat[c("d03prff01", "d03prff02")]
dat$d03prff <- rowMeans(d03prff, na.rm=TRUE)
psych::describe(dat$d03prff)
cor.test(dat$d03prff01, dat$d03prff02)

d05prff <- dat[c("d05prff01", "d05prff02")]
dat$d05prff <- rowMeans(d05prff, na.rm=TRUE)
psych::describe(dat$d05prff)
cor.test(dat$d05prff01, dat$d05prff02)

### INTERVIEWER
# Higher scores = quieter/safer/more well-maintained
# 1 reverse-keyed item about noise

# fin4 = noise; 2 = very quiet and 5 = very noisy (needs to be reverse-scored)
# fin5 = safety; 2 = dangerous and 5 = obviously safe
# fin6 = deterioration; 2 = very deteriorated and 5 = very well-maintained

dat$c01v1fin4r <- 7-dat$c01v1fin4
dat$c03v1fin4r <- 7-dat$c03v1fin4
dat$c03v2fin4r <- 7-dat$c03v2fin4
dat$c05v1fin4r <- 7-dat$c05v1fin4
dat$c05v2fin4r <- 7-dat$c05v2fin4
dat$c07v1fin4r <- 7-dat$c07v1fin4
dat$c07v2fin4r <- 7-dat$c07v2fin4

dat$m01v1fin4r <- 7-dat$m01v1fin4
dat$m03v1fin4r <- 7-dat$m03v1fin4
dat$m03v2fin4r <- 7-dat$m03v2fin4
dat$m05v1fin4r <- 7-dat$m05v1fin4
dat$m05v2fin4r <- 7-dat$m05v2fin4
dat$m07v1fin4r <- 7-dat$m07v1fin4
dat$m07v2fin4r <- 7-dat$m07v2fin4

dat$d01v1fin4r <- 7-dat$d01v1fin4
dat$d03v1fin4r <- 7-dat$d03v1fin4
dat$d03v2fin4r <- 7-dat$d03v2fin4
dat$d05v1fin4r <- 7-dat$d05v1fin4
dat$d05v2fin4r <- 7-dat$d05v2fin4
dat$d07v1fin4r <- 7-dat$d07v1fin4
dat$d07v2fin4r <- 7-dat$d07v2fin4

### Child

# Wave 1
c01intneigh <- dat[c("c01v1fin4r", "c01v1fin5", "c01v1fin6")]
dat$c01intneigh <- rowMeans(c01intneigh, na.rm=TRUE)
dat$c01intneigh <- dat$c01intneigh-1
psych::describe(dat$c01intneigh)
omega(c01intneigh)

# Wave 3
c03intneigh <- dat[c("c03v1fin4r", "c03v1fin5", "c03v1fin6",
                     "c03v2fin4r", "c03v2fin5", "c03v2fin6")]
dat$c03intneigh <- rowMeans(c03intneigh, na.rm=TRUE)
dat$c03intneigh <- dat$c03intneigh-1
psych::describe(dat$c03intneigh)
omega(c03intneigh)

c03v1intneigh <- dat[c("c03v1fin4r", "c03v1fin5", "c03v1fin6")]
dat$c03v1intneigh <- rowMeans(c03v1intneigh, na.rm=TRUE)
dat$c03v1intneigh <- dat$c03v1intneigh-1
psych::describe(dat$c03v1intneigh)

c03v2intneigh <- dat[c("c03v2fin4r", "c03v2fin5", "c03v2fin6")]
dat$c03v2intneigh <- rowMeans(c03v2intneigh, na.rm=TRUE)
dat$c03v2intneigh <- dat$c03v2intneigh-1
psych::describe(dat$c03v2intneigh)

# Wave 5
c05intneigh <- dat[c("c05v1fin4r", "c05v1fin5", "c05v1fin6",
                     "c05v2fin4r", "c05v2fin5", "c05v2fin6")]
dat$c05intneigh <- rowMeans(c05intneigh, na.rm=TRUE)
dat$c05intneigh <- dat$c05intneigh-1
psych::describe(dat$c05intneigh)
omega(c05intneigh)

c05v1intneigh <- dat[c("c05v1fin4r", "c05v1fin5", "c05v1fin6")]
dat$c05v1intneigh <- rowMeans(c05v1intneigh, na.rm=TRUE)
dat$c05v1intneigh <- dat$c05v1intneigh-1
psych::describe(dat$c05v1intneigh)

c05v2intneigh <- dat[c("c05v2fin4r", "c05v2fin5", "c05v2fin6")]
dat$c05v2intneigh <- rowMeans(c05v2intneigh, na.rm=TRUE)
dat$c05v2intneigh <- dat$c05v2intneigh-1
psych::describe(dat$c05v2intneigh)

# Wave 7
c07intneigh <- dat[c("c07v1fin4r", "c07v1fin5", "c07v1fin6",
                     "c07v2fin4r", "c07v2fin5", "c07v2fin6")]
dat$c07intneigh <- rowMeans(c07intneigh, na.rm=TRUE)
dat$c07intneigh <- dat$c07intneigh-1
psych::describe(dat$c07intneigh)
omega(c07intneigh)

c07v1intneigh <- dat[c("c07v1fin4r", "c07v1fin5", "c07v1fin6")]
dat$c07v1intneigh <- rowMeans(c07v1intneigh, na.rm=TRUE)
dat$c07v1intneigh <- dat$c07v1intneigh-1
psych::describe(dat$c07v1intneigh)

c07v2intneigh <- dat[c("c07v2fin4r", "c07v2fin5", "c07v2fin6")]
dat$c07v2intneigh <- rowMeans(c07v2intneigh, na.rm=TRUE)
dat$c07v2intneigh <- dat$c07v2intneigh-1
psych::describe(dat$c07v2intneigh)

### Mom

# Wave 1
m01intneigh <- dat[c("m01v1fin4r", "m01v1fin5", "m01v1fin6")]
dat$m01intneigh <- rowMeans(m01intneigh, na.rm=TRUE)
dat$m01intneigh <- dat$m01intneigh-1
psych::describe(dat$m01intneigh)
omega(m01intneigh)

# Wave 3
m03intneigh <- dat[c("m03v1fin4r", "m03v1fin5", "m03v1fin6",
                     "m03v2fin4r", "m03v2fin5", "m03v2fin6")]
dat$m03intneigh <- rowMeans(m03intneigh, na.rm=TRUE)
dat$m03intneigh <- dat$m03intneigh-1
psych::describe(dat$m03intneigh)
omega(m03intneigh)

m03v1intneigh <- dat[c("m03v1fin4r", "m03v1fin5", "m03v1fin6")]
dat$m03v1intneigh <- rowMeans(m03v1intneigh, na.rm=TRUE)
dat$m03v1intneigh <- dat$m03v1intneigh-1
psych::describe(dat$m03v1intneigh)

m03v2intneigh <- dat[c("m03v2fin4r", "m03v2fin5", "m03v2fin6")]
dat$m03v2intneigh <- rowMeans(m03v2intneigh, na.rm=TRUE)
dat$m03v2intneigh <- dat$m03v2intneigh-1
psych::describe(dat$m03v2intneigh)

# Wave 5
m05intneigh <- dat[c("m05v1fin4r", "m05v1fin5", "m05v1fin6",
                     "m05v2fin4r", "m05v2fin5", "m05v2fin6")]
dat$m05intneigh <- rowMeans(m05intneigh, na.rm=TRUE)
dat$m05intneigh <- dat$m05intneigh-1
psych::describe(dat$m05intneigh)
omega(m05intneigh)

m05v1intneigh <- dat[c("m05v1fin4r", "m05v1fin5", "m05v1fin6")]
dat$m05v1intneigh <- rowMeans(m05v1intneigh, na.rm=TRUE)
dat$m05v1intneigh <- dat$m05v1intneigh-1
psych::describe(dat$m05v1intneigh)

m05v2intneigh <- dat[c("m05v2fin4r", "m05v2fin5", "m05v2fin6")]
dat$m05v2intneigh <- rowMeans(m05v2intneigh, na.rm=TRUE)
dat$m05v2intneigh <- dat$m05v2intneigh-1
psych::describe(dat$m05v2intneigh)

# Wave 7
m07intneigh <- dat[c("m07v1fin4r", "m07v1fin5", "m07v1fin6",
                     "m07v2fin4r", "m07v2fin5", "m07v2fin6")]
dat$m07intneigh <- rowMeans(m07intneigh, na.rm=TRUE)
dat$m07intneigh <- dat$m07intneigh-1
psych::describe(dat$m07intneigh)
omega(m07intneigh)

m07v1intneigh <- dat[c("m07v1fin4r", "m07v1fin5", "m07v1fin6")]
dat$m07v1intneigh <- rowMeans(m07v1intneigh, na.rm=TRUE)
dat$m07v1intneigh <- dat$m07v1intneigh-1
psych::describe(dat$m07v1intneigh)

m07v2intneigh <- dat[c("m07v2fin4r", "m07v2fin5", "m07v2fin6")]
dat$m07v2intneigh <- rowMeans(m07v2intneigh, na.rm=TRUE)
dat$m07v2intneigh <- dat$m07v2intneigh-1
psych::describe(dat$m07v2intneigh)

### Dad

# Wave 1
d01intneigh <- dat[c("d01v1fin4r", "d01v1fin5", "d01v1fin6")]
dat$d01intneigh <- rowMeans(d01intneigh, na.rm=TRUE)
dat$d01intneigh <- dat$d01intneigh-1
psych::describe(dat$d01intneigh)
omega(d01intneigh)

# Wave 3
d03intneigh <- dat[c("d03v1fin4r", "d03v1fin5", "d03v1fin6",
                     "d03v2fin4r", "d03v2fin5", "d03v2fin6")]
dat$d03intneigh <- rowMeans(d03intneigh, na.rm=TRUE)
dat$d03intneigh <- dat$d03intneigh-1
psych::describe(dat$d03intneigh)
omega(d03intneigh)

d03v1intneigh <- dat[c("d03v1fin4r", "d03v1fin5", "d03v1fin6")]
dat$d03v1intneigh <- rowMeans(d03v1intneigh, na.rm=TRUE)
dat$d03v1intneigh <- dat$d03v1intneigh-1
psych::describe(dat$d03v1intneigh)

d03v2intneigh <- dat[c("d03v2fin4r", "d03v2fin5", "d03v2fin6")]
dat$d03v2intneigh <- rowMeans(d03v2intneigh, na.rm=TRUE)
dat$d03v2intneigh <- dat$d03v2intneigh-1
psych::describe(dat$d03v2intneigh)

# Wave 5
d05intneigh <- dat[c("d05v1fin4r", "d05v1fin5", "d05v1fin6",
                     "d05v2fin4r", "d05v2fin5", "d05v2fin6")]
dat$d05intneigh <- rowMeans(d05intneigh, na.rm=TRUE)
dat$d05intneigh <- dat$d05intneigh-1
psych::describe(dat$d05intneigh)
omega(d05intneigh)

d05v1intneigh <- dat[c("d05v1fin4r", "d05v1fin5", "d05v1fin6")]
dat$d05v1intneigh <- rowMeans(d05v1intneigh, na.rm=TRUE)
dat$d05v1intneigh <- dat$d05v1intneigh-1
psych::describe(dat$d05v1intneigh)

d05v2intneigh <- dat[c("d05v2fin4r", "d05v2fin5", "d05v2fin6")]
dat$d05v2intneigh <- rowMeans(d05v2intneigh, na.rm=TRUE)
dat$d05v2intneigh <- dat$d05v2intneigh-1
psych::describe(dat$d05v2intneigh)

# Wave 7
d07intneigh <- dat[c("d07v1fin4r", "d07v1fin5", "d07v1fin6",
                     "d07v2fin4r", "d07v2fin5", "d07v2fin6")]
dat$d07intneigh <- rowMeans(d07intneigh, na.rm=TRUE)
dat$d07intneigh <- dat$d07intneigh-1
psych::describe(dat$d07intneigh)
omega(d07intneigh)

d07v1intneigh <- dat[c("d07v1fin4r", "d07v1fin5", "d07v1fin6")]
dat$d07v1intneigh <- rowMeans(d07v1intneigh, na.rm=TRUE)
dat$d07v1intneigh <- dat$d07v1intneigh-1
psych::describe(dat$d07v1intneigh)

d07v2intneigh <- dat[c("d07v2fin4r", "d07v2fin5", "d07v2fin6")]
dat$d07v2intneigh <- rowMeans(d07v2intneigh, na.rm=TRUE)
dat$d07v2intneigh <- dat$d07v2intneigh-1
psych::describe(dat$d07v2intneigh)

##### RESEARCH QUESTION 1: AGREEMENT AMONG INFORMANTS ##############################################################

# Criminal events
cor.test(dat$c01ncev, dat$m01ncev, use = "complete.obs")
cor.test(dat$c03ncev, dat$m03ncev, use = "complete.obs")
cor.test(dat$c05ncev, dat$m05ncev, use = "complete.obs")
cor.test(dat$c07ncev, dat$m07ncev, use = "complete.obs")
cor.test(dat$c07ncev, dat$d07ncev, use = "complete.obs")
cor.test(dat$m07ncev, dat$d07ncev, use = "complete.obs")

# Neighborhood quality
cor.test(dat$c01nqua, dat$m01nqua, use = "complete.obs")
cor.test(dat$c03nqua, dat$m03nqua, use = "complete.obs")
cor.test(dat$c05nqua, dat$m05nqua, use = "complete.obs")
cor.test(dat$c07nqua, dat$m07nqua, use = "complete.obs")
cor.test(dat$c07nqua, dat$d07nqua, use = "complete.obs")
cor.test(dat$m07nqua, dat$d07nqua, use = "complete.obs")

# Neighborhood safety
cor.test(dat$m03pact, dat$d03pact, use = "complete.obs")
cor.test(dat$m05pact, dat$d05pact, use = "complete.obs")

# Interviewer ratings
cor.test(dat$c03v1intneigh, dat$c03v2intneigh, use = "complete.obs")
cor.test(dat$c05v1intneigh, dat$c05v2intneigh, use = "complete.obs")
cor.test(dat$c07v1intneigh, dat$c07v2intneigh, use = "complete.obs")
cor.test(dat$m03v1intneigh, dat$m03v2intneigh, use = "complete.obs")
cor.test(dat$m05v1intneigh, dat$m05v2intneigh, use = "complete.obs")
cor.test(dat$m07v1intneigh, dat$m07v2intneigh, use = "complete.obs")
cor.test(dat$d03v1intneigh, dat$d03v2intneigh, use = "complete.obs")
cor.test(dat$d05v1intneigh, dat$d05v2intneigh, use = "complete.obs")
cor.test(dat$d07v1intneigh, dat$d07v2intneigh, use = "complete.obs")

cor.test(dat$c01intneigh, dat$m01intneigh, use = "complete.obs")
cor.test(dat$c01intneigh, dat$d01intneigh, use = "complete.obs")
cor.test(dat$m01intneigh, dat$d01intneigh, use = "complete.obs")
cor.test(dat$c03v1intneigh, dat$m03v1intneigh, use = "complete.obs")
cor.test(dat$c03v1intneigh, dat$d03v1intneigh, use = "complete.obs")
cor.test(dat$m03v1intneigh, dat$d03v1intneigh, use = "complete.obs")
cor.test(dat$c05v1intneigh, dat$m05v1intneigh, use = "complete.obs")
cor.test(dat$c05v1intneigh, dat$d05v1intneigh, use = "complete.obs")
cor.test(dat$m05v1intneigh, dat$d05v1intneigh, use = "complete.obs")
cor.test(dat$c07v1intneigh, dat$m07v1intneigh, use = "complete.obs")
cor.test(dat$c07v1intneigh, dat$d07v1intneigh, use = "complete.obs")
cor.test(dat$m07v1intneigh, dat$d07v1intneigh, use = "complete.obs")

cor.test(dat$c03v2intneigh, dat$m03v2intneigh, use = "complete.obs")
cor.test(dat$c03v2intneigh, dat$d03v2intneigh, use = "complete.obs")
cor.test(dat$m03v2intneigh, dat$d03v2intneigh, use = "complete.obs")
cor.test(dat$c05v2intneigh, dat$m05v2intneigh, use = "complete.obs")
cor.test(dat$c05v2intneigh, dat$d05v2intneigh, use = "complete.obs")
cor.test(dat$m05v2intneigh, dat$d05v2intneigh, use = "complete.obs")
cor.test(dat$c07v2intneigh, dat$m07v2intneigh, use = "complete.obs")
cor.test(dat$c07v2intneigh, dat$d07v2intneigh, use = "complete.obs")
cor.test(dat$m07v2intneigh, dat$d07v2intneigh, use = "complete.obs")

cor.test(dat$m05clef, dat$d05clef, use = "complete.obs")
cor.test(dat$m07clef, dat$d07clef, use = "complete.obs")

cor.test(dat$m05cohesion, dat$d05cohesion, use = "complete.obs")

cor.test(dat$m01prff, dat$d01prff, use = "complete.obs")
cor.test(dat$m03prff, dat$d03prff, use = "complete.obs")
cor.test(dat$m05prff, dat$d05prff, use = "complete.obs")

# Calculate medians

child_mom_dad_correlations <- c(.39, .37, .32, .37, .25, .50, .39, .39, .49, .45, .43, .48, .42, .11,
                                .17, .21, .30, .19, .29, .21)
median(child_mom_dad_correlations)

child_mom_dad_institutionalresources_correlations <- c(.39, .37, .32, .37, .25, .50, .39, .39, .49, .45, .43, .48, .42, .11)
median(child_mom_dad_institutionalresources_correlations)

child_mom_dad_socialcohesion_correlations <- c(.17, .21, .30, .19, .29, .21)
median(child_mom_dad_socialcohesion_correlations)

interviewer_correlations <- c(.44, .64, .73, .39, .75, .80, .66, .65, .77, .39, .31, .43, .50, .37, .20, .54, .76,
                              .88, .80, .41, .53, .30, .70, .69, .81, .43, .52, .30, .43, .53)
median(interviewer_correlations)

participant_interviewer_quality_correlations <- c(.20, .34, .32, .31, .46, .43, .40, .41, .34)
median(participant_interviewer_quality_correlations)

### Participant vs. interviewer correlations

# Overall interviewer ratings per wave

interviewer_ratings_w1 <- dat[c("c01intneigh", "m01intneigh", "d01intneigh")]
dat$interviewer_ratings_w1 <- rowMeans(interviewer_ratings_w1, na.rm=TRUE)-1

interviewer_ratings_w3 <- dat[c("c03intneigh", "m03intneigh", "d03intneigh")]
dat$interviewer_ratings_w3 <- rowMeans(interviewer_ratings_w3, na.rm=TRUE)-1

interviewer_ratings_w5 <- dat[c("c05intneigh", "m05intneigh", "d05intneigh")]
dat$interviewer_ratings_w5 <- rowMeans(interviewer_ratings_w5, na.rm=TRUE)-1

interviewer_ratings_w7 <- dat[c("c07intneigh", "m07intneigh", "d07intneigh")]
dat$interviewer_ratings_w7 <- rowMeans(interviewer_ratings_w7, na.rm=TRUE)-1

# Correlations
cor.test(dat$c01nqua, dat$interviewer_ratings_w1, use = "complete.obs")
cor.test(dat$m01nqua, dat$interviewer_ratings_w1, use = "complete.obs")

cor.test(dat$c03nqua, dat$interviewer_ratings_w3, use = "complete.obs")
cor.test(dat$m03nqua, dat$interviewer_ratings_w3, use = "complete.obs")

cor.test(dat$c05nqua, dat$interviewer_ratings_w5, use = "complete.obs")
cor.test(dat$m05nqua, dat$interviewer_ratings_w5, use = "complete.obs")

cor.test(dat$c07nqua, dat$interviewer_ratings_w7, use = "complete.obs")
cor.test(dat$m07nqua, dat$interviewer_ratings_w7, use = "complete.obs")
cor.test(dat$d07nqua, dat$interviewer_ratings_w7, use = "complete.obs")

##### RESEARCH QUESTION 2: RANK-ORDER STABILITY ############################################################

# Criminal events
cor.test(dat$c01ncev, dat$c03ncev, use = "complete.obs")
cor.test(dat$c03ncev, dat$c05ncev, use = "complete.obs")
cor.test(dat$c05ncev, dat$c07ncev, use = "complete.obs")
cor.test(dat$c01ncev, dat$c07ncev, use = "complete.obs")

cor.test(dat$m01ncev, dat$m03ncev, use = "complete.obs")
cor.test(dat$m03ncev, dat$m05ncev, use = "complete.obs")
cor.test(dat$m05ncev, dat$m07ncev, use = "complete.obs")
cor.test(dat$m01ncev, dat$m07ncev, use = "complete.obs")

# Neighborhood quality
cor.test(dat$c01nqua, dat$c03nqua, use = "complete.obs")
cor.test(dat$c03nqua, dat$c05nqua, use = "complete.obs")
cor.test(dat$c05nqua, dat$c07nqua, use = "complete.obs")
cor.test(dat$c01nqua, dat$c07nqua, use = "complete.obs")

cor.test(dat$m01nqua, dat$m03nqua, use = "complete.obs")
cor.test(dat$m03nqua, dat$m05nqua, use = "complete.obs")
cor.test(dat$m05nqua, dat$m07nqua, use = "complete.obs")
cor.test(dat$m01nqua, dat$m07nqua, use = "complete.obs")

# Neighborhood safety
cor.test(dat$m01pact, dat$m03pact, use = "complete.obs")
cor.test(dat$m03pact, dat$m05pact, use = "complete.obs")

cor.test(dat$d03pact, dat$d05pact, use = "complete.obs")

# Interviewer ratings
cor.test(dat$c01intneigh, dat$c03intneigh, use = "complete.obs")
cor.test(dat$c03intneigh, dat$c05intneigh, use = "complete.obs")
cor.test(dat$c05intneigh, dat$c07intneigh, use = "complete.obs")
cor.test(dat$c01intneigh, dat$c07intneigh, use = "complete.obs")

cor.test(dat$m01intneigh, dat$m03intneigh, use = "complete.obs")
cor.test(dat$m03intneigh, dat$m05intneigh, use = "complete.obs")
cor.test(dat$m05intneigh, dat$m07intneigh, use = "complete.obs")
cor.test(dat$m01intneigh, dat$m07intneigh, use = "complete.obs")

cor.test(dat$d01intneigh, dat$d03intneigh, use = "complete.obs")
cor.test(dat$d03intneigh, dat$d05intneigh, use = "complete.obs")
cor.test(dat$d05intneigh, dat$d07intneigh, use = "complete.obs")
cor.test(dat$d01intneigh, dat$d07intneigh, use = "complete.obs")

# Collective efficacy
cor.test(dat$m01clef, dat$m03clef, use = "complete.obs")
cor.test(dat$m03clef, dat$m05clef, use = "complete.obs")
cor.test(dat$m05clef, dat$m07clef, use = "complete.obs")
cor.test(dat$m01clef, dat$m07clef, use = "complete.obs")

cor.test(dat$d05clef, dat$d07clef, use = "complete.obs")

# Social Cohesion
cor.test(dat$m01cohesion, dat$m03cohesion, use = "complete.obs")
cor.test(dat$m03cohesion, dat$m05cohesion, use = "complete.obs")

# Reciprocated Exchange
cor.test(dat$m01nrex, dat$m03nrex, use = "complete.obs")
cor.test(dat$m03nrex, dat$m05nrex, use = "complete.obs")

# Proximity
cor.test(dat$m01prff, dat$m03prff, use = "complete.obs")
cor.test(dat$m03prff, dat$m05prff, use = "complete.obs")

cor.test(dat$d01prff, dat$d03prff, use = "complete.obs")
cor.test(dat$d03prff, dat$d05prff, use = "complete.obs")

#Medians

rankorder_twoyear_stabilities <- c(.48, .43, .59, .57, .56, .59, .39, .45, .58,
                                   .60, .64, .69, .33, .31, .30, .47, .39, .33, .40, .42, 
                                   .29, .27, .37, .31, .36, .44, .39, .45, .48,
                                   .48, .57, .33, .40, .47, .33)
median(rankorder_twoyear_stabilities)

# Institutional resources

# Reverse-score negatively-keyed scales 

dat$c01ncevr <- 5-dat$c01ncev
dat$m01ncevr <- 5-dat$m01ncev
dat$m01pactr <- 5-dat$m01pact

dat$c03ncevr <- 5-dat$c03ncev
dat$m03ncevr <- 5-dat$m03ncev
dat$m03pactr <- 5-dat$m03pact
dat$d03pactr <- 5-dat$d03pact

dat$c05ncevr <- 5-dat$c05ncev
dat$m05ncevr <- 5-dat$m05ncev
dat$m05pactr <- 5-dat$m05pact
dat$d05pactr <- 5-dat$d05pact

dat$c07ncevr <- 5-dat$c07ncev
dat$m07ncevr <- 5-dat$m07ncev
dat$d07ncevr <- 5-dat$d07ncev

##### Rank-Order Stability with Observed Variables -------------------------------------------------------------------

c01institutionalresources <- dat[c("c01ncevr", "c01nqua", "c01intneigh")]
dat$c01institutionalresources <- rowMeans(c01institutionalresources, na.rm=TRUE)
c03institutionalresources <- dat[c("c03ncevr", "c03nqua", "c03intneigh")]
dat$c03institutionalresources <- rowMeans(c03institutionalresources, na.rm=TRUE)
c05institutionalresources <- dat[c("c05ncevr", "c05nqua", "c05intneigh")]
dat$c05institutionalresources <- rowMeans(c05institutionalresources, na.rm=TRUE)
c07institutionalresources <- dat[c("c07ncevr", "c07nqua", "c07intneigh")]
dat$c07institutionalresources <- rowMeans(c07institutionalresources, na.rm=TRUE)

cor.test(dat$c01institutionalresources, dat$c03institutionalresources, use = "complete.obs")
cor.test(dat$c03institutionalresources, dat$c05institutionalresources, use = "complete.obs")
cor.test(dat$c05institutionalresources, dat$c07institutionalresources, use = "complete.obs")
cor.test(dat$c01institutionalresources, dat$c07institutionalresources, use = "complete.obs")

m01institutionalresources <- dat[c("m01ncevr", "m01nqua", "m01pactr", "m01intneigh")]
dat$m01institutionalresources <- rowMeans(m01institutionalresources, na.rm=TRUE)
m03institutionalresources <- dat[c("m03ncevr", "m03nqua", "m03pactr", "m03intneigh")]
dat$m03institutionalresources <- rowMeans(m03institutionalresources, na.rm=TRUE)
m05institutionalresources <- dat[c("m05ncevr", "m05nqua", "m05pactr", "m05intneigh")]
dat$m05institutionalresources <- rowMeans(m05institutionalresources, na.rm=TRUE)
m07institutionalresources <- dat[c("m07ncevr", "m07nqua", "m07intneigh")]
dat$m07institutionalresources <- rowMeans(m07institutionalresources, na.rm=TRUE)

cor.test(dat$m01institutionalresources, dat$m03institutionalresources, use = "complete.obs")
cor.test(dat$m03institutionalresources, dat$m05institutionalresources, use = "complete.obs")
cor.test(dat$m05institutionalresources, dat$m07institutionalresources, use = "complete.obs")
cor.test(dat$m01institutionalresources, dat$m07institutionalresources, use = "complete.obs")

d01institutionalresources <- dat[c("d01intneigh")]
dat$d01institutionalresources <- rowMeans(d01institutionalresources, na.rm=TRUE)
d03institutionalresources <- dat[c("d03pactr", "d03intneigh")]
dat$d03institutionalresources <- rowMeans(d03institutionalresources, na.rm=TRUE)
d05institutionalresources <- dat[c("d05pactr", "d05intneigh")]
dat$d05institutionalresources <- rowMeans(d05institutionalresources, na.rm=TRUE)
d07institutionalresources <- dat[c("d07ncevr", "d07nqua", "d07intneigh")]
dat$d07institutionalresources <- rowMeans(d07institutionalresources, na.rm=TRUE)

cor.test(dat$d01institutionalresources, dat$d03institutionalresources, use = "complete.obs")
cor.test(dat$d03institutionalresources, dat$d05institutionalresources, use = "complete.obs")
cor.test(dat$d05institutionalresources, dat$d07institutionalresources, use = "complete.obs")
cor.test(dat$d01institutionalresources, dat$d07institutionalresources, use = "complete.obs")

# Social cohesion
m01socialcohesion <- dat[c("m01clef", "m01cohesion", "m01nrex", "m01prff")]
dat$m01socialcohesion <- rowMeans(m01socialcohesion, na.rm=TRUE)
m03socialcohesion <- dat[c("m03clef", "m03cohesion", "m03nrex", "m03prff")]
dat$m03socialcohesion <- rowMeans(m03socialcohesion, na.rm=TRUE)
m05socialcohesion <- dat[c("m05clef", "m05cohesion", "m05nrex", "m05prff")]
dat$m05socialcohesion <- rowMeans(m05socialcohesion, na.rm=TRUE)
m07socialcohesion <- dat[c("m07clef")]
dat$m07socialcohesion <- rowMeans(m07socialcohesion, na.rm=TRUE)

cor.test(dat$m01socialcohesion, dat$m03socialcohesion, use = "complete.obs")
cor.test(dat$m03socialcohesion, dat$m05socialcohesion, use = "complete.obs")
cor.test(dat$m05socialcohesion, dat$m07socialcohesion, use = "complete.obs")
cor.test(dat$m01socialcohesion, dat$m07socialcohesion, use = "complete.obs")

d01socialcohesion <- dat[c("d01prff")]
dat$d01socialcohesion <- rowMeans(d01socialcohesion, na.rm=TRUE)
d03socialcohesion <- dat[c("d03prff")]
dat$d03socialcohesion <- rowMeans(d03socialcohesion, na.rm=TRUE)
d05socialcohesion <- dat[c("d05clef", "d05cohesion", "d05prff")]
dat$d05socialcohesion <- rowMeans(d05socialcohesion, na.rm=TRUE)
d07socialcohesion <- dat[c("d07clef")]
dat$d07socialcohesion <- rowMeans(d07socialcohesion, na.rm=TRUE)

cor.test(dat$d01socialcohesion, dat$d03socialcohesion, use = "complete.obs")
cor.test(dat$d03socialcohesion, dat$d05socialcohesion, use = "complete.obs")
cor.test(dat$d05socialcohesion, dat$d07socialcohesion, use = "complete.obs")
cor.test(dat$d01socialcohesion, dat$d07socialcohesion, use = "complete.obs")

# Institutional resources

age10institutionalresources <- dat[c("c01ncevr", "m01ncevr", "c01nqua", "m01nqua", 
                                     "m01pact", "c01intneigh", "m01intneigh", "d01intneigh")]
dat$age10institutionalresources <- rowMeans(age10institutionalresources, na.rm=TRUE)
age12institutionalresources <- dat[c("c03ncevr", "m03ncevr", "c03nqua", "m03nqua", 
                                     "m03pactr", "d03pact", 
                                     "c03intneigh", "m03intneigh", "d03intneigh")]
dat$age12institutionalresources <- rowMeans(age12institutionalresources, na.rm=TRUE)
age14institutionalresources <- dat[c("c05ncevr", "m05ncevr", "c05nqua", "m05nqua", 
                                     "m05pactr", "d05pactr", 
                                     "c05intneigh", "m05intneigh", "d05intneigh")]
dat$age14institutionalresources <- rowMeans(age14institutionalresources, na.rm=TRUE)
age16institutionalresources <- dat[c("c07ncevr", "m07ncevr", "d07ncevr", 
                                     "c07nqua", "m07nqua", "d07nqua",
                                     "c07intneigh", "m07intneigh", "d07intneigh")]
dat$age16institutionalresources <- rowMeans(age16institutionalresources, na.rm=TRUE)
institutionalresources_allwaves <- dat[c("c01ncevr", "m01ncevr", "c01nqua", "m01nqua", 
                                         "m01pactr", "c01intneigh", "m01intneigh", "d01intneigh",
                                         "c03ncevr", "m03ncevr", "c03nqua", "m03nqua", 
                                         "m03pactr", "d03pactr", 
                                         "c03intneigh", "m03intneigh", "d03intneigh",
                                         "c05ncevr", "m05ncevr", "c05nqua", "m05nqua", 
                                         "m05pactr", "d05pactr", 
                                         "c05intneigh", "m05intneigh", "d05intneigh",
                                         "c07ncevr", "m07ncevr", "d07ncevr", 
                                         "c07nqua", "m07nqua", "d07nqua",
                                         "c07intneigh", "m07intneigh", "d07intneigh")]
dat$institutionalresources_allwaves <- rowMeans(institutionalresources_allwaves, na.rm=TRUE)

cor.test(dat$age10institutionalresources, dat$age12institutionalresources, use = "complete.obs")
cor.test(dat$age12institutionalresources, dat$age14institutionalresources, use = "complete.obs")
cor.test(dat$age14institutionalresources, dat$age16institutionalresources, use = "complete.obs")
cor.test(dat$age10institutionalresources, dat$age16institutionalresources, use = "complete.obs")

# Social cohesion
age10socialcohesion <- dat[c("m01clef", "m01cohesion", "m01nrex", "m01prff", 
                             "d01prff")]
dat$age10socialcohesion <- rowMeans(age10socialcohesion, na.rm=TRUE)
age12socialcohesion <- dat[c("m03clef", "m03cohesion", "m03nrex", "m03prff", 
                             "d03prff")]
dat$age12socialcohesion <- rowMeans(age12socialcohesion, na.rm=TRUE)
age14socialcohesion <- dat[c("m05clef", "d05clef", "m05cohesion", "d05cohesion",
                             "m05nrex", "m05prff", "d05prff")]
dat$age14socialcohesion <- rowMeans(age14socialcohesion, na.rm=TRUE)
age16socialcohesion <- dat[c("m07clef", "d07clef")]
dat$age16socialcohesion <- rowMeans(age16socialcohesion, na.rm=TRUE)
socialcohesion_allwaves <- dat[c("m01clef", "m01cohesion", "m01nrex", "m01prff", 
                                 "d01prff",
                                 "m03clef", "m03cohesion", "m03nrex", "m03prff", 
                                 "d03prff",
                                 "m05clef", "d05clef", "m05cohesion", "d05cohesion",
                                 "m05nrex", "m05prff", "d05prff",
                                 "m07clef", "d07clef")]
dat$socialcohesion_allwaves <- rowMeans(socialcohesion_allwaves, na.rm=TRUE)

cor.test(dat$age10socialcohesion, dat$age12socialcohesion, use = "complete.obs")
cor.test(dat$age12socialcohesion, dat$age14socialcohesion, use = "complete.obs")
cor.test(dat$age14socialcohesion, dat$age16socialcohesion, use = "complete.obs")
cor.test(dat$age10socialcohesion, dat$age16socialcohesion, use = "complete.obs")

# median for observed composite scores
median(c(.64, .70, .42, .50, .51, .42))

# median for all observed scores
median(c(.48, .43, .59,
         .45, .56, .59,
         .39,	.45, .58,
         .60,	.64, .69,
         .33,	.31,
         .30,	.47, .39,
         .33,	.40, .42,
         .29,	.27, .37,
         .31,	.36, .44,
         .39,
         .45,	.48,
         .48,	.57,
         .33,	.40,
         .47,	.33))

min(c(.48, .43, .59,
          .45, .56, .59,
          .39,	.45, .58,
          .60,	.64, .69,
          .33,	.31,
          .30,	.47, .39,
          .33,	.40, .42,
          .29,	.27, .37,
          .31,	.36, .44,
          .39,
          .45,	.48,
          .48,	.57,
          .33,	.40,
          .47,	.33))

max(c(.48, .43, .59,
      .45, .56, .59,
      .39,	.45, .58,
      .60,	.64, .69,
      .33,	.31,
      .30,	.47, .39,
      .33,	.40, .42,
      .29,	.27, .37,
      .31,	.36, .44,
      .39,
      .45,	.48,
      .48,	.57,
      .33,	.40,
      .47,	.33))

### Parcels for Neighborhood Latent Variables -----------------------------------------------------------------

### Institutional resources

# Criminal events

criminal_events_w1 <- dat[c("c01ncev", "m01ncev")]
dat$criminal_events_w1 <- rowMeans(criminal_events_w1, na.rm=TRUE)

criminal_events_w3 <- dat[c("c03ncev", "m03ncev")]
dat$criminal_events_w3 <- rowMeans(criminal_events_w3, na.rm=TRUE)

criminal_events_w5 <- dat[c("c05ncev", "m05ncev")]
dat$criminal_events_w5 <- rowMeans(criminal_events_w5, na.rm=TRUE)

criminal_events_w7 <- dat[c("c07ncev", "m07ncev", "d07ncev")]
dat$criminal_events_w7 <- rowMeans(criminal_events_w7, na.rm=TRUE)

# Neighborhood quality

neighborhood_quality_w1 <- dat[c("c01nqua", "m01nqua")]
dat$neighborhood_quality_w1 <- rowMeans(neighborhood_quality_w1, na.rm=TRUE)

neighborhood_quality_w3 <- dat[c("c03nqua", "m03nqua")]
dat$neighborhood_quality_w3 <- rowMeans(neighborhood_quality_w3, na.rm=TRUE)

neighborhood_quality_w5 <- dat[c("c05nqua", "m05nqua")]
dat$neighborhood_quality_w5 <- rowMeans(neighborhood_quality_w5, na.rm=TRUE)

neighborhood_quality_w7 <- dat[c("c07nqua", "m07nqua", "d07nqua")]
dat$neighborhood_quality_w7 <- rowMeans(neighborhood_quality_w7, na.rm=TRUE)

# Neighborhood safety (parents actions concerning children)

parents_actions_w1 <- dat[c("m01pact")]
dat$parents_actions_w1 <- rowMeans(parents_actions_w1, na.rm=TRUE)

parents_actions_w3 <- dat[c("m03pact", "d03pact")]
dat$parents_actions_w3 <- rowMeans(parents_actions_w3, na.rm=TRUE)

parents_actions_w5 <- dat[c("m05pact", "d05pact")]
dat$parents_actions_w5 <- rowMeans(parents_actions_w5, na.rm=TRUE)

dat$parents_actions_w7 <- NA

# Interviewer ratings

interviewer_ratings_w1 <- dat[c("c01intneigh", "m01intneigh", "d01intneigh")]
dat$interviewer_ratings_w1 <- rowMeans(interviewer_ratings_w1, na.rm=TRUE)-1

interviewer_ratings_w3 <- dat[c("c03intneigh", "m03intneigh", "d03intneigh")]
dat$interviewer_ratings_w3 <- rowMeans(interviewer_ratings_w3, na.rm=TRUE)-1

interviewer_ratings_w5 <- dat[c("c05intneigh", "m05intneigh", "d05intneigh")]
dat$interviewer_ratings_w5 <- rowMeans(interviewer_ratings_w5, na.rm=TRUE)-1

interviewer_ratings_w7 <- dat[c("c07intneigh", "m07intneigh", "d07intneigh")]
dat$interviewer_ratings_w7 <- rowMeans(interviewer_ratings_w7, na.rm=TRUE)-1

### SOCIAL COHESION PARCELS

# Collective efficacy

collective_efficacy_w1 <- dat[c("m01clef")]
dat$collective_efficacy_w1 <- rowMeans(collective_efficacy_w1, na.rm=TRUE)

collective_efficacy_w3 <- dat[c("m03clef")]
dat$collective_efficacy_w3 <- rowMeans(collective_efficacy_w3, na.rm=TRUE)

collective_efficacy_w5 <- dat[c("m05clef", "d05clef")]
dat$collective_efficacy_w5 <- rowMeans(collective_efficacy_w5, na.rm=TRUE)

collective_efficacy_w7 <- dat[c("m07clef", "d07clef")]
dat$collective_efficacy_w7 <- rowMeans(collective_efficacy_w7, na.rm=TRUE)

# Neighborhood Cultural and Social Cohesion

neighborhood_cohesion_w1 <- dat[c("m01cohesion")]
dat$neighborhood_cohesion_w1 <- rowMeans(neighborhood_cohesion_w1, na.rm=TRUE)

neighborhood_cohesion_w3 <- dat[c("m03cohesion")]
dat$neighborhood_cohesion_w3 <- rowMeans(neighborhood_cohesion_w3, na.rm=TRUE)

neighborhood_cohesion_w5 <- dat[c("m05cohesion", "d05cohesion")]
dat$neighborhood_cohesion_w5 <- rowMeans(neighborhood_cohesion_w5, na.rm=TRUE)

dat$neighborhood_cohesion_w7 <- NA

# Neighborhood Reciprocated Exchange

reciprocated_exchange_w1 <- dat[c("m01nrex")]
dat$reciprocated_exchange_w1 <- rowMeans(reciprocated_exchange_w1, na.rm=TRUE)

reciprocated_exchange_w3 <- dat[c("m03nrex")]
dat$reciprocated_exchange_w3 <- rowMeans(reciprocated_exchange_w3, na.rm=TRUE)

reciprocated_exchange_w5 <- dat[c("m05nrex")]
dat$reciprocated_exchange_w5 <- rowMeans(reciprocated_exchange_w5, na.rm=TRUE)

dat$reciprocated_exchange_w7 <- NA

# Neighbors Good People

good_neighbors_w1 <- dat[c("c01nqua12", "m01nqua12")]
dat$good_neighbors_w1 <- rowMeans(good_neighbors_w1, na.rm=TRUE)

good_neighbors_w3 <- dat[c("c03nqua12", "m03nqua12")]
dat$good_neighbors_w3 <- rowMeans(good_neighbors_w3, na.rm=TRUE)

good_neighbors_w5 <- dat[c("c05nqua12", "m05nqua12")]
dat$good_neighbors_w5 <- rowMeans(good_neighbors_w5, na.rm=TRUE)

good_neighbors_w7 <- dat[c("c07nqua12", "m07nqua12", "d07nqua12")]
dat$good_neighbors_w7 <- rowMeans(good_neighbors_w7, na.rm=TRUE)

# Proximity of Family and Friends

proximity_family_w1 <- dat[c("m01prff", "d01prff")]
dat$proximity_family_w1 <- rowMeans(proximity_family_w1, na.rm=TRUE)

proximity_family_w3 <- dat[c("m03prff", "d01prff")]
dat$proximity_family_w3 <- rowMeans(proximity_family_w3, na.rm=TRUE)

proximity_family_w5 <- dat[c("m05prff", "d05prff")]
dat$proximity_family_w5 <- rowMeans(proximity_family_w5, na.rm=TRUE)

dat$proximity_family_w7 <- NA

####### Longitudinal Measurement Invariance ================================================================== 

### Neighborhood Resources

  resources_configural <- ' # configural
                      ## Define factors
                      resources01_lat =~ 1*neighborhood_quality_w1 + criminal_events_w1 + parents_actions_w1 + interviewer_ratings_w1
                      resources03_lat =~ 1*neighborhood_quality_w3 + criminal_events_w3 + parents_actions_w3 + interviewer_ratings_w3
                      resources05_lat =~ 1*neighborhood_quality_w5 + criminal_events_w5 + parents_actions_w5 + interviewer_ratings_w5
                      resources07_lat =~ 1*neighborhood_quality_w7 + criminal_events_w7 + interviewer_ratings_w7
                      
                      # Intercepts
                      neighborhood_quality_w1 ~ 1
                      criminal_events_w1 ~ 1
                      parents_actions_w1 ~ 1
                      interviewer_ratings_w1 ~ 1
                      
                      neighborhood_quality_w3 ~ 1
                      criminal_events_w3 ~ 1
                      parents_actions_w3 ~ 1
                      interviewer_ratings_w3 ~ 1
                      
                      neighborhood_quality_w5 ~ 1
                      criminal_events_w5 ~ 1
                      parents_actions_w5 ~ 1
                      interviewer_ratings_w5 ~ 1
                      
                      neighborhood_quality_w7 ~ 1
                      criminal_events_w7 ~ 1
                      interviewer_ratings_w7 ~ 1
                      
                      # Unique variances and covariances
                      neighborhood_quality_w1 ~~ neighborhood_quality_w1
                      criminal_events_w1 ~~ criminal_events_w1
                      parents_actions_w1 ~~ parents_actions_w1
                      interviewer_ratings_w1 ~~ interviewer_ratings_w1
                      
                      neighborhood_quality_w3 ~~ neighborhood_quality_w3
                      criminal_events_w3 ~~ criminal_events_w3
                      parents_actions_w3 ~~ parents_actions_w3
                      interviewer_ratings_w3 ~~ interviewer_ratings_w3
                      
                      neighborhood_quality_w5 ~~ neighborhood_quality_w5
                      criminal_events_w5 ~~ criminal_events_w5
                      parents_actions_w5 ~~ parents_actions_w5
                      interviewer_ratings_w5 ~~ interviewer_ratings_w5
                      
                      neighborhood_quality_w7 ~~ neighborhood_quality_w7
                      criminal_events_w7 ~~ criminal_events_w7
                      interviewer_ratings_w7 ~~ interviewer_ratings_w7
                      
                      neighborhood_quality_w1 ~~ neighborhood_quality_w3
                      criminal_events_w1 ~~ criminal_events_w3
                      parents_actions_w1 ~~ parents_actions_w3
                      interviewer_ratings_w1 ~~ interviewer_ratings_w3
          
                      neighborhood_quality_w1 ~~ neighborhood_quality_w5
                      criminal_events_w1 ~~ criminal_events_w5
                      parents_actions_w1 ~~ parents_actions_w5
                      interviewer_ratings_w1 ~~ interviewer_ratings_w5
                      
                      neighborhood_quality_w1 ~~ neighborhood_quality_w7
                      criminal_events_w1 ~~ criminal_events_w7
                      interviewer_ratings_w1 ~~ interviewer_ratings_w7

                      neighborhood_quality_w3 ~~ neighborhood_quality_w5
                      criminal_events_w3 ~~ criminal_events_w5
                      parents_actions_w3 ~~ parents_actions_w5
                      interviewer_ratings_w3 ~~ interviewer_ratings_w5

                      neighborhood_quality_w3 ~~ neighborhood_quality_w7
                      criminal_events_w3 ~~ criminal_events_w7
                      interviewer_ratings_w3 ~~ interviewer_ratings_w7

                      neighborhood_quality_w5 ~~ neighborhood_quality_w7
                      criminal_events_w5 ~~ criminal_events_w7
                      interviewer_ratings_w5 ~~ interviewer_ratings_w7
                      
                      # Latent variable means
                      resources01_lat ~ 0*1
                      resources03_lat ~ 0*1
                      resources05_lat ~ 0*1
                      resources07_lat ~ 0*1
                      
                      # Latent variable variances and covariances
                      resources01_lat ~~ resources01_lat
                      resources03_lat ~~ resources03_lat
                      resources05_lat ~~ resources05_lat
                      resources07_lat ~~ resources07_lat
                      
                      resources01_lat ~~ resources03_lat
                      resources01_lat ~~ resources05_lat
                      resources01_lat ~~ resources07_lat
                      resources03_lat ~~ resources05_lat
                      resources03_lat ~~ resources07_lat
                      resources05_lat ~~ resources07_lat'

fit_resources_configural <- cfa(resources_configural, data = dat, mimic = "mplus")
summary(fit_resources_configural, fit.measures=TRUE, standardized = TRUE)
  
resources_weak <- ' # weak
                      ## Define factors
                      resources01_lat =~ 1*neighborhood_quality_w1 + lambda2*criminal_events_w1 + lambda3*parents_actions_w1 + lambda4*interviewer_ratings_w1
                      resources03_lat =~ 1*neighborhood_quality_w3 + lambda2*criminal_events_w3 + lambda3*parents_actions_w3 + lambda4*interviewer_ratings_w3
                      resources05_lat =~ 1*neighborhood_quality_w5 + lambda2*criminal_events_w5 + lambda3*parents_actions_w5 + lambda4*interviewer_ratings_w5
                      resources07_lat =~ 1*neighborhood_quality_w7 + lambda2*criminal_events_w7 + lambda4*interviewer_ratings_w7
                      
                      # Intercepts
                      neighborhood_quality_w1 ~ 1
                      criminal_events_w1 ~ 1
                      parents_actions_w1 ~ 1
                      interviewer_ratings_w1 ~ 1
                      
                      neighborhood_quality_w3 ~ 1
                      criminal_events_w3 ~ 1
                      parents_actions_w3 ~ 1
                      interviewer_ratings_w3 ~ 1
                      
                      neighborhood_quality_w5 ~ 1
                      criminal_events_w5 ~ 1
                      parents_actions_w5 ~ 1
                      interviewer_ratings_w5 ~ 1
                      
                      neighborhood_quality_w7 ~ 1
                      criminal_events_w7 ~ 1
                      interviewer_ratings_w7 ~ 1
                      
                      # Unique variances and covariances
                      neighborhood_quality_w1 ~~ neighborhood_quality_w1
                      criminal_events_w1 ~~ criminal_events_w1
                      parents_actions_w1 ~~ parents_actions_w1
                      interviewer_ratings_w1 ~~ interviewer_ratings_w1
                      
                      neighborhood_quality_w3 ~~ neighborhood_quality_w3
                      criminal_events_w3 ~~ criminal_events_w3
                      parents_actions_w3 ~~ parents_actions_w3
                      interviewer_ratings_w3 ~~ interviewer_ratings_w3
                      
                      neighborhood_quality_w5 ~~ neighborhood_quality_w5
                      criminal_events_w5 ~~ criminal_events_w5
                      parents_actions_w5 ~~ parents_actions_w5
                      interviewer_ratings_w5 ~~ interviewer_ratings_w5
                      
                      neighborhood_quality_w7 ~~ neighborhood_quality_w7
                      criminal_events_w7 ~~ criminal_events_w7
                      interviewer_ratings_w7 ~~ interviewer_ratings_w7
                      
                      neighborhood_quality_w1 ~~ neighborhood_quality_w3
                      criminal_events_w1 ~~ criminal_events_w3
                      parents_actions_w1 ~~ parents_actions_w3
                      interviewer_ratings_w1 ~~ interviewer_ratings_w3
          
                      neighborhood_quality_w1 ~~ neighborhood_quality_w5
                      criminal_events_w1 ~~ criminal_events_w5
                      parents_actions_w1 ~~ parents_actions_w5
                      interviewer_ratings_w1 ~~ interviewer_ratings_w5
                      
                      neighborhood_quality_w1 ~~ neighborhood_quality_w7
                      criminal_events_w1 ~~ criminal_events_w7
                      interviewer_ratings_w1 ~~ interviewer_ratings_w7

                      neighborhood_quality_w3 ~~ neighborhood_quality_w5
                      criminal_events_w3 ~~ criminal_events_w5
                      parents_actions_w3 ~~ parents_actions_w5
                      interviewer_ratings_w3 ~~ interviewer_ratings_w5

                      neighborhood_quality_w3 ~~ neighborhood_quality_w7
                      criminal_events_w3 ~~ criminal_events_w7
                      interviewer_ratings_w3 ~~ interviewer_ratings_w7

                      neighborhood_quality_w5 ~~ neighborhood_quality_w7
                      criminal_events_w5 ~~ criminal_events_w7
                      interviewer_ratings_w5 ~~ interviewer_ratings_w7
                      
                      # Latent variable means
                      resources01_lat ~ 0*1
                      resources03_lat ~ 0*1
                      resources05_lat ~ 0*1
                      resources07_lat ~ 0*1
                      
                      # Latent variable variances and covariances
                      resources01_lat ~~ resources01_lat
                      resources03_lat ~~ resources03_lat
                      resources05_lat ~~ resources05_lat
                      resources07_lat ~~ resources07_lat
                      
                      resources01_lat ~~ resources03_lat
                      resources01_lat ~~ resources05_lat
                      resources01_lat ~~ resources07_lat
                      resources03_lat ~~ resources05_lat
                      resources03_lat ~~ resources07_lat
                      resources05_lat ~~ resources07_lat'

fit_resources_weak <- cfa(resources_weak, data = dat, mimic = "mplus")
summary(fit_resources_weak, fit.measures=TRUE, standardized = TRUE)

resources_strong <- ' # strong
                      ## Define factors
                      resources01_lat =~ 1*neighborhood_quality_w1 + lambda2*criminal_events_w1 + lambda3*parents_actions_w1 + lambda4*interviewer_ratings_w1
                      resources03_lat =~ 1*neighborhood_quality_w3 + lambda2*criminal_events_w3 + lambda3*parents_actions_w3 + lambda4*interviewer_ratings_w3
                      resources05_lat =~ 1*neighborhood_quality_w5 + lambda2*criminal_events_w5 + lambda3*parents_actions_w5 + lambda4*interviewer_ratings_w5
                      resources07_lat =~ 1*neighborhood_quality_w7 + lambda2*criminal_events_w7 + lambda4*interviewer_ratings_w7
                      
                      # Intercepts
                      neighborhood_quality_w1 ~ i1*1
                      criminal_events_w1 ~ i2*1
                      parents_actions_w1 ~ i3*1
                      interviewer_ratings_w1 ~ i4*1
                      
                      neighborhood_quality_w3 ~ i1*1
                      criminal_events_w3 ~ i2*1
                      parents_actions_w3 ~ i3*1
                      interviewer_ratings_w3 ~ i4*1
                      
                      neighborhood_quality_w5 ~ i1*1
                      criminal_events_w5 ~ i2*1
                      parents_actions_w5 ~ i3*1
                      interviewer_ratings_w5 ~ i4*1
                      
                      neighborhood_quality_w7 ~ i1*1
                      criminal_events_w7 ~ i2*1
                      interviewer_ratings_w7 ~ i4*1
                      
                      # Unique variances and covariances
                      neighborhood_quality_w1 ~~ neighborhood_quality_w1
                      criminal_events_w1 ~~ criminal_events_w1
                      parents_actions_w1 ~~ parents_actions_w1
                      interviewer_ratings_w1 ~~ interviewer_ratings_w1
                      
                      neighborhood_quality_w3 ~~ neighborhood_quality_w3
                      criminal_events_w3 ~~ criminal_events_w3
                      parents_actions_w3 ~~ parents_actions_w3
                      interviewer_ratings_w3 ~~ interviewer_ratings_w3
                      
                      neighborhood_quality_w5 ~~ neighborhood_quality_w5
                      criminal_events_w5 ~~ criminal_events_w5
                      parents_actions_w5 ~~ parents_actions_w5
                      interviewer_ratings_w5 ~~ interviewer_ratings_w5
                      
                      neighborhood_quality_w7 ~~ neighborhood_quality_w7
                      criminal_events_w7 ~~ criminal_events_w7
                      interviewer_ratings_w7 ~~ interviewer_ratings_w7
                      
                      neighborhood_quality_w1 ~~ neighborhood_quality_w3
                      criminal_events_w1 ~~ criminal_events_w3
                      parents_actions_w1 ~~ parents_actions_w3
                      interviewer_ratings_w1 ~~ interviewer_ratings_w3
          
                      neighborhood_quality_w1 ~~ neighborhood_quality_w5
                      criminal_events_w1 ~~ criminal_events_w5
                      parents_actions_w1 ~~ parents_actions_w5
                      interviewer_ratings_w1 ~~ interviewer_ratings_w5
                      
                      neighborhood_quality_w1 ~~ neighborhood_quality_w7
                      criminal_events_w1 ~~ criminal_events_w7
                      interviewer_ratings_w1 ~~ interviewer_ratings_w7

                      neighborhood_quality_w3 ~~ neighborhood_quality_w5
                      criminal_events_w3 ~~ criminal_events_w5
                      parents_actions_w3 ~~ parents_actions_w5
                      interviewer_ratings_w3 ~~ interviewer_ratings_w5

                      neighborhood_quality_w3 ~~ neighborhood_quality_w7
                      criminal_events_w3 ~~ criminal_events_w7
                      interviewer_ratings_w3 ~~ interviewer_ratings_w7

                      neighborhood_quality_w5 ~~ neighborhood_quality_w7
                      criminal_events_w5 ~~ criminal_events_w7
                      interviewer_ratings_w5 ~~ interviewer_ratings_w7
                      
                      # Latent variable means
                      resources01_lat ~ 0*1
                      resources03_lat ~ 0*1
                      resources05_lat ~ 0*1
                      resources07_lat ~ 0*1
                      
                      # Latent variable variances and covariances
                      resources01_lat ~~ resources01_lat
                      resources03_lat ~~ resources03_lat
                      resources05_lat ~~ resources05_lat
                      resources07_lat ~~ resources07_lat
                      
                      resources01_lat ~~ resources03_lat
                      resources01_lat ~~ resources05_lat
                      resources01_lat ~~ resources07_lat
                      resources03_lat ~~ resources05_lat
                      resources03_lat ~~ resources07_lat
                      resources05_lat ~~ resources07_lat'

fit_resources_strong <- cfa(resources_strong, data = dat, mimic = "mplus")
summary(fit_resources_strong, fit.measures=TRUE, standardized = TRUE)

resources_partialstrong <- ' # partial strong
                      ## Define factors
                      resources01_lat =~ 1*neighborhood_quality_w1 + lambda2*criminal_events_w1 + lambda3*parents_actions_w1 + lambda4*interviewer_ratings_w1
                      resources03_lat =~ 1*neighborhood_quality_w3 + lambda2*criminal_events_w3 + lambda3*parents_actions_w3 + lambda4*interviewer_ratings_w3
                      resources05_lat =~ 1*neighborhood_quality_w5 + lambda2*criminal_events_w5 + lambda3*parents_actions_w5 + lambda4*interviewer_ratings_w5
                      resources07_lat =~ 1*neighborhood_quality_w7 + lambda2*criminal_events_w7 + lambda4*interviewer_ratings_w7
                      
                      # Intercepts
                      neighborhood_quality_w1 ~ 1
                      criminal_events_w1 ~ i2*1
                      parents_actions_w1 ~ 1
                      interviewer_ratings_w1 ~ i4*1
                      
                      neighborhood_quality_w3 ~ 1
                      criminal_events_w3 ~ i2*1
                      parents_actions_w3 ~ 1
                      interviewer_ratings_w3 ~ i4*1
                      
                      neighborhood_quality_w5 ~ 1
                      criminal_events_w5 ~ i2*1
                      parents_actions_w5 ~ 1
                      interviewer_ratings_w5 ~ i4*1
                      
                      neighborhood_quality_w7 ~ 1
                      criminal_events_w7 ~ i2*1
                      interviewer_ratings_w7 ~ i4*1
                      
                      # Unique variances and covariances
                      neighborhood_quality_w1 ~~ neighborhood_quality_w1
                      criminal_events_w1 ~~ criminal_events_w1
                      parents_actions_w1 ~~ parents_actions_w1
                      interviewer_ratings_w1 ~~ interviewer_ratings_w1
                      
                      neighborhood_quality_w3 ~~ neighborhood_quality_w3
                      criminal_events_w3 ~~ criminal_events_w3
                      parents_actions_w3 ~~ parents_actions_w3
                      interviewer_ratings_w3 ~~ interviewer_ratings_w3
                      
                      neighborhood_quality_w5 ~~ neighborhood_quality_w5
                      criminal_events_w5 ~~ criminal_events_w5
                      parents_actions_w5 ~~ parents_actions_w5
                      interviewer_ratings_w5 ~~ interviewer_ratings_w5
                      
                      neighborhood_quality_w7 ~~ neighborhood_quality_w7
                      criminal_events_w7 ~~ criminal_events_w7
                      interviewer_ratings_w7 ~~ interviewer_ratings_w7
                      
                      neighborhood_quality_w1 ~~ neighborhood_quality_w3
                      criminal_events_w1 ~~ criminal_events_w3
                      parents_actions_w1 ~~ parents_actions_w3
                      interviewer_ratings_w1 ~~ interviewer_ratings_w3
          
                      neighborhood_quality_w1 ~~ neighborhood_quality_w5
                      criminal_events_w1 ~~ criminal_events_w5
                      parents_actions_w1 ~~ parents_actions_w5
                      interviewer_ratings_w1 ~~ interviewer_ratings_w5
                      
                      neighborhood_quality_w1 ~~ neighborhood_quality_w7
                      criminal_events_w1 ~~ criminal_events_w7
                      interviewer_ratings_w1 ~~ interviewer_ratings_w7

                      neighborhood_quality_w3 ~~ neighborhood_quality_w5
                      criminal_events_w3 ~~ criminal_events_w5
                      parents_actions_w3 ~~ parents_actions_w5
                      interviewer_ratings_w3 ~~ interviewer_ratings_w5

                      neighborhood_quality_w3 ~~ neighborhood_quality_w7
                      criminal_events_w3 ~~ criminal_events_w7
                      interviewer_ratings_w3 ~~ interviewer_ratings_w7

                      neighborhood_quality_w5 ~~ neighborhood_quality_w7
                      criminal_events_w5 ~~ criminal_events_w7
                      interviewer_ratings_w5 ~~ interviewer_ratings_w7
                      
                      # Latent variable means
                      resources01_lat ~ 0*1
                      resources03_lat ~ 0*1
                      resources05_lat ~ 0*1
                      resources07_lat ~ 0*1
                      
                      # Latent variable variances and covariances
                      resources01_lat ~~ resources01_lat
                      resources03_lat ~~ resources03_lat
                      resources05_lat ~~ resources05_lat
                      resources07_lat ~~ resources07_lat
                      
                      resources01_lat ~~ resources03_lat
                      resources01_lat ~~ resources05_lat
                      resources01_lat ~~ resources07_lat
                      resources03_lat ~~ resources05_lat
                      resources03_lat ~~ resources07_lat
                      resources05_lat ~~ resources07_lat'

fit_resources_partialstrong <- cfa(resources_partialstrong, data = dat, mimic = "mplus")
summary(fit_resources_partialstrong, fit.measures=TRUE, standardized = TRUE)

# Social Cohesion

social_configural <- ' # configural
                      ## Define factors
                      social01_lat =~ 1*collective_efficacy_w1 + neighborhood_cohesion_w1 + reciprocated_exchange_w1 + proximity_family_w1 + good_neighbors_w1
                      social03_lat =~ 1*collective_efficacy_w3 + neighborhood_cohesion_w3 + reciprocated_exchange_w3 + proximity_family_w3 + good_neighbors_w3
                      social05_lat =~ 1*collective_efficacy_w5 + neighborhood_cohesion_w5 + reciprocated_exchange_w5 + proximity_family_w5 + good_neighbors_w5
                      social07_lat =~ 1*collective_efficacy_w7 + good_neighbors_w7
                      
                      # Intercepts
                      collective_efficacy_w1 ~ 1
                      neighborhood_cohesion_w1 ~ 1
                      reciprocated_exchange_w1 ~ 1
                      proximity_family_w1 ~ 1
                      good_neighbors_w1 ~ 1
                      
                      collective_efficacy_w3 ~ 1
                      neighborhood_cohesion_w3 ~ 1
                      reciprocated_exchange_w3 ~ 1
                      proximity_family_w3 ~ 1
                      good_neighbors_w3 ~ 1
                      
                      collective_efficacy_w5 ~ 1
                      neighborhood_cohesion_w5 ~ 1
                      reciprocated_exchange_w5 ~ 1
                      proximity_family_w5 ~ 1
                      good_neighbors_w5 ~ 1
                      
                      collective_efficacy_w7 ~ 1
                      good_neighbors_w7 ~ 1
                      
                      # Unique variances and covariances
                      collective_efficacy_w1 ~~ collective_efficacy_w1
                      neighborhood_cohesion_w1 ~~ neighborhood_cohesion_w1
                      reciprocated_exchange_w1 ~~ reciprocated_exchange_w1
                      proximity_family_w1 ~~ proximity_family_w1
                      good_neighbors_w1 ~~ good_neighbors_w1
                      
                      collective_efficacy_w3 ~~ collective_efficacy_w3
                      neighborhood_cohesion_w3 ~~ neighborhood_cohesion_w3
                      reciprocated_exchange_w3 ~~ reciprocated_exchange_w3
                      proximity_family_w3 ~~ proximity_family_w3
                      good_neighbors_w3 ~~ good_neighbors_w3
                      
                      collective_efficacy_w5 ~~ collective_efficacy_w5
                      neighborhood_cohesion_w5 ~~ neighborhood_cohesion_w5
                      reciprocated_exchange_w5 ~~ reciprocated_exchange_w5
                      proximity_family_w5 ~~ proximity_family_w5
                      good_neighbors_w5 ~~ good_neighbors_w5
                      
                      collective_efficacy_w7 ~~ collective_efficacy_w7
                      good_neighbors_w7 ~~ good_neighbors_w7
                      
                      collective_efficacy_w1 ~~ collective_efficacy_w3
                      neighborhood_cohesion_w1 ~~ neighborhood_cohesion_w3
                      reciprocated_exchange_w1 ~~ reciprocated_exchange_w3
                      proximity_family_w1 ~~ proximity_family_w3
                      good_neighbors_w1 ~~ good_neighbors_w3
                      
                      collective_efficacy_w1 ~~ collective_efficacy_w5
                      neighborhood_cohesion_w1 ~~ neighborhood_cohesion_w5
                      reciprocated_exchange_w1 ~~ reciprocated_exchange_w5
                      proximity_family_w1 ~~ proximity_family_w5
                      good_neighbors_w1 ~~ good_neighbors_w5
                      
                      collective_efficacy_w1 ~~ collective_efficacy_w7
                      good_neighbors_w1 ~~ good_neighbors_w7
                      
                      collective_efficacy_w3 ~~ collective_efficacy_w5
                      neighborhood_cohesion_w3 ~~ neighborhood_cohesion_w5
                      reciprocated_exchange_w3 ~~ reciprocated_exchange_w5
                      proximity_family_w3 ~~ proximity_family_w5
                      good_neighbors_w3 ~~ good_neighbors_w5
                      
                      collective_efficacy_w3 ~~ collective_efficacy_w7
                      good_neighbors_w3 ~~ good_neighbors_w7
                      
                      collective_efficacy_w5 ~~ collective_efficacy_w7
                      good_neighbors_w5 ~~ good_neighbors_w7
                      
                      # Latent variable means
                      social01_lat ~ 0*1
                      social03_lat ~ 0*1
                      social05_lat ~ 0*1
                      social07_lat ~ 0*1
                      
                      # Latent variable variances and covariances
                      social01_lat ~~ social01_lat
                      social03_lat ~~ social03_lat
                      social05_lat ~~ social05_lat
                      social07_lat ~~ social07_lat
                      
                      social01_lat ~~ social03_lat
                      social01_lat ~~ social05_lat
                      social01_lat ~~ social07_lat
                      social03_lat ~~ social05_lat
                      social03_lat ~~ social07_lat
                      social05_lat ~~ social07_lat'

fit_social_configural <- cfa(social_configural, data = dat, mimic = "mplus")
summary(fit_social_configural, fit.measures=TRUE, standardized = TRUE)

social_weak <- ' # weak
                      ## Define factors
                      social01_lat =~ 1*collective_efficacy_w1 + lambda2*neighborhood_cohesion_w1 + lambda3*reciprocated_exchange_w1 + lambda4*proximity_family_w1 + lambda5*good_neighbors_w1
                      social03_lat =~ 1*collective_efficacy_w3 + lambda2*neighborhood_cohesion_w3 + lambda3*reciprocated_exchange_w3 + lambda4*proximity_family_w3 + lambda5*good_neighbors_w3
                      social05_lat =~ 1*collective_efficacy_w5 + lambda2*neighborhood_cohesion_w5 + lambda3*reciprocated_exchange_w5 + lambda4*proximity_family_w5 + lambda5*good_neighbors_w5
                      social07_lat =~ 1*collective_efficacy_w7 + lambda5*good_neighbors_w7
                      
                      # Intercepts
                      collective_efficacy_w1 ~ 1
                      neighborhood_cohesion_w1 ~ 1
                      reciprocated_exchange_w1 ~ 1
                      proximity_family_w1 ~ 1
                      good_neighbors_w1 ~ 1
                      
                      collective_efficacy_w3 ~ 1
                      neighborhood_cohesion_w3 ~ 1
                      reciprocated_exchange_w3 ~ 1
                      proximity_family_w3 ~ 1
                      good_neighbors_w3 ~ 1
                      
                      collective_efficacy_w5 ~ 1
                      neighborhood_cohesion_w5 ~ 1
                      reciprocated_exchange_w5 ~ 1
                      proximity_family_w5 ~ 1
                      good_neighbors_w5 ~ 1
                      
                      collective_efficacy_w7 ~ 1
                      good_neighbors_w7 ~ 1
                      
                      # Unique variances and covariances
                      collective_efficacy_w1 ~~ collective_efficacy_w1
                      neighborhood_cohesion_w1 ~~ neighborhood_cohesion_w1
                      reciprocated_exchange_w1 ~~ reciprocated_exchange_w1
                      proximity_family_w1 ~~ proximity_family_w1
                      good_neighbors_w1 ~~ good_neighbors_w1
                      
                      collective_efficacy_w3 ~~ collective_efficacy_w3
                      neighborhood_cohesion_w3 ~~ neighborhood_cohesion_w3
                      reciprocated_exchange_w3 ~~ reciprocated_exchange_w3
                      proximity_family_w3 ~~ proximity_family_w3
                      good_neighbors_w3 ~~ good_neighbors_w3
                      
                      collective_efficacy_w5 ~~ collective_efficacy_w5
                      neighborhood_cohesion_w5 ~~ neighborhood_cohesion_w5
                      reciprocated_exchange_w5 ~~ reciprocated_exchange_w5
                      proximity_family_w5 ~~ proximity_family_w5
                      good_neighbors_w5 ~~ good_neighbors_w5
                      
                      collective_efficacy_w7 ~~ collective_efficacy_w7
                      good_neighbors_w7 ~~ good_neighbors_w7
                      
                      collective_efficacy_w1 ~~ collective_efficacy_w3
                      neighborhood_cohesion_w1 ~~ neighborhood_cohesion_w3
                      reciprocated_exchange_w1 ~~ reciprocated_exchange_w3
                      proximity_family_w1 ~~ proximity_family_w3
                      good_neighbors_w1 ~~ good_neighbors_w3
                      
                      collective_efficacy_w1 ~~ collective_efficacy_w5
                      neighborhood_cohesion_w1 ~~ neighborhood_cohesion_w5
                      reciprocated_exchange_w1 ~~ reciprocated_exchange_w5
                      proximity_family_w1 ~~ proximity_family_w5
                      good_neighbors_w1 ~~ good_neighbors_w5
                      
                      collective_efficacy_w1 ~~ collective_efficacy_w7
                      good_neighbors_w1 ~~ good_neighbors_w7
                      
                      collective_efficacy_w3 ~~ collective_efficacy_w5
                      neighborhood_cohesion_w3 ~~ neighborhood_cohesion_w5
                      reciprocated_exchange_w3 ~~ reciprocated_exchange_w5
                      proximity_family_w3 ~~ proximity_family_w5
                      good_neighbors_w3 ~~ good_neighbors_w5
                      
                      collective_efficacy_w3 ~~ collective_efficacy_w7
                      good_neighbors_w3 ~~ good_neighbors_w7
                      
                      collective_efficacy_w5 ~~ collective_efficacy_w7
                      good_neighbors_w5 ~~ good_neighbors_w7
                      
                      # Latent variable means
                      social01_lat ~ 0*1
                      social03_lat ~ 0*1
                      social05_lat ~ 0*1
                      social07_lat ~ 0*1
                      
                      # Latent variable variances and covariances
                      social01_lat ~~ social01_lat
                      social03_lat ~~ social03_lat
                      social05_lat ~~ social05_lat
                      social07_lat ~~ social07_lat
                      
                      social01_lat ~~ social03_lat
                      social01_lat ~~ social05_lat
                      social01_lat ~~ social07_lat
                      social03_lat ~~ social05_lat
                      social03_lat ~~ social07_lat
                      social05_lat ~~ social07_lat'

fit_social_weak <- cfa(social_weak, data = dat, mimic = "mplus")
summary(fit_social_weak, fit.measures=TRUE, standardized = TRUE)

social_strong <- ' # strong
                      ## Define factors
                      social01_lat =~ 1*collective_efficacy_w1 + lambda2*neighborhood_cohesion_w1 + lambda3*reciprocated_exchange_w1 + lambda4*proximity_family_w1 + lambda5*good_neighbors_w1
                      social03_lat =~ 1*collective_efficacy_w3 + lambda2*neighborhood_cohesion_w3 + lambda3*reciprocated_exchange_w3 + lambda4*proximity_family_w3 + lambda5*good_neighbors_w3
                      social05_lat =~ 1*collective_efficacy_w5 + lambda2*neighborhood_cohesion_w5 + lambda3*reciprocated_exchange_w5 + lambda4*proximity_family_w5 + lambda5*good_neighbors_w5
                      social07_lat =~ 1*collective_efficacy_w7 + lambda5*good_neighbors_w7
                      
                      # Intercepts
                      collective_efficacy_w1 ~ i1*1
                      neighborhood_cohesion_w1 ~ i2*1
                      reciprocated_exchange_w1 ~ i3*1
                      proximity_family_w1 ~ i4*1
                      good_neighbors_w1 ~ i5*1
                      
                      collective_efficacy_w3 ~ i1*1
                      neighborhood_cohesion_w3 ~ i2*1
                      reciprocated_exchange_w3 ~ i3*1
                      proximity_family_w3 ~ i4*1
                      good_neighbors_w3 ~ i5*1
                      
                      collective_efficacy_w5 ~ i1*1
                      neighborhood_cohesion_w5 ~ i2*1
                      reciprocated_exchange_w5 ~ i3*1
                      proximity_family_w5 ~ i4*1
                      good_neighbors_w5 ~ i5*1
                      
                      collective_efficacy_w7 ~ i1*1
                      good_neighbors_w7 ~ i5*1
                      
                      # Unique variances and covariances
                      collective_efficacy_w1 ~~ collective_efficacy_w1
                      neighborhood_cohesion_w1 ~~ neighborhood_cohesion_w1
                      reciprocated_exchange_w1 ~~ reciprocated_exchange_w1
                      proximity_family_w1 ~~ proximity_family_w1
                      good_neighbors_w1 ~~ good_neighbors_w1
                      
                      collective_efficacy_w3 ~~ collective_efficacy_w3
                      neighborhood_cohesion_w3 ~~ neighborhood_cohesion_w3
                      reciprocated_exchange_w3 ~~ reciprocated_exchange_w3
                      proximity_family_w3 ~~ proximity_family_w3
                      good_neighbors_w3 ~~ good_neighbors_w3
                      
                      collective_efficacy_w5 ~~ collective_efficacy_w5
                      neighborhood_cohesion_w5 ~~ neighborhood_cohesion_w5
                      reciprocated_exchange_w5 ~~ reciprocated_exchange_w5
                      proximity_family_w5 ~~ proximity_family_w5
                      good_neighbors_w5 ~~ good_neighbors_w5
                      
                      collective_efficacy_w7 ~~ collective_efficacy_w7
                      good_neighbors_w7 ~~ good_neighbors_w7
                      
                      collective_efficacy_w1 ~~ collective_efficacy_w3
                      neighborhood_cohesion_w1 ~~ neighborhood_cohesion_w3
                      reciprocated_exchange_w1 ~~ reciprocated_exchange_w3
                      proximity_family_w1 ~~ proximity_family_w3
                      good_neighbors_w1 ~~ good_neighbors_w3
                      
                      collective_efficacy_w1 ~~ collective_efficacy_w5
                      neighborhood_cohesion_w1 ~~ neighborhood_cohesion_w5
                      reciprocated_exchange_w1 ~~ reciprocated_exchange_w5
                      proximity_family_w1 ~~ proximity_family_w5
                      good_neighbors_w1 ~~ good_neighbors_w5
                      
                      collective_efficacy_w1 ~~ collective_efficacy_w7
                      good_neighbors_w1 ~~ good_neighbors_w7
                      
                      collective_efficacy_w3 ~~ collective_efficacy_w5
                      neighborhood_cohesion_w3 ~~ neighborhood_cohesion_w5
                      reciprocated_exchange_w3 ~~ reciprocated_exchange_w5
                      proximity_family_w3 ~~ proximity_family_w5
                      good_neighbors_w3 ~~ good_neighbors_w5
                      
                      collective_efficacy_w3 ~~ collective_efficacy_w7
                      good_neighbors_w3 ~~ good_neighbors_w7
                      
                      collective_efficacy_w5 ~~ collective_efficacy_w7
                      good_neighbors_w5 ~~ good_neighbors_w7
                      
                      # Latent variable means
                      social01_lat ~ 0*1
                      social03_lat ~ 0*1
                      social05_lat ~ 0*1
                      social07_lat ~ 0*1
                      
                      # Latent variable variances and covariances
                      social01_lat ~~ social01_lat
                      social03_lat ~~ social03_lat
                      social05_lat ~~ social05_lat
                      social07_lat ~~ social07_lat
                      
                      social01_lat ~~ social03_lat
                      social01_lat ~~ social05_lat
                      social01_lat ~~ social07_lat
                      social03_lat ~~ social05_lat
                      social03_lat ~~ social07_lat
                      social05_lat ~~ social07_lat'

fit_social_strong <- cfa(social_strong, data = dat, mimic = "mplus")
summary(fit_social_strong, fit.measures=TRUE, standardized = TRUE)

social_partialstrong <- ' # partial strong
                      ## Define factors
                      social01_lat =~ 1*collective_efficacy_w1 + lambda2*neighborhood_cohesion_w1 + lambda3*reciprocated_exchange_w1 + lambda4*proximity_family_w1 + lambda5*good_neighbors_w1
                      social03_lat =~ 1*collective_efficacy_w3 + lambda2*neighborhood_cohesion_w3 + lambda3*reciprocated_exchange_w3 + lambda4*proximity_family_w3 + lambda5*good_neighbors_w3
                      social05_lat =~ 1*collective_efficacy_w5 + lambda2*neighborhood_cohesion_w5 + lambda3*reciprocated_exchange_w5 + lambda4*proximity_family_w5 + lambda5*good_neighbors_w5
                      social07_lat =~ 1*collective_efficacy_w7 + lambda5*good_neighbors_w7
                      
                      # Intercepts
                      collective_efficacy_w1 ~ i1*1
                      neighborhood_cohesion_w1 ~ i2*1
                      reciprocated_exchange_w1 ~ i3*1
                      proximity_family_w1 ~ i4*1
                      good_neighbors_w1 ~ 1
                      
                      collective_efficacy_w3 ~ i1*1
                      neighborhood_cohesion_w3 ~ i2*1
                      reciprocated_exchange_w3 ~ i3*1
                      proximity_family_w3 ~ i4*1
                      good_neighbors_w3 ~ 1
                      
                      collective_efficacy_w5 ~ i1*1
                      neighborhood_cohesion_w5 ~ i2*1
                      reciprocated_exchange_w5 ~ i3*1
                      proximity_family_w5 ~ i4*1
                      good_neighbors_w5 ~ 1
                      
                      collective_efficacy_w7 ~ i1*1
                      good_neighbors_w7 ~ 1
                      
                      # Unique variances and covariances
                      collective_efficacy_w1 ~~ collective_efficacy_w1
                      neighborhood_cohesion_w1 ~~ neighborhood_cohesion_w1
                      reciprocated_exchange_w1 ~~ reciprocated_exchange_w1
                      proximity_family_w1 ~~ proximity_family_w1
                      good_neighbors_w1 ~~ good_neighbors_w1
                      
                      collective_efficacy_w3 ~~ collective_efficacy_w3
                      neighborhood_cohesion_w3 ~~ neighborhood_cohesion_w3
                      reciprocated_exchange_w3 ~~ reciprocated_exchange_w3
                      proximity_family_w3 ~~ proximity_family_w3
                      good_neighbors_w3 ~~ good_neighbors_w3
                      
                      collective_efficacy_w5 ~~ collective_efficacy_w5
                      neighborhood_cohesion_w5 ~~ neighborhood_cohesion_w5
                      reciprocated_exchange_w5 ~~ reciprocated_exchange_w5
                      proximity_family_w5 ~~ proximity_family_w5
                      good_neighbors_w5 ~~ good_neighbors_w5
                      
                      collective_efficacy_w7 ~~ collective_efficacy_w7
                      good_neighbors_w7 ~~ good_neighbors_w7
                      
                      collective_efficacy_w1 ~~ collective_efficacy_w3
                      neighborhood_cohesion_w1 ~~ neighborhood_cohesion_w3
                      reciprocated_exchange_w1 ~~ reciprocated_exchange_w3
                      proximity_family_w1 ~~ proximity_family_w3
                      good_neighbors_w1 ~~ good_neighbors_w3
                      
                      collective_efficacy_w1 ~~ collective_efficacy_w5
                      neighborhood_cohesion_w1 ~~ neighborhood_cohesion_w5
                      reciprocated_exchange_w1 ~~ reciprocated_exchange_w5
                      proximity_family_w1 ~~ proximity_family_w5
                      good_neighbors_w1 ~~ good_neighbors_w5
                      
                      collective_efficacy_w1 ~~ collective_efficacy_w7
                      good_neighbors_w1 ~~ good_neighbors_w7
                      
                      collective_efficacy_w3 ~~ collective_efficacy_w5
                      neighborhood_cohesion_w3 ~~ neighborhood_cohesion_w5
                      reciprocated_exchange_w3 ~~ reciprocated_exchange_w5
                      proximity_family_w3 ~~ proximity_family_w5
                      good_neighbors_w3 ~~ good_neighbors_w5
                      
                      collective_efficacy_w3 ~~ collective_efficacy_w7
                      good_neighbors_w3 ~~ good_neighbors_w7
                      
                      collective_efficacy_w5 ~~ collective_efficacy_w7
                      good_neighbors_w5 ~~ good_neighbors_w7
                      
                      # Latent variable means
                      social01_lat ~ 0*1
                      social03_lat ~ 0*1
                      social05_lat ~ 0*1
                      social07_lat ~ 0*1
                      
                      # Latent variable variances and covariances
                      social01_lat ~~ social01_lat
                      social03_lat ~~ social03_lat
                      social05_lat ~~ social05_lat
                      social07_lat ~~ social07_lat
                      
                      social01_lat ~~ social03_lat
                      social01_lat ~~ social05_lat
                      social01_lat ~~ social07_lat
                      social03_lat ~~ social05_lat
                      social03_lat ~~ social07_lat
                      social05_lat ~~ social07_lat'

fit_social_partialstrong <- cfa(social_partialstrong, data = dat, mimic = "mplus")
summary(fit_social_partialstrong, fit.measures=TRUE, standardized = TRUE)

##### Save Neighborhood Factor Scores ----------------------------------------------------------------------------

# Institutional resources
institutionalresources_partialstrong_fscores <- (lavPredict(fit_resources_partialstrong, type="lv", method = "regression"))
dat$institutionalresources01_fscores <- institutionalresources_partialstrong_fscores[,1] # institutional resources factor scores at Wave 1
dat$institutionalresources03_fscores <- institutionalresources_partialstrong_fscores[,2] # institutional resources factor scores at Wave 3
dat$institutionalresources05_fscores <- institutionalresources_partialstrong_fscores[,3] # institutional resources factor scores at Wave 5
dat$institutionalresources07_fscores <- institutionalresources_partialstrong_fscores[,4] # institutional resources factor scores at Wave 7

# Social cohesion
socialcohesion_partialstrong_fscores <- (lavPredict(fit_social_partialstrong, type="lv", method = "regression"))
dat$socialcohesion01_fscores <- socialcohesion_partialstrong_fscores[,1] # social cohesion factor scores at Wave 1
dat$socialcohesion03_fscores <- socialcohesion_partialstrong_fscores[,2] # social cohesion factor scores at Wave 3
dat$socialcohesion05_fscores <- socialcohesion_partialstrong_fscores[,3] # social cohesion factor scores at Wave 5
dat$socialcohesion07_fscores <- socialcohesion_partialstrong_fscores[,4] # social cohesion factor scores at Wave 7

##### Rank-Order Stability with Saved Factor Scores -----------------------------------------------------------

cor.test(dat$institutionalresources01_fscores, dat$institutionalresources03_fscores, use = "complete.obs")
cor.test(dat$institutionalresources03_fscores, dat$institutionalresources05_fscores, use = "complete.obs")
cor.test(dat$institutionalresources05_fscores, dat$institutionalresources07_fscores, use = "complete.obs")
cor.test(dat$institutionalresources01_fscores, dat$institutionalresources07_fscores, use = "complete.obs")

cor.test(dat$socialcohesion01_fscores, dat$socialcohesion03_fscores, use = "complete.obs")
cor.test(dat$socialcohesion03_fscores, dat$socialcohesion05_fscores, use = "complete.obs")
cor.test(dat$socialcohesion05_fscores, dat$socialcohesion07_fscores, use = "complete.obs")
cor.test(dat$socialcohesion01_fscores, dat$socialcohesion07_fscores, use = "complete.obs")

median(c(.78, .77, .86, .78, .80, .92))

##### Who Moved and When ------------------------------------------------------------------------------------------

# ncsc15 = how many different homes have you lived in during the past 2 years?
table(dat$m01ncsc15)
table(dat$m03ncsc15)
417/(417+126+22+5+3) #73% lived in 1 home
126/(417+126+22+5+3) #33% lived in 2 homes
(22+5+3)/(417+126+22+5+3) # 5% lived in 3+ homes
table(dat$m05ncsc15)
451/(451+131+12+2+1+1)
131/(451+131+12+2+1+1)
(12+2+1+1)/(451+131+12+2+1+1)
table(dat$m07ncsc15)
446/(446+128+8+3+1)
128/(446+128+8+3+1)
(8+3+1)/(446+128+8+3+1)

table(dat$d05ncsc15)
table(dat$d07ncsc15)

neighborhood_factorscores <- dat[c("institutionalresources01_fscores", "institutionalresources03_fscores", "institutionalresources05_fscores", "institutionalresources07_fscores",
                                   "socialcohesion01_fscores", "socialcohesion03_fscores", "socialcohesion05_fscores", "socialcohesion07_fscores",
                                   "m01ncsc15", "m03ncsc15", "m05ncsc15", "m07ncsc15", "d05ncsc15", "d07ncsc15")]
head(neighborhood_factorscores)

# Moved between Waves 1 and 3
moved_between13_dat <- which(neighborhood_factorscores$m03ncsc15 > 1)
length(moved_between13_dat) #156 families moved between waves 1 to 3
samehouse_w13_dat <- neighborhood_factorscores[-moved_between13_dat,]
dim(samehouse_w13_dat)
diffhouse_w13_dat <- neighborhood_factorscores[moved_between13_dat,]
dim(diffhouse_w13_dat)

cor.test(samehouse_w13_dat$institutionalresources01_fscores, samehouse_w13_dat$institutionalresources03_fscores, use = "complete.obs")
cor.test(diffhouse_w13_dat$institutionalresources01_fscores, diffhouse_w13_dat$institutionalresources03_fscores, use = "complete.obs")
cocor.indep.groups(.82, .64, 518, 156)

cor.test(samehouse_w13_dat$socialcohesion01_fscores, samehouse_w13_dat$socialcohesion03_fscores, use = "complete.obs")
cor.test(diffhouse_w13_dat$socialcohesion01_fscores, diffhouse_w13_dat$socialcohesion03_fscores, use = "complete.obs")
cocor.indep.groups(.79, .73, 518, 156)

# Moved between Waves 3 and 5
moved_between35_dat <- which(neighborhood_factorscores$m05ncsc15 > 1)
length(moved_between35_dat) #147 families moved between waves 3 to 5
samehouse_w35_dat <- neighborhood_factorscores[-moved_between35_dat,]
dim(samehouse_w35_dat)
diffhouse_w35_dat <- neighborhood_factorscores[moved_between35_dat,]
dim(diffhouse_w35_dat)

cor.test(samehouse_w35_dat$institutionalresources03_fscores, samehouse_w35_dat$institutionalresources05_fscores, use = "complete.obs")
cor.test(diffhouse_w35_dat$institutionalresources03_fscores, diffhouse_w35_dat$institutionalresources05_fscores, use = "complete.obs")
cocor.indep.groups(.85, .53, 527, 147)

cor.test(samehouse_w35_dat$socialcohesion03_fscores, samehouse_w35_dat$socialcohesion05_fscores, use = "complete.obs")
cor.test(diffhouse_w35_dat$socialcohesion03_fscores, diffhouse_w35_dat$socialcohesion05_fscores, use = "complete.obs")
cocor.indep.groups(.82, .69, 527, 147)

# Moved between Waves 5 and 7
moved_between57_dat <- which(neighborhood_factorscores$m07ncsc15 > 1)
length(moved_between57_dat) #140 families moved between waves 3 to 5
samehouse_w57_dat <- neighborhood_factorscores[-moved_between57_dat,]
dim(samehouse_w57_dat)
diffhouse_w57_dat <- neighborhood_factorscores[moved_between57_dat,]
dim(diffhouse_w57_dat)

cor.test(samehouse_w57_dat$institutionalresources05_fscores, samehouse_w57_dat$institutionalresources07_fscores, use = "complete.obs")
cor.test(diffhouse_w57_dat$institutionalresources05_fscores, diffhouse_w57_dat$institutionalresources07_fscores, use = "complete.obs")
cocor.indep.groups(.90, .71, 534, 140)

cor.test(samehouse_w57_dat$socialcohesion05_fscores, samehouse_w57_dat$socialcohesion07_fscores, use = "complete.obs")
cor.test(diffhouse_w57_dat$socialcohesion05_fscores, diffhouse_w57_dat$socialcohesion07_fscores, use = "complete.obs")
cocor.indep.groups(.92, .90, 534, 140)

# Moved at any point between Waves 1 and 7
moved_between17_dat <- which(neighborhood_factorscores$m03ncsc15 > 1 | neighborhood_factorscores$m05ncsc15 > 1 | neighborhood_factorscores$m07ncsc15 > 1)
length(moved_between17_dat) #306 families moved between waves 1 to 7
(674-306)/674
samehouse_w17_dat <- neighborhood_factorscores[-moved_between17_dat,]
dim(samehouse_w17_dat)
diffhouse_w17_dat <- neighborhood_factorscores[moved_between17_dat,]
dim(diffhouse_w17_dat)

cor.test(samehouse_w17_dat$institutionalresources01_fscores, samehouse_w17_dat$institutionalresources07_fscores, use = "complete.obs")
cor.test(diffhouse_w17_dat$institutionalresources01_fscores, diffhouse_w17_dat$institutionalresources07_fscores, use = "complete.obs")
cocor.indep.groups(.66, .38, 368, 306)

cor.test(samehouse_w17_dat$socialcohesion01_fscores, samehouse_w17_dat$socialcohesion07_fscores, use = "complete.obs")
cor.test(diffhouse_w17_dat$socialcohesion01_fscores, diffhouse_w17_dat$socialcohesion07_fscores, use = "complete.obs")
cocor.indep.groups(.71, .54, 368, 306)

##### Rank-Order Stability Incorporating Moving Variable -----------------------------------------------------------

cor.test(dat$institutionalresources01_fscores, dat$institutionalresources03_fscores, use = "complete.obs")
cor.test(dat$institutionalresources03_fscores, dat$institutionalresources05_fscores, use = "complete.obs")
cor.test(dat$institutionalresources05_fscores, dat$institutionalresources07_fscores, use = "complete.obs")
cor.test(dat$institutionalresources01_fscores, dat$institutionalresources07_fscores, use = "complete.obs")

cor.test(dat$socialcohesion01_fscores, dat$socialcohesion03_fscores, use = "complete.obs")
cor.test(dat$socialcohesion03_fscores, dat$socialcohesion05_fscores, use = "complete.obs")
cor.test(dat$socialcohesion05_fscores, dat$socialcohesion07_fscores, use = "complete.obs")
cor.test(dat$socialcohesion01_fscores, dat$socialcohesion07_fscores, use = "complete.obs")

median(c(.78, .77, .86, .78, .80, .92))


##### RESEARCH QUESTION 3: NEIGHBORHOOD MEAN-LEVEL CHANGE ########################################################

##### Neighborhood Latent Growth Curve Models ======================================================================

resources_lgc_nogrowth <- ' # no growth
                      ## Define factors
                      resources01_lat =~ 1*neighborhood_quality_w1 + lambda2*criminal_events_w1 + lambda3*parents_actions_w1 + lambda4*interviewer_ratings_w1
                      resources03_lat =~ 1*neighborhood_quality_w3 + lambda2*criminal_events_w3 + lambda3*parents_actions_w3 + lambda4*interviewer_ratings_w3
                      resources05_lat =~ 1*neighborhood_quality_w5 + lambda2*criminal_events_w5 + lambda3*parents_actions_w5 + lambda4*interviewer_ratings_w5
                      resources07_lat =~ 1*neighborhood_quality_w7 + lambda2*criminal_events_w7 + lambda4*interviewer_ratings_w7
                      
                      # Intercepts
                      neighborhood_quality_w1 ~ 1
                      criminal_events_w1 ~ i2*1
                      parents_actions_w1 ~ 1
                      interviewer_ratings_w1 ~ i4*1
                      
                      neighborhood_quality_w3 ~ 1
                      criminal_events_w3 ~ i2*1
                      parents_actions_w3 ~ 1
                      interviewer_ratings_w3 ~ i4*1
                      
                      neighborhood_quality_w5 ~ 1
                      criminal_events_w5 ~ i2*1
                      parents_actions_w5 ~ 1
                      interviewer_ratings_w5 ~ i4*1
                      
                      neighborhood_quality_w7 ~ 1
                      criminal_events_w7 ~ i2*1
                      interviewer_ratings_w7 ~ i4*1
                      
                      # Unique variances and covariances
                      neighborhood_quality_w1 ~~ neighborhood_quality_w1
                      criminal_events_w1 ~~ criminal_events_w1
                      parents_actions_w1 ~~ parents_actions_w1
                      interviewer_ratings_w1 ~~ interviewer_ratings_w1
                      
                      neighborhood_quality_w3 ~~ neighborhood_quality_w3
                      criminal_events_w3 ~~ criminal_events_w3
                      parents_actions_w3 ~~ parents_actions_w3
                      interviewer_ratings_w3 ~~ interviewer_ratings_w3
                      
                      neighborhood_quality_w5 ~~ neighborhood_quality_w5
                      criminal_events_w5 ~~ criminal_events_w5
                      parents_actions_w5 ~~ parents_actions_w5
                      interviewer_ratings_w5 ~~ interviewer_ratings_w5
                      
                      neighborhood_quality_w7 ~~ neighborhood_quality_w7
                      criminal_events_w7 ~~ criminal_events_w7
                      interviewer_ratings_w7 ~~ interviewer_ratings_w7
                      
                      neighborhood_quality_w1 ~~ neighborhood_quality_w3
                      criminal_events_w1 ~~ criminal_events_w3
                      parents_actions_w1 ~~ parents_actions_w3
                      interviewer_ratings_w1 ~~ interviewer_ratings_w3
          
                      neighborhood_quality_w1 ~~ neighborhood_quality_w5
                      criminal_events_w1 ~~ criminal_events_w5
                      parents_actions_w1 ~~ parents_actions_w5
                      interviewer_ratings_w1 ~~ interviewer_ratings_w5
                      
                      neighborhood_quality_w1 ~~ neighborhood_quality_w7
                      criminal_events_w1 ~~ criminal_events_w7
                      interviewer_ratings_w1 ~~ interviewer_ratings_w7

                      neighborhood_quality_w3 ~~ neighborhood_quality_w5
                      criminal_events_w3 ~~ criminal_events_w5
                      parents_actions_w3 ~~ parents_actions_w5
                      interviewer_ratings_w3 ~~ interviewer_ratings_w5

                      neighborhood_quality_w3 ~~ neighborhood_quality_w7
                      criminal_events_w3 ~~ criminal_events_w7
                      interviewer_ratings_w3 ~~ interviewer_ratings_w7

                      neighborhood_quality_w5 ~~ neighborhood_quality_w7
                      criminal_events_w5 ~~ criminal_events_w7
                      interviewer_ratings_w5 ~~ interviewer_ratings_w7
                      
                      # Latent variable means
                      resources01_lat ~ 0*1
                      resources03_lat ~ 0*1
                      resources05_lat ~ 0*1
                      resources07_lat ~ 0*1
                      
                      # Latent variable variances
                      resources01_lat ~~ resources01_lat
                      resources03_lat ~~ resources03_lat
                      resources05_lat ~~ resources05_lat
                      resources07_lat ~~ resources07_lat
                      
                      # Level factor loadings
                      resources_level =~ 1*resources01_lat + 1*resources03_lat + 1*resources05_lat + 1*resources07_lat

                      # Means
                      resources_level ~ 0*1
                      
                      # Variances
                      resources_level ~~ resources_level'

fit_resources_nogrowth <- sem(resources_lgc_nogrowth, data=dat, missing = "ml")
summary(fit_resources_nogrowth, fit.measures=T, standardized = TRUE)

resources_lgc_linear <- ' # linear growth
                      ## Define factors
                      resources01_lat =~ 1*neighborhood_quality_w1 + lambda2*criminal_events_w1 + lambda3*parents_actions_w1 + lambda4*interviewer_ratings_w1
                      resources03_lat =~ 1*neighborhood_quality_w3 + lambda2*criminal_events_w3 + lambda3*parents_actions_w3 + lambda4*interviewer_ratings_w3
                      resources05_lat =~ 1*neighborhood_quality_w5 + lambda2*criminal_events_w5 + lambda3*parents_actions_w5 + lambda4*interviewer_ratings_w5
                      resources07_lat =~ 1*neighborhood_quality_w7 + lambda2*criminal_events_w7 + lambda4*interviewer_ratings_w7
                      
                      # Intercepts
                      neighborhood_quality_w1 ~ 1
                      criminal_events_w1 ~ i2*1
                      parents_actions_w1 ~ 1
                      interviewer_ratings_w1 ~ i4*1
                      
                      neighborhood_quality_w3 ~ 1
                      criminal_events_w3 ~ i2*1
                      parents_actions_w3 ~ 1
                      interviewer_ratings_w3 ~ i4*1
                      
                      neighborhood_quality_w5 ~ 1
                      criminal_events_w5 ~ i2*1
                      parents_actions_w5 ~ 1
                      interviewer_ratings_w5 ~ i4*1
                      
                      neighborhood_quality_w7 ~ 1
                      criminal_events_w7 ~ i2*1
                      interviewer_ratings_w7 ~ i4*1
                      
                      # Unique variances and covariances
                      neighborhood_quality_w1 ~~ neighborhood_quality_w1
                      criminal_events_w1 ~~ criminal_events_w1
                      parents_actions_w1 ~~ parents_actions_w1
                      interviewer_ratings_w1 ~~ interviewer_ratings_w1
                      
                      neighborhood_quality_w3 ~~ neighborhood_quality_w3
                      criminal_events_w3 ~~ criminal_events_w3
                      parents_actions_w3 ~~ parents_actions_w3
                      interviewer_ratings_w3 ~~ interviewer_ratings_w3
                      
                      neighborhood_quality_w5 ~~ neighborhood_quality_w5
                      criminal_events_w5 ~~ criminal_events_w5
                      parents_actions_w5 ~~ parents_actions_w5
                      interviewer_ratings_w5 ~~ interviewer_ratings_w5
                      
                      neighborhood_quality_w7 ~~ neighborhood_quality_w7
                      criminal_events_w7 ~~ criminal_events_w7
                      interviewer_ratings_w7 ~~ interviewer_ratings_w7
                      
                      neighborhood_quality_w1 ~~ neighborhood_quality_w3
                      criminal_events_w1 ~~ criminal_events_w3
                      parents_actions_w1 ~~ parents_actions_w3
                      interviewer_ratings_w1 ~~ interviewer_ratings_w3
          
                      neighborhood_quality_w1 ~~ neighborhood_quality_w5
                      criminal_events_w1 ~~ criminal_events_w5
                      parents_actions_w1 ~~ parents_actions_w5
                      interviewer_ratings_w1 ~~ interviewer_ratings_w5
                      
                      neighborhood_quality_w1 ~~ neighborhood_quality_w7
                      criminal_events_w1 ~~ criminal_events_w7
                      interviewer_ratings_w1 ~~ interviewer_ratings_w7

                      neighborhood_quality_w3 ~~ neighborhood_quality_w5
                      criminal_events_w3 ~~ criminal_events_w5
                      parents_actions_w3 ~~ parents_actions_w5
                      interviewer_ratings_w3 ~~ interviewer_ratings_w5

                      neighborhood_quality_w3 ~~ neighborhood_quality_w7
                      criminal_events_w3 ~~ criminal_events_w7
                      interviewer_ratings_w3 ~~ interviewer_ratings_w7

                      neighborhood_quality_w5 ~~ neighborhood_quality_w7
                      criminal_events_w5 ~~ criminal_events_w7
                      interviewer_ratings_w5 ~~ interviewer_ratings_w7
                      
                      # Latent variable means
                      resources01_lat ~ 0*1
                      resources03_lat ~ 0*1
                      resources05_lat ~ 0*1
                      resources07_lat ~ 0*1
                      
                      # Latent variable variances
                      resources01_lat ~~ resources01_lat
                      resources03_lat ~~ resources03_lat
                      resources05_lat ~~ resources05_lat
                      resources07_lat ~~ resources07_lat
                      
                      # Level factor loadings
                      resources_level =~ 1*resources01_lat + 1*resources03_lat + 1*resources05_lat + 1*resources07_lat

                      # Slope factor loadings
                      resources_slope =~ 0*resources01_lat + 2*resources03_lat + 4*resources05_lat + 6*resources07_lat

                      # Means
                      resources_level ~ 0*1
                      resources_slope ~ 1
                      
                      # Variances
                      resources_level ~~ resources_level
                      resources_level ~~ resources_slope
                      resources_slope ~~ resources_slope'

fit_resources_linear <- sem(resources_lgc_linear, data=dat, missing = "ml")
summary(fit_resources_linear, fit.measures=T, standardized = TRUE)

resources_lgc_latent <- ' # latent basis
                      ## Define factors
                      resources01_lat =~ 1*neighborhood_quality_w1 + lambda2*criminal_events_w1 + lambda3*parents_actions_w1 + lambda4*interviewer_ratings_w1
                      resources03_lat =~ 1*neighborhood_quality_w3 + lambda2*criminal_events_w3 + lambda3*parents_actions_w3 + lambda4*interviewer_ratings_w3
                      resources05_lat =~ 1*neighborhood_quality_w5 + lambda2*criminal_events_w5 + lambda3*parents_actions_w5 + lambda4*interviewer_ratings_w5
                      resources07_lat =~ 1*neighborhood_quality_w7 + lambda2*criminal_events_w7 + lambda4*interviewer_ratings_w7
                      
                      # Intercepts
                      neighborhood_quality_w1 ~ 1
                      criminal_events_w1 ~ i2*1
                      parents_actions_w1 ~ 1
                      interviewer_ratings_w1 ~ i4*1
                      
                      neighborhood_quality_w3 ~ 1
                      criminal_events_w3 ~ i2*1
                      parents_actions_w3 ~ 1
                      interviewer_ratings_w3 ~ i4*1
                      
                      neighborhood_quality_w5 ~ 1
                      criminal_events_w5 ~ i2*1
                      parents_actions_w5 ~ 1
                      interviewer_ratings_w5 ~ i4*1
                      
                      neighborhood_quality_w7 ~ 1
                      criminal_events_w7 ~ i2*1
                      interviewer_ratings_w7 ~ i4*1
                      
                      # Unique variances and covariances
                      neighborhood_quality_w1 ~~ neighborhood_quality_w1
                      criminal_events_w1 ~~ criminal_events_w1
                      parents_actions_w1 ~~ parents_actions_w1
                      interviewer_ratings_w1 ~~ interviewer_ratings_w1
                      
                      neighborhood_quality_w3 ~~ neighborhood_quality_w3
                      criminal_events_w3 ~~ criminal_events_w3
                      parents_actions_w3 ~~ parents_actions_w3
                      interviewer_ratings_w3 ~~ interviewer_ratings_w3
                      
                      neighborhood_quality_w5 ~~ neighborhood_quality_w5
                      criminal_events_w5 ~~ criminal_events_w5
                      parents_actions_w5 ~~ parents_actions_w5
                      interviewer_ratings_w5 ~~ interviewer_ratings_w5
                      
                      neighborhood_quality_w7 ~~ neighborhood_quality_w7
                      criminal_events_w7 ~~ criminal_events_w7
                      interviewer_ratings_w7 ~~ interviewer_ratings_w7
                      
                      neighborhood_quality_w1 ~~ neighborhood_quality_w3
                      criminal_events_w1 ~~ criminal_events_w3
                      parents_actions_w1 ~~ parents_actions_w3
                      interviewer_ratings_w1 ~~ interviewer_ratings_w3
          
                      neighborhood_quality_w1 ~~ neighborhood_quality_w5
                      criminal_events_w1 ~~ criminal_events_w5
                      parents_actions_w1 ~~ parents_actions_w5
                      interviewer_ratings_w1 ~~ interviewer_ratings_w5
                      
                      neighborhood_quality_w1 ~~ neighborhood_quality_w7
                      criminal_events_w1 ~~ criminal_events_w7
                      interviewer_ratings_w1 ~~ interviewer_ratings_w7

                      neighborhood_quality_w3 ~~ neighborhood_quality_w5
                      criminal_events_w3 ~~ criminal_events_w5
                      parents_actions_w3 ~~ parents_actions_w5
                      interviewer_ratings_w3 ~~ interviewer_ratings_w5

                      neighborhood_quality_w3 ~~ neighborhood_quality_w7
                      criminal_events_w3 ~~ criminal_events_w7
                      interviewer_ratings_w3 ~~ interviewer_ratings_w7

                      neighborhood_quality_w5 ~~ neighborhood_quality_w7
                      criminal_events_w5 ~~ criminal_events_w7
                      interviewer_ratings_w5 ~~ interviewer_ratings_w7
                      
                      # Latent variable means
                      resources01_lat ~ 0*1
                      resources03_lat ~ 0*1
                      resources05_lat ~ 0*1
                      resources07_lat ~ 0*1
                      
                      # Latent variable variances
                      resources01_lat ~~ resources01_lat
                      resources03_lat ~~ resources03_lat
                      resources05_lat ~~ resources05_lat
                      resources07_lat ~~ 0*resources07_lat # needs to be constrained to 0 because initially negative
                      
                      # Level factor loadings
                      resources_level =~ 1*resources01_lat + 1*resources03_lat + 1*resources05_lat + 1*resources07_lat

                      # Slope factor loadings
                      resources_slope =~ 0*resources01_lat + resources03_lat + resources05_lat + 6*resources07_lat

                      # Means
                      resources_level ~ 0*1
                      resources_slope ~ 1
                      
                      # Variances
                      resources_level ~~ resources_level
                      resources_level ~~ resources_slope
                      resources_slope ~~ resources_slope'

fit_resources_latent <- sem(resources_lgc_latent, data=dat, missing = "ml")
summary(fit_resources_latent, fit.measures=T, standardized = TRUE)

social_lgc_nogrowth <- ' # no growth
                      ## Define factors
                      social01_lat =~ 1*collective_efficacy_w1 + lambda2*neighborhood_cohesion_w1 + lambda3*reciprocated_exchange_w1 + lambda4*proximity_family_w1 + lambda5*good_neighbors_w1
                      social03_lat =~ 1*collective_efficacy_w3 + lambda2*neighborhood_cohesion_w3 + lambda3*reciprocated_exchange_w3 + lambda4*proximity_family_w3 + lambda5*good_neighbors_w3
                      social05_lat =~ 1*collective_efficacy_w5 + lambda2*neighborhood_cohesion_w5 + lambda3*reciprocated_exchange_w5 + lambda4*proximity_family_w5 + lambda5*good_neighbors_w5
                      social07_lat =~ 1*collective_efficacy_w7 + lambda5*good_neighbors_w7
                      
                      # Intercepts
                      collective_efficacy_w1 ~ i1*1
                      neighborhood_cohesion_w1 ~ i2*1
                      reciprocated_exchange_w1 ~ i3*1
                      proximity_family_w1 ~ i4*1
                      good_neighbors_w1 ~ 1
                      
                      collective_efficacy_w3 ~ i1*1
                      neighborhood_cohesion_w3 ~ i2*1
                      reciprocated_exchange_w3 ~ i3*1
                      proximity_family_w3 ~ i4*1
                      good_neighbors_w3 ~ 1
                      
                      collective_efficacy_w5 ~ i1*1
                      neighborhood_cohesion_w5 ~ i2*1
                      reciprocated_exchange_w5 ~ i3*1
                      proximity_family_w5 ~ i4*1
                      good_neighbors_w5 ~ 1
                      
                      collective_efficacy_w7 ~ i1*1
                      good_neighbors_w7 ~ 1
                      
                      # Unique variances and covariances
                      collective_efficacy_w1 ~~ collective_efficacy_w1
                      neighborhood_cohesion_w1 ~~ neighborhood_cohesion_w1
                      reciprocated_exchange_w1 ~~ reciprocated_exchange_w1
                      proximity_family_w1 ~~ proximity_family_w1
                      good_neighbors_w1 ~~ good_neighbors_w1
                      
                      collective_efficacy_w3 ~~ collective_efficacy_w3
                      neighborhood_cohesion_w3 ~~ neighborhood_cohesion_w3
                      reciprocated_exchange_w3 ~~ reciprocated_exchange_w3
                      proximity_family_w3 ~~ proximity_family_w3
                      good_neighbors_w3 ~~ good_neighbors_w3
                      
                      collective_efficacy_w5 ~~ collective_efficacy_w5
                      neighborhood_cohesion_w5 ~~ neighborhood_cohesion_w5
                      reciprocated_exchange_w5 ~~ reciprocated_exchange_w5
                      proximity_family_w5 ~~ proximity_family_w5
                      good_neighbors_w5 ~~ good_neighbors_w5
                      
                      collective_efficacy_w7 ~~ collective_efficacy_w7
                      good_neighbors_w7 ~~ good_neighbors_w7
                      
                      collective_efficacy_w1 ~~ collective_efficacy_w3
                      neighborhood_cohesion_w1 ~~ neighborhood_cohesion_w3
                      reciprocated_exchange_w1 ~~ reciprocated_exchange_w3
                      proximity_family_w1 ~~ proximity_family_w3
                      good_neighbors_w1 ~~ good_neighbors_w3
                      
                      collective_efficacy_w1 ~~ collective_efficacy_w5
                      neighborhood_cohesion_w1 ~~ neighborhood_cohesion_w5
                      reciprocated_exchange_w1 ~~ reciprocated_exchange_w5
                      proximity_family_w1 ~~ proximity_family_w5
                      good_neighbors_w1 ~~ good_neighbors_w5
                      
                      collective_efficacy_w1 ~~ collective_efficacy_w7
                      good_neighbors_w1 ~~ good_neighbors_w7
                      
                      collective_efficacy_w3 ~~ collective_efficacy_w5
                      neighborhood_cohesion_w3 ~~ neighborhood_cohesion_w5
                      reciprocated_exchange_w3 ~~ reciprocated_exchange_w5
                      proximity_family_w3 ~~ proximity_family_w5
                      good_neighbors_w3 ~~ good_neighbors_w5
                      
                      collective_efficacy_w3 ~~ collective_efficacy_w7
                      good_neighbors_w3 ~~ good_neighbors_w7
                      
                      collective_efficacy_w5 ~~ collective_efficacy_w7
                      good_neighbors_w5 ~~ good_neighbors_w7
                      
                      # Latent variable means
                      social01_lat ~ 0*1
                      social03_lat ~ 0*1
                      social05_lat ~ 0*1
                      social07_lat ~ 0*1
                      
                      # Latent variable variances and covariances
                      social01_lat ~~ social01_lat
                      social03_lat ~~ social03_lat
                      social05_lat ~~ social05_lat
                      social07_lat ~~ social07_lat

                      # Level factor loadings
                      social_level =~ 1*social01_lat + 1*social03_lat + 1*social05_lat + 1*social07_lat

                      # Means
                      social_level ~ 0*1
                      
                      # Variances
                      social_level ~~ social_level'

fit_social_nogrowth <- sem(social_lgc_nogrowth, data=dat, missing = "ml")
summary(fit_social_nogrowth, fit.measures=T, standardized = TRUE)


social_lgc_linear <- ' # linear
                      ## Define factors
                      social01_lat =~ 1*collective_efficacy_w1 + lambda2*neighborhood_cohesion_w1 + lambda3*reciprocated_exchange_w1 + lambda4*proximity_family_w1 + lambda5*good_neighbors_w1
                      social03_lat =~ 1*collective_efficacy_w3 + lambda2*neighborhood_cohesion_w3 + lambda3*reciprocated_exchange_w3 + lambda4*proximity_family_w3 + lambda5*good_neighbors_w3
                      social05_lat =~ 1*collective_efficacy_w5 + lambda2*neighborhood_cohesion_w5 + lambda3*reciprocated_exchange_w5 + lambda4*proximity_family_w5 + lambda5*good_neighbors_w5
                      social07_lat =~ 1*collective_efficacy_w7 + lambda5*good_neighbors_w7
                      
                      # Intercepts
                      collective_efficacy_w1 ~ i1*1
                      neighborhood_cohesion_w1 ~ i2*1
                      reciprocated_exchange_w1 ~ i3*1
                      proximity_family_w1 ~ i4*1
                      good_neighbors_w1 ~ 1
                      
                      collective_efficacy_w3 ~ i1*1
                      neighborhood_cohesion_w3 ~ i2*1
                      reciprocated_exchange_w3 ~ i3*1
                      proximity_family_w3 ~ i4*1
                      good_neighbors_w3 ~ 1
                      
                      collective_efficacy_w5 ~ i1*1
                      neighborhood_cohesion_w5 ~ i2*1
                      reciprocated_exchange_w5 ~ i3*1
                      proximity_family_w5 ~ i4*1
                      good_neighbors_w5 ~ 1
                      
                      collective_efficacy_w7 ~ i1*1
                      good_neighbors_w7 ~ 1
                      
                      # Unique variances and covariances
                      collective_efficacy_w1 ~~ collective_efficacy_w1
                      neighborhood_cohesion_w1 ~~ neighborhood_cohesion_w1
                      reciprocated_exchange_w1 ~~ reciprocated_exchange_w1
                      proximity_family_w1 ~~ proximity_family_w1
                      good_neighbors_w1 ~~ good_neighbors_w1
                      
                      collective_efficacy_w3 ~~ collective_efficacy_w3
                      neighborhood_cohesion_w3 ~~ neighborhood_cohesion_w3
                      reciprocated_exchange_w3 ~~ reciprocated_exchange_w3
                      proximity_family_w3 ~~ proximity_family_w3
                      good_neighbors_w3 ~~ good_neighbors_w3
                      
                      collective_efficacy_w5 ~~ collective_efficacy_w5
                      neighborhood_cohesion_w5 ~~ neighborhood_cohesion_w5
                      reciprocated_exchange_w5 ~~ reciprocated_exchange_w5
                      proximity_family_w5 ~~ proximity_family_w5
                      good_neighbors_w5 ~~ good_neighbors_w5
                      
                      collective_efficacy_w7 ~~ collective_efficacy_w7
                      good_neighbors_w7 ~~ good_neighbors_w7
                      
                      collective_efficacy_w1 ~~ collective_efficacy_w3
                      neighborhood_cohesion_w1 ~~ neighborhood_cohesion_w3
                      reciprocated_exchange_w1 ~~ reciprocated_exchange_w3
                      proximity_family_w1 ~~ proximity_family_w3
                      good_neighbors_w1 ~~ good_neighbors_w3
                      
                      collective_efficacy_w1 ~~ collective_efficacy_w5
                      neighborhood_cohesion_w1 ~~ neighborhood_cohesion_w5
                      reciprocated_exchange_w1 ~~ reciprocated_exchange_w5
                      proximity_family_w1 ~~ proximity_family_w5
                      good_neighbors_w1 ~~ good_neighbors_w5
                      
                      collective_efficacy_w1 ~~ collective_efficacy_w7
                      good_neighbors_w1 ~~ good_neighbors_w7
                      
                      collective_efficacy_w3 ~~ collective_efficacy_w5
                      neighborhood_cohesion_w3 ~~ neighborhood_cohesion_w5
                      reciprocated_exchange_w3 ~~ reciprocated_exchange_w5
                      proximity_family_w3 ~~ proximity_family_w5
                      good_neighbors_w3 ~~ good_neighbors_w5
                      
                      collective_efficacy_w3 ~~ collective_efficacy_w7
                      good_neighbors_w3 ~~ good_neighbors_w7
                      
                      collective_efficacy_w5 ~~ collective_efficacy_w7
                      good_neighbors_w5 ~~ good_neighbors_w7
                      
                      # Latent variable means
                      social01_lat ~ 0*1
                      social03_lat ~ 0*1
                      social05_lat ~ 0*1
                      social07_lat ~ 0*1
                      
                      # Latent variable variances and covariances
                      social01_lat ~~ social01_lat
                      social03_lat ~~ social03_lat
                      social05_lat ~~ social05_lat
                      social07_lat ~~ social07_lat

                      # Level factor loadings
                      social_level =~ 1*social01_lat + 1*social03_lat + 1*social05_lat + 1*social07_lat

                      # Slope factor loadings
                      social_slope =~ 0*social01_lat + 2*social03_lat + 4*social05_lat + 6*social07_lat

                      # Means
                      social_level ~ 0*1
                      social_slope ~ 1
                      
                      # Variances
                      social_level ~~ social_level
                      social_level ~~ social_slope
                      social_slope ~~ social_slope'

fit_social_linear <- sem(social_lgc_linear, data=dat, missing = "ml")
summary(fit_social_linear, fit.measures=T, standardized = TRUE)

social_lgc_latent <- ' # latent
                      ## Define factors
                      social01_lat =~ 1*collective_efficacy_w1 + lambda2*neighborhood_cohesion_w1 + lambda3*reciprocated_exchange_w1 + lambda4*proximity_family_w1 + lambda5*good_neighbors_w1
                      social03_lat =~ 1*collective_efficacy_w3 + lambda2*neighborhood_cohesion_w3 + lambda3*reciprocated_exchange_w3 + lambda4*proximity_family_w3 + lambda5*good_neighbors_w3
                      social05_lat =~ 1*collective_efficacy_w5 + lambda2*neighborhood_cohesion_w5 + lambda3*reciprocated_exchange_w5 + lambda4*proximity_family_w5 + lambda5*good_neighbors_w5
                      social07_lat =~ 1*collective_efficacy_w7 + lambda5*good_neighbors_w7
                      
                      # Intercepts
                      collective_efficacy_w1 ~ i1*1
                      neighborhood_cohesion_w1 ~ i2*1
                      reciprocated_exchange_w1 ~ i3*1
                      proximity_family_w1 ~ i4*1
                      good_neighbors_w1 ~ 1
                      
                      collective_efficacy_w3 ~ i1*1
                      neighborhood_cohesion_w3 ~ i2*1
                      reciprocated_exchange_w3 ~ i3*1
                      proximity_family_w3 ~ i4*1
                      good_neighbors_w3 ~ 1
                      
                      collective_efficacy_w5 ~ i1*1
                      neighborhood_cohesion_w5 ~ i2*1
                      reciprocated_exchange_w5 ~ i3*1
                      proximity_family_w5 ~ i4*1
                      good_neighbors_w5 ~ 1
                      
                      collective_efficacy_w7 ~ i1*1
                      good_neighbors_w7 ~ 1
                      
                      # Unique variances and covariances
                      collective_efficacy_w1 ~~ collective_efficacy_w1
                      neighborhood_cohesion_w1 ~~ neighborhood_cohesion_w1
                      reciprocated_exchange_w1 ~~ reciprocated_exchange_w1
                      proximity_family_w1 ~~ proximity_family_w1
                      good_neighbors_w1 ~~ good_neighbors_w1
                      
                      collective_efficacy_w3 ~~ collective_efficacy_w3
                      neighborhood_cohesion_w3 ~~ neighborhood_cohesion_w3
                      reciprocated_exchange_w3 ~~ reciprocated_exchange_w3
                      proximity_family_w3 ~~ proximity_family_w3
                      good_neighbors_w3 ~~ good_neighbors_w3
                      
                      collective_efficacy_w5 ~~ collective_efficacy_w5
                      neighborhood_cohesion_w5 ~~ neighborhood_cohesion_w5
                      reciprocated_exchange_w5 ~~ reciprocated_exchange_w5
                      proximity_family_w5 ~~ proximity_family_w5
                      good_neighbors_w5 ~~ good_neighbors_w5
                      
                      collective_efficacy_w7 ~~ collective_efficacy_w7
                      good_neighbors_w7 ~~ good_neighbors_w7
                      
                      collective_efficacy_w1 ~~ collective_efficacy_w3
                      neighborhood_cohesion_w1 ~~ neighborhood_cohesion_w3
                      reciprocated_exchange_w1 ~~ reciprocated_exchange_w3
                      proximity_family_w1 ~~ proximity_family_w3
                      good_neighbors_w1 ~~ good_neighbors_w3
                      
                      collective_efficacy_w1 ~~ collective_efficacy_w5
                      neighborhood_cohesion_w1 ~~ neighborhood_cohesion_w5
                      reciprocated_exchange_w1 ~~ reciprocated_exchange_w5
                      proximity_family_w1 ~~ proximity_family_w5
                      good_neighbors_w1 ~~ good_neighbors_w5
                      
                      collective_efficacy_w1 ~~ collective_efficacy_w7
                      good_neighbors_w1 ~~ good_neighbors_w7
                      
                      collective_efficacy_w3 ~~ collective_efficacy_w5
                      neighborhood_cohesion_w3 ~~ neighborhood_cohesion_w5
                      reciprocated_exchange_w3 ~~ reciprocated_exchange_w5
                      proximity_family_w3 ~~ proximity_family_w5
                      good_neighbors_w3 ~~ good_neighbors_w5
                      
                      collective_efficacy_w3 ~~ collective_efficacy_w7
                      good_neighbors_w3 ~~ good_neighbors_w7
                      
                      collective_efficacy_w5 ~~ collective_efficacy_w7
                      good_neighbors_w5 ~~ good_neighbors_w7
                      
                      # Latent variable means
                      social01_lat ~ 0*1
                      social03_lat ~ 0*1
                      social05_lat ~ 0*1
                      social07_lat ~ 0*1
                      
                      # Latent variable variances and covariances
                      social01_lat ~~ social01_lat
                      social03_lat ~~ social03_lat
                      social05_lat ~~ social05_lat
                      social07_lat ~~ social07_lat

                      # Level factor loadings
                      social_level =~ 1*social01_lat + 1*social03_lat + 1*social05_lat + 1*social07_lat

                      # Slope factor loadings
                      social_slope =~ 0*social01_lat + social03_lat + social05_lat + 6*social07_lat

                      # Means
                      social_level ~ 0*1
                      social_slope ~ 1
                      
                      # Variances
                      social_level ~~ social_level
                      social_level ~~ social_slope
                      social_slope ~~ social_slope'

fit_social_latent <- sem(social_lgc_latent, data=dat, missing = "ml")
summary(fit_social_latent, fit.measures=T, standardized = TRUE)

##### Plotting Longitudinal Trajectories ======================================================================

neigh_ages <- c(10, 12, 14, 16)

plot_neigh_trajectories <- function(variable_names, neigh_ages, slope_plot_title, slope_weights, slope_mean, neigh_color) {
  
  molten_vars <- melt(dat, measure.vars = variable_names,
                      id.vars = c("famid"), variable.name = "age",
                      value.name = "neigh") # melt data to move from wide to long format
  molten_vars <- molten_vars %>% arrange(famid) # sort melted data by famid to group individual trajectories
  molten_vars$famid <- as.factor(molten_vars$famid) # make famid and level host into factors to prep for plotting
  repetitions <- dim(molten_vars)[1]/length(variable_names) # create value (repetitions) which is the number of times to repeat the age list
  molten_vars$age <- rep(neigh_ages, times = repetitions) # recode as ages
  
  mean_neigh10 <- 0  + slope_mean*slope_weights[1]
  mean_neigh12 <- 0  + slope_mean*slope_weights[2]
  mean_neigh14 <- 0  + slope_mean*slope_weights[3]
  mean_neigh16 <- 0  + slope_mean*slope_weights[4]
  average_line <- data.frame(age=neigh_ages, mean = c(mean_neigh10, mean_neigh12, mean_neigh14, mean_neigh16))
  
  plot_neigh_traj <- ggplot() +     # plot individual trajectories with spaghetti plot
    geom_line(data = molten_vars, aes(x = age, y = neigh, group = famid), alpha = .2, color = neigh_color) +
    geom_line(data = average_line, aes(x=age, y=mean), size=3, color = "black") +
    scale_x_continuous(breaks=neigh_ages) +
    scale_y_continuous(limits = c(-1.8, 1), breaks = c(-1.5, -1, -0.5, 0, 0.5, 1)) +
    labs(x="Age", y=slope_plot_title) +
    theme(axis.line = element_line(size=.7, colour = "black"),
          panel.grid.major = element_blank(), panel.grid.minor = element_blank(),
          panel.border = element_blank(), panel.background = element_blank()) +
    theme(text=element_text(family="Times New Roman", face="bold", size=24))
  plot_neigh_traj
}

# Institutional Resources
names(dat)
variable_names <- c("institutionalresources01_fscores", "institutionalresources03_fscores", "institutionalresources05_fscores", "institutionalresources07_fscores")
slope_plot_title <- "Institutional Resources"
summary(fit_resources_linear)
slope_weights <- c(0, 2, 4, 6)
slope_mean <- .00
neigh_color <- "turquoise"
plot_neigh_trajectories(variable_names, neigh_ages, slope_plot_title, slope_weights, slope_mean, neigh_color)

# Social Cohesion
names(dat)
variable_names <- c("socialcohesion01_fscores", "socialcohesion03_fscores", "socialcohesion05_fscores", "socialcohesion07_fscores")
slope_plot_title <- "Social Cohesion"
summary(fit_social_linear)
slope_weights <- c(0, 2, 4, 6)
slope_mean <- .012
neigh_color <- "pink3"
plot_neigh_trajectories(variable_names, neigh_ages, slope_plot_title, slope_weights, slope_mean, neigh_color)


##### RESEARCH QUESTION 4: CONCURRENT CORRELATIONS #############################################################

# Effortful control

ec_allwaves <- dat[c("cm01ec", "cm03ec", "cm05ec", "cm07ec")]
dat$ec_allwaves <- rowMeans(ec_allwaves, na.rm=TRUE)

act_allwaves <- dat[c("cm01act", "cm03act", "cm05act", "cm07act")]
dat$act_allwaves <- rowMeans(act_allwaves, na.rm=TRUE)

att_allwaves <- dat[c("cm01att", "cm03att", "cm05att", "cm07att")]
dat$att_allwaves <- rowMeans(att_allwaves, na.rm=TRUE)

inh_allwaves <- dat[c("cm01inh", "cm03inh", "cm05inh", "cm07inh")]
dat$inh_allwaves <- rowMeans(inh_allwaves, na.rm=TRUE)

# NEM

nebeh_allwaves <- dat[c("cm01nebeh", "cm03nebeh", "cm05nebeh", "cm07nebeh")]
dat$nebeh_allwaves <- rowMeans(nebeh_allwaves, na.rm=TRUE)

ne_allwaves <- dat[c("cm01ne", "cm03ne", "cm05ne", "cm07ne")]
dat$ne_allwaves <- rowMeans(ne_allwaves, na.rm=TRUE)

fea_allwaves <- dat[c("cm01fea", "cm03fea", "cm05fea", "cm07fea")]
dat$fea_allwaves <- rowMeans(fea_allwaves, na.rm=TRUE)

fru_allwaves <- dat[c("cm01fru", "cm03fru", "cm05fru", "cm07fru")]
dat$fru_allwaves <- rowMeans(fru_allwaves, na.rm=TRUE)

agg_allwaves <- dat[c("cm01agg", "cm03agg", "cm05agg", "cm07agg")]
dat$agg_allwaves <- rowMeans(agg_allwaves, na.rm=TRUE)

dep_allwaves <- dat[c("cm01dep", "cm03dep", "cm05dep", "cm07dep")]
dat$dep_allwaves <- rowMeans(dep_allwaves, na.rm=TRUE)

shy_allwaves <- dat[c("cm01shy", "cm03shy", "cm05shy", "cm07shy")]
dat$shy_allwaves <- rowMeans(shy_allwaves, na.rm=TRUE)

# PEM

sur_allwaves <- dat[c("cm03sur", "cm05sur", "cm07sur")]
dat$sur_allwaves <- rowMeans(sur_allwaves, na.rm=TRUE)

aff_allwaves <- dat[c("cm01aff", "cm03aff", "cm05aff", "cm07aff")]
dat$aff_allwaves <- rowMeans(aff_allwaves, na.rm=TRUE)

# Institutional Resources

# Criminal events
criminal_events_allwaves <- dat[c("criminal_events_w1", "criminal_events_w3", "criminal_events_w5", "criminal_events_w7")]
dat$criminal_events_allwaves <- rowMeans(criminal_events_allwaves, na.rm=TRUE)

# Neighborhood quality
neighborhood_quality_allwaves <- dat[c("neighborhood_quality_w1", "neighborhood_quality_w3", "neighborhood_quality_w5", "neighborhood_quality_w7")]
dat$neighborhood_quality_allwaves <- rowMeans(neighborhood_quality_allwaves, na.rm=TRUE)

# Parents actions
parents_actions_allwaves <- dat[c("parents_actions_w1", "parents_actions_w3", "parents_actions_w5", "parents_actions_w7")]
dat$parents_actions_allwaves <- rowMeans(parents_actions_allwaves, na.rm=TRUE)

# Interviewer ratings
interviewer_ratings_allwaves <- dat[c("interviewer_ratings_w1", "interviewer_ratings_w3", "interviewer_ratings_w5", "interviewer_ratings_w7")]
dat$interviewer_ratings_allwaves <- rowMeans(interviewer_ratings_allwaves, na.rm=TRUE)

# Collective efficacy
collective_efficacy_allwaves <- dat[c("collective_efficacy_w1", "collective_efficacy_w3", "collective_efficacy_w5", "collective_efficacy_w7")]
dat$collective_efficacy_allwaves <- rowMeans(collective_efficacy_allwaves, na.rm=TRUE)

# Neighborhood cohesion
neighborhood_cohesion_allwaves <- dat[c("neighborhood_cohesion_w1", "neighborhood_cohesion_w3", "neighborhood_cohesion_w5", "neighborhood_cohesion_w7")]
dat$neighborhood_cohesion_allwaves <- rowMeans(neighborhood_cohesion_allwaves, na.rm=TRUE)

# Reciprocated exchange
reciprocated_exchange_allwaves <- dat[c("reciprocated_exchange_w1", "reciprocated_exchange_w3", "reciprocated_exchange_w5", "reciprocated_exchange_w7")]
dat$reciprocated_exchange_allwaves <- rowMeans(reciprocated_exchange_allwaves, na.rm=TRUE)

# Proximity family
proximity_family_allwaves <- dat[c("proximity_family_w1", "proximity_family_w3", "proximity_family_w5", "proximity_family_w7")]
dat$proximity_family_allwaves <- rowMeans(proximity_family_allwaves, na.rm=TRUE)

### Correlations between Observed Neighborhood and Temperament Variables ------------------------------------------------------------------------------------------

# Institutional resources
cor.test(dat$age10institutionalresources, dat$cm01ec, use = "complete.obs")
cor.test(dat$age12institutionalresources, dat$cm03ec, use = "complete.obs")
cor.test(dat$age14institutionalresources, dat$cm05ec, use = "complete.obs")
cor.test(dat$age16institutionalresources, dat$cm07ec, use = "complete.obs")
cor.test(dat$institutionalresources_allwaves, dat$ec_allwaves, use = "complete.obs")

cor.test(dat$age10institutionalresources, dat$cm01nebeh, use = "complete.obs")
cor.test(dat$age12institutionalresources, dat$cm03nebeh, use = "complete.obs")
cor.test(dat$age14institutionalresources, dat$cm05nebeh, use = "complete.obs")
cor.test(dat$age16institutionalresources, dat$cm07nebeh, use = "complete.obs")
cor.test(dat$institutionalresources_allwaves, dat$nebeh_allwaves, use = "complete.obs")

cor.test(dat$age12institutionalresources, dat$cm03sur, use = "complete.obs")
cor.test(dat$age14institutionalresources, dat$cm05sur, use = "complete.obs")
cor.test(dat$age16institutionalresources, dat$cm07sur, use = "complete.obs")
cor.test(dat$institutionalresources_allwaves, dat$sur_allwaves, use = "complete.obs")

cor.test(dat$age10institutionalresources, dat$cm01aff, use = "complete.obs")
cor.test(dat$age12institutionalresources, dat$cm03aff, use = "complete.obs")
cor.test(dat$age14institutionalresources, dat$cm05aff, use = "complete.obs")
cor.test(dat$age16institutionalresources, dat$cm07aff, use = "complete.obs")
cor.test(dat$institutionalresources_allwaves, dat$aff_allwaves, use = "complete.obs")

# Social cohesion
cor.test(dat$age10socialcohesion, dat$cm01ec, use = "complete.obs")
cor.test(dat$age12socialcohesion, dat$cm03ec, use = "complete.obs")
cor.test(dat$age14socialcohesion, dat$cm05ec, use = "complete.obs")
cor.test(dat$age16socialcohesion, dat$cm07ec, use = "complete.obs")
cor.test(dat$socialcohesion_allwaves, dat$ec_allwaves, use = "complete.obs")

cor.test(dat$age10socialcohesion, dat$cm01nebeh, use = "complete.obs")
cor.test(dat$age12socialcohesion, dat$cm03nebeh, use = "complete.obs")
cor.test(dat$age14socialcohesion, dat$cm05nebeh, use = "complete.obs")
cor.test(dat$age16socialcohesion, dat$cm07nebeh, use = "complete.obs")
cor.test(dat$socialcohesion_allwaves, dat$nebeh_allwaves, use = "complete.obs")

cor.test(dat$age12socialcohesion, dat$cm03sur, use = "complete.obs")
cor.test(dat$age14socialcohesion, dat$cm05sur, use = "complete.obs")
cor.test(dat$age16socialcohesion, dat$cm07sur, use = "complete.obs")
cor.test(dat$socialcohesion_allwaves, dat$sur_allwaves, use = "complete.obs")

cor.test(dat$age10socialcohesion, dat$cm01aff, use = "complete.obs")
cor.test(dat$age12socialcohesion, dat$cm03aff, use = "complete.obs")
cor.test(dat$age14socialcohesion, dat$cm05aff, use = "complete.obs")
cor.test(dat$age16socialcohesion, dat$cm07aff, use = "complete.obs")
cor.test(dat$socialcohesion_allwaves, dat$aff_allwaves, use = "complete.obs")

# Correlations between institutional resources variables
cor.test(dat$criminal_events_allwaves, dat$neighborhood_quality_allwaves, use = "complete.obs")
cor.test(dat$criminal_events_allwaves, dat$parents_actions_allwaves, use = "complete.obs")
cor.test(dat$criminal_events_allwaves, dat$interviewer_ratings_allwaves, use = "complete.obs")
cor.test(dat$neighborhood_quality_allwaves, dat$parents_actions_allwaves, use = "complete.obs")
cor.test(dat$neighborhood_quality_allwaves, dat$interviewer_ratings_allwaves, use = "complete.obs")
cor.test(dat$parents_actions_allwaves, dat$interviewer_ratings_allwaves, use = "complete.obs")

# Correlations between social cohesion variables
cor.test(dat$collective_efficacy_allwaves, dat$neighborhood_cohesion_allwaves, use = "complete.obs")
cor.test(dat$collective_efficacy_allwaves, dat$reciprocated_exchange_allwaves, use = "complete.obs")
cor.test(dat$collective_efficacy_allwaves, dat$proximity_family_allwaves, use = "complete.obs")
cor.test(dat$neighborhood_cohesion_allwaves, dat$reciprocated_exchange_allwaves, use = "complete.obs")
cor.test(dat$neighborhood_cohesion_allwaves, dat$proximity_family_allwaves, use = "complete.obs")
cor.test(dat$reciprocated_exchange_allwaves, dat$proximity_family_allwaves, use = "complete.obs")

### Effortful control

# Institutional Resources
cor.test(dat$ec_allwaves, dat$institutionalresources_allwaves, use = "complete.obs")
cor.test(dat$act_allwaves, dat$institutionalresources_allwaves, use = "complete.obs")
cor.test(dat$att_allwaves, dat$institutionalresources_allwaves, use = "complete.obs")
cor.test(dat$inh_allwaves, dat$institutionalresources_allwaves, use = "complete.obs")

# Criminal events
cor.test(dat$ec_allwaves, dat$criminal_events_allwaves, use = "complete.obs")
cor.test(dat$act_allwaves, dat$criminal_events_allwaves, use = "complete.obs")
cor.test(dat$att_allwaves, dat$criminal_events_allwaves, use = "complete.obs")
cor.test(dat$inh_allwaves, dat$criminal_events_allwaves, use = "complete.obs")

# Neighborhood quality
cor.test(dat$ec_allwaves, dat$neighborhood_quality_allwaves, use = "complete.obs")
cor.test(dat$act_allwaves, dat$neighborhood_quality_allwaves, use = "complete.obs")
cor.test(dat$att_allwaves, dat$neighborhood_quality_allwaves, use = "complete.obs")
cor.test(dat$inh_allwaves, dat$neighborhood_quality_allwaves, use = "complete.obs")

# Parent decisions around safety
cor.test(dat$ec_allwaves, dat$parents_actions_allwaves, use = "complete.obs")
cor.test(dat$act_allwaves, dat$parents_actions_allwaves, use = "complete.obs")
cor.test(dat$att_allwaves, dat$parents_actions_allwaves, use = "complete.obs")
cor.test(dat$inh_allwaves, dat$parents_actions_allwaves, use = "complete.obs")

# Interviewer ratings
cor.test(dat$ec_allwaves, dat$interviewer_ratings_allwaves, use = "complete.obs")
cor.test(dat$act_allwaves, dat$interviewer_ratings_allwaves, use = "complete.obs")
cor.test(dat$att_allwaves, dat$interviewer_ratings_allwaves, use = "complete.obs")
cor.test(dat$inh_allwaves, dat$interviewer_ratings_allwaves, use = "complete.obs")

# Social cohesion
cor.test(dat$ec_allwaves,  dat$socialcohesion_allwaves, use = "complete.obs")
cor.test(dat$act_allwaves, dat$socialcohesion_allwaves, use = "complete.obs")
cor.test(dat$att_allwaves, dat$socialcohesion_allwaves, use = "complete.obs")
cor.test(dat$inh_allwaves, dat$socialcohesion_allwaves, use = "complete.obs")

# Collective efficacy
cor.test(dat$ec_allwaves, dat$collective_efficacy_allwaves, use = "complete.obs")
cor.test(dat$act_allwaves, dat$collective_efficacy_allwaves, use = "complete.obs")
cor.test(dat$att_allwaves, dat$collective_efficacy_allwaves, use = "complete.obs")
cor.test(dat$inh_allwaves, dat$collective_efficacy_allwaves, use = "complete.obs")

# Neighborhood cohesion
cor.test(dat$ec_allwaves, dat$neighborhood_cohesion_allwaves, use = "complete.obs")
cor.test(dat$act_allwaves, dat$neighborhood_cohesion_allwaves, use = "complete.obs")
cor.test(dat$att_allwaves, dat$neighborhood_cohesion_allwaves, use = "complete.obs")
cor.test(dat$inh_allwaves, dat$neighborhood_cohesion_allwaves, use = "complete.obs")

# Reciprocated exchange
cor.test(dat$ec_allwaves, dat$reciprocated_exchange_allwaves, use = "complete.obs")
cor.test(dat$act_allwaves, dat$reciprocated_exchange_allwaves, use = "complete.obs")
cor.test(dat$att_allwaves, dat$reciprocated_exchange_allwaves, use = "complete.obs")
cor.test(dat$inh_allwaves, dat$reciprocated_exchange_allwaves, use = "complete.obs")

# Proximity of family and friends
cor.test(dat$ec_allwaves, dat$proximity_family_allwaves, use = "complete.obs")
cor.test(dat$act_allwaves, dat$proximity_family_allwaves, use = "complete.obs")
cor.test(dat$att_allwaves, dat$proximity_family_allwaves, use = "complete.obs")
cor.test(dat$inh_allwaves, dat$proximity_family_allwaves, use = "complete.obs")

# Negative Emotionality

# Institutional Resources
cor.test(dat$nebeh_allwaves, dat$institutionalresources_allwaves, use = "complete.obs")
cor.test(dat$fea_allwaves, dat$institutionalresources_allwaves, use = "complete.obs")
cor.test(dat$fru_allwaves, dat$institutionalresources_allwaves, use = "complete.obs")
cor.test(dat$agg_allwaves, dat$institutionalresources_allwaves, use = "complete.obs")
cor.test(dat$dep_allwaves, dat$institutionalresources_allwaves, use = "complete.obs")
cor.test(dat$shy_allwaves, dat$institutionalresources_allwaves, use = "complete.obs")

# Criminal events
cor.test(dat$nebeh_allwaves,dat$criminal_events_allwaves, use = "complete.obs")
cor.test(dat$fea_allwaves,  dat$criminal_events_allwaves, use = "complete.obs")
cor.test(dat$fru_allwaves,  dat$criminal_events_allwaves, use = "complete.obs")
cor.test(dat$agg_allwaves,  dat$criminal_events_allwaves, use = "complete.obs")
cor.test(dat$dep_allwaves,  dat$criminal_events_allwaves, use = "complete.obs")
cor.test(dat$shy_allwaves,  dat$criminal_events_allwaves, use = "complete.obs")

# Neighborhood quality
cor.test(dat$nebeh_allwaves,dat$neighborhood_quality_allwaves, use = "complete.obs")
cor.test(dat$fea_allwaves,  dat$neighborhood_quality_allwaves, use = "complete.obs")
cor.test(dat$fru_allwaves,  dat$neighborhood_quality_allwaves, use = "complete.obs")
cor.test(dat$agg_allwaves,  dat$neighborhood_quality_allwaves, use = "complete.obs")
cor.test(dat$dep_allwaves,  dat$neighborhood_quality_allwaves, use = "complete.obs")
cor.test(dat$shy_allwaves,  dat$neighborhood_quality_allwaves, use = "complete.obs")

# Parent decisions around safety
cor.test(dat$nebeh_allwaves,dat$parents_actions_allwaves, use = "complete.obs")
cor.test(dat$fea_allwaves,  dat$parents_actions_allwaves, use = "complete.obs")
cor.test(dat$fru_allwaves,  dat$parents_actions_allwaves, use = "complete.obs")
cor.test(dat$agg_allwaves,  dat$parents_actions_allwaves, use = "complete.obs")
cor.test(dat$dep_allwaves,  dat$parents_actions_allwaves, use = "complete.obs")
cor.test(dat$shy_allwaves,  dat$parents_actions_allwaves, use = "complete.obs")

# Interviewer ratings
cor.test(dat$nebeh_allwaves,dat$interviewer_ratings_allwaves, use = "complete.obs")
cor.test(dat$fea_allwaves,  dat$interviewer_ratings_allwaves, use = "complete.obs")
cor.test(dat$fru_allwaves,  dat$interviewer_ratings_allwaves, use = "complete.obs")
cor.test(dat$agg_allwaves,  dat$interviewer_ratings_allwaves, use = "complete.obs")
cor.test(dat$dep_allwaves,  dat$interviewer_ratings_allwaves, use = "complete.obs")
cor.test(dat$shy_allwaves,  dat$interviewer_ratings_allwaves, use = "complete.obs")

# Social cohesion
cor.test(dat$nebeh_allwaves,dat$socialcohesion_allwaves, use = "complete.obs")
cor.test(dat$fea_allwaves,  dat$socialcohesion_allwaves, use = "complete.obs")
cor.test(dat$fru_allwaves,  dat$socialcohesion_allwaves, use = "complete.obs")
cor.test(dat$agg_allwaves,  dat$socialcohesion_allwaves, use = "complete.obs")
cor.test(dat$dep_allwaves,  dat$socialcohesion_allwaves, use = "complete.obs")
cor.test(dat$shy_allwaves,  dat$socialcohesion_allwaves, use = "complete.obs")

# Collective efficacy
cor.test(dat$nebeh_allwaves,dat$collective_efficacy_allwaves, use = "complete.obs")
cor.test(dat$fea_allwaves,  dat$collective_efficacy_allwaves, use = "complete.obs")
cor.test(dat$fru_allwaves,  dat$collective_efficacy_allwaves, use = "complete.obs")
cor.test(dat$agg_allwaves,  dat$collective_efficacy_allwaves, use = "complete.obs")
cor.test(dat$dep_allwaves,  dat$collective_efficacy_allwaves, use = "complete.obs")
cor.test(dat$shy_allwaves,  dat$collective_efficacy_allwaves, use = "complete.obs")

# Neighborhood cohesion
cor.test(dat$nebeh_allwaves,dat$neighborhood_cohesion_allwaves, use = "complete.obs")
cor.test(dat$fea_allwaves,  dat$neighborhood_cohesion_allwaves, use = "complete.obs")
cor.test(dat$fru_allwaves,  dat$neighborhood_cohesion_allwaves, use = "complete.obs")
cor.test(dat$agg_allwaves,  dat$neighborhood_cohesion_allwaves, use = "complete.obs")
cor.test(dat$dep_allwaves,  dat$neighborhood_cohesion_allwaves, use = "complete.obs")
cor.test(dat$shy_allwaves,  dat$neighborhood_cohesion_allwaves, use = "complete.obs")

# Reciprocated exchange
cor.test(dat$nebeh_allwaves,dat$reciprocated_exchange_allwaves, use = "complete.obs")
cor.test(dat$fea_allwaves,  dat$reciprocated_exchange_allwaves, use = "complete.obs")
cor.test(dat$fru_allwaves,  dat$reciprocated_exchange_allwaves, use = "complete.obs")
cor.test(dat$agg_allwaves,  dat$reciprocated_exchange_allwaves, use = "complete.obs")
cor.test(dat$dep_allwaves,  dat$reciprocated_exchange_allwaves, use = "complete.obs")
cor.test(dat$shy_allwaves,  dat$reciprocated_exchange_allwaves, use = "complete.obs")

# Proximity of family and friends
cor.test(dat$nebeh_allwaves,dat$proximity_family_allwaves, use = "complete.obs")
cor.test(dat$fea_allwaves,  dat$proximity_family_allwaves, use = "complete.obs")
cor.test(dat$fru_allwaves,  dat$proximity_family_allwaves, use = "complete.obs")
cor.test(dat$agg_allwaves,  dat$proximity_family_allwaves, use = "complete.obs")
cor.test(dat$dep_allwaves,  dat$proximity_family_allwaves, use = "complete.obs")
cor.test(dat$shy_allwaves,  dat$proximity_family_allwaves, use = "complete.obs")

# Positive Emotionality

cor.test(dat$sur_allwaves,dat$institutionalresources_allwaves, use = "complete.obs")
cor.test(dat$sur_allwaves,dat$criminal_events_allwaves, use = "complete.obs")
cor.test(dat$sur_allwaves,dat$neighborhood_quality_allwaves, use = "complete.obs")
cor.test(dat$sur_allwaves,dat$parents_actions_allwaves, use = "complete.obs")
cor.test(dat$sur_allwaves,dat$interviewer_ratings_allwaves, use = "complete.obs")
cor.test(dat$sur_allwaves,dat$socialcohesion_allwaves, use = "complete.obs")
cor.test(dat$sur_allwaves,dat$collective_efficacy_allwaves, use = "complete.obs")
cor.test(dat$sur_allwaves,dat$neighborhood_cohesion_allwaves, use = "complete.obs")
cor.test(dat$sur_allwaves,dat$reciprocated_exchange_allwaves, use = "complete.obs")
cor.test(dat$sur_allwaves,dat$proximity_family_allwaves, use = "complete.obs")

cor.test(dat$aff_allwaves,dat$institutionalresources_allwaves, use = "complete.obs")
cor.test(dat$aff_allwaves,dat$criminal_events_allwaves, use = "complete.obs")
cor.test(dat$aff_allwaves,dat$neighborhood_quality_allwaves, use = "complete.obs")
cor.test(dat$aff_allwaves,dat$parents_actions_allwaves, use = "complete.obs")
cor.test(dat$aff_allwaves,dat$interviewer_ratings_allwaves, use = "complete.obs")
cor.test(dat$aff_allwaves,dat$socialcohesion_allwaves, use = "complete.obs")
cor.test(dat$aff_allwaves,dat$collective_efficacy_allwaves, use = "complete.obs")
cor.test(dat$aff_allwaves,dat$neighborhood_cohesion_allwaves, use = "complete.obs")
cor.test(dat$aff_allwaves,dat$reciprocated_exchange_allwaves, use = "complete.obs")
cor.test(dat$aff_allwaves,dat$proximity_family_allwaves, use = "complete.obs")

### Correlations between Latent Neighborhood and Temperament Variables ==============================================================================================

### Parcels for Temperament Latent Variables ----------------------------------------------------------------------------

### Effortful Control

dat$ec01_cmpar1 <- rowMeans(dat[c("c01eatq07r", "c01eatq01",  "c01eatq59",  "c01eatq14",
                                  "m01eatc07r", "m01eatc01",  "m01eatc59",  "m01eatc14")], na.rm=TRUE)


dat$ec01_cmpar2 <- rowMeans(dat[c("c01eatq30",  "c01eatq49r", "c01eatq10r", "c01eatq26r",
                                  "m01eatc30",  "m01eatc49r", "m01eatc10r", "m01eatc26r")], na.rm=TRUE)


dat$ec01_cmpar3 <- rowMeans(dat[c("c01eatq18r", "c01eatq38r", "c01eatq41",  "c01eatq43",
                                  "m01eatc18r", "m01eatc38r", "m01eatc41",  "m01eatc43")], na.rm=TRUE)


dat$ec01_cmpar4 <- rowMeans(dat[c("c01eatq39",  "c01eatq34r", "c01eatq61r", "c01eatq63",
                                  "m01eatc39",  "m01eatc34r", "m01eatc61r", "m01eatc63")], na.rm=TRUE)



dat$ec03_cmpar1 <- rowMeans(dat[c("c03eatq07r", "c03eatq01",  "c03eatq59",  "c03eatq14",
                                  "m03eatc07r", "m03eatc01",  "m03eatc59",  "m03eatc14")], na.rm=TRUE)
dat$ec03_cmpar2 <- rowMeans(dat[c("c03eatq30",  "c03eatq49r", "c03eatq10r", "c03eatq26r",
                                  "m03eatc30",  "m03eatc49r", "m03eatc10r", "m03eatc26r")], na.rm=TRUE)
dat$ec03_cmpar3 <- rowMeans(dat[c("c03eatq18r", "c03eatq38r", "c03eatq41",  "c03eatq43",
                                  "m03eatc18r", "m03eatc38r", "m03eatc41",  "m03eatc43")], na.rm=TRUE)
dat$ec03_cmpar4 <- rowMeans(dat[c("c03eatq39",  "c03eatq34r", "c03eatq61r", "c03eatq63",
                                  "m03eatc39",  "m03eatc34r", "m03eatc61r", "m03eatc63")], na.rm=TRUE)

dat$ec05_cmpar1 <- rowMeans(dat[c("c05eatq07r", "c05eatq01",  "c05eatq59",  "c05eatq14",
                                  "m05eatc07r", "m05eatc01",  "m05eatc59",  "m05eatc14")], na.rm=TRUE)
dat$ec05_cmpar2 <- rowMeans(dat[c("c05eatq30",  "c05eatq49r", "c05eatq10r", "c05eatq26r",
                                  "m05eatc30",  "m05eatc49r", "m05eatc10r", "m05eatc26r")], na.rm=TRUE)
dat$ec05_cmpar3 <- rowMeans(dat[c("c05eatq18r", "c05eatq38r", "c05eatq41",  "c05eatq43",
                                  "m05eatc18r", "m05eatc38r", "m05eatc41",  "m05eatc43")], na.rm=TRUE)
dat$ec05_cmpar4 <- rowMeans(dat[c("c05eatq39",  "c05eatq34r", "c05eatq61r", "c05eatq63",
                                  "m05eatc39",  "m05eatc34r", "m05eatc61r", "m05eatc63")], na.rm=TRUE)

dat$ec07_cmpar1 <- rowMeans(dat[c("c07eatq07r", "c07eatq01",  "c07eatq59",  "c07eatq14",
                                  "m07eatc07r", "m07eatc01",  "m07eatc59",  "m07eatc14")], na.rm=TRUE)
dat$ec07_cmpar2 <- rowMeans(dat[c("c07eatq30",  "c07eatq49r", "c07eatq10r", "c07eatq26r",
                                  "m07eatc30",  "m07eatc49r", "m07eatc10r", "m07eatc26r")], na.rm=TRUE)
dat$ec07_cmpar3 <- rowMeans(dat[c("c07eatq18r", "c07eatq38r", "c07eatq41",  "c07eatq43",
                                  "m07eatc18r", "m07eatc38r", "m07eatc41",  "m07eatc43")], na.rm=TRUE)
dat$ec07_cmpar4 <- rowMeans(dat[c("c07eatq39",  "c07eatq34r", "c07eatq61r", "c07eatq63",
                                  "m07eatc39",  "m07eatc34r", "m07eatc61r", "m07eatc63")], na.rm=TRUE)

# Activational control - 7R, 18R, 30, 39, 49R

dat$act01_cmpar1 <- rowMeans(dat[c("c01eatq07r","c01eatq30", "m01eatc07r","m01eatc30")], na.rm=TRUE)
dat$act01_cmpar2 <- rowMeans(dat[c("c01eatq18r","c01eatq39", "m01eatc18r","m01eatc39")], na.rm=TRUE)
dat$act01_cmpar3 <- rowMeans(dat[c("c01eatq49r", "m01eatc49r")], na.rm=TRUE)

dat$act03_cmpar1 <- rowMeans(dat[c("c03eatq07r","c03eatq30", "m03eatc07r","m03eatc30")], na.rm=TRUE)
dat$act03_cmpar2 <- rowMeans(dat[c("c03eatq18r","c03eatq39", "m03eatc18r","m03eatc39")], na.rm=TRUE)
dat$act03_cmpar3 <- rowMeans(dat[c("c03eatq49r", "m03eatc49r")], na.rm=TRUE)

dat$act05_cmpar1 <- rowMeans(dat[c("c05eatq07r","c05eatq30", "m05eatc07r","m05eatc30")], na.rm=TRUE)
dat$act05_cmpar2 <- rowMeans(dat[c("c05eatq18r","c05eatq39", "m05eatc18r","m05eatc39")], na.rm=TRUE)
dat$act05_cmpar3 <- rowMeans(dat[c("c05eatq49r", "m05eatc49r")], na.rm=TRUE)

dat$act07_cmpar1 <- rowMeans(dat[c("c07eatq07r","c07eatq30", "m07eatc07r","m07eatc30")], na.rm=TRUE)
dat$act07_cmpar2 <- rowMeans(dat[c("c07eatq18r","c07eatq39", "m07eatc18r","m07eatc39")], na.rm=TRUE)
dat$act07_cmpar3 <- rowMeans(dat[c("c07eatq49r", "m07eatc49r")], na.rm=TRUE)

# Attentional control - 1, 34R, 38R, 41, 59, 61R

dat$att01_cmpar1 <- rowMeans(dat[c("c01eatq01", "c01eatq38r", "m01eatc01", "m01eatc38r")], na.rm=TRUE)
dat$att01_cmpar2 <- rowMeans(dat[c("c01eatq34r","c01eatq41", "m01eatc34r","m01eatc41")], na.rm=TRUE)
dat$att01_cmpar3 <- rowMeans(dat[c("c01eatq59", "c01eatq61r", "m01eatc59", "m01eatc61r")], na.rm=TRUE)

dat$att03_cmpar1 <- rowMeans(dat[c("c03eatq01", "c03eatq38r", "m03eatc01", "m03eatc38r")], na.rm=TRUE)
dat$att03_cmpar2 <- rowMeans(dat[c("c03eatq34r","c03eatq41", "m03eatc34r","m03eatc41")], na.rm=TRUE)
dat$att03_cmpar3 <- rowMeans(dat[c("c03eatq59", "c03eatq61r", "m03eatc59", "m03eatc61r")], na.rm=TRUE)

dat$att05_cmpar1 <- rowMeans(dat[c("c05eatq01", "c05eatq38r", "m05eatc01", "m05eatc38r")], na.rm=TRUE)
dat$att05_cmpar2 <- rowMeans(dat[c("c05eatq34r","c05eatq41", "m05eatc34r","m05eatc41")], na.rm=TRUE)
dat$att05_cmpar3 <- rowMeans(dat[c("c05eatq59", "c05eatq61r", "m05eatc59", "m05eatc61r")], na.rm=TRUE)

dat$att07_cmpar1 <- rowMeans(dat[c("c07eatq01", "c07eatq38r", "m07eatc01", "m07eatc38r")], na.rm=TRUE)
dat$att07_cmpar2 <- rowMeans(dat[c("c07eatq34r","c07eatq41", "m07eatc34r","m07eatc41")], na.rm=TRUE)
dat$att07_cmpar3 <- rowMeans(dat[c("c07eatq59", "c07eatq61r", "m07eatc59", "m07eatc61r")], na.rm=TRUE)

# Inhibitory control - 10R, 14, 26R, 43, 63

dat$inh01_cmpar1 <- rowMeans(dat[c("c01eatq10r","c01eatq43", "m01eatc10r","m01eatc43")], na.rm=TRUE)
dat$inh01_cmpar2 <- rowMeans(dat[c("c01eatq14", "c01eatq26r", "m01eatc14", "m01eatc26r")], na.rm=TRUE)
dat$inh01_cmpar3 <- rowMeans(dat[c("c01eatq63", "m01eatc63")], na.rm=TRUE)

dat$inh03_cmpar1 <- rowMeans(dat[c("c03eatq10r","c03eatq43", "m03eatc10r","m03eatc43")], na.rm=TRUE)
dat$inh03_cmpar2 <- rowMeans(dat[c("c03eatq14", "c03eatq26r", "m03eatc14", "m03eatc26r")], na.rm=TRUE)
dat$inh03_cmpar3 <- rowMeans(dat[c("c03eatq63", "m03eatc63")], na.rm=TRUE)

dat$inh05_cmpar1 <- rowMeans(dat[c("c05eatq10r","c05eatq43", "m05eatc10r","m05eatc43")], na.rm=TRUE)
dat$inh05_cmpar2 <- rowMeans(dat[c("c05eatq14", "c05eatq26r", "m05eatc14", "m05eatc26r")], na.rm=TRUE)
dat$inh05_cmpar3 <- rowMeans(dat[c("c05eatq63", "m05eatc63")], na.rm=TRUE)

dat$inh07_cmpar1 <- rowMeans(dat[c("c07eatq10r","c07eatq43", "m07eatc10r","m07eatc43")], na.rm=TRUE)
dat$inh07_cmpar2 <- rowMeans(dat[c("c07eatq14", "c07eatq26r", "m07eatc14", "m07eatc26r")], na.rm=TRUE)
dat$inh07_cmpar3 <- rowMeans(dat[c("c07eatq63", "m07eatc63")], na.rm=TRUE)

# Negative Emotionality with Aggression, Depressed Mood, and Shyness

dat$nebeh01_cmpar1 <- rowMeans(dat[c("c01eatq32", "c01eatq40", "c01eatq64", "c01eatq36",
                                     "c01eatq05", "c01eatq50", "c01eatq20", "c01eatq08",
                                     "m01eatc32", "m01eatc40", "m01eatc64", "m01eatc36",
                                     "m01eatc05", "m01eatc50", "m01eatc20", "m01eatc08")], na.rm=TRUE)
dat$nebeh01_cmpar2 <- rowMeans(dat[c("c01eatq46", "c01eatq57", "c01eatq47", "c01eatq15",
                                     "c01eatq09", "c01eatq58", "c01eatq29",
                                     "m01eatc46", "m01eatc57", "m01eatc47", "m01eatc15",  
                                     "m01eatc09", "m01eatc58", "m01eatc29")], na.rm=TRUE)
dat$nebeh01_cmpar3 <- rowMeans(dat[c("c01eatq35", "c01eatq25", "c01eatq62", "c01eatq45",
                                     "c01eatq13", "c01eatq02r","c01eatq37",
                                     "m01eatc35", "m01eatc25", "m01eatc62", "m01eatc45",
                                     "m01eatc13", "m01eatc02r","m01eatc37")], na.rm=TRUE)
dat$nebeh01_cmpar4 <- rowMeans(dat[c("c01eatq51", "c01eatq56", "c01eatq60", "c01eatq53r",
                                     "c01eatq22", "c01eatq11", "c01eatq55",
                                     "m01eatc51", "m01eatc56", "m01eatc60", "m01eatc53r",
                                     "m01eatc22", "m01eatc11", "m01eatc55")], na.rm=TRUE)

dat$nebeh03_cmpar1 <- rowMeans(dat[c("c03eatq32", "c03eatq40", "c03eatq64", "c03eatq36",
                                     "c03eatq05", "c03eatq50", "c03eatq20", "c03eatq08",
                                     "m03eatc32", "m03eatc40", "m03eatc64", "m03eatc36", 
                                     "m03eatc05", "m03eatc50", "m03eatc20", "m03eatc08")], na.rm=TRUE)
dat$nebeh03_cmpar2 <- rowMeans(dat[c("c03eatq46", "c03eatq57", "c03eatq47", "c03eatq15", 
                                     "c03eatq09", "c03eatq58", "c03eatq29",
                                     "m03eatc46", "m03eatc57", "m03eatc47", "m03eatc15",
                                     "m03eatc09", "m03eatc58", "m03eatc29")], na.rm=TRUE)
dat$nebeh03_cmpar3 <- rowMeans(dat[c("c03eatq35", "c03eatq25", "c03eatq62", "c03eatq45",
                                     "c03eatq13", "c03eatq02r","c03eatq37",
                                     "m03eatc35", "m03eatc25", "m03eatc62", "m03eatc45",
                                     "m03eatc13", "m03eatc02r","m03eatc37")], na.rm=TRUE)
dat$nebeh03_cmpar4 <- rowMeans(dat[c("c03eatq51", "c03eatq56", "c03eatq60", "c03eatq53r",
                                     "c03eatq22", "c03eatq11", "c03eatq55",
                                     "m03eatc51", "m03eatc56", "m03eatc60", "m03eatc53r",
                                     "m03eatc22", "m03eatc11", "m03eatc55")], na.rm=TRUE)

dat$nebeh05_cmpar1 <- rowMeans(dat[c("c05eatq32", "c05eatq40", "c05eatq64", "c05eatq36", 
                                     "c05eatq05", "c05eatq50", "c05eatq20", "c05eatq08",
                                     "m05eatc32", "m05eatc40", "m05eatc64", "m05eatc36",
                                     "m05eatc05", "m05eatc50", "m05eatc20", "m05eatc08")], na.rm=TRUE)
dat$nebeh05_cmpar2 <- rowMeans(dat[c("c05eatq46", "c05eatq57", "c05eatq47", "c05eatq15", 
                                     "c05eatq09", "c05eatq58", "c05eatq29",
                                     "m05eatc46", "m05eatc57", "m05eatc47", "m05eatc15",
                                     "m05eatc09", "m05eatc58", "m05eatc29")], na.rm=TRUE)
dat$nebeh05_cmpar3 <- rowMeans(dat[c("c05eatq35", "c05eatq25", "c05eatq62", "c05eatq45",
                                     "c05eatq13", "c05eatq02r","c05eatq37",
                                     "m05eatc35", "m05eatc25", "m05eatc62", "m05eatc45",
                                     "m05eatc13", "m05eatc02r","m05eatc37")], na.rm=TRUE)
dat$nebeh05_cmpar4 <- rowMeans(dat[c("c05eatq51", "c05eatq56", "c05eatq60", "c05eatq53r",
                                     "c05eatq22", "c05eatq11", "c05eatq55",
                                     "m05eatc51", "m05eatc56", "m05eatc60", "m05eatc53r",
                                     "m05eatc22", "m05eatc11", "m05eatc55")], na.rm=TRUE)

dat$nebeh07_cmpar1 <- rowMeans(dat[c("c07eatq32", "c07eatq40", "c07eatq64", "c07eatq36",
                                     "c07eatq05", "c07eatq50", "c07eatq20", "c07eatq08",
                                     "m07eatc32", "m07eatc40", "m07eatc64", "m07eatc36", 
                                     "m07eatc05", "m07eatc50", "m07eatc20", "m07eatc08")], na.rm=TRUE)
dat$nebeh07_cmpar2 <- rowMeans(dat[c("c07eatq46", "c07eatq57", "c07eatq47", "c07eatq15",
                                     "c07eatq09", "c07eatq58", "c07eatq29",
                                     "m07eatc46", "m07eatc57", "m07eatc47", "m07eatc15",
                                     "m07eatc09", "m07eatc58", "m07eatc29")], na.rm=TRUE)
dat$nebeh07_cmpar3 <- rowMeans(dat[c("c07eatq35", "c07eatq25", "c07eatq62", "c07eatq45",
                                     "c07eatq13", "c07eatq02r","c07eatq37",
                                     "m07eatc35", "m07eatc25", "m07eatc62", "m07eatc45",
                                     "m07eatc13", "m07eatc02r","m07eatc37")], na.rm=TRUE)
dat$nebeh07_cmpar4 <- rowMeans(dat[c("c07eatq51", "c07eatq56", "c07eatq60", "c07eatq53r",
                                     "c07eatq22", "c07eatq11", "c07eatq55",
                                     "m07eatc51", "m07eatc56", "m07eatc60", "m07eatc53r",
                                     "m07eatc22", "m07eatc11", "m07eatc55")], na.rm=TRUE)

### Negative Emotionality without Aggression, Depressed Mood, or Shyness

dat$ne01_cmpar1 <- rowMeans(dat[c("c01eatq32", "c01eatq40", "c01eatq64", "c01eatq36",
                                  "m01eatc32", "m01eatc40", "m01eatc64", "m01eatc36")], na.rm=TRUE)
dat$ne01_cmpar2 <- rowMeans(dat[c("c01eatq46", "c01eatq57", "c01eatq47", 
                                  "m01eatc46", "m01eatc57", "m01eatc47")], na.rm=TRUE)
dat$ne01_cmpar3 <- rowMeans(dat[c("c01eatq35", "c01eatq25", "c01eatq62",
                                  "m01eatc35", "m01eatc25", "m01eatc62")], na.rm=TRUE)
dat$ne01_cmpar4 <- rowMeans(dat[c("c01eatq51", "c01eatq56", "c01eatq60",
                                  "m01eatc51", "m01eatc56", "m01eatc60")], na.rm=TRUE)

dat$ne03_cmpar1 <- rowMeans(dat[c("c03eatq32", "c03eatq40", "c03eatq64", "c03eatq36",
                                  "m03eatc32", "m03eatc40", "m03eatc64", "m03eatc36")], na.rm=TRUE)
dat$ne03_cmpar2 <- rowMeans(dat[c("c03eatq46", "c03eatq57", "c03eatq47",
                                  "m03eatc46", "m03eatc57", "m03eatc47")], na.rm=TRUE)
dat$ne03_cmpar3 <- rowMeans(dat[c("c03eatq35", "c03eatq25", "c03eatq62",
                                  "m03eatc35", "m03eatc25", "m03eatc62")], na.rm=TRUE)
dat$ne03_cmpar4 <- rowMeans(dat[c("c03eatq51", "c03eatq56", "c03eatq60",
                                  "m03eatc51", "m03eatc56", "m03eatc60")], na.rm=TRUE)

dat$ne05_cmpar1 <- rowMeans(dat[c("c05eatq32", "c05eatq40", "c05eatq64", "c05eatq36",
                                  "m05eatc32", "m05eatc40", "m05eatc64", "m05eatc36")], na.rm=TRUE)
dat$ne05_cmpar2 <- rowMeans(dat[c("c05eatq46", "c05eatq57", "c05eatq47",
                                  "m05eatc46", "m05eatc57", "m05eatc47")], na.rm=TRUE)
dat$ne05_cmpar3 <- rowMeans(dat[c("c05eatq35", "c05eatq25", "c05eatq62",
                                  "m05eatc35", "m05eatc25", "m05eatc62")], na.rm=TRUE)
dat$ne05_cmpar4 <- rowMeans(dat[c("c05eatq51", "c05eatq56", "c05eatq60",
                                  "m05eatc51", "m05eatc56", "m05eatc60")], na.rm=TRUE)

dat$ne07_cmpar1 <- rowMeans(dat[c("c07eatq32", "c07eatq40", "c07eatq64", "c07eatq36",
                                  "m07eatc32", "m07eatc40", "m07eatc64", "m07eatc36")], na.rm=TRUE)
dat$ne07_cmpar2 <- rowMeans(dat[c("c07eatq46", "c07eatq57", "c07eatq47",
                                  "m07eatc46", "m07eatc57", "m07eatc47")], na.rm=TRUE)
dat$ne07_cmpar3 <- rowMeans(dat[c("c07eatq35", "c07eatq25", "c07eatq62",
                                  "m07eatc35", "m07eatc25", "m07eatc62")], na.rm=TRUE)
dat$ne07_cmpar4 <- rowMeans(dat[c("c07eatq51", "c07eatq56", "c07eatq60",
                                  "m07eatc51", "m07eatc56", "m07eatc60")], na.rm=TRUE)

# Fear - 32, 35, 40, 46, 51, 57

dat$fea01_cmpar1 <- rowMeans(dat[c("c01eatq32", "c01eatq46", "m01eatc32", "m01eatc46")], na.rm=TRUE)
dat$fea01_cmpar2 <- rowMeans(dat[c("c01eatq35", "c01eatq51", "m01eatc35", "m01eatc51")], na.rm=TRUE)
dat$fea01_cmpar3 <- rowMeans(dat[c("c01eatq40", "c01eatq57", "m01eatc40", "m01eatc57")], na.rm=TRUE)

dat$fea03_cmpar1 <- rowMeans(dat[c("c03eatq32", "c03eatq46", "m03eatc32", "m03eatc46")], na.rm=TRUE)
dat$fea03_cmpar2 <- rowMeans(dat[c("c03eatq35", "c03eatq51", "m03eatc35", "m03eatc51")], na.rm=TRUE)
dat$fea03_cmpar3 <- rowMeans(dat[c("c03eatq40", "c03eatq57", "m03eatc40", "m03eatc57")], na.rm=TRUE)

dat$fea05_cmpar1 <- rowMeans(dat[c("c05eatq32", "c05eatq46", "m05eatc32", "m05eatc46")], na.rm=TRUE)
dat$fea05_cmpar2 <- rowMeans(dat[c("c05eatq35", "c05eatq51", "m05eatc35", "m05eatc51")], na.rm=TRUE)
dat$fea05_cmpar3 <- rowMeans(dat[c("c05eatq40", "c05eatq57", "m05eatc40", "m05eatc57")], na.rm=TRUE)

dat$fea07_cmpar1 <- rowMeans(dat[c("c07eatq32", "c07eatq46", "m07eatc32", "m07eatc46")], na.rm=TRUE)
dat$fea07_cmpar2 <- rowMeans(dat[c("c07eatq35", "c07eatq51", "m07eatc35", "m07eatc51")], na.rm=TRUE)
dat$fea07_cmpar3 <- rowMeans(dat[c("c07eatq40", "c07eatq57", "m07eatc40", "m07eatc57")], na.rm=TRUE)

# Frustration - 25, 36, 47, 56, 60, 62, 64

dat$fru01_cmpar1 <- rowMeans(dat[c("c01eatq25", "c01eatq56", "c01eatq64", "m01eatc25", "m01eatc56", "m01eatc64")], na.rm=TRUE)
dat$fru01_cmpar2 <- rowMeans(dat[c("c01eatq47", "c01eatq62", "m01eatc47", "m01eatc62")], na.rm=TRUE)
dat$fru01_cmpar3 <- rowMeans(dat[c("c01eatq60", "c01eatq36", "m01eatc60", "m01eatc36")], na.rm=TRUE)

dat$fru03_cmpar1 <- rowMeans(dat[c("c03eatq25", "c03eatq56", "c03eatq64", "m03eatc25", "m03eatc56", "m03eatc64")], na.rm=TRUE)
dat$fru03_cmpar2 <- rowMeans(dat[c("c03eatq47", "c03eatq62", "m03eatc47", "m03eatc62")], na.rm=TRUE)
dat$fru03_cmpar3 <- rowMeans(dat[c("c03eatq60", "c03eatq36", "m03eatc60", "m03eatc36")], na.rm=TRUE)

dat$fru05_cmpar1 <- rowMeans(dat[c("c05eatq25", "c05eatq56", "c05eatq64", "m05eatc25", "m05eatc56", "m05eatc64")], na.rm=TRUE)
dat$fru05_cmpar2 <- rowMeans(dat[c("c05eatq47", "c05eatq62", "m05eatc47", "m05eatc62")], na.rm=TRUE)
dat$fru05_cmpar3 <- rowMeans(dat[c("c05eatq60", "c05eatq36","m05eatc60", "m05eatc36")], na.rm=TRUE)

dat$fru07_cmpar1 <- rowMeans(dat[c("c07eatq25", "c07eatq56", "c07eatq64", "m07eatc25", "m07eatc56", "m07eatc64")], na.rm=TRUE)
dat$fru07_cmpar2 <- rowMeans(dat[c("c07eatq47", "c07eatq62", "m07eatc47", "m07eatc62")], na.rm=TRUE)
dat$fru07_cmpar3 <- rowMeans(dat[c("c07eatq60", "c07eatq36", "m07eatc60", "m07eatc36")], na.rm=TRUE)

# Shyness - 8, 15, 45, 53R

dat$shy01_cmpar1 <- rowMeans(dat[c("c01eatq08", "c01eatq53r", "m01eatc08", "m01eatc53r")], na.rm=TRUE)
dat$shy01_cmpar2 <- rowMeans(dat[c("c01eatq15", "m01eatc15")], na.rm=TRUE)
dat$shy01_cmpar3 <- rowMeans(dat[c("c01eatq45", "m01eatc45")], na.rm=TRUE)

dat$shy03_cmpar1 <- rowMeans(dat[c("c03eatq08", "c03eatq53r", "m03eatc08", "m03eatc53r")], na.rm=TRUE)
dat$shy03_cmpar2 <- rowMeans(dat[c("c03eatq15", "m03eatc15")], na.rm=TRUE)
dat$shy03_cmpar3 <- rowMeans(dat[c("c03eatq45",  "m03eatc45")], na.rm=TRUE)

dat$shy05_cmpar1 <- rowMeans(dat[c("c05eatq08", "c05eatq53r", "m05eatc08", "m05eatc53r")], na.rm=TRUE)
dat$shy05_cmpar2 <- rowMeans(dat[c("c05eatq15", "m05eatc15")], na.rm=TRUE)
dat$shy05_cmpar3 <- rowMeans(dat[c("c05eatq45", "m05eatc45")], na.rm=TRUE)

dat$shy07_cmpar1 <- rowMeans(dat[c("c07eatq08", "c07eatq53r", "m07eatc08", "m07eatc53r")], na.rm=TRUE)
dat$shy07_cmpar2 <- rowMeans(dat[c("c07eatq15", "m07eatc15")], na.rm=TRUE)
dat$shy07_cmpar3 <- rowMeans(dat[c("c07eatq45", "m07eatc45")], na.rm=TRUE)

# Aggression - 5, 9, 13, 22, 50, 58

dat$agg01_cmpar1 <- rowMeans(dat[c("c01eatq05", "c01eatq22", "m01eatc05", "m01eatc22")], na.rm=TRUE)
dat$agg01_cmpar2 <- rowMeans(dat[c("c01eatq09", "c01eatq50", "m01eatc09", "m01eatc50")], na.rm=TRUE)
dat$agg01_cmpar3 <- rowMeans(dat[c("c01eatq13", "c01eatq58", "m01eatc13", "m01eatc58")], na.rm=TRUE)

dat$agg03_cmpar1 <- rowMeans(dat[c("c03eatq05", "c03eatq22", "m03eatc05", "m03eatc22")], na.rm=TRUE)
dat$agg03_cmpar2 <- rowMeans(dat[c("c03eatq09", "c03eatq50", "m03eatc09", "m03eatc50")], na.rm=TRUE)
dat$agg03_cmpar3 <- rowMeans(dat[c("c03eatq13", "c03eatq58", "m03eatc13", "m03eatc58")], na.rm=TRUE)

dat$agg05_cmpar1 <- rowMeans(dat[c("c05eatq05", "c05eatq22", "m05eatc05", "m05eatc22")], na.rm=TRUE)
dat$agg05_cmpar2 <- rowMeans(dat[c("c05eatq09", "c05eatq50", "m05eatc09", "m05eatc50")], na.rm=TRUE)
dat$agg05_cmpar3 <- rowMeans(dat[c("c05eatq13", "c05eatq58", "m05eatc13", "m05eatc58")], na.rm=TRUE)

dat$agg07_cmpar1 <- rowMeans(dat[c("c07eatq05", "c07eatq22", "m07eatc05", "m07eatc22")], na.rm=TRUE)
dat$agg07_cmpar2 <- rowMeans(dat[c("c07eatq09", "c07eatq50", "m07eatc09", "m07eatc50")], na.rm=TRUE)
dat$agg07_cmpar3 <- rowMeans(dat[c("c07eatq13", "c07eatq58", "m07eatc13", "m07eatc58")], na.rm=TRUE)

# Depressed mood - 2R, 11, 20, 29, 37, 55

dat$dep01_cmpar1 <- rowMeans(dat[c("c01eatq02r", "c01eatq29", "m01eatc02r", "m01eatc29")], na.rm=TRUE)
dat$dep01_cmpar2 <- rowMeans(dat[c("c01eatq11",  "c01eatq37", "m01eatc11",  "m01eatc37")], na.rm=TRUE)
dat$dep01_cmpar3 <- rowMeans(dat[c("c01eatq20",  "c01eatq55", "m01eatc20",  "m01eatc55")], na.rm=TRUE)

dat$dep03_cmpar1 <- rowMeans(dat[c("c03eatq02r", "c03eatq29", "m03eatc02r", "m03eatc29")], na.rm=TRUE)
dat$dep03_cmpar2 <- rowMeans(dat[c("c03eatq11",  "c03eatq37", "m03eatc11",  "m03eatc37")], na.rm=TRUE)
dat$dep03_cmpar3 <- rowMeans(dat[c("c03eatq20",  "c03eatq55", "m03eatc20",  "m03eatc55")], na.rm=TRUE)

dat$dep05_cmpar1 <- rowMeans(dat[c("c05eatq02r", "c05eatq29", "m05eatc02r", "m05eatc29")], na.rm=TRUE)
dat$dep05_cmpar2 <- rowMeans(dat[c("c05eatq11",  "c05eatq37", "m05eatc11",  "m05eatc37")], na.rm=TRUE)
dat$dep05_cmpar3 <- rowMeans(dat[c("c05eatq20",  "c05eatq55", "m05eatc20",  "m05eatc55")], na.rm=TRUE)

dat$dep07_cmpar1 <- rowMeans(dat[c("c07eatq02r", "c07eatq29", "m07eatc02r", "m07eatc29")], na.rm=TRUE)
dat$dep07_cmpar2 <- rowMeans(dat[c("c07eatq11",  "c07eatq37", "m07eatc11",  "m07eatc37")], na.rm=TRUE)
dat$dep07_cmpar3 <- rowMeans(dat[c("c07eatq20",  "c07eatq55", "m07eatc20",  "m07eatc55")], na.rm=TRUE)

### Positive Emotionality

# Surgency (high intensity pleasure) - 3, 19R, 28R, 42, 48, 52, 65, 66, 67, 68R, 69, 70, 71, 72 (65-72 not available as age 10)

dat$sur01_cmpar1 <- rowMeans(dat[c("c01eatq03", "c01eatq42",
                                   "m01eatc03", "m01eatc42")], na.rm=TRUE)
dat$sur01_cmpar2 <- rowMeans(dat[c("c01eatq19r","c01eatq48",
                                   "m01eatc19r","m01eatc48")], na.rm=TRUE)
dat$sur01_cmpar3 <- rowMeans(dat[c("c01eatq28r","c01eatq52",
                                   "m01eatc28r","m01eatc52")], na.rm=TRUE)

dat$sur03_cmpar1 <- rowMeans(dat[c("c03eatq03", "c03eatq42", "c03eatq65", "c03eatq68r", "c03eatq71",
                                   "m03eatc03", "m03eatc42", "m03eatc65", "m03eatc68r", "m03eatc71")], na.rm=TRUE)
dat$sur03_cmpar2 <- rowMeans(dat[c("c03eatq19r","c03eatq48", "c03eatq66", "c03eatq69",  "c03eatq72",
                                   "m03eatc19r","m03eatc48", "m03eatc66", "m03eatc69",  "m03eatc72")], na.rm=TRUE)
dat$sur03_cmpar3 <- rowMeans(dat[c("c03eatq28r","c03eatq52", "c03eatq67", "c03eatq70",
                                   "m03eatc28r","m03eatc52", "m03eatc67", "m03eatc70")], na.rm=TRUE)

dat$sur05_cmpar1 <- rowMeans(dat[c("c05eatq03", "c05eatq42", "c05eatq65", "c05eatq68r", "c05eatq71",
                                   "m05eatc03", "m05eatc42", "m05eatc65", "m05eatc68r", "m05eatc71")], na.rm=TRUE)
dat$sur05_cmpar2 <- rowMeans(dat[c("c05eatq19r","c05eatq48", "c05eatq66", "c05eatq69",  "c05eatq72",
                                   "m05eatc19r","m05eatc48", "m05eatc66", "m05eatc69",  "m05eatc72")], na.rm=TRUE)
dat$sur05_cmpar3 <- rowMeans(dat[c("c05eatq28r","c05eatq52", "c05eatq67", "c05eatq70",
                                   "m05eatc28r","m05eatc52", "m05eatc67", "m05eatc70")], na.rm=TRUE)

dat$sur07_cmpar1 <- rowMeans(dat[c("c07eatq03", "c07eatq42", "c07eatq65", "c07eatq68r", "c07eatq71",
                                   "m07eatc03", "m07eatc42", "m07eatc65", "m07eatc68r", "m07eatc71")], na.rm=TRUE)
dat$sur07_cmpar2 <- rowMeans(dat[c("c07eatq19r","c07eatq48", "c07eatq66", "c07eatq69",  "c07eatq72",
                                   "m07eatc19r","m07eatc48", "m07eatc66", "m07eatc69",  "m07eatc72")], na.rm=TRUE)
dat$sur07_cmpar3 <- rowMeans(dat[c("c07eatq28r","c07eatq52", "c07eatq67", "c07eatq70",
                                   "m07eatc28r","m07eatc52", "m07eatc67", "m07eatc70")], na.rm=TRUE)

# Affiliation - 17, 27, 31, 44, 54

dat$aff01_cmpar1 <- rowMeans(dat[c("c01eatq17", "c01eatq44", "m01eatc17", "m01eatc44")], na.rm=TRUE)
dat$aff01_cmpar2 <- rowMeans(dat[c("c01eatq27", "c01eatq54", "m01eatc27", "m01eatc54")], na.rm=TRUE)
dat$aff01_cmpar3 <- rowMeans(dat[c("c01eatq31", "m01eatc31")], na.rm=TRUE)

dat$aff03_cmpar1 <- rowMeans(dat[c("c03eatq17", "c03eatq44", "m03eatc17", "m03eatc44")], na.rm=TRUE)
dat$aff03_cmpar2 <- rowMeans(dat[c("c03eatq27", "c03eatq54", "m03eatc27", "m03eatc54")], na.rm=TRUE)
dat$aff03_cmpar3 <- rowMeans(dat[c("c03eatq31", "m03eatc31")], na.rm=TRUE)

dat$aff05_cmpar1 <- rowMeans(dat[c("c05eatq17", "c05eatq44", "m05eatc17", "m05eatc44")], na.rm=TRUE)
dat$aff05_cmpar2 <- rowMeans(dat[c("c05eatq27", "c05eatq54", "m05eatc27", "m05eatc54")], na.rm=TRUE)
dat$aff05_cmpar3 <- rowMeans(dat[c("c05eatq31", "m05eatc31")], na.rm=TRUE)

dat$aff07_cmpar1 <- rowMeans(dat[c("c07eatq17", "c07eatq44", "m07eatc17", "m07eatc44")], na.rm=TRUE)
dat$aff07_cmpar2 <- rowMeans(dat[c("c07eatq27", "c07eatq54", "m07eatc27", "m07eatc54")], na.rm=TRUE)
dat$aff07_cmpar3 <- rowMeans(dat[c("c07eatq31", "m07eatc31")], na.rm=TRUE)   

### Temperament Latent Growth Curve Models ==========================================================================

# Effortful control

#cm stands for child-mother
ec_cm_linear <- '
             # Define factors
             cm01ec_lat =~ 1*ec01_cmpar1 + lambda2*ec01_cmpar2 + lambda3*ec01_cmpar3 + lambda4*ec01_cmpar4
             cm03ec_lat =~ 1*ec03_cmpar1 + lambda2*ec03_cmpar2 + lambda3*ec03_cmpar3 + lambda4*ec03_cmpar4
             cm05ec_lat =~ 1*ec05_cmpar1 + lambda2*ec05_cmpar2 + lambda3*ec05_cmpar3 + lambda4*ec05_cmpar4
             cm07ec_lat =~ 1*ec07_cmpar1 + lambda2*ec07_cmpar2 + lambda3*ec07_cmpar3 + lambda4*ec07_cmpar4
             
             # Intercepts
             ec01_cmpar1 ~ i1*1
             ec01_cmpar2 ~ i2*1
             ec01_cmpar3 ~ 1
             ec01_cmpar4 ~ i4*1
             
             ec03_cmpar1 ~ i1*1
             ec03_cmpar2 ~ i2*1
             ec03_cmpar3 ~ 1
             ec03_cmpar4 ~ i4*1
             
             ec05_cmpar1 ~ i1*1
             ec05_cmpar2 ~ i2*1
             ec05_cmpar3 ~ 1
             ec05_cmpar4 ~ i4*1
             
             ec07_cmpar1 ~ i1*1
             ec07_cmpar2 ~ i2*1
             ec07_cmpar3 ~ 1
             ec07_cmpar4 ~ i4*1
             
             # Unique variances and covariances
             ec01_cmpar1 ~~ ec01_cmpar1
             ec01_cmpar2 ~~ ec01_cmpar2
             ec01_cmpar3 ~~ ec01_cmpar3
             ec01_cmpar4 ~~ ec01_cmpar4
             
             ec03_cmpar1 ~~ ec03_cmpar1
             ec03_cmpar2 ~~ ec03_cmpar2
             ec03_cmpar3 ~~ ec03_cmpar3
             ec03_cmpar4 ~~ ec03_cmpar4
             
             ec05_cmpar1 ~~ ec05_cmpar1
             ec05_cmpar2 ~~ ec05_cmpar2
             ec05_cmpar3 ~~ ec05_cmpar3
             ec05_cmpar4 ~~ ec05_cmpar4
             
             ec07_cmpar1 ~~ ec07_cmpar1
             ec07_cmpar2 ~~ ec07_cmpar2
             ec07_cmpar3 ~~ ec07_cmpar3
             ec07_cmpar4 ~~ ec07_cmpar4
             
             ec01_cmpar1 ~~ ec03_cmpar1
             ec01_cmpar2 ~~ ec03_cmpar2
             ec01_cmpar3 ~~ ec03_cmpar3
             ec01_cmpar4 ~~ ec03_cmpar4
             
             ec01_cmpar1 ~~ ec05_cmpar1
             ec01_cmpar2 ~~ ec05_cmpar2
             ec01_cmpar3 ~~ ec05_cmpar3
             ec01_cmpar4 ~~ ec05_cmpar4
             
             ec01_cmpar1 ~~ ec07_cmpar1
             ec01_cmpar2 ~~ ec07_cmpar2
             ec01_cmpar3 ~~ ec07_cmpar3
             ec01_cmpar4 ~~ ec07_cmpar4
             
             ec03_cmpar1 ~~ ec05_cmpar1
             ec03_cmpar2 ~~ ec05_cmpar2
             ec03_cmpar3 ~~ ec05_cmpar3
             ec03_cmpar4 ~~ ec05_cmpar4
             
             ec03_cmpar1 ~~ ec07_cmpar1
             ec03_cmpar2 ~~ ec07_cmpar2
             ec03_cmpar3 ~~ ec07_cmpar3
             ec03_cmpar4 ~~ ec07_cmpar4
             
             ec05_cmpar1 ~~ ec07_cmpar1
             ec05_cmpar2 ~~ ec07_cmpar2
             ec05_cmpar3 ~~ ec07_cmpar3
             ec05_cmpar4 ~~ ec07_cmpar4
             
             # Latent variable means
             cm01ec_lat ~ 0*1
             cm03ec_lat ~ 0*1
             cm05ec_lat ~ 0*1
             cm07ec_lat ~ 0*1
             
             # Latent variable variances and covariances
             cm01ec_lat ~~ cm01ec_lat
             cm03ec_lat ~~ cm03ec_lat
             cm05ec_lat ~~ cm05ec_lat
             cm07ec_lat ~~ cm07ec_lat
             
             # Level factor loadings
             ec_level =~ 1*cm01ec_lat + 1*cm03ec_lat + 1*cm05ec_lat + 1*cm07ec_lat
             
             # Slope factor loadings
             ec_slope =~ 0*cm01ec_lat + 2*cm03ec_lat + 4*cm05ec_lat + 6*cm07ec_lat
             
             # Means
             ec_level ~ 0*1
             ec_slope ~ 1
             
             # Variances
             ec_level ~~ ec_level
             ec_level ~~ ec_slope
             ec_slope ~~ ec_slope'

fit_linear_ec <- sem(ec_cm_linear, data=dat, missing = "ml")
summary(fit_linear_ec, fit.measures=T, standardized = TRUE)
# -0.295
####### ********
alt_fit_linear_ec_EAW = sem(ec_cm_linear, data=dat, missing = "fiml", estimator = "MLR")
standardizedsolution(alt_fit_linear_ec_EAW) |> filter(op == "~~")
# -.295 Standardizd Slope Intercept correlation

alt_fit_linear_ec_EAW2 = lavaan(ec_cm_linear, data=dat, missing = "fiml",parallel = "multicore", estimator = "MLR")
standardizedsolution(alt_fit_linear_ec_EAW2) |> filter(op == "~~")
#-.295
colnames(dat)
####### ************
### Negative Emotionality

nebeh_cm_latentbasis <- '
             # Define factors
             cm01nebeh_lat =~ 1*nebeh01_cmpar1 + lambda2*nebeh01_cmpar2 + lambda3*nebeh01_cmpar3 + lambda4*nebeh01_cmpar4
             cm03nebeh_lat =~ 1*nebeh03_cmpar1 + lambda2*nebeh03_cmpar2 + lambda3*nebeh03_cmpar3 + lambda4*nebeh03_cmpar4
             cm05nebeh_lat =~ 1*nebeh05_cmpar1 + lambda2*nebeh05_cmpar2 + lambda3*nebeh05_cmpar3 + lambda4*nebeh05_cmpar4
             cm07nebeh_lat =~ 1*nebeh07_cmpar1 + lambda2*nebeh07_cmpar2 + lambda3*nebeh07_cmpar3 + lambda4*nebeh07_cmpar4
             
             # Intercepts
             nebeh01_cmpar1 ~ i1*1
             nebeh01_cmpar2 ~ 1
             nebeh01_cmpar3 ~ i3*1
             nebeh01_cmpar4 ~ i4*1
             
             nebeh03_cmpar1 ~ i1*1
             nebeh03_cmpar2 ~ 1
             nebeh03_cmpar3 ~ i3*1
             nebeh03_cmpar4 ~ i4*1
             
             nebeh05_cmpar1 ~ i1*1
             nebeh05_cmpar2 ~ 1
             nebeh05_cmpar3 ~ i3*1
             nebeh05_cmpar4 ~ i4*1
             
             nebeh07_cmpar1 ~ i1*1
             nebeh07_cmpar2 ~ 1
             nebeh07_cmpar3 ~ i3*1
             nebeh07_cmpar4 ~ i4*1
             
             # Unique variances and covariances
             nebeh01_cmpar1 ~~ nebeh01_cmpar1
             nebeh01_cmpar2 ~~ nebeh01_cmpar2
             nebeh01_cmpar3 ~~ nebeh01_cmpar3
             nebeh01_cmpar4 ~~ nebeh01_cmpar4
             
             nebeh03_cmpar1 ~~ nebeh03_cmpar1
             nebeh03_cmpar2 ~~ nebeh03_cmpar2
             nebeh03_cmpar3 ~~ nebeh03_cmpar3
             nebeh03_cmpar4 ~~ nebeh03_cmpar4
             
             nebeh05_cmpar1 ~~ nebeh05_cmpar1
             nebeh05_cmpar2 ~~ nebeh05_cmpar2
             nebeh05_cmpar3 ~~ nebeh05_cmpar3
             nebeh05_cmpar4 ~~ nebeh05_cmpar4
             
             nebeh07_cmpar1 ~~ nebeh07_cmpar1
             nebeh07_cmpar2 ~~ nebeh07_cmpar2
             nebeh07_cmpar3 ~~ nebeh07_cmpar3
             nebeh07_cmpar4 ~~ nebeh07_cmpar4
             
             nebeh01_cmpar1 ~~ nebeh03_cmpar1
             nebeh01_cmpar2 ~~ nebeh03_cmpar2
             nebeh01_cmpar3 ~~ nebeh03_cmpar3
             nebeh01_cmpar4 ~~ nebeh03_cmpar4
             
             nebeh01_cmpar1 ~~ nebeh05_cmpar1
             nebeh01_cmpar2 ~~ nebeh05_cmpar2
             nebeh01_cmpar3 ~~ nebeh05_cmpar3
             nebeh01_cmpar4 ~~ nebeh05_cmpar4
             
             nebeh01_cmpar1 ~~ nebeh07_cmpar1
             nebeh01_cmpar2 ~~ nebeh07_cmpar2
             nebeh01_cmpar3 ~~ nebeh07_cmpar3
             nebeh01_cmpar4 ~~ nebeh07_cmpar4
             
             nebeh03_cmpar1 ~~ nebeh05_cmpar1
             nebeh03_cmpar2 ~~ nebeh05_cmpar2
             nebeh03_cmpar3 ~~ nebeh05_cmpar3
             nebeh03_cmpar4 ~~ nebeh05_cmpar4
             
             nebeh03_cmpar1 ~~ nebeh07_cmpar1
             nebeh03_cmpar2 ~~ nebeh07_cmpar2
             nebeh03_cmpar3 ~~ nebeh07_cmpar3
             nebeh03_cmpar4 ~~ nebeh07_cmpar4
             
             nebeh05_cmpar1 ~~ nebeh07_cmpar1
             nebeh05_cmpar2 ~~ nebeh07_cmpar2
             nebeh05_cmpar3 ~~ nebeh07_cmpar3
             nebeh05_cmpar4 ~~ nebeh07_cmpar4
             
             # Latent variable means
             cm01nebeh_lat ~ 0*1
             cm03nebeh_lat ~ 0*1
             cm05nebeh_lat ~ 0*1
             cm07nebeh_lat ~ 0*1
             
             # Latent variable variances and covariances
             cm01nebeh_lat ~~ cm01nebeh_lat
             cm03nebeh_lat ~~ cm03nebeh_lat
             cm05nebeh_lat ~~ cm05nebeh_lat
             cm07nebeh_lat ~~ cm07nebeh_lat
             
             # Level factor loadings
             nebeh_level =~ 1*cm01nebeh_lat + 1*cm03nebeh_lat + 1*cm05nebeh_lat + 1*cm07nebeh_lat
             
             # Slope factor loadings
             nebeh_slope =~ 0*cm01nebeh_lat + NA*cm03nebeh_lat + NA*cm05nebeh_lat + 6*cm07nebeh_lat
             
             # Means
             nebeh_level ~ 0*1
             nebeh_slope ~ 1
             
             # Variances
             nebeh_level ~~ nebeh_level
             nebeh_level ~~ nebeh_slope
             nebeh_slope ~~ nebeh_slope'

fit_latentbasis_nebeh <- sem(nebeh_cm_latentbasis, data=dat, missing = "ml")
summary(fit_latentbasis_nebeh, fit.measures=T, standardized = TRUE)

# Surgency (age 12-16)

sur_cm_linear <- '
             # Define factors
             cm03sur_lat =~ 1*sur03_cmpar1 + lambda2*sur03_cmpar2 + lambda3*sur03_cmpar3
             cm05sur_lat =~ 1*sur05_cmpar1 + lambda2*sur05_cmpar2 + lambda3*sur05_cmpar3
             cm07sur_lat =~ 1*sur07_cmpar1 + lambda2*sur07_cmpar2 + lambda3*sur07_cmpar3
             
             # Intercepts
             sur03_cmpar1 ~ i1*1
             sur03_cmpar2 ~ i2*1
             sur03_cmpar3 ~ 1

             sur05_cmpar1 ~ i1*1
             sur05_cmpar2 ~ i2*1
             sur05_cmpar3 ~ 1

             sur07_cmpar1 ~ i1*1
             sur07_cmpar2 ~ i2*1
             sur07_cmpar3 ~ 1

             # Unique variances and covariances
             sur03_cmpar1 ~~ sur03_cmpar1
             sur03_cmpar2 ~~ sur03_cmpar2
             sur03_cmpar3 ~~ sur03_cmpar3

             sur05_cmpar1 ~~ sur05_cmpar1
             sur05_cmpar2 ~~ sur05_cmpar2
             sur05_cmpar3 ~~ sur05_cmpar3

             sur07_cmpar1 ~~ sur07_cmpar1
             sur07_cmpar2 ~~ sur07_cmpar2
             sur07_cmpar3 ~~ sur07_cmpar3

             sur03_cmpar1 ~~ sur05_cmpar1
             sur03_cmpar2 ~~ sur05_cmpar2
             sur03_cmpar3 ~~ sur05_cmpar3

             sur03_cmpar1 ~~ sur07_cmpar1
             sur03_cmpar2 ~~ sur07_cmpar2
             sur03_cmpar3 ~~ sur07_cmpar3

             sur05_cmpar1 ~~ sur07_cmpar1
             sur05_cmpar2 ~~ sur07_cmpar2
             sur05_cmpar3 ~~ sur07_cmpar3

             # Latent variable means
             cm03sur_lat ~ 0*1
             cm05sur_lat ~ 0*1
             cm07sur_lat ~ 0*1
             
             # Latent variable variances and covariances
             cm03sur_lat ~~ cm03sur_lat
             cm05sur_lat ~~ cm05sur_lat
             cm07sur_lat ~~ cm07sur_lat
             
             # Level factor loadings
             sur_level =~ 1*cm03sur_lat + 1*cm05sur_lat + 1*cm07sur_lat
             
             # Slope factor loadings
             sur_slope =~ 0*cm03sur_lat + 2*cm05sur_lat + 4*cm07sur_lat
             
             # Means
             sur_level ~ 0*1
             sur_slope ~ 1
             
             # Variances
             sur_level ~~ sur_level
             sur_level ~~ sur_slope
             sur_slope ~~ sur_slope'

fit_linear_sur <- sem(sur_cm_linear, data=dat, missing = "ml")
summary(fit_linear_sur, fit.measures=T, standardized = TRUE)

# Affiliation

aff_cm_linear <- '
             # Define factors
             cm01aff_lat =~ 1*aff01_cmpar1 + lambda2*aff01_cmpar2 + lambda3*aff01_cmpar3
             cm03aff_lat =~ 1*aff03_cmpar1 + lambda2*aff03_cmpar2 + lambda3*aff03_cmpar3
             cm05aff_lat =~ 1*aff05_cmpar1 + lambda2*aff05_cmpar2 + lambda3*aff05_cmpar3
             cm07aff_lat =~ 1*aff07_cmpar1 + lambda2*aff07_cmpar2 + lambda3*aff07_cmpar3
             
             # Intercepts
             aff01_cmpar1 ~ i1*1
             aff01_cmpar2 ~ i2*1
             aff01_cmpar3 ~ 1

             aff03_cmpar1 ~ i1*1
             aff03_cmpar2 ~ i2*1
             aff03_cmpar3 ~ 1

             aff05_cmpar1 ~ i1*1
             aff05_cmpar2 ~ i2*1
             aff05_cmpar3 ~ 1

             aff07_cmpar1 ~ i1*1
             aff07_cmpar2 ~ i2*1
             aff07_cmpar3 ~ 1

             # Unique variances and covariances
             aff01_cmpar1 ~~ aff01_cmpar1
             aff01_cmpar2 ~~ aff01_cmpar2
             aff01_cmpar3 ~~ aff01_cmpar3

             aff03_cmpar1 ~~ aff03_cmpar1
             aff03_cmpar2 ~~ aff03_cmpar2
             aff03_cmpar3 ~~ aff03_cmpar3

             aff05_cmpar1 ~~ aff05_cmpar1
             aff05_cmpar2 ~~ aff05_cmpar2
             aff05_cmpar3 ~~ aff05_cmpar3

             aff07_cmpar1 ~~ aff07_cmpar1
             aff07_cmpar2 ~~ aff07_cmpar2
             aff07_cmpar3 ~~ aff07_cmpar3

             aff01_cmpar1 ~~ aff03_cmpar1
             aff01_cmpar2 ~~ aff03_cmpar2
             aff01_cmpar3 ~~ aff03_cmpar3

             aff01_cmpar1 ~~ aff05_cmpar1
             aff01_cmpar2 ~~ aff05_cmpar2
             aff01_cmpar3 ~~ aff05_cmpar3

             aff01_cmpar1 ~~ aff07_cmpar1
             aff01_cmpar2 ~~ aff07_cmpar2
             aff01_cmpar3 ~~ aff07_cmpar3

             aff03_cmpar1 ~~ aff05_cmpar1
             aff03_cmpar2 ~~ aff05_cmpar2
             aff03_cmpar3 ~~ aff05_cmpar3

             aff03_cmpar1 ~~ aff07_cmpar1
             aff03_cmpar2 ~~ aff07_cmpar2
             aff03_cmpar3 ~~ aff07_cmpar3

             aff05_cmpar1 ~~ aff07_cmpar1
             aff05_cmpar2 ~~ aff07_cmpar2
             aff05_cmpar3 ~~ aff07_cmpar3

             # Latent variable means
             cm01aff_lat ~ 0*1
             cm03aff_lat ~ 0*1
             cm05aff_lat ~ 0*1
             cm07aff_lat ~ 0*1
             
             # Latent variable variances and covariances
             cm01aff_lat ~~ cm01aff_lat
             cm03aff_lat ~~ cm03aff_lat
             cm05aff_lat ~~ cm05aff_lat
             cm07aff_lat ~~ cm07aff_lat
             
             # Level factor loadings
             aff_level =~ 1*cm01aff_lat + 1*cm03aff_lat + 1*cm05aff_lat + 1*cm07aff_lat
             
             # Slope factor loadings
             aff_slope =~ 0*cm01aff_lat + 2*cm03aff_lat + 4*cm05aff_lat + 6*cm07aff_lat
             
             # Means
             aff_level ~ 0*1
             aff_slope ~ 1
             
             # Variances
             aff_level ~~ aff_level
             aff_level ~~ aff_slope
             aff_slope ~~ aff_slope'

fit_linear_aff <- sem(aff_cm_linear, data=dat, missing = "ml")
summary(fit_linear_aff, fit.measures=T, standardized = TRUE)

##### Save Temperament Domain Factor Scores -------------------------------------------------------------------------

# Effortful Control
idx_ec_linear_cm <- lavInspect(fit_linear_ec, "case.idx")
ec_linear_cm_fscores <- (lavPredict(fit_linear_ec, type="lv", method = "regression"))
for (fs in colnames(ec_linear_cm_fscores)) {
  dat[idx_ec_linear_cm, fs] <- ec_linear_cm_fscores[, fs]}

# Negative Emotionality
idx_nebeh_latent_cm <- lavInspect(fit_latentbasis_nebeh, "case.idx")
nebeh_latent_cm_fscores <- (lavPredict(fit_latentbasis_nebeh, type="lv", method = "regression"))
for (fs in colnames(nebeh_latent_cm_fscores)) {
  dat[idx_nebeh_latent_cm, fs] <- nebeh_latent_cm_fscores[, fs]}

# Surgency (age 12 to 16)
idx_sur_linear_cm <- lavInspect(fit_linear_sur, "case.idx")
sur_linear_cm_fscores <- (lavPredict(fit_linear_sur, type="lv", method = "regression"))
for (fs in colnames(sur_linear_cm_fscores)) {
  dat[idx_sur_linear_cm, fs] <- sur_linear_cm_fscores[, fs]}

# Affiliation
idx_aff_linear_cm <- lavInspect(fit_linear_aff, "case.idx")
aff_linear_cm_fscores <- (lavPredict(fit_linear_aff, type="lv", method = "regression"))
for (fs in colnames(aff_linear_cm_fscores)) {
  dat[idx_aff_linear_cm, fs] <- aff_linear_cm_fscores[, fs]}

### Create average factor scores across waves

institutionalresources_fscores_average <- dat[c("institutionalresources01_fscores", "institutionalresources03_fscores", "institutionalresources05_fscores", "institutionalresources07_fscores")]
dat$institutionalresources_fscores_average <- rowMeans(institutionalresources_fscores_average, na.rm=TRUE)

socialcohesion_fscores_average <- dat[c("socialcohesion01_fscores", "socialcohesion03_fscores", "socialcohesion05_fscores", "socialcohesion07_fscores")]
dat$socialcohesion_fscores_average <- rowMeans(socialcohesion_fscores_average, na.rm=TRUE)

ec_fscores_average <- dat[c("cm01ec_lat", "cm03ec_lat", "cm05ec_lat", "cm07ec_lat")]
dat$ec_fscores_average <- rowMeans(ec_fscores_average, na.rm=TRUE)

nebeh_fscores_average <- dat[c("cm01nebeh_lat", "cm03nebeh_lat", "cm05nebeh_lat", "cm07nebeh_lat")]
dat$nebeh_fscores_average <- rowMeans(nebeh_fscores_average, na.rm=TRUE)

sur_fscores_average <- dat[c("cm03sur_lat", "cm05sur_lat", "cm07sur_lat")]
dat$sur_fscores_average <- rowMeans(sur_fscores_average, na.rm=TRUE)

aff_fscores_average <- dat[c("cm01aff_lat", "cm03aff_lat", "cm05aff_lat", "cm07aff_lat")]
dat$aff_fscores_average <- rowMeans(aff_fscores_average, na.rm=TRUE)

# Institutional resources
cor.test(dat$institutionalresources01_fscores, dat$cm01ec_lat, use = "complete.obs")
cor.test(dat$institutionalresources03_fscores, dat$cm03ec_lat, use = "complete.obs")
cor.test(dat$institutionalresources05_fscores, dat$cm05ec_lat, use = "complete.obs")
cor.test(dat$institutionalresources07_fscores, dat$cm07ec_lat, use = "complete.obs")
cor.test(dat$institutionalresources_fscores_average, dat$ec_fscores_average, use = "complete.obs")

cor.test(dat$institutionalresources01_fscores, dat$cm01nebeh_lat, use = "complete.obs")
cor.test(dat$institutionalresources03_fscores, dat$cm03nebeh_lat, use = "complete.obs")
cor.test(dat$institutionalresources05_fscores, dat$cm05nebeh_lat, use = "complete.obs")
cor.test(dat$institutionalresources07_fscores, dat$cm07nebeh_lat, use = "complete.obs")
cor.test(dat$institutionalresources_fscores_average, dat$nebeh_fscores_average, use = "complete.obs")

cor.test(dat$institutionalresources03_fscores, dat$cm03sur_lat, use = "complete.obs")
cor.test(dat$institutionalresources05_fscores, dat$cm05sur_lat, use = "complete.obs")
cor.test(dat$institutionalresources07_fscores, dat$cm07sur_lat, use = "complete.obs")
cor.test(dat$institutionalresources_fscores_average, dat$sur_fscores_average, use = "complete.obs")

cor.test(dat$institutionalresources01_fscores, dat$cm01aff_lat, use = "complete.obs")
cor.test(dat$institutionalresources03_fscores, dat$cm03aff_lat, use = "complete.obs")
cor.test(dat$institutionalresources05_fscores, dat$cm05aff_lat, use = "complete.obs")
cor.test(dat$institutionalresources07_fscores, dat$cm07aff_lat, use = "complete.obs")
cor.test(dat$institutionalresources_fscores_average, dat$aff_fscores_average, use = "complete.obs")

# Social cohesion
cor.test(dat$socialcohesion01_fscores, dat$cm01ec_lat, use = "complete.obs")
cor.test(dat$socialcohesion03_fscores, dat$cm03ec_lat, use = "complete.obs")
cor.test(dat$socialcohesion05_fscores, dat$cm05ec_lat, use = "complete.obs")
cor.test(dat$socialcohesion07_fscores, dat$cm07ec_lat, use = "complete.obs")
cor.test(dat$socialcohesion_fscores_average, dat$ec_fscores_average, use = "complete.obs")

cor.test(dat$socialcohesion01_fscores, dat$cm01nebeh_lat, use = "complete.obs")
cor.test(dat$socialcohesion03_fscores, dat$cm03nebeh_lat, use = "complete.obs")
cor.test(dat$socialcohesion05_fscores, dat$cm05nebeh_lat, use = "complete.obs")
cor.test(dat$socialcohesion07_fscores, dat$cm07nebeh_lat, use = "complete.obs")
cor.test(dat$socialcohesion_fscores_average, dat$nebeh_fscores_average, use = "complete.obs")

cor.test(dat$socialcohesion03_fscores, dat$cm03sur_lat, use = "complete.obs")
cor.test(dat$socialcohesion05_fscores, dat$cm05sur_lat, use = "complete.obs")
cor.test(dat$socialcohesion07_fscores, dat$cm07sur_lat, use = "complete.obs")
cor.test(dat$socialcohesion_fscores_average, dat$sur_fscores_average, use = "complete.obs")

cor.test(dat$socialcohesion01_fscores, dat$cm01aff_lat, use = "complete.obs")
cor.test(dat$socialcohesion03_fscores, dat$cm03aff_lat, use = "complete.obs")
cor.test(dat$socialcohesion05_fscores, dat$cm05aff_lat, use = "complete.obs")
cor.test(dat$socialcohesion07_fscores, dat$cm07aff_lat, use = "complete.obs")
cor.test(dat$socialcohesion_fscores_average, dat$aff_fscores_average, use = "complete.obs")

##### RESEARCH QUESTION 5: CO-DEVELOPMENT #####################################################################

##### Bivariate Latent Growth Curve Models ====================================================================

# Effortful Control and Institutional Resources

ec_institutionalresources_bivariate <- '
            # Define factors
            cm01ec_lat_biv =~ 1*ec01_cmpar1 + lambda2*ec01_cmpar2 + lambda3*ec01_cmpar3 + lambda4*ec01_cmpar4
            cm03ec_lat_biv =~ 1*ec03_cmpar1 + lambda2*ec03_cmpar2 + lambda3*ec03_cmpar3 + lambda4*ec03_cmpar4
            cm05ec_lat_biv =~ 1*ec05_cmpar1 + lambda2*ec05_cmpar2 + lambda3*ec05_cmpar3 + lambda4*ec05_cmpar4
            cm07ec_lat_biv =~ 1*ec07_cmpar1 + lambda2*ec07_cmpar2 + lambda3*ec07_cmpar3 + lambda4*ec07_cmpar4
            
            # Intercepts
            ec01_cmpar1 ~ i1*1
            ec01_cmpar2 ~ i2*1
            ec01_cmpar3 ~ 1
            ec01_cmpar4 ~ i4*1
            
            ec03_cmpar1 ~ i1*1
            ec03_cmpar2 ~ i2*1
            ec03_cmpar3 ~ 1
            ec03_cmpar4 ~ i4*1
            
            ec05_cmpar1 ~ i1*1
            ec05_cmpar2 ~ i2*1
            ec05_cmpar3 ~ 1
            ec05_cmpar4 ~ i4*1
            
            ec07_cmpar1 ~ i1*1
            ec07_cmpar2 ~ i2*1
            ec07_cmpar3 ~ 1
            ec07_cmpar4 ~ i4*1
            
            # Unique variances and covariances
            ec01_cmpar1 ~~ ec01_cmpar1
            ec01_cmpar2 ~~ ec01_cmpar2
            ec01_cmpar3 ~~ ec01_cmpar3
            ec01_cmpar4 ~~ ec01_cmpar4
            
            ec03_cmpar1 ~~ ec03_cmpar1
            ec03_cmpar2 ~~ ec03_cmpar2
            ec03_cmpar3 ~~ ec03_cmpar3
            ec03_cmpar4 ~~ ec03_cmpar4
            
            ec05_cmpar1 ~~ ec05_cmpar1
            ec05_cmpar2 ~~ ec05_cmpar2
            ec05_cmpar3 ~~ ec05_cmpar3
            ec05_cmpar4 ~~ ec05_cmpar4
            
            ec07_cmpar1 ~~ ec07_cmpar1
            ec07_cmpar2 ~~ ec07_cmpar2
            ec07_cmpar3 ~~ ec07_cmpar3
            ec07_cmpar4 ~~ ec07_cmpar4
            
            ec01_cmpar1 ~~ ec03_cmpar1
            ec01_cmpar2 ~~ ec03_cmpar2
            ec01_cmpar3 ~~ ec03_cmpar3
            ec01_cmpar4 ~~ ec03_cmpar4
            
            ec01_cmpar1 ~~ ec05_cmpar1
            ec01_cmpar2 ~~ ec05_cmpar2
            ec01_cmpar3 ~~ ec05_cmpar3
            ec01_cmpar4 ~~ ec05_cmpar4
            
            ec01_cmpar1 ~~ ec07_cmpar1
            ec01_cmpar2 ~~ ec07_cmpar2
            ec01_cmpar3 ~~ ec07_cmpar3
            ec01_cmpar4 ~~ ec07_cmpar4
            
            ec03_cmpar1 ~~ ec05_cmpar1
            ec03_cmpar2 ~~ ec05_cmpar2
            ec03_cmpar3 ~~ ec05_cmpar3
            ec03_cmpar4 ~~ ec05_cmpar4
            
            ec03_cmpar1 ~~ ec07_cmpar1
            ec03_cmpar2 ~~ ec07_cmpar2
            ec03_cmpar3 ~~ ec07_cmpar3
            ec03_cmpar4 ~~ ec07_cmpar4
            
            ec05_cmpar1 ~~ ec07_cmpar1
            ec05_cmpar2 ~~ ec07_cmpar2
            ec05_cmpar3 ~~ ec07_cmpar3
            ec05_cmpar4 ~~ ec07_cmpar4
            
            # Latent variable means
            cm01ec_lat_biv ~ 0*1
            cm03ec_lat_biv ~ 0*1
            cm05ec_lat_biv ~ 0*1
            cm07ec_lat_biv ~ 0*1
            
            # Latent variable variances and covariances
            cm01ec_lat_biv ~~ cm01ec_lat_biv
            cm03ec_lat_biv ~~ cm03ec_lat_biv
            cm05ec_lat_biv ~~ cm05ec_lat_biv
            cm07ec_lat_biv ~~ cm07ec_lat_biv
            
            # Level factor loadings
            ec_level_biv =~ 1*cm01ec_lat_biv + 1*cm03ec_lat_biv + 1*cm05ec_lat_biv + 1*cm07ec_lat_biv
            
            # Slope factor loadings
            ec_slope_biv =~ 0*cm01ec_lat_biv + 2*cm03ec_lat_biv + 4*cm05ec_lat_biv + 6*cm07ec_lat_biv
            
            # Means
            ec_level_biv ~ 0*1
            ec_slope_biv ~ 1
            
            # Variances
            ec_level_biv ~~ ec_level_biv
            ec_level_biv ~~ ec_slope_biv
            ec_slope_biv ~~ ec_slope_biv
            
            ## Define factors
            resources01_lat =~ 1*neighborhood_quality_w1 + lambdaB*criminal_events_w1 + lambdaC*parents_actions_w1 + lambdaD*interviewer_ratings_w1
            resources03_lat =~ 1*neighborhood_quality_w3 + lambdaB*criminal_events_w3 + lambdaC*parents_actions_w3 + lambdaD*interviewer_ratings_w3
            resources05_lat =~ 1*neighborhood_quality_w5 + lambdaB*criminal_events_w5 + lambdaC*parents_actions_w5 + lambdaD*interviewer_ratings_w5
            resources07_lat =~ 1*neighborhood_quality_w7 + lambdaB*criminal_events_w7 + lambdaD*interviewer_ratings_w7
                                  
            # Intercepts
            neighborhood_quality_w1 ~ 1
            criminal_events_w1 ~ j2*1
            parents_actions_w1 ~ 1
            interviewer_ratings_w1 ~ j4*1
            
            neighborhood_quality_w3 ~ 1
            criminal_events_w3 ~ j2*1
            parents_actions_w3 ~ 1
            interviewer_ratings_w3 ~ j4*1
                                  
            neighborhood_quality_w5 ~ 1
            criminal_events_w5 ~ j2*1
            parents_actions_w5 ~ 1
            interviewer_ratings_w5 ~ j4*1
                                  
            neighborhood_quality_w7 ~ 1
            criminal_events_w7 ~ j2*1
            interviewer_ratings_w7 ~ j4*1
                                  
            # Unique variances and covariances
            neighborhood_quality_w1 ~~ neighborhood_quality_w1
            criminal_events_w1 ~~ criminal_events_w1
            parents_actions_w1 ~~ parents_actions_w1
            interviewer_ratings_w1 ~~ interviewer_ratings_w1
                                  
            neighborhood_quality_w3 ~~ neighborhood_quality_w3
            criminal_events_w3 ~~ criminal_events_w3
            parents_actions_w3 ~~ parents_actions_w3
            interviewer_ratings_w3 ~~ interviewer_ratings_w3
                                  
            neighborhood_quality_w5 ~~ neighborhood_quality_w5
            criminal_events_w5 ~~ criminal_events_w5
            parents_actions_w5 ~~ parents_actions_w5
            interviewer_ratings_w5 ~~ interviewer_ratings_w5
                                  
            neighborhood_quality_w7 ~~ neighborhood_quality_w7
            criminal_events_w7 ~~ criminal_events_w7
            interviewer_ratings_w7 ~~ interviewer_ratings_w7
                                  
            neighborhood_quality_w1 ~~ neighborhood_quality_w3
            criminal_events_w1 ~~ criminal_events_w3
            parents_actions_w1 ~~ parents_actions_w3
            interviewer_ratings_w1 ~~ interviewer_ratings_w3
                      
            neighborhood_quality_w1 ~~ neighborhood_quality_w5
            criminal_events_w1 ~~ criminal_events_w5
            parents_actions_w1 ~~ parents_actions_w5
            interviewer_ratings_w1 ~~ interviewer_ratings_w5
                                  
            neighborhood_quality_w1 ~~ neighborhood_quality_w7
            criminal_events_w1 ~~ criminal_events_w7
            interviewer_ratings_w1 ~~ interviewer_ratings_w7
            
            neighborhood_quality_w3 ~~ neighborhood_quality_w5
            criminal_events_w3 ~~ criminal_events_w5
            parents_actions_w3 ~~ parents_actions_w5
            interviewer_ratings_w3 ~~ interviewer_ratings_w5
            
            neighborhood_quality_w3 ~~ neighborhood_quality_w7
            criminal_events_w3 ~~ criminal_events_w7
            interviewer_ratings_w3 ~~ interviewer_ratings_w7
            
            neighborhood_quality_w5 ~~ neighborhood_quality_w7
            criminal_events_w5 ~~ criminal_events_w7
            interviewer_ratings_w5 ~~ interviewer_ratings_w7
                                  
            # Latent variable means
            resources01_lat ~ 0*1
            resources03_lat ~ 0*1
            resources05_lat ~ 0*1
            resources07_lat ~ 0*1
                                  
            # Latent variable variances
            resources01_lat ~~ resources01_lat
            resources03_lat ~~ resources03_lat
            resources05_lat ~~ resources05_lat
            resources07_lat ~~ resources07_lat
                                  
            # Level factor loadings
            resources_level =~ 1*resources01_lat + 1*resources03_lat + 1*resources05_lat + 1*resources07_lat
            
            # Slope factor loadings
            resources_slope =~ 0*resources01_lat + 2*resources03_lat + 4*resources05_lat + 6*resources07_lat
            
            # Means
            resources_level ~ 0*1
            resources_slope ~ 1
                                  
            # Variances
            resources_level ~~ resources_level
            resources_level ~~ resources_slope
            resources_slope ~~ resources_slope
            
            # Bivariate
            resources_level ~~ ec_level_biv
            resources_slope ~~ ec_slope_biv
            resources_level ~~ ec_slope_biv
            ec_level_biv ~~ resources_slope'
            
fit_ec_institutionalresources_bivariate <- sem(ec_institutionalresources_bivariate, data=dat, missing = "ml")
summary(fit_ec_institutionalresources_bivariate, fit.measures=T, standardized = TRUE)

# Effortful Control and Social Cohesion

ec_socialcohesion_bivariate <- '
            # Define factors
            cm01ec_lat_biv =~ 1*ec01_cmpar1 + lambda2*ec01_cmpar2 + lambda3*ec01_cmpar3 + lambda4*ec01_cmpar4
            cm03ec_lat_biv =~ 1*ec03_cmpar1 + lambda2*ec03_cmpar2 + lambda3*ec03_cmpar3 + lambda4*ec03_cmpar4
            cm05ec_lat_biv =~ 1*ec05_cmpar1 + lambda2*ec05_cmpar2 + lambda3*ec05_cmpar3 + lambda4*ec05_cmpar4
            cm07ec_lat_biv =~ 1*ec07_cmpar1 + lambda2*ec07_cmpar2 + lambda3*ec07_cmpar3 + lambda4*ec07_cmpar4
            
            # Intercepts
            ec01_cmpar1 ~ i1*1
            ec01_cmpar2 ~ i2*1
            ec01_cmpar3 ~ 1
            ec01_cmpar4 ~ i4*1
            
            ec03_cmpar1 ~ i1*1
            ec03_cmpar2 ~ i2*1
            ec03_cmpar3 ~ 1
            ec03_cmpar4 ~ i4*1
            
            ec05_cmpar1 ~ i1*1
            ec05_cmpar2 ~ i2*1
            ec05_cmpar3 ~ 1
            ec05_cmpar4 ~ i4*1
            
            ec07_cmpar1 ~ i1*1
            ec07_cmpar2 ~ i2*1
            ec07_cmpar3 ~ 1
            ec07_cmpar4 ~ i4*1
            
            # Unique variances and covariances
            ec01_cmpar1 ~~ ec01_cmpar1
            ec01_cmpar2 ~~ ec01_cmpar2
            ec01_cmpar3 ~~ ec01_cmpar3
            ec01_cmpar4 ~~ ec01_cmpar4
            
            ec03_cmpar1 ~~ ec03_cmpar1
            ec03_cmpar2 ~~ ec03_cmpar2
            ec03_cmpar3 ~~ ec03_cmpar3
            ec03_cmpar4 ~~ ec03_cmpar4
            
            ec05_cmpar1 ~~ ec05_cmpar1
            ec05_cmpar2 ~~ ec05_cmpar2
            ec05_cmpar3 ~~ ec05_cmpar3
            ec05_cmpar4 ~~ ec05_cmpar4
            
            ec07_cmpar1 ~~ ec07_cmpar1
            ec07_cmpar2 ~~ ec07_cmpar2
            ec07_cmpar3 ~~ ec07_cmpar3
            ec07_cmpar4 ~~ ec07_cmpar4
            
            ec01_cmpar1 ~~ ec03_cmpar1
            ec01_cmpar2 ~~ ec03_cmpar2
            ec01_cmpar3 ~~ ec03_cmpar3
            ec01_cmpar4 ~~ ec03_cmpar4
            
            ec01_cmpar1 ~~ ec05_cmpar1
            ec01_cmpar2 ~~ ec05_cmpar2
            ec01_cmpar3 ~~ ec05_cmpar3
            ec01_cmpar4 ~~ ec05_cmpar4
            
            ec01_cmpar1 ~~ ec07_cmpar1
            ec01_cmpar2 ~~ ec07_cmpar2
            ec01_cmpar3 ~~ ec07_cmpar3
            ec01_cmpar4 ~~ ec07_cmpar4
            
            ec03_cmpar1 ~~ ec05_cmpar1
            ec03_cmpar2 ~~ ec05_cmpar2
            ec03_cmpar3 ~~ ec05_cmpar3
            ec03_cmpar4 ~~ ec05_cmpar4
            
            ec03_cmpar1 ~~ ec07_cmpar1
            ec03_cmpar2 ~~ ec07_cmpar2
            ec03_cmpar3 ~~ ec07_cmpar3
            ec03_cmpar4 ~~ ec07_cmpar4
            
            ec05_cmpar1 ~~ ec07_cmpar1
            ec05_cmpar2 ~~ ec07_cmpar2
            ec05_cmpar3 ~~ ec07_cmpar3
            ec05_cmpar4 ~~ ec07_cmpar4
            
            # Latent variable means
            cm01ec_lat_biv ~ 0*1
            cm03ec_lat_biv ~ 0*1
            cm05ec_lat_biv ~ 0*1
            cm07ec_lat_biv ~ 0*1
            
            # Latent variable variances and covariances
            cm01ec_lat_biv ~~ cm01ec_lat_biv
            cm03ec_lat_biv ~~ cm03ec_lat_biv
            cm05ec_lat_biv ~~ cm05ec_lat_biv
            cm07ec_lat_biv ~~ cm07ec_lat_biv
            
            # Level factor loadings
            ec_level_biv =~ 1*cm01ec_lat_biv + 1*cm03ec_lat_biv + 1*cm05ec_lat_biv + 1*cm07ec_lat_biv
            
            # Slope factor loadings
            ec_slope_biv =~ 0*cm01ec_lat_biv + 2*cm03ec_lat_biv + 4*cm05ec_lat_biv + 6*cm07ec_lat_biv
            
            # Means
            ec_level_biv ~ 0*1
            ec_slope_biv ~ 1
            
            # Variances
            ec_level_biv ~~ ec_level_biv
            ec_level_biv ~~ ec_slope_biv
            ec_slope_biv ~~ ec_slope_biv
            
            ## Define factors
            social01_lat =~ 1*collective_efficacy_w1 + lambdaB*neighborhood_cohesion_w1 + lambdaC*reciprocated_exchange_w1 + lambdaD*proximity_family_w1 + lambdaE*good_neighbors_w1
            social03_lat =~ 1*collective_efficacy_w3 + lambdaB*neighborhood_cohesion_w3 + lambdaC*reciprocated_exchange_w3 + lambdaD*proximity_family_w3 + lambdaE*good_neighbors_w3
            social05_lat =~ 1*collective_efficacy_w5 + lambdaB*neighborhood_cohesion_w5 + lambdaC*reciprocated_exchange_w5 + lambdaD*proximity_family_w5 + lambdaE*good_neighbors_w5
            social07_lat =~ 1*collective_efficacy_w7 + lambdaE*good_neighbors_w7
                      
            # Intercepts
            collective_efficacy_w1 ~ j1*1
            neighborhood_cohesion_w1 ~ j2*1
            reciprocated_exchange_w1 ~ j3*1
            proximity_family_w1 ~ j4*1
            good_neighbors_w1 ~ 1
                      
            collective_efficacy_w3 ~ j1*1
            neighborhood_cohesion_w3 ~ j2*1
            reciprocated_exchange_w3 ~ j3*1
            proximity_family_w3 ~ j4*1
            good_neighbors_w3 ~ 1
                      
            collective_efficacy_w5 ~ j1*1
            neighborhood_cohesion_w5 ~ j2*1
            reciprocated_exchange_w5 ~ j3*1
            proximity_family_w5 ~ j4*1
            good_neighbors_w5 ~ 1
                      
            collective_efficacy_w7 ~ j1*1
            good_neighbors_w7 ~ 1
                      
            # Unique variances and covariances
            collective_efficacy_w1 ~~ collective_efficacy_w1
            neighborhood_cohesion_w1 ~~ neighborhood_cohesion_w1
            reciprocated_exchange_w1 ~~ reciprocated_exchange_w1
            proximity_family_w1 ~~ proximity_family_w1
            good_neighbors_w1 ~~ good_neighbors_w1
                      
            collective_efficacy_w3 ~~ collective_efficacy_w3
            neighborhood_cohesion_w3 ~~ neighborhood_cohesion_w3
            reciprocated_exchange_w3 ~~ reciprocated_exchange_w3
            proximity_family_w3 ~~ proximity_family_w3
            good_neighbors_w3 ~~ good_neighbors_w3
                      
            collective_efficacy_w5 ~~ collective_efficacy_w5
            neighborhood_cohesion_w5 ~~ neighborhood_cohesion_w5
            reciprocated_exchange_w5 ~~ reciprocated_exchange_w5
            proximity_family_w5 ~~ proximity_family_w5
            good_neighbors_w5 ~~ good_neighbors_w5
                      
            collective_efficacy_w7 ~~ collective_efficacy_w7
            good_neighbors_w7 ~~ good_neighbors_w7
                      
            collective_efficacy_w1 ~~ collective_efficacy_w3
            neighborhood_cohesion_w1 ~~ neighborhood_cohesion_w3
            reciprocated_exchange_w1 ~~ reciprocated_exchange_w3
            proximity_family_w1 ~~ proximity_family_w3
            good_neighbors_w1 ~~ good_neighbors_w3
                      
            collective_efficacy_w1 ~~ collective_efficacy_w5
            neighborhood_cohesion_w1 ~~ neighborhood_cohesion_w5
            reciprocated_exchange_w1 ~~ reciprocated_exchange_w5
            proximity_family_w1 ~~ proximity_family_w5
            good_neighbors_w1 ~~ good_neighbors_w5
                      
            collective_efficacy_w1 ~~ collective_efficacy_w7
            good_neighbors_w1 ~~ good_neighbors_w7
                      
            collective_efficacy_w3 ~~ collective_efficacy_w5
            neighborhood_cohesion_w3 ~~ neighborhood_cohesion_w5
            reciprocated_exchange_w3 ~~ reciprocated_exchange_w5
            proximity_family_w3 ~~ proximity_family_w5
            good_neighbors_w3 ~~ good_neighbors_w5
                      
            collective_efficacy_w3 ~~ collective_efficacy_w7
            good_neighbors_w3 ~~ good_neighbors_w7
                      
            collective_efficacy_w5 ~~ collective_efficacy_w7
            good_neighbors_w5 ~~ good_neighbors_w7
                      
            # Latent variable means
            social01_lat ~ 0*1
            social03_lat ~ 0*1
            social05_lat ~ 0*1
            social07_lat ~ 0*1
                      
            # Latent variable variances and covariances
            social01_lat ~~ social01_lat
            social03_lat ~~ social03_lat
            social05_lat ~~ social05_lat
            social07_lat ~~ social07_lat

            # Level factor loadings
            social_level =~ 1*social01_lat + 1*social03_lat + 1*social05_lat + 1*social07_lat

            # Slope factor loadings
            social_slope =~ 0*social01_lat + 2*social03_lat + 4*social05_lat + 6*social07_lat

            # Means
            social_level ~ 0*1
            social_slope ~ 1
                      
            # Variances
            social_level ~~ social_level
            social_level ~~ social_slope
            social_slope ~~ social_slope
            
            # Bivariate
            social_level ~~ ec_level_biv
            social_slope ~~ ec_slope_biv
            social_level ~~ ec_slope_biv
            ec_level_biv ~~ social_slope'

fit_ec_socialcohesion_bivariate <- sem(ec_socialcohesion_bivariate, data=dat, missing = "ml")
summary(fit_ec_socialcohesion_bivariate, fit.measures=T, standardized = TRUE)

# Activation Control and Institutional Resources

act_institutionalresources_bivariate <- '
            # Define factors
            cm01act_lat_biv =~ 1*act01_cmpar1 + lambda2*act01_cmpar2 + lambda3*act01_cmpar3
            cm03act_lat_biv =~ 1*act03_cmpar1 + lambda2*act03_cmpar2 + lambda3*act03_cmpar3
            cm05act_lat_biv =~ 1*act05_cmpar1 + lambda2*act05_cmpar2 + lambda3*act05_cmpar3
            cm07act_lat_biv =~ 1*act07_cmpar1 + lambda2*act07_cmpar2 + lambda3*act07_cmpar3
            
            # Intercepts
            act01_cmpar1 ~ i1*1
            act01_cmpar2 ~ 1
            act01_cmpar3 ~ i3*1
            
            act03_cmpar1 ~ i1*1
            act03_cmpar2 ~ 1
            act03_cmpar3 ~ i3*1
            
            act05_cmpar1 ~ i1*1
            act05_cmpar2 ~ 1
            act05_cmpar3 ~ i3*1

            act07_cmpar1 ~ i1*1
            act07_cmpar2 ~ 1
            act07_cmpar3 ~ i3*1

            # Unique variances and covariances
            act01_cmpar1 ~~ act01_cmpar1
            act01_cmpar2 ~~ act01_cmpar2
            act01_cmpar3 ~~ act01_cmpar3

            act03_cmpar1 ~~ act03_cmpar1
            act03_cmpar2 ~~ act03_cmpar2
            act03_cmpar3 ~~ act03_cmpar3

            act05_cmpar1 ~~ act05_cmpar1
            act05_cmpar2 ~~ act05_cmpar2
            act05_cmpar3 ~~ act05_cmpar3

            act07_cmpar1 ~~ act07_cmpar1
            act07_cmpar2 ~~ act07_cmpar2
            act07_cmpar3 ~~ act07_cmpar3

            act01_cmpar1 ~~ act03_cmpar1
            act01_cmpar2 ~~ act03_cmpar2
            act01_cmpar3 ~~ act03_cmpar3

            act01_cmpar1 ~~ act05_cmpar1
            act01_cmpar2 ~~ act05_cmpar2
            act01_cmpar3 ~~ act05_cmpar3

            act01_cmpar1 ~~ act07_cmpar1
            act01_cmpar2 ~~ act07_cmpar2
            act01_cmpar3 ~~ act07_cmpar3

            act03_cmpar1 ~~ act05_cmpar1
            act03_cmpar2 ~~ act05_cmpar2
            act03_cmpar3 ~~ act05_cmpar3

            act03_cmpar1 ~~ act07_cmpar1
            act03_cmpar2 ~~ act07_cmpar2
            act03_cmpar3 ~~ act07_cmpar3

            act05_cmpar1 ~~ act07_cmpar1
            act05_cmpar2 ~~ act07_cmpar2
            act05_cmpar3 ~~ act07_cmpar3

            # Latent variable means
            cm01act_lat_biv ~ 0*1
            cm03act_lat_biv ~ 0*1
            cm05act_lat_biv ~ 0*1
            cm07act_lat_biv ~ 0*1
            
            # Latent variable variances and covariances
            cm01act_lat_biv ~~ cm01act_lat_biv
            cm03act_lat_biv ~~ cm03act_lat_biv
            cm05act_lat_biv ~~ cm05act_lat_biv
            cm07act_lat_biv ~~ cm07act_lat_biv
            
            # Level factor loadings
            act_level_biv =~ 1*cm01act_lat_biv + 1*cm03act_lat_biv + 1*cm05act_lat_biv + 1*cm07act_lat_biv
            
            # Slope factor loadings
            act_slope_biv =~ 0*cm01act_lat_biv + 2*cm03act_lat_biv + 4*cm05act_lat_biv + 6*cm07act_lat_biv
            
            # Means
            act_level_biv ~ 0*1
            act_slope_biv ~ 1
            
            # Variances
            act_level_biv ~~ act_level_biv
            act_level_biv ~~ act_slope_biv
            act_slope_biv ~~ act_slope_biv
            
            ## Define factors
            resources01_lat =~ 1*neighborhood_quality_w1 + lambdaB*criminal_events_w1 + lambdaC*parents_actions_w1 + lambdaD*interviewer_ratings_w1
            resources03_lat =~ 1*neighborhood_quality_w3 + lambdaB*criminal_events_w3 + lambdaC*parents_actions_w3 + lambdaD*interviewer_ratings_w3
            resources05_lat =~ 1*neighborhood_quality_w5 + lambdaB*criminal_events_w5 + lambdaC*parents_actions_w5 + lambdaD*interviewer_ratings_w5
            resources07_lat =~ 1*neighborhood_quality_w7 + lambdaB*criminal_events_w7 + lambdaD*interviewer_ratings_w7
                                  
            # Intercepts
            neighborhood_quality_w1 ~ 1
            criminal_events_w1 ~ j2*1
            parents_actions_w1 ~ 1
            interviewer_ratings_w1 ~ j4*1
            
            neighborhood_quality_w3 ~ 1
            criminal_events_w3 ~ j2*1
            parents_actions_w3 ~ 1
            interviewer_ratings_w3 ~ j4*1
                                  
            neighborhood_quality_w5 ~ 1
            criminal_events_w5 ~ j2*1
            parents_actions_w5 ~ 1
            interviewer_ratings_w5 ~ j4*1
                                  
            neighborhood_quality_w7 ~ 1
            criminal_events_w7 ~ j2*1
            interviewer_ratings_w7 ~ j4*1
                                  
            # Unique variances and covariances
            neighborhood_quality_w1 ~~ neighborhood_quality_w1
            criminal_events_w1 ~~ criminal_events_w1
            parents_actions_w1 ~~ parents_actions_w1
            interviewer_ratings_w1 ~~ interviewer_ratings_w1
                                  
            neighborhood_quality_w3 ~~ neighborhood_quality_w3
            criminal_events_w3 ~~ criminal_events_w3
            parents_actions_w3 ~~ parents_actions_w3
            interviewer_ratings_w3 ~~ interviewer_ratings_w3
                                  
            neighborhood_quality_w5 ~~ neighborhood_quality_w5
            criminal_events_w5 ~~ criminal_events_w5
            parents_actions_w5 ~~ parents_actions_w5
            interviewer_ratings_w5 ~~ interviewer_ratings_w5
                                  
            neighborhood_quality_w7 ~~ neighborhood_quality_w7
            criminal_events_w7 ~~ criminal_events_w7
            interviewer_ratings_w7 ~~ interviewer_ratings_w7
                                  
            neighborhood_quality_w1 ~~ neighborhood_quality_w3
            criminal_events_w1 ~~ criminal_events_w3
            parents_actions_w1 ~~ parents_actions_w3
            interviewer_ratings_w1 ~~ interviewer_ratings_w3
                      
            neighborhood_quality_w1 ~~ neighborhood_quality_w5
            criminal_events_w1 ~~ criminal_events_w5
            parents_actions_w1 ~~ parents_actions_w5
            interviewer_ratings_w1 ~~ interviewer_ratings_w5
                                  
            neighborhood_quality_w1 ~~ neighborhood_quality_w7
            criminal_events_w1 ~~ criminal_events_w7
            interviewer_ratings_w1 ~~ interviewer_ratings_w7
            
            neighborhood_quality_w3 ~~ neighborhood_quality_w5
            criminal_events_w3 ~~ criminal_events_w5
            parents_actions_w3 ~~ parents_actions_w5
            interviewer_ratings_w3 ~~ interviewer_ratings_w5
            
            neighborhood_quality_w3 ~~ neighborhood_quality_w7
            criminal_events_w3 ~~ criminal_events_w7
            interviewer_ratings_w3 ~~ interviewer_ratings_w7
            
            neighborhood_quality_w5 ~~ neighborhood_quality_w7
            criminal_events_w5 ~~ criminal_events_w7
            interviewer_ratings_w5 ~~ interviewer_ratings_w7
                                  
            # Latent variable means
            resources01_lat ~ 0*1
            resources03_lat ~ 0*1
            resources05_lat ~ 0*1
            resources07_lat ~ 0*1
                                  
            # Latent variable variances
            resources01_lat ~~ resources01_lat
            resources03_lat ~~ resources03_lat
            resources05_lat ~~ resources05_lat
            resources07_lat ~~ resources07_lat
                                  
            # Level factor loadings
            resources_level =~ 1*resources01_lat + 1*resources03_lat + 1*resources05_lat + 1*resources07_lat
            
            # Slope factor loadings
            resources_slope =~ 0*resources01_lat + 2*resources03_lat + 4*resources05_lat + 6*resources07_lat
            
            # Means
            resources_level ~ 0*1
            resources_slope ~ 1
                                  
            # Variances
            resources_level ~~ resources_level
            resources_level ~~ resources_slope
            resources_slope ~~ resources_slope
            
            # Bivariate
            resources_level ~~ act_level_biv
            resources_slope ~~ act_slope_biv
            resources_level ~~ act_slope_biv
            act_level_biv ~~ resources_slope'

fit_act_institutionalresources_bivariate <- sem(act_institutionalresources_bivariate, data=dat, missing = "ml")
summary(fit_act_institutionalresources_bivariate, fit.measures=T, standardized = TRUE)

# Activation Control and Social Cohesion

act_socialcohesion_bivariate <- '
            # Define factors
            cm01act_lat_biv =~ 1*act01_cmpar1 + lambda2*act01_cmpar2 + lambda3*act01_cmpar3
            cm03act_lat_biv =~ 1*act03_cmpar1 + lambda2*act03_cmpar2 + lambda3*act03_cmpar3
            cm05act_lat_biv =~ 1*act05_cmpar1 + lambda2*act05_cmpar2 + lambda3*act05_cmpar3
            cm07act_lat_biv =~ 1*act07_cmpar1 + lambda2*act07_cmpar2 + lambda3*act07_cmpar3
            
            # Intercepts
            act01_cmpar1 ~ i1*1
            act01_cmpar2 ~ 1
            act01_cmpar3 ~ i3*1
            
            act03_cmpar1 ~ i1*1
            act03_cmpar2 ~ 1
            act03_cmpar3 ~ i3*1
            
            act05_cmpar1 ~ i1*1
            act05_cmpar2 ~ 1
            act05_cmpar3 ~ i3*1

            act07_cmpar1 ~ i1*1
            act07_cmpar2 ~ 1
            act07_cmpar3 ~ i3*1

            # Unique variances and covariances
            act01_cmpar1 ~~ act01_cmpar1
            act01_cmpar2 ~~ act01_cmpar2
            act01_cmpar3 ~~ act01_cmpar3

            act03_cmpar1 ~~ act03_cmpar1
            act03_cmpar2 ~~ act03_cmpar2
            act03_cmpar3 ~~ act03_cmpar3

            act05_cmpar1 ~~ act05_cmpar1
            act05_cmpar2 ~~ act05_cmpar2
            act05_cmpar3 ~~ act05_cmpar3

            act07_cmpar1 ~~ act07_cmpar1
            act07_cmpar2 ~~ act07_cmpar2
            act07_cmpar3 ~~ act07_cmpar3

            act01_cmpar1 ~~ act03_cmpar1
            act01_cmpar2 ~~ act03_cmpar2
            act01_cmpar3 ~~ act03_cmpar3

            act01_cmpar1 ~~ act05_cmpar1
            act01_cmpar2 ~~ act05_cmpar2
            act01_cmpar3 ~~ act05_cmpar3

            act01_cmpar1 ~~ act07_cmpar1
            act01_cmpar2 ~~ act07_cmpar2
            act01_cmpar3 ~~ act07_cmpar3

            act03_cmpar1 ~~ act05_cmpar1
            act03_cmpar2 ~~ act05_cmpar2
            act03_cmpar3 ~~ act05_cmpar3

            act03_cmpar1 ~~ act07_cmpar1
            act03_cmpar2 ~~ act07_cmpar2
            act03_cmpar3 ~~ act07_cmpar3

            act05_cmpar1 ~~ act07_cmpar1
            act05_cmpar2 ~~ act07_cmpar2
            act05_cmpar3 ~~ act07_cmpar3

            # Latent variable means
            cm01act_lat_biv ~ 0*1
            cm03act_lat_biv ~ 0*1
            cm05act_lat_biv ~ 0*1
            cm07act_lat_biv ~ 0*1
            
            # Latent variable variances and covariances
            cm01act_lat_biv ~~ cm01act_lat_biv
            cm03act_lat_biv ~~ cm03act_lat_biv
            cm05act_lat_biv ~~ cm05act_lat_biv
            cm07act_lat_biv ~~ cm07act_lat_biv
            
            # Level factor loadings
            act_level_biv =~ 1*cm01act_lat_biv + 1*cm03act_lat_biv + 1*cm05act_lat_biv + 1*cm07act_lat_biv
            
            # Slope factor loadings
            act_slope_biv =~ 0*cm01act_lat_biv + 2*cm03act_lat_biv + 4*cm05act_lat_biv + 6*cm07act_lat_biv
            
            # Means
            act_level_biv ~ 0*1
            act_slope_biv ~ 1
            
            # Variances
            act_level_biv ~~ act_level_biv
            act_level_biv ~~ act_slope_biv
            act_slope_biv ~~ act_slope_biv
            
            ## Define factors
            social01_lat =~ 1*collective_efficacy_w1 + lambdaB*neighborhood_cohesion_w1 + lambdaC*reciprocated_exchange_w1 + lambdaD*proximity_family_w1 + lambdaE*good_neighbors_w1
            social03_lat =~ 1*collective_efficacy_w3 + lambdaB*neighborhood_cohesion_w3 + lambdaC*reciprocated_exchange_w3 + lambdaD*proximity_family_w3 + lambdaE*good_neighbors_w3
            social05_lat =~ 1*collective_efficacy_w5 + lambdaB*neighborhood_cohesion_w5 + lambdaC*reciprocated_exchange_w5 + lambdaD*proximity_family_w5 + lambdaE*good_neighbors_w5
            social07_lat =~ 1*collective_efficacy_w7 + lambdaE*good_neighbors_w7
                      
            # Intercepts
            collective_efficacy_w1 ~ j1*1
            neighborhood_cohesion_w1 ~ j2*1
            reciprocated_exchange_w1 ~ j3*1
            proximity_family_w1 ~ j4*1
            good_neighbors_w1 ~ 1
                      
            collective_efficacy_w3 ~ j1*1
            neighborhood_cohesion_w3 ~ j2*1
            reciprocated_exchange_w3 ~ j3*1
            proximity_family_w3 ~ j4*1
            good_neighbors_w3 ~ 1
                      
            collective_efficacy_w5 ~ j1*1
            neighborhood_cohesion_w5 ~ j2*1
            reciprocated_exchange_w5 ~ j3*1
            proximity_family_w5 ~ j4*1
            good_neighbors_w5 ~ 1
                      
            collective_efficacy_w7 ~ j1*1
            good_neighbors_w7 ~ 1
                      
            # Unique variances and covariances
            collective_efficacy_w1 ~~ collective_efficacy_w1
            neighborhood_cohesion_w1 ~~ neighborhood_cohesion_w1
            reciprocated_exchange_w1 ~~ reciprocated_exchange_w1
            proximity_family_w1 ~~ proximity_family_w1
            good_neighbors_w1 ~~ good_neighbors_w1
                      
            collective_efficacy_w3 ~~ collective_efficacy_w3
            neighborhood_cohesion_w3 ~~ neighborhood_cohesion_w3
            reciprocated_exchange_w3 ~~ reciprocated_exchange_w3
            proximity_family_w3 ~~ proximity_family_w3
            good_neighbors_w3 ~~ good_neighbors_w3
                      
            collective_efficacy_w5 ~~ collective_efficacy_w5
            neighborhood_cohesion_w5 ~~ neighborhood_cohesion_w5
            reciprocated_exchange_w5 ~~ reciprocated_exchange_w5
            proximity_family_w5 ~~ proximity_family_w5
            good_neighbors_w5 ~~ good_neighbors_w5
                      
            collective_efficacy_w7 ~~ collective_efficacy_w7
            good_neighbors_w7 ~~ good_neighbors_w7
                      
            collective_efficacy_w1 ~~ collective_efficacy_w3
            neighborhood_cohesion_w1 ~~ neighborhood_cohesion_w3
            reciprocated_exchange_w1 ~~ reciprocated_exchange_w3
            proximity_family_w1 ~~ proximity_family_w3
            good_neighbors_w1 ~~ good_neighbors_w3
                      
            collective_efficacy_w1 ~~ collective_efficacy_w5
            neighborhood_cohesion_w1 ~~ neighborhood_cohesion_w5
            reciprocated_exchange_w1 ~~ reciprocated_exchange_w5
            proximity_family_w1 ~~ proximity_family_w5
            good_neighbors_w1 ~~ good_neighbors_w5
                      
            collective_efficacy_w1 ~~ collective_efficacy_w7
            good_neighbors_w1 ~~ good_neighbors_w7
                      
            collective_efficacy_w3 ~~ collective_efficacy_w5
            neighborhood_cohesion_w3 ~~ neighborhood_cohesion_w5
            reciprocated_exchange_w3 ~~ reciprocated_exchange_w5
            proximity_family_w3 ~~ proximity_family_w5
            good_neighbors_w3 ~~ good_neighbors_w5
                      
            collective_efficacy_w3 ~~ collective_efficacy_w7
            good_neighbors_w3 ~~ good_neighbors_w7
                      
            collective_efficacy_w5 ~~ collective_efficacy_w7
            good_neighbors_w5 ~~ good_neighbors_w7
                      
            # Latent variable means
            social01_lat ~ 0*1
            social03_lat ~ 0*1
            social05_lat ~ 0*1
            social07_lat ~ 0*1
                      
            # Latent variable variances and covariances
            social01_lat ~~ social01_lat
            social03_lat ~~ social03_lat
            social05_lat ~~ social05_lat
            social07_lat ~~ social07_lat

            # Level factor loadings
            social_level =~ 1*social01_lat + 1*social03_lat + 1*social05_lat + 1*social07_lat

            # Slope factor loadings
            social_slope =~ 0*social01_lat + 2*social03_lat + 4*social05_lat + 6*social07_lat

            # Means
            social_level ~ 0*1
            social_slope ~ 1
                      
            # Variances
            social_level ~~ social_level
            social_level ~~ social_slope
            social_slope ~~ social_slope
            
            # Bivariate
            social_level ~~ act_level_biv
            social_slope ~~ act_slope_biv
            social_level ~~ act_slope_biv
            act_level_biv ~~ social_slope'

fit_act_socialcohesion_bivariate <- sem(act_socialcohesion_bivariate, data=dat, missing = "ml")
summary(fit_act_socialcohesion_bivariate, fit.measures=T, standardized = TRUE)

# Attention and Institutional Resources

att_institutionalresources_bivariate <- '
            # Define factors
            cm01att_lat_biv =~ 1*att01_cmpar1 + lambda2*att01_cmpar2 + lambda3*att01_cmpar3
            cm03att_lat_biv =~ 1*att03_cmpar1 + lambda2*att03_cmpar2 + lambda3*att03_cmpar3
            cm05att_lat_biv =~ 1*att05_cmpar1 + lambda2*att05_cmpar2 + lambda3*att05_cmpar3
            cm07att_lat_biv =~ 1*att07_cmpar1 + lambda2*att07_cmpar2 + lambda3*att07_cmpar3
            
            # Intercepts
            att01_cmpar1 ~ i1*1
            att01_cmpar2 ~ i2*1
            att01_cmpar3 ~ 1
            
            att03_cmpar1 ~ i1*1
            att03_cmpar2 ~ i2*1
            att03_cmpar3 ~ 1
            
            att05_cmpar1 ~ i1*1
            att05_cmpar2 ~ i2*1
            att05_cmpar3 ~ 1

            att07_cmpar1 ~ i1*1
            att07_cmpar2 ~ i2*1
            att07_cmpar3 ~ 1

            # Unique variances and covariances
            att01_cmpar1 ~~ att01_cmpar1
            att01_cmpar2 ~~ att01_cmpar2
            att01_cmpar3 ~~ att01_cmpar3

            att03_cmpar1 ~~ att03_cmpar1
            att03_cmpar2 ~~ att03_cmpar2
            att03_cmpar3 ~~ att03_cmpar3

            att05_cmpar1 ~~ att05_cmpar1
            att05_cmpar2 ~~ att05_cmpar2
            att05_cmpar3 ~~ att05_cmpar3

            att07_cmpar1 ~~ att07_cmpar1
            att07_cmpar2 ~~ att07_cmpar2
            att07_cmpar3 ~~ att07_cmpar3

            att01_cmpar1 ~~ att03_cmpar1
            att01_cmpar2 ~~ att03_cmpar2
            att01_cmpar3 ~~ att03_cmpar3

            att01_cmpar1 ~~ att05_cmpar1
            att01_cmpar2 ~~ att05_cmpar2
            att01_cmpar3 ~~ att05_cmpar3

            att01_cmpar1 ~~ att07_cmpar1
            att01_cmpar2 ~~ att07_cmpar2
            att01_cmpar3 ~~ att07_cmpar3

            att03_cmpar1 ~~ att05_cmpar1
            att03_cmpar2 ~~ att05_cmpar2
            att03_cmpar3 ~~ att05_cmpar3

            att03_cmpar1 ~~ att07_cmpar1
            att03_cmpar2 ~~ att07_cmpar2
            att03_cmpar3 ~~ att07_cmpar3

            att05_cmpar1 ~~ att07_cmpar1
            att05_cmpar2 ~~ att07_cmpar2
            att05_cmpar3 ~~ att07_cmpar3

            # Latent variable means
            cm01att_lat_biv ~ 0*1
            cm03att_lat_biv ~ 0*1
            cm05att_lat_biv ~ 0*1
            cm07att_lat_biv ~ 0*1
            
            # Latent variable variances and covariances
            cm01att_lat_biv ~~ cm01att_lat_biv
            cm03att_lat_biv ~~ cm03att_lat_biv
            cm05att_lat_biv ~~ cm05att_lat_biv
            cm07att_lat_biv ~~ cm07att_lat_biv
            
            # Level fattor loadings
            att_level_biv =~ 1*cm01att_lat_biv + 1*cm03att_lat_biv + 1*cm05att_lat_biv + 1*cm07att_lat_biv
            
            # Slope fattor loadings
            att_slope_biv =~ 0*cm01att_lat_biv + 2*cm03att_lat_biv + 4*cm05att_lat_biv + 6*cm07att_lat_biv
            
            # Means
            att_level_biv ~ 0*1
            att_slope_biv ~ 1
            
            # Variances
            att_level_biv ~~ att_level_biv
            att_level_biv ~~ att_slope_biv
            att_slope_biv ~~ att_slope_biv
            
            ## Define factors
            resources01_lat =~ 1*neighborhood_quality_w1 + lambdaB*criminal_events_w1 + lambdaC*parents_actions_w1 + lambdaD*interviewer_ratings_w1
            resources03_lat =~ 1*neighborhood_quality_w3 + lambdaB*criminal_events_w3 + lambdaC*parents_actions_w3 + lambdaD*interviewer_ratings_w3
            resources05_lat =~ 1*neighborhood_quality_w5 + lambdaB*criminal_events_w5 + lambdaC*parents_actions_w5 + lambdaD*interviewer_ratings_w5
            resources07_lat =~ 1*neighborhood_quality_w7 + lambdaB*criminal_events_w7 + lambdaD*interviewer_ratings_w7
                                  
            # Intercepts
            neighborhood_quality_w1 ~ 1
            criminal_events_w1 ~ j2*1
            parents_actions_w1 ~ 1
            interviewer_ratings_w1 ~ j4*1
            
            neighborhood_quality_w3 ~ 1
            criminal_events_w3 ~ j2*1
            parents_actions_w3 ~ 1
            interviewer_ratings_w3 ~ j4*1
                                  
            neighborhood_quality_w5 ~ 1
            criminal_events_w5 ~ j2*1
            parents_actions_w5 ~ 1
            interviewer_ratings_w5 ~ j4*1
                                  
            neighborhood_quality_w7 ~ 1
            criminal_events_w7 ~ j2*1
            interviewer_ratings_w7 ~ j4*1
                                  
            # Unique variances and covariances
            neighborhood_quality_w1 ~~ neighborhood_quality_w1
            criminal_events_w1 ~~ criminal_events_w1
            parents_actions_w1 ~~ parents_actions_w1
            interviewer_ratings_w1 ~~ interviewer_ratings_w1
                                  
            neighborhood_quality_w3 ~~ neighborhood_quality_w3
            criminal_events_w3 ~~ criminal_events_w3
            parents_actions_w3 ~~ parents_actions_w3
            interviewer_ratings_w3 ~~ interviewer_ratings_w3
                                  
            neighborhood_quality_w5 ~~ neighborhood_quality_w5
            criminal_events_w5 ~~ criminal_events_w5
            parents_actions_w5 ~~ parents_actions_w5
            interviewer_ratings_w5 ~~ interviewer_ratings_w5
                                  
            neighborhood_quality_w7 ~~ neighborhood_quality_w7
            criminal_events_w7 ~~ criminal_events_w7
            interviewer_ratings_w7 ~~ interviewer_ratings_w7
                                  
            neighborhood_quality_w1 ~~ neighborhood_quality_w3
            criminal_events_w1 ~~ criminal_events_w3
            parents_actions_w1 ~~ parents_actions_w3
            interviewer_ratings_w1 ~~ interviewer_ratings_w3
                      
            neighborhood_quality_w1 ~~ neighborhood_quality_w5
            criminal_events_w1 ~~ criminal_events_w5
            parents_actions_w1 ~~ parents_actions_w5
            interviewer_ratings_w1 ~~ interviewer_ratings_w5
                                  
            neighborhood_quality_w1 ~~ neighborhood_quality_w7
            criminal_events_w1 ~~ criminal_events_w7
            interviewer_ratings_w1 ~~ interviewer_ratings_w7
            
            neighborhood_quality_w3 ~~ neighborhood_quality_w5
            criminal_events_w3 ~~ criminal_events_w5
            parents_actions_w3 ~~ parents_actions_w5
            interviewer_ratings_w3 ~~ interviewer_ratings_w5
            
            neighborhood_quality_w3 ~~ neighborhood_quality_w7
            criminal_events_w3 ~~ criminal_events_w7
            interviewer_ratings_w3 ~~ interviewer_ratings_w7
            
            neighborhood_quality_w5 ~~ neighborhood_quality_w7
            criminal_events_w5 ~~ criminal_events_w7
            interviewer_ratings_w5 ~~ interviewer_ratings_w7
                                  
            # Latent variable means
            resources01_lat ~ 0*1
            resources03_lat ~ 0*1
            resources05_lat ~ 0*1
            resources07_lat ~ 0*1
                                  
            # Latent variable variances
            resources01_lat ~~ resources01_lat
            resources03_lat ~~ resources03_lat
            resources05_lat ~~ resources05_lat
            resources07_lat ~~ resources07_lat
                                  
            # Level factor loadings
            resources_level =~ 1*resources01_lat + 1*resources03_lat + 1*resources05_lat + 1*resources07_lat
            
            # Slope factor loadings
            resources_slope =~ 0*resources01_lat + 2*resources03_lat + 4*resources05_lat + 6*resources07_lat
            
            # Means
            resources_level ~ 0*1
            resources_slope ~ 1
                                  
            # Variances
            resources_level ~~ resources_level
            resources_level ~~ resources_slope
            resources_slope ~~ resources_slope
            
            # Bivariate
            resources_level ~~ att_level_biv
            resources_slope ~~ att_slope_biv
            resources_level ~~ att_slope_biv
            att_level_biv ~~ resources_slope'

fit_att_institutionalresources_bivariate <- sem(att_institutionalresources_bivariate, data=dat, missing = "ml")
summary(fit_att_institutionalresources_bivariate, fit.measures=T, standardized = TRUE)

# Attention and Social Cohesion

att_socialcohesion_bivariate <- '
            # Define factors
            cm01att_lat_biv =~ 1*att01_cmpar1 + lambda2*att01_cmpar2 + lambda3*att01_cmpar3
            cm03att_lat_biv =~ 1*att03_cmpar1 + lambda2*att03_cmpar2 + lambda3*att03_cmpar3
            cm05att_lat_biv =~ 1*att05_cmpar1 + lambda2*att05_cmpar2 + lambda3*att05_cmpar3
            cm07att_lat_biv =~ 1*att07_cmpar1 + lambda2*att07_cmpar2 + lambda3*att07_cmpar3
            
            # Intercepts
            att01_cmpar1 ~ i1*1
            att01_cmpar2 ~ i2*1
            att01_cmpar3 ~ 1
            
            att03_cmpar1 ~ i1*1
            att03_cmpar2 ~ i2*1
            att03_cmpar3 ~ 1
            
            att05_cmpar1 ~ i1*1
            att05_cmpar2 ~ i2*1
            att05_cmpar3 ~ 1

            att07_cmpar1 ~ i1*1
            att07_cmpar2 ~ i2*1
            att07_cmpar3 ~ 1

            # Unique variances and covariances
            att01_cmpar1 ~~ att01_cmpar1
            att01_cmpar2 ~~ att01_cmpar2
            att01_cmpar3 ~~ att01_cmpar3

            att03_cmpar1 ~~ att03_cmpar1
            att03_cmpar2 ~~ att03_cmpar2
            att03_cmpar3 ~~ att03_cmpar3

            att05_cmpar1 ~~ att05_cmpar1
            att05_cmpar2 ~~ att05_cmpar2
            att05_cmpar3 ~~ att05_cmpar3

            att07_cmpar1 ~~ att07_cmpar1
            att07_cmpar2 ~~ att07_cmpar2
            att07_cmpar3 ~~ att07_cmpar3

            att01_cmpar1 ~~ att03_cmpar1
            att01_cmpar2 ~~ att03_cmpar2
            att01_cmpar3 ~~ att03_cmpar3

            att01_cmpar1 ~~ att05_cmpar1
            att01_cmpar2 ~~ att05_cmpar2
            att01_cmpar3 ~~ att05_cmpar3

            att01_cmpar1 ~~ att07_cmpar1
            att01_cmpar2 ~~ att07_cmpar2
            att01_cmpar3 ~~ att07_cmpar3

            att03_cmpar1 ~~ att05_cmpar1
            att03_cmpar2 ~~ att05_cmpar2
            att03_cmpar3 ~~ att05_cmpar3

            att03_cmpar1 ~~ att07_cmpar1
            att03_cmpar2 ~~ att07_cmpar2
            att03_cmpar3 ~~ att07_cmpar3

            att05_cmpar1 ~~ att07_cmpar1
            att05_cmpar2 ~~ att07_cmpar2
            att05_cmpar3 ~~ att07_cmpar3

            # Latent variable means
            cm01att_lat_biv ~ 0*1
            cm03att_lat_biv ~ 0*1
            cm05att_lat_biv ~ 0*1
            cm07att_lat_biv ~ 0*1
            
            # Latent variable variances and covariances
            cm01att_lat_biv ~~ cm01att_lat_biv
            cm03att_lat_biv ~~ cm03att_lat_biv
            cm05att_lat_biv ~~ cm05att_lat_biv
            cm07att_lat_biv ~~ cm07att_lat_biv
            
            # Level fattor loadings
            att_level_biv =~ 1*cm01att_lat_biv + 1*cm03att_lat_biv + 1*cm05att_lat_biv + 1*cm07att_lat_biv
            
            # Slope fattor loadings
            att_slope_biv =~ 0*cm01att_lat_biv + 2*cm03att_lat_biv + 4*cm05att_lat_biv + 6*cm07att_lat_biv
            
            # Means
            att_level_biv ~ 0*1
            att_slope_biv ~ 1
            
            # Variances
            att_level_biv ~~ att_level_biv
            att_level_biv ~~ att_slope_biv
            att_slope_biv ~~ att_slope_biv
            
            ## Define factors
            social01_lat =~ 1*collective_efficacy_w1 + lambdaB*neighborhood_cohesion_w1 + lambdaC*reciprocated_exchange_w1 + lambdaD*proximity_family_w1 + lambdaE*good_neighbors_w1
            social03_lat =~ 1*collective_efficacy_w3 + lambdaB*neighborhood_cohesion_w3 + lambdaC*reciprocated_exchange_w3 + lambdaD*proximity_family_w3 + lambdaE*good_neighbors_w3
            social05_lat =~ 1*collective_efficacy_w5 + lambdaB*neighborhood_cohesion_w5 + lambdaC*reciprocated_exchange_w5 + lambdaD*proximity_family_w5 + lambdaE*good_neighbors_w5
            social07_lat =~ 1*collective_efficacy_w7 + lambdaE*good_neighbors_w7
                      
            # Intercepts
            collective_efficacy_w1 ~ j1*1
            neighborhood_cohesion_w1 ~ j2*1
            reciprocated_exchange_w1 ~ j3*1
            proximity_family_w1 ~ j4*1
            good_neighbors_w1 ~ 1
                      
            collective_efficacy_w3 ~ j1*1
            neighborhood_cohesion_w3 ~ j2*1
            reciprocated_exchange_w3 ~ j3*1
            proximity_family_w3 ~ j4*1
            good_neighbors_w3 ~ 1
                      
            collective_efficacy_w5 ~ j1*1
            neighborhood_cohesion_w5 ~ j2*1
            reciprocated_exchange_w5 ~ j3*1
            proximity_family_w5 ~ j4*1
            good_neighbors_w5 ~ 1
                      
            collective_efficacy_w7 ~ j1*1
            good_neighbors_w7 ~ 1
                      
            # Unique variances and covariances
            collective_efficacy_w1 ~~ collective_efficacy_w1
            neighborhood_cohesion_w1 ~~ neighborhood_cohesion_w1
            reciprocated_exchange_w1 ~~ reciprocated_exchange_w1
            proximity_family_w1 ~~ proximity_family_w1
            good_neighbors_w1 ~~ good_neighbors_w1
                      
            collective_efficacy_w3 ~~ collective_efficacy_w3
            neighborhood_cohesion_w3 ~~ neighborhood_cohesion_w3
            reciprocated_exchange_w3 ~~ reciprocated_exchange_w3
            proximity_family_w3 ~~ proximity_family_w3
            good_neighbors_w3 ~~ good_neighbors_w3
                      
            collective_efficacy_w5 ~~ collective_efficacy_w5
            neighborhood_cohesion_w5 ~~ neighborhood_cohesion_w5
            reciprocated_exchange_w5 ~~ reciprocated_exchange_w5
            proximity_family_w5 ~~ proximity_family_w5
            good_neighbors_w5 ~~ good_neighbors_w5
                      
            collective_efficacy_w7 ~~ collective_efficacy_w7
            good_neighbors_w7 ~~ good_neighbors_w7
                      
            collective_efficacy_w1 ~~ collective_efficacy_w3
            neighborhood_cohesion_w1 ~~ neighborhood_cohesion_w3
            reciprocated_exchange_w1 ~~ reciprocated_exchange_w3
            proximity_family_w1 ~~ proximity_family_w3
            good_neighbors_w1 ~~ good_neighbors_w3
                      
            collective_efficacy_w1 ~~ collective_efficacy_w5
            neighborhood_cohesion_w1 ~~ neighborhood_cohesion_w5
            reciprocated_exchange_w1 ~~ reciprocated_exchange_w5
            proximity_family_w1 ~~ proximity_family_w5
            good_neighbors_w1 ~~ good_neighbors_w5
                      
            collective_efficacy_w1 ~~ collective_efficacy_w7
            good_neighbors_w1 ~~ good_neighbors_w7
                      
            collective_efficacy_w3 ~~ collective_efficacy_w5
            neighborhood_cohesion_w3 ~~ neighborhood_cohesion_w5
            reciprocated_exchange_w3 ~~ reciprocated_exchange_w5
            proximity_family_w3 ~~ proximity_family_w5
            good_neighbors_w3 ~~ good_neighbors_w5
                      
            collective_efficacy_w3 ~~ collective_efficacy_w7
            good_neighbors_w3 ~~ good_neighbors_w7
                      
            collective_efficacy_w5 ~~ collective_efficacy_w7
            good_neighbors_w5 ~~ good_neighbors_w7
                      
            # Latent variable means
            social01_lat ~ 0*1
            social03_lat ~ 0*1
            social05_lat ~ 0*1
            social07_lat ~ 0*1
                      
            # Latent variable variances and covariances
            social01_lat ~~ social01_lat
            social03_lat ~~ social03_lat
            social05_lat ~~ social05_lat
            social07_lat ~~ social07_lat

            # Level factor loadings
            social_level =~ 1*social01_lat + 1*social03_lat + 1*social05_lat + 1*social07_lat

            # Slope factor loadings
            social_slope =~ 0*social01_lat + 2*social03_lat + 4*social05_lat + 6*social07_lat

            # Means
            social_level ~ 0*1
            social_slope ~ 1
                      
            # Variances
            social_level ~~ social_level
            social_level ~~ social_slope
            social_slope ~~ social_slope
            
            # Bivariate
            social_level ~~ att_level_biv
            social_slope ~~ att_slope_biv
            social_level ~~ att_slope_biv
            att_level_biv ~~ social_slope'

fit_att_socialcohesion_bivariate <- sem(att_socialcohesion_bivariate, data=dat, missing = "ml")
summary(fit_att_socialcohesion_bivariate, fit.measures=T, standardized = TRUE)

# Inhibitory Control and Institutional Resources

inh_institutionalresources_bivariate <- '
            # Define factors
            cm01inh_lat_biv =~ 1*inh01_cmpar1 + lambda2*inh01_cmpar2 + lambda3*inh01_cmpar3
            cm03inh_lat_biv =~ 1*inh03_cmpar1 + lambda2*inh03_cmpar2 + lambda3*inh03_cmpar3
            cm05inh_lat_biv =~ 1*inh05_cmpar1 + lambda2*inh05_cmpar2 + lambda3*inh05_cmpar3
            cm07inh_lat_biv =~ 1*inh07_cmpar1 + lambda2*inh07_cmpar2 + lambda3*inh07_cmpar3
            
            # Intercepts
            inh01_cmpar1 ~ i1*1
            inh01_cmpar2 ~ i2*1
            inh01_cmpar3 ~ 1
            
            inh03_cmpar1 ~ i1*1
            inh03_cmpar2 ~ i2*1
            inh03_cmpar3 ~ 1
            
            inh05_cmpar1 ~ i1*1
            inh05_cmpar2 ~ i2*1
            inh05_cmpar3 ~ 1

            inh07_cmpar1 ~ i1*1
            inh07_cmpar2 ~ i2*1
            inh07_cmpar3 ~ 1

            # Unique variances and covariances
            inh01_cmpar1 ~~ inh01_cmpar1
            inh01_cmpar2 ~~ inh01_cmpar2
            inh01_cmpar3 ~~ inh01_cmpar3

            inh03_cmpar1 ~~ inh03_cmpar1
            inh03_cmpar2 ~~ inh03_cmpar2
            inh03_cmpar3 ~~ inh03_cmpar3

            inh05_cmpar1 ~~ inh05_cmpar1
            inh05_cmpar2 ~~ inh05_cmpar2
            inh05_cmpar3 ~~ inh05_cmpar3

            inh07_cmpar1 ~~ inh07_cmpar1
            inh07_cmpar2 ~~ inh07_cmpar2
            inh07_cmpar3 ~~ inh07_cmpar3

            inh01_cmpar1 ~~ inh03_cmpar1
            inh01_cmpar2 ~~ inh03_cmpar2
            inh01_cmpar3 ~~ inh03_cmpar3

            inh01_cmpar1 ~~ inh05_cmpar1
            inh01_cmpar2 ~~ inh05_cmpar2
            inh01_cmpar3 ~~ inh05_cmpar3

            inh01_cmpar1 ~~ inh07_cmpar1
            inh01_cmpar2 ~~ inh07_cmpar2
            inh01_cmpar3 ~~ inh07_cmpar3

            inh03_cmpar1 ~~ inh05_cmpar1
            inh03_cmpar2 ~~ inh05_cmpar2
            inh03_cmpar3 ~~ inh05_cmpar3

            inh03_cmpar1 ~~ inh07_cmpar1
            inh03_cmpar2 ~~ inh07_cmpar2
            inh03_cmpar3 ~~ inh07_cmpar3

            inh05_cmpar1 ~~ inh07_cmpar1
            inh05_cmpar2 ~~ inh07_cmpar2
            inh05_cmpar3 ~~ inh07_cmpar3

            # Latent variable means
            cm01inh_lat_biv ~ 0*1
            cm03inh_lat_biv ~ 0*1
            cm05inh_lat_biv ~ 0*1
            cm07inh_lat_biv ~ 0*1
            
            # Latent variable variances and covariances
            cm01inh_lat_biv ~~ cm01inh_lat_biv
            cm03inh_lat_biv ~~ cm03inh_lat_biv
            cm05inh_lat_biv ~~ cm05inh_lat_biv
            cm07inh_lat_biv ~~ cm07inh_lat_biv
            
            # Level factor loadings
            inh_level_biv =~ 1*cm01inh_lat_biv + 1*cm03inh_lat_biv + 1*cm05inh_lat_biv + 1*cm07inh_lat_biv
            
            # Slope factor loadings
            inh_slope_biv =~ 0*cm01inh_lat_biv + 2*cm03inh_lat_biv + 4*cm05inh_lat_biv + 6*cm07inh_lat_biv
            
            # Means
            inh_level_biv ~ 0*1
            inh_slope_biv ~ 1
            
            # Variances
            inh_level_biv ~~ inh_level_biv
            inh_level_biv ~~ inh_slope_biv
            inh_slope_biv ~~ inh_slope_biv
            
            ## Define factors
            resources01_lat =~ 1*neighborhood_quality_w1 + lambdaB*criminal_events_w1 + lambdaC*parents_actions_w1 + lambdaD*interviewer_ratings_w1
            resources03_lat =~ 1*neighborhood_quality_w3 + lambdaB*criminal_events_w3 + lambdaC*parents_actions_w3 + lambdaD*interviewer_ratings_w3
            resources05_lat =~ 1*neighborhood_quality_w5 + lambdaB*criminal_events_w5 + lambdaC*parents_actions_w5 + lambdaD*interviewer_ratings_w5
            resources07_lat =~ 1*neighborhood_quality_w7 + lambdaB*criminal_events_w7 + lambdaD*interviewer_ratings_w7
                                  
            # Intercepts
            neighborhood_quality_w1 ~ 1
            criminal_events_w1 ~ j2*1
            parents_actions_w1 ~ 1
            interviewer_ratings_w1 ~ j4*1
            
            neighborhood_quality_w3 ~ 1
            criminal_events_w3 ~ j2*1
            parents_actions_w3 ~ 1
            interviewer_ratings_w3 ~ j4*1
                                  
            neighborhood_quality_w5 ~ 1
            criminal_events_w5 ~ j2*1
            parents_actions_w5 ~ 1
            interviewer_ratings_w5 ~ j4*1
                                  
            neighborhood_quality_w7 ~ 1
            criminal_events_w7 ~ j2*1
            interviewer_ratings_w7 ~ j4*1
                                  
            # Unique variances and covariances
            neighborhood_quality_w1 ~~ neighborhood_quality_w1
            criminal_events_w1 ~~ criminal_events_w1
            parents_actions_w1 ~~ parents_actions_w1
            interviewer_ratings_w1 ~~ interviewer_ratings_w1
                                  
            neighborhood_quality_w3 ~~ neighborhood_quality_w3
            criminal_events_w3 ~~ criminal_events_w3
            parents_actions_w3 ~~ parents_actions_w3
            interviewer_ratings_w3 ~~ interviewer_ratings_w3
                                  
            neighborhood_quality_w5 ~~ neighborhood_quality_w5
            criminal_events_w5 ~~ criminal_events_w5
            parents_actions_w5 ~~ parents_actions_w5
            interviewer_ratings_w5 ~~ interviewer_ratings_w5
                                  
            neighborhood_quality_w7 ~~ neighborhood_quality_w7
            criminal_events_w7 ~~ criminal_events_w7
            interviewer_ratings_w7 ~~ interviewer_ratings_w7
                                  
            neighborhood_quality_w1 ~~ neighborhood_quality_w3
            criminal_events_w1 ~~ criminal_events_w3
            parents_actions_w1 ~~ parents_actions_w3
            interviewer_ratings_w1 ~~ interviewer_ratings_w3
                      
            neighborhood_quality_w1 ~~ neighborhood_quality_w5
            criminal_events_w1 ~~ criminal_events_w5
            parents_actions_w1 ~~ parents_actions_w5
            interviewer_ratings_w1 ~~ interviewer_ratings_w5
                                  
            neighborhood_quality_w1 ~~ neighborhood_quality_w7
            criminal_events_w1 ~~ criminal_events_w7
            interviewer_ratings_w1 ~~ interviewer_ratings_w7
            
            neighborhood_quality_w3 ~~ neighborhood_quality_w5
            criminal_events_w3 ~~ criminal_events_w5
            parents_actions_w3 ~~ parents_actions_w5
            interviewer_ratings_w3 ~~ interviewer_ratings_w5
            
            neighborhood_quality_w3 ~~ neighborhood_quality_w7
            criminal_events_w3 ~~ criminal_events_w7
            interviewer_ratings_w3 ~~ interviewer_ratings_w7
            
            neighborhood_quality_w5 ~~ neighborhood_quality_w7
            criminal_events_w5 ~~ criminal_events_w7
            interviewer_ratings_w5 ~~ interviewer_ratings_w7
                                  
            # Latent variable means
            resources01_lat ~ 0*1
            resources03_lat ~ 0*1
            resources05_lat ~ 0*1
            resources07_lat ~ 0*1
                                  
            # Latent variable variances
            resources01_lat ~~ resources01_lat
            resources03_lat ~~ resources03_lat
            resources05_lat ~~ resources05_lat
            resources07_lat ~~ resources07_lat
                                  
            # Level factor loadings
            resources_level =~ 1*resources01_lat + 1*resources03_lat + 1*resources05_lat + 1*resources07_lat
            
            # Slope factor loadings
            resources_slope =~ 0*resources01_lat + 2*resources03_lat + 4*resources05_lat + 6*resources07_lat
            
            # Means
            resources_level ~ 0*1
            resources_slope ~ 1
                                  
            # Variances
            resources_level ~~ resources_level
            resources_level ~~ resources_slope
            resources_slope ~~ resources_slope
            
            # Bivariate
            resources_level ~~ inh_level_biv
            resources_slope ~~ inh_slope_biv
            resources_level ~~ inh_slope_biv
            inh_level_biv ~~ resources_slope'

fit_inh_institutionalresources_bivariate <- sem(inh_institutionalresources_bivariate, data=dat, missing = "ml")
summary(fit_inh_institutionalresources_bivariate, fit.measures=T, standardized = TRUE)

# Inhibitory Control and Social Cohesion

inh_socialcohesion_bivariate <- '
            # Define factors
            cm01inh_lat_biv =~ 1*inh01_cmpar1 + lambda2*inh01_cmpar2 + lambda3*inh01_cmpar3
            cm03inh_lat_biv =~ 1*inh03_cmpar1 + lambda2*inh03_cmpar2 + lambda3*inh03_cmpar3
            cm05inh_lat_biv =~ 1*inh05_cmpar1 + lambda2*inh05_cmpar2 + lambda3*inh05_cmpar3
            cm07inh_lat_biv =~ 1*inh07_cmpar1 + lambda2*inh07_cmpar2 + lambda3*inh07_cmpar3
            
            # Intercepts
            inh01_cmpar1 ~ i1*1
            inh01_cmpar2 ~ i2*1
            inh01_cmpar3 ~ 1
            
            inh03_cmpar1 ~ i1*1
            inh03_cmpar2 ~ i2*1
            inh03_cmpar3 ~ 1
            
            inh05_cmpar1 ~ i1*1
            inh05_cmpar2 ~ i2*1
            inh05_cmpar3 ~ 1

            inh07_cmpar1 ~ i1*1
            inh07_cmpar2 ~ i2*1
            inh07_cmpar3 ~ 1

            # Unique variances and covariances
            inh01_cmpar1 ~~ inh01_cmpar1
            inh01_cmpar2 ~~ inh01_cmpar2
            inh01_cmpar3 ~~ inh01_cmpar3

            inh03_cmpar1 ~~ inh03_cmpar1
            inh03_cmpar2 ~~ inh03_cmpar2
            inh03_cmpar3 ~~ inh03_cmpar3

            inh05_cmpar1 ~~ inh05_cmpar1
            inh05_cmpar2 ~~ inh05_cmpar2
            inh05_cmpar3 ~~ inh05_cmpar3

            inh07_cmpar1 ~~ inh07_cmpar1
            inh07_cmpar2 ~~ inh07_cmpar2
            inh07_cmpar3 ~~ inh07_cmpar3

            inh01_cmpar1 ~~ inh03_cmpar1
            inh01_cmpar2 ~~ inh03_cmpar2
            inh01_cmpar3 ~~ inh03_cmpar3

            inh01_cmpar1 ~~ inh05_cmpar1
            inh01_cmpar2 ~~ inh05_cmpar2
            inh01_cmpar3 ~~ inh05_cmpar3

            inh01_cmpar1 ~~ inh07_cmpar1
            inh01_cmpar2 ~~ inh07_cmpar2
            inh01_cmpar3 ~~ inh07_cmpar3

            inh03_cmpar1 ~~ inh05_cmpar1
            inh03_cmpar2 ~~ inh05_cmpar2
            inh03_cmpar3 ~~ inh05_cmpar3

            inh03_cmpar1 ~~ inh07_cmpar1
            inh03_cmpar2 ~~ inh07_cmpar2
            inh03_cmpar3 ~~ inh07_cmpar3

            inh05_cmpar1 ~~ inh07_cmpar1
            inh05_cmpar2 ~~ inh07_cmpar2
            inh05_cmpar3 ~~ inh07_cmpar3

            # Latent variable means
            cm01inh_lat_biv ~ 0*1
            cm03inh_lat_biv ~ 0*1
            cm05inh_lat_biv ~ 0*1
            cm07inh_lat_biv ~ 0*1
            
            # Latent variable variances and covariances
            cm01inh_lat_biv ~~ cm01inh_lat_biv
            cm03inh_lat_biv ~~ cm03inh_lat_biv
            cm05inh_lat_biv ~~ cm05inh_lat_biv
            cm07inh_lat_biv ~~ cm07inh_lat_biv
            
            # Level factor loadings
            inh_level_biv =~ 1*cm01inh_lat_biv + 1*cm03inh_lat_biv + 1*cm05inh_lat_biv + 1*cm07inh_lat_biv
            
            # Slope factor loadings
            inh_slope_biv =~ 0*cm01inh_lat_biv + 2*cm03inh_lat_biv + 4*cm05inh_lat_biv + 6*cm07inh_lat_biv
            
            # Means
            inh_level_biv ~ 0*1
            inh_slope_biv ~ 1
            
            # Variances
            inh_level_biv ~~ inh_level_biv
            inh_level_biv ~~ inh_slope_biv
            inh_slope_biv ~~ inh_slope_biv

            ## Define factors
            social01_lat =~ 1*collective_efficacy_w1 + lambdaB*neighborhood_cohesion_w1 + lambdaC*reciprocated_exchange_w1 + lambdaD*proximity_family_w1 + lambdaE*good_neighbors_w1
            social03_lat =~ 1*collective_efficacy_w3 + lambdaB*neighborhood_cohesion_w3 + lambdaC*reciprocated_exchange_w3 + lambdaD*proximity_family_w3 + lambdaE*good_neighbors_w3
            social05_lat =~ 1*collective_efficacy_w5 + lambdaB*neighborhood_cohesion_w5 + lambdaC*reciprocated_exchange_w5 + lambdaD*proximity_family_w5 + lambdaE*good_neighbors_w5
            social07_lat =~ 1*collective_efficacy_w7 + lambdaE*good_neighbors_w7
                      
            # Intercepts
            collective_efficacy_w1 ~ j1*1
            neighborhood_cohesion_w1 ~ j2*1
            reciprocated_exchange_w1 ~ j3*1
            proximity_family_w1 ~ j4*1
            good_neighbors_w1 ~ 1
                      
            collective_efficacy_w3 ~ j1*1
            neighborhood_cohesion_w3 ~ j2*1
            reciprocated_exchange_w3 ~ j3*1
            proximity_family_w3 ~ j4*1
            good_neighbors_w3 ~ 1
                      
            collective_efficacy_w5 ~ j1*1
            neighborhood_cohesion_w5 ~ j2*1
            reciprocated_exchange_w5 ~ j3*1
            proximity_family_w5 ~ j4*1
            good_neighbors_w5 ~ 1
                      
            collective_efficacy_w7 ~ j1*1
            good_neighbors_w7 ~ 1
                      
            # Unique variances and covariances
            collective_efficacy_w1 ~~ collective_efficacy_w1
            neighborhood_cohesion_w1 ~~ neighborhood_cohesion_w1
            reciprocated_exchange_w1 ~~ reciprocated_exchange_w1
            proximity_family_w1 ~~ proximity_family_w1
            good_neighbors_w1 ~~ good_neighbors_w1
                      
            collective_efficacy_w3 ~~ collective_efficacy_w3
            neighborhood_cohesion_w3 ~~ neighborhood_cohesion_w3
            reciprocated_exchange_w3 ~~ reciprocated_exchange_w3
            proximity_family_w3 ~~ proximity_family_w3
            good_neighbors_w3 ~~ good_neighbors_w3
                      
            collective_efficacy_w5 ~~ collective_efficacy_w5
            neighborhood_cohesion_w5 ~~ neighborhood_cohesion_w5
            reciprocated_exchange_w5 ~~ reciprocated_exchange_w5
            proximity_family_w5 ~~ proximity_family_w5
            good_neighbors_w5 ~~ good_neighbors_w5
                      
            collective_efficacy_w7 ~~ collective_efficacy_w7
            good_neighbors_w7 ~~ good_neighbors_w7
                      
            collective_efficacy_w1 ~~ collective_efficacy_w3
            neighborhood_cohesion_w1 ~~ neighborhood_cohesion_w3
            reciprocated_exchange_w1 ~~ reciprocated_exchange_w3
            proximity_family_w1 ~~ proximity_family_w3
            good_neighbors_w1 ~~ good_neighbors_w3
                      
            collective_efficacy_w1 ~~ collective_efficacy_w5
            neighborhood_cohesion_w1 ~~ neighborhood_cohesion_w5
            reciprocated_exchange_w1 ~~ reciprocated_exchange_w5
            proximity_family_w1 ~~ proximity_family_w5
            good_neighbors_w1 ~~ good_neighbors_w5
                      
            collective_efficacy_w1 ~~ collective_efficacy_w7
            good_neighbors_w1 ~~ good_neighbors_w7
                      
            collective_efficacy_w3 ~~ collective_efficacy_w5
            neighborhood_cohesion_w3 ~~ neighborhood_cohesion_w5
            reciprocated_exchange_w3 ~~ reciprocated_exchange_w5
            proximity_family_w3 ~~ proximity_family_w5
            good_neighbors_w3 ~~ good_neighbors_w5
                      
            collective_efficacy_w3 ~~ collective_efficacy_w7
            good_neighbors_w3 ~~ good_neighbors_w7
                      
            collective_efficacy_w5 ~~ collective_efficacy_w7
            good_neighbors_w5 ~~ good_neighbors_w7
                      
            # Latent variable means
            social01_lat ~ 0*1
            social03_lat ~ 0*1
            social05_lat ~ 0*1
            social07_lat ~ 0*1
                      
            # Latent variable variances and covariances
            social01_lat ~~ social01_lat
            social03_lat ~~ social03_lat
            social05_lat ~~ social05_lat
            social07_lat ~~ social07_lat

            # Level factor loadings
            social_level =~ 1*social01_lat + 1*social03_lat + 1*social05_lat + 1*social07_lat

            # Slope factor loadings
            social_slope =~ 0*social01_lat + 2*social03_lat + 4*social05_lat + 6*social07_lat

            # Means
            social_level ~ 0*1
            social_slope ~ 1
                      
            # Variances
            social_level ~~ social_level
            social_level ~~ social_slope
            social_slope ~~ social_slope
            
            # Bivariate
            social_level ~~ inh_level_biv
            social_slope ~~ inh_slope_biv
            social_level ~~ inh_slope_biv
            inh_level_biv ~~ social_slope'

fit_inh_socialcohesion_bivariate <- sem(inh_socialcohesion_bivariate, data=dat, missing = "ml")
summary(fit_inh_socialcohesion_bivariate, fit.measures=T, standardized = TRUE)

# Negative Emotionality and Institutional Resources
            
ne_institutionalresources_bivariate <- '
            # Define factors
            cm01nebeh_lat_biv =~ 1*nebeh01_cmpar1 + lambda2*nebeh01_cmpar2 + lambda3*nebeh01_cmpar3 + lambda4*nebeh01_cmpar4
            cm03nebeh_lat_biv =~ 1*nebeh03_cmpar1 + lambda2*nebeh03_cmpar2 + lambda3*nebeh03_cmpar3 + lambda4*nebeh03_cmpar4
            cm05nebeh_lat_biv =~ 1*nebeh05_cmpar1 + lambda2*nebeh05_cmpar2 + lambda3*nebeh05_cmpar3 + lambda4*nebeh05_cmpar4
            cm07nebeh_lat_biv =~ 1*nebeh07_cmpar1 + lambda2*nebeh07_cmpar2 + lambda3*nebeh07_cmpar3 + lambda4*nebeh07_cmpar4
            
            # Intercepts
            nebeh01_cmpar1 ~ i1*1
            nebeh01_cmpar2 ~ 1
            nebeh01_cmpar3 ~ i3*1
            nebeh01_cmpar4 ~ i4*1
            
            nebeh03_cmpar1 ~ i1*1
            nebeh03_cmpar2 ~ 1
            nebeh03_cmpar3 ~ i3*1
            nebeh03_cmpar4 ~ i4*1
            
            nebeh05_cmpar1 ~ i1*1
            nebeh05_cmpar2 ~ 1
            nebeh05_cmpar3 ~ i3*1
            nebeh05_cmpar4 ~ i4*1
            
            nebeh07_cmpar1 ~ i1*1
            nebeh07_cmpar2 ~ 1
            nebeh07_cmpar3 ~ i3*1
            nebeh07_cmpar4 ~ i4*1
            
            # Unique variances and covariances
            nebeh01_cmpar1 ~~ nebeh01_cmpar1
            nebeh01_cmpar2 ~~ nebeh01_cmpar2
            nebeh01_cmpar3 ~~ nebeh01_cmpar3
            nebeh01_cmpar4 ~~ nebeh01_cmpar4
            
            nebeh03_cmpar1 ~~ nebeh03_cmpar1
            nebeh03_cmpar2 ~~ nebeh03_cmpar2
            nebeh03_cmpar3 ~~ nebeh03_cmpar3
            nebeh03_cmpar4 ~~ nebeh03_cmpar4
            
            nebeh05_cmpar1 ~~ nebeh05_cmpar1
            nebeh05_cmpar2 ~~ nebeh05_cmpar2
            nebeh05_cmpar3 ~~ nebeh05_cmpar3
            nebeh05_cmpar4 ~~ nebeh05_cmpar4
            
            nebeh07_cmpar1 ~~ nebeh07_cmpar1
            nebeh07_cmpar2 ~~ nebeh07_cmpar2
            nebeh07_cmpar3 ~~ nebeh07_cmpar3
            nebeh07_cmpar4 ~~ nebeh07_cmpar4
            
            nebeh01_cmpar1 ~~ nebeh03_cmpar1
            nebeh01_cmpar2 ~~ nebeh03_cmpar2
            nebeh01_cmpar3 ~~ nebeh03_cmpar3
            nebeh01_cmpar4 ~~ nebeh03_cmpar4
            
            nebeh01_cmpar1 ~~ nebeh05_cmpar1
            nebeh01_cmpar2 ~~ nebeh05_cmpar2
            nebeh01_cmpar3 ~~ nebeh05_cmpar3
            nebeh01_cmpar4 ~~ nebeh05_cmpar4
            
            nebeh01_cmpar1 ~~ nebeh07_cmpar1
            nebeh01_cmpar2 ~~ nebeh07_cmpar2
            nebeh01_cmpar3 ~~ nebeh07_cmpar3
            nebeh01_cmpar4 ~~ nebeh07_cmpar4
            
            nebeh03_cmpar1 ~~ nebeh05_cmpar1
            nebeh03_cmpar2 ~~ nebeh05_cmpar2
            nebeh03_cmpar3 ~~ nebeh05_cmpar3
            nebeh03_cmpar4 ~~ nebeh05_cmpar4
            
            nebeh03_cmpar1 ~~ nebeh07_cmpar1
            nebeh03_cmpar2 ~~ nebeh07_cmpar2
            nebeh03_cmpar3 ~~ nebeh07_cmpar3
            nebeh03_cmpar4 ~~ nebeh07_cmpar4
            
            nebeh05_cmpar1 ~~ nebeh07_cmpar1
            nebeh05_cmpar2 ~~ nebeh07_cmpar2
            nebeh05_cmpar3 ~~ nebeh07_cmpar3
            nebeh05_cmpar4 ~~ nebeh07_cmpar4
            
            # Latent variable means
            cm01nebeh_lat_biv ~ 0*1
            cm03nebeh_lat_biv ~ 0*1
            cm05nebeh_lat_biv ~ 0*1
            cm07nebeh_lat_biv ~ 0*1
            
            # Latent variable variances and covariances
            cm01nebeh_lat_biv ~~ cm01nebeh_lat_biv
            cm03nebeh_lat_biv ~~ cm03nebeh_lat_biv
            cm05nebeh_lat_biv ~~ cm05nebeh_lat_biv
            cm07nebeh_lat_biv ~~ cm07nebeh_lat_biv
            
            # Level factor loadings
            nebeh_level_biv =~ 1*cm01nebeh_lat_biv + 1*cm03nebeh_lat_biv + 1*cm05nebeh_lat_biv + 1*cm07nebeh_lat_biv
            
            # Slope factor loadings
            nebeh_slope_biv =~ 0*cm01nebeh_lat_biv + 2*cm03nebeh_lat_biv + 4*cm05nebeh_lat_biv + 6*cm07nebeh_lat_biv
            
            # Means
            nebeh_level_biv ~ 0*1
            nebeh_slope_biv ~ 1
            
            # Variances
            nebeh_level_biv ~~ nebeh_level_biv
            nebeh_level_biv ~~ nebeh_slope_biv
            nebeh_slope_biv ~~ nebeh_slope_biv
            
            ## Define factors
            resources01_lat =~ 1*neighborhood_quality_w1 + lambdaB*criminal_events_w1 + lambdaC*parents_actions_w1 + lambdaD*interviewer_ratings_w1
            resources03_lat =~ 1*neighborhood_quality_w3 + lambdaB*criminal_events_w3 + lambdaC*parents_actions_w3 + lambdaD*interviewer_ratings_w3
            resources05_lat =~ 1*neighborhood_quality_w5 + lambdaB*criminal_events_w5 + lambdaC*parents_actions_w5 + lambdaD*interviewer_ratings_w5
            resources07_lat =~ 1*neighborhood_quality_w7 + lambdaB*criminal_events_w7 + lambdaD*interviewer_ratings_w7
                                  
            # Intercepts
            neighborhood_quality_w1 ~ 1
            criminal_events_w1 ~ j2*1
            parents_actions_w1 ~ 1
            interviewer_ratings_w1 ~ j4*1
            
            neighborhood_quality_w3 ~ 1
            criminal_events_w3 ~ j2*1
            parents_actions_w3 ~ 1
            interviewer_ratings_w3 ~ j4*1
                                  
            neighborhood_quality_w5 ~ 1
            criminal_events_w5 ~ j2*1
            parents_actions_w5 ~ 1
            interviewer_ratings_w5 ~ j4*1
                                  
            neighborhood_quality_w7 ~ 1
            criminal_events_w7 ~ j2*1
            interviewer_ratings_w7 ~ j4*1
                                  
            # Unique variances and covariances
            neighborhood_quality_w1 ~~ neighborhood_quality_w1
            criminal_events_w1 ~~ criminal_events_w1
            parents_actions_w1 ~~ parents_actions_w1
            interviewer_ratings_w1 ~~ interviewer_ratings_w1
                                  
            neighborhood_quality_w3 ~~ neighborhood_quality_w3
            criminal_events_w3 ~~ criminal_events_w3
            parents_actions_w3 ~~ parents_actions_w3
            interviewer_ratings_w3 ~~ interviewer_ratings_w3
                                  
            neighborhood_quality_w5 ~~ neighborhood_quality_w5
            criminal_events_w5 ~~ criminal_events_w5
            parents_actions_w5 ~~ parents_actions_w5
            interviewer_ratings_w5 ~~ interviewer_ratings_w5
                                  
            neighborhood_quality_w7 ~~ neighborhood_quality_w7
            criminal_events_w7 ~~ criminal_events_w7
            interviewer_ratings_w7 ~~ interviewer_ratings_w7
                                  
            neighborhood_quality_w1 ~~ neighborhood_quality_w3
            criminal_events_w1 ~~ criminal_events_w3
            parents_actions_w1 ~~ parents_actions_w3
            interviewer_ratings_w1 ~~ interviewer_ratings_w3
                      
            neighborhood_quality_w1 ~~ neighborhood_quality_w5
            criminal_events_w1 ~~ criminal_events_w5
            parents_actions_w1 ~~ parents_actions_w5
            interviewer_ratings_w1 ~~ interviewer_ratings_w5
                                  
            neighborhood_quality_w1 ~~ neighborhood_quality_w7
            criminal_events_w1 ~~ criminal_events_w7
            interviewer_ratings_w1 ~~ interviewer_ratings_w7
            
            neighborhood_quality_w3 ~~ neighborhood_quality_w5
            criminal_events_w3 ~~ criminal_events_w5
            parents_actions_w3 ~~ parents_actions_w5
            interviewer_ratings_w3 ~~ interviewer_ratings_w5
            
            neighborhood_quality_w3 ~~ neighborhood_quality_w7
            criminal_events_w3 ~~ criminal_events_w7
            interviewer_ratings_w3 ~~ interviewer_ratings_w7
            
            neighborhood_quality_w5 ~~ neighborhood_quality_w7
            criminal_events_w5 ~~ criminal_events_w7
            interviewer_ratings_w5 ~~ interviewer_ratings_w7
                                  
            # Latent variable means
            resources01_lat ~ 0*1
            resources03_lat ~ 0*1
            resources05_lat ~ 0*1
            resources07_lat ~ 0*1
                                  
            # Latent variable variances
            resources01_lat ~~ resources01_lat
            resources03_lat ~~ resources03_lat
            resources05_lat ~~ resources05_lat
            resources07_lat ~~ resources07_lat
                                  
            # Level factor loadings
            resources_level =~ 1*resources01_lat + 1*resources03_lat + 1*resources05_lat + 1*resources07_lat
            
            # Slope factor loadings
            resources_slope =~ 0*resources01_lat + 2*resources03_lat + 4*resources05_lat + 6*resources07_lat
            
            # Means
            resources_level ~ 0*1
            resources_slope ~ 1
                                  
            # Variances
            resources_level ~~ resources_level
            resources_level ~~ resources_slope
            resources_slope ~~ resources_slope
            
            # Bivariate
            resources_level ~~ nebeh_level_biv
            resources_slope ~~ nebeh_slope_biv
            resources_level ~~ nebeh_slope_biv
            nebeh_level_biv ~~ resources_slope'
            
fit_ne_institutionalresources_bivariate <- sem(ne_institutionalresources_bivariate, data=dat, missing = "ml")
summary(fit_ne_institutionalresources_bivariate, fit.measures=T, standardized = TRUE)

# Negative Emotionality and Social Cohesion

ne_socialcohesion_bivariate <- '
            # Define factors
            cm01nebeh_lat_biv =~ 1*nebeh01_cmpar1 + lambda2*nebeh01_cmpar2 + lambda3*nebeh01_cmpar3 + lambda4*nebeh01_cmpar4
            cm03nebeh_lat_biv =~ 1*nebeh03_cmpar1 + lambda2*nebeh03_cmpar2 + lambda3*nebeh03_cmpar3 + lambda4*nebeh03_cmpar4
            cm05nebeh_lat_biv =~ 1*nebeh05_cmpar1 + lambda2*nebeh05_cmpar2 + lambda3*nebeh05_cmpar3 + lambda4*nebeh05_cmpar4
            cm07nebeh_lat_biv =~ 1*nebeh07_cmpar1 + lambda2*nebeh07_cmpar2 + lambda3*nebeh07_cmpar3 + lambda4*nebeh07_cmpar4
            
            # Intercepts
            nebeh01_cmpar1 ~ i1*1
            nebeh01_cmpar2 ~ 1
            nebeh01_cmpar3 ~ i3*1
            nebeh01_cmpar4 ~ i4*1
            
            nebeh03_cmpar1 ~ i1*1
            nebeh03_cmpar2 ~ 1
            nebeh03_cmpar3 ~ i3*1
            nebeh03_cmpar4 ~ i4*1
            
            nebeh05_cmpar1 ~ i1*1
            nebeh05_cmpar2 ~ 1
            nebeh05_cmpar3 ~ i3*1
            nebeh05_cmpar4 ~ i4*1
            
            nebeh07_cmpar1 ~ i1*1
            nebeh07_cmpar2 ~ 1
            nebeh07_cmpar3 ~ i3*1
            nebeh07_cmpar4 ~ i4*1
            
            # Unique variances and covariances
            nebeh01_cmpar1 ~~ nebeh01_cmpar1
            nebeh01_cmpar2 ~~ nebeh01_cmpar2
            nebeh01_cmpar3 ~~ nebeh01_cmpar3
            nebeh01_cmpar4 ~~ nebeh01_cmpar4
            
            nebeh03_cmpar1 ~~ nebeh03_cmpar1
            nebeh03_cmpar2 ~~ nebeh03_cmpar2
            nebeh03_cmpar3 ~~ nebeh03_cmpar3
            nebeh03_cmpar4 ~~ nebeh03_cmpar4
            
            nebeh05_cmpar1 ~~ nebeh05_cmpar1
            nebeh05_cmpar2 ~~ nebeh05_cmpar2
            nebeh05_cmpar3 ~~ nebeh05_cmpar3
            nebeh05_cmpar4 ~~ nebeh05_cmpar4
            
            nebeh07_cmpar1 ~~ nebeh07_cmpar1
            nebeh07_cmpar2 ~~ nebeh07_cmpar2
            nebeh07_cmpar3 ~~ nebeh07_cmpar3
            nebeh07_cmpar4 ~~ nebeh07_cmpar4
            
            nebeh01_cmpar1 ~~ nebeh03_cmpar1
            nebeh01_cmpar2 ~~ nebeh03_cmpar2
            nebeh01_cmpar3 ~~ nebeh03_cmpar3
            nebeh01_cmpar4 ~~ nebeh03_cmpar4
            
            nebeh01_cmpar1 ~~ nebeh05_cmpar1
            nebeh01_cmpar2 ~~ nebeh05_cmpar2
            nebeh01_cmpar3 ~~ nebeh05_cmpar3
            nebeh01_cmpar4 ~~ nebeh05_cmpar4
            
            nebeh01_cmpar1 ~~ nebeh07_cmpar1
            nebeh01_cmpar2 ~~ nebeh07_cmpar2
            nebeh01_cmpar3 ~~ nebeh07_cmpar3
            nebeh01_cmpar4 ~~ nebeh07_cmpar4
            
            nebeh03_cmpar1 ~~ nebeh05_cmpar1
            nebeh03_cmpar2 ~~ nebeh05_cmpar2
            nebeh03_cmpar3 ~~ nebeh05_cmpar3
            nebeh03_cmpar4 ~~ nebeh05_cmpar4
            
            nebeh03_cmpar1 ~~ nebeh07_cmpar1
            nebeh03_cmpar2 ~~ nebeh07_cmpar2
            nebeh03_cmpar3 ~~ nebeh07_cmpar3
            nebeh03_cmpar4 ~~ nebeh07_cmpar4
            
            nebeh05_cmpar1 ~~ nebeh07_cmpar1
            nebeh05_cmpar2 ~~ nebeh07_cmpar2
            nebeh05_cmpar3 ~~ nebeh07_cmpar3
            nebeh05_cmpar4 ~~ nebeh07_cmpar4
            
            # Latent variable means
            cm01nebeh_lat_biv ~ 0*1
            cm03nebeh_lat_biv ~ 0*1
            cm05nebeh_lat_biv ~ 0*1
            cm07nebeh_lat_biv ~ 0*1
            
            # Latent variable variances and covariances
            cm01nebeh_lat_biv ~~ cm01nebeh_lat_biv
            cm03nebeh_lat_biv ~~ cm03nebeh_lat_biv
            cm05nebeh_lat_biv ~~ cm05nebeh_lat_biv
            cm07nebeh_lat_biv ~~ cm07nebeh_lat_biv
            
            # Level factor loadings
            nebeh_level_biv =~ 1*cm01nebeh_lat_biv + 1*cm03nebeh_lat_biv + 1*cm05nebeh_lat_biv + 1*cm07nebeh_lat_biv
            
            # Slope factor loadings
            nebeh_slope_biv =~ 0*cm01nebeh_lat_biv + 2*cm03nebeh_lat_biv + 4*cm05nebeh_lat_biv + 6*cm07nebeh_lat_biv
            
            # Means
            nebeh_level_biv ~ 0*1
            nebeh_slope_biv ~ 1
            
            # Variances
            nebeh_level_biv ~~ nebeh_level_biv
            nebeh_level_biv ~~ nebeh_slope_biv
            nebeh_slope_biv ~~ nebeh_slope_biv

            ## Define factors
            social01_lat =~ 1*collective_efficacy_w1 + lambdaB*neighborhood_cohesion_w1 + lambdaC*reciprocated_exchange_w1 + lambdaD*proximity_family_w1 + lambdaE*good_neighbors_w1
            social03_lat =~ 1*collective_efficacy_w3 + lambdaB*neighborhood_cohesion_w3 + lambdaC*reciprocated_exchange_w3 + lambdaD*proximity_family_w3 + lambdaE*good_neighbors_w3
            social05_lat =~ 1*collective_efficacy_w5 + lambdaB*neighborhood_cohesion_w5 + lambdaC*reciprocated_exchange_w5 + lambdaD*proximity_family_w5 + lambdaE*good_neighbors_w5
            social07_lat =~ 1*collective_efficacy_w7 + lambdaE*good_neighbors_w7
            
            # Intercepts
            collective_efficacy_w1 ~ j1*1
            neighborhood_cohesion_w1 ~ j2*1
            reciprocated_exchange_w1 ~ j3*1
            proximity_family_w1 ~ j4*1
            good_neighbors_w1 ~ 1
            
            collective_efficacy_w3 ~ j1*1
            neighborhood_cohesion_w3 ~ j2*1
            reciprocated_exchange_w3 ~ j3*1
            proximity_family_w3 ~ j4*1
            good_neighbors_w3 ~ 1
            
            collective_efficacy_w5 ~ j1*1
            neighborhood_cohesion_w5 ~ j2*1
            reciprocated_exchange_w5 ~ j3*1
            proximity_family_w5 ~ j4*1
            good_neighbors_w5 ~ 1
            
            collective_efficacy_w7 ~ j1*1
            good_neighbors_w7 ~ 1
            
            # Unique variances and covariances
            collective_efficacy_w1 ~~ collective_efficacy_w1
            neighborhood_cohesion_w1 ~~ neighborhood_cohesion_w1
            reciprocated_exchange_w1 ~~ reciprocated_exchange_w1
            proximity_family_w1 ~~ proximity_family_w1
            good_neighbors_w1 ~~ good_neighbors_w1
            
            collective_efficacy_w3 ~~ collective_efficacy_w3
            neighborhood_cohesion_w3 ~~ neighborhood_cohesion_w3
            reciprocated_exchange_w3 ~~ reciprocated_exchange_w3
            proximity_family_w3 ~~ proximity_family_w3
            good_neighbors_w3 ~~ good_neighbors_w3
            
            collective_efficacy_w5 ~~ collective_efficacy_w5
            neighborhood_cohesion_w5 ~~ neighborhood_cohesion_w5
            reciprocated_exchange_w5 ~~ reciprocated_exchange_w5
            proximity_family_w5 ~~ proximity_family_w5
            good_neighbors_w5 ~~ good_neighbors_w5
            
            collective_efficacy_w7 ~~ collective_efficacy_w7
            good_neighbors_w7 ~~ good_neighbors_w7
            
            collective_efficacy_w1 ~~ collective_efficacy_w3
            neighborhood_cohesion_w1 ~~ neighborhood_cohesion_w3
            reciprocated_exchange_w1 ~~ reciprocated_exchange_w3
            proximity_family_w1 ~~ proximity_family_w3
            good_neighbors_w1 ~~ good_neighbors_w3
            
            collective_efficacy_w1 ~~ collective_efficacy_w5
            neighborhood_cohesion_w1 ~~ neighborhood_cohesion_w5
            reciprocated_exchange_w1 ~~ reciprocated_exchange_w5
            proximity_family_w1 ~~ proximity_family_w5
            good_neighbors_w1 ~~ good_neighbors_w5
            
            collective_efficacy_w1 ~~ collective_efficacy_w7
            good_neighbors_w1 ~~ good_neighbors_w7
            
            collective_efficacy_w3 ~~ collective_efficacy_w5
            neighborhood_cohesion_w3 ~~ neighborhood_cohesion_w5
            reciprocated_exchange_w3 ~~ reciprocated_exchange_w5
            proximity_family_w3 ~~ proximity_family_w5
            good_neighbors_w3 ~~ good_neighbors_w5
            
            collective_efficacy_w3 ~~ collective_efficacy_w7
            good_neighbors_w3 ~~ good_neighbors_w7
            
            collective_efficacy_w5 ~~ collective_efficacy_w7
            good_neighbors_w5 ~~ good_neighbors_w7
            
            # Latent variable means
            social01_lat ~ 0*1
            social03_lat ~ 0*1
            social05_lat ~ 0*1
            social07_lat ~ 0*1
            
            # Latent variable variances and covariances
            social01_lat ~~ social01_lat
            social03_lat ~~ social03_lat
            social05_lat ~~ social05_lat
            social07_lat ~~ social07_lat
            
            # Level factor loadings
            social_level =~ 1*social01_lat + 1*social03_lat + 1*social05_lat + 1*social07_lat
            
            # Slope factor loadings
            social_slope =~ 0*social01_lat + 2*social03_lat + 4*social05_lat + 6*social07_lat
            
            # Means
            social_level ~ 0*1
            social_slope ~ 1
            
            # Variances
            social_level ~~ social_level
            social_level ~~ social_slope
            social_slope ~~ social_slope
            
            # Bivariate
            social_level ~~ nebeh_level_biv
            social_slope ~~ nebeh_slope_biv
            social_level ~~ nebeh_slope_biv
            nebeh_level_biv ~~ social_slope'

fit_ne_socialcohesion_bivariate <- sem(ne_socialcohesion_bivariate, data=dat, missing = "ml")
summary(fit_ne_socialcohesion_bivariate, fit.measures=T, standardized = TRUE)

# Fear and Institutional Resources

fea_institutionalresources_bivariate <- '
            # Define factors
            cm01fea_lat_biv =~ 1*fea01_cmpar1 + lambda2*fea01_cmpar2 + lambda3*fea01_cmpar3
            cm03fea_lat_biv =~ 1*fea03_cmpar1 + lambda2*fea03_cmpar2 + lambda3*fea03_cmpar3
            cm05fea_lat_biv =~ 1*fea05_cmpar1 + lambda2*fea05_cmpar2 + lambda3*fea05_cmpar3
            cm07fea_lat_biv =~ 1*fea07_cmpar1 + lambda2*fea07_cmpar2 + lambda3*fea07_cmpar3
            
            # Intercepts
            fea01_cmpar1 ~ i1*1
            fea01_cmpar2 ~ i2*1
            fea01_cmpar3 ~ i3*1
            
            fea03_cmpar1 ~ i1*1
            fea03_cmpar2 ~ i2*1
            fea03_cmpar3 ~ i3*1
            
            fea05_cmpar1 ~ i1*1
            fea05_cmpar2 ~ i2*1
            fea05_cmpar3 ~ i3*1

            fea07_cmpar1 ~ i1*1
            fea07_cmpar2 ~ i2*1
            fea07_cmpar3 ~ i3*1

            # Unique variances and covariances
            fea01_cmpar1 ~~ fea01_cmpar1
            fea01_cmpar2 ~~ fea01_cmpar2
            fea01_cmpar3 ~~ fea01_cmpar3

            fea03_cmpar1 ~~ fea03_cmpar1
            fea03_cmpar2 ~~ fea03_cmpar2
            fea03_cmpar3 ~~ fea03_cmpar3

            fea05_cmpar1 ~~ fea05_cmpar1
            fea05_cmpar2 ~~ fea05_cmpar2
            fea05_cmpar3 ~~ fea05_cmpar3

            fea07_cmpar1 ~~ fea07_cmpar1
            fea07_cmpar2 ~~ fea07_cmpar2
            fea07_cmpar3 ~~ fea07_cmpar3

            fea01_cmpar1 ~~ fea03_cmpar1
            fea01_cmpar2 ~~ fea03_cmpar2
            fea01_cmpar3 ~~ fea03_cmpar3

            fea01_cmpar1 ~~ fea05_cmpar1
            fea01_cmpar2 ~~ fea05_cmpar2
            fea01_cmpar3 ~~ fea05_cmpar3

            fea01_cmpar1 ~~ fea07_cmpar1
            fea01_cmpar2 ~~ fea07_cmpar2
            fea01_cmpar3 ~~ fea07_cmpar3

            fea03_cmpar1 ~~ fea05_cmpar1
            fea03_cmpar2 ~~ fea05_cmpar2
            fea03_cmpar3 ~~ fea05_cmpar3

            fea03_cmpar1 ~~ fea07_cmpar1
            fea03_cmpar2 ~~ fea07_cmpar2
            fea03_cmpar3 ~~ fea07_cmpar3

            fea05_cmpar1 ~~ fea07_cmpar1
            fea05_cmpar2 ~~ fea07_cmpar2
            fea05_cmpar3 ~~ fea07_cmpar3

            # Latent variable means
            cm01fea_lat_biv ~ 0*1
            cm03fea_lat_biv ~ 0*1
            cm05fea_lat_biv ~ 0*1
            cm07fea_lat_biv ~ 0*1
            
            # Latent variable variances and covariances
            cm01fea_lat_biv ~~ cm01fea_lat_biv
            cm03fea_lat_biv ~~ cm03fea_lat_biv
            cm05fea_lat_biv ~~ cm05fea_lat_biv
            cm07fea_lat_biv ~~ cm07fea_lat_biv
            
            # Level factor loadings
            fea_level_biv =~ 1*cm01fea_lat_biv + 1*cm03fea_lat_biv + 1*cm05fea_lat_biv + 1*cm07fea_lat_biv
            
            # Slope factor loadings
            fea_slope_biv =~ 0*cm01fea_lat_biv + 2*cm03fea_lat_biv + 4*cm05fea_lat_biv + 6*cm07fea_lat_biv
            
            # Means
            fea_level_biv ~ 0*1
            fea_slope_biv ~ 1
            
            # Variances
            fea_level_biv ~~ fea_level_biv
            fea_level_biv ~~ fea_slope_biv
            fea_slope_biv ~~ fea_slope_biv
            
            ## Define factors
            resources01_lat =~ 1*neighborhood_quality_w1 + lambdaB*criminal_events_w1 + lambdaC*parents_actions_w1 + lambdaD*interviewer_ratings_w1
            resources03_lat =~ 1*neighborhood_quality_w3 + lambdaB*criminal_events_w3 + lambdaC*parents_actions_w3 + lambdaD*interviewer_ratings_w3
            resources05_lat =~ 1*neighborhood_quality_w5 + lambdaB*criminal_events_w5 + lambdaC*parents_actions_w5 + lambdaD*interviewer_ratings_w5
            resources07_lat =~ 1*neighborhood_quality_w7 + lambdaB*criminal_events_w7 + lambdaD*interviewer_ratings_w7
                                  
            # Intercepts
            neighborhood_quality_w1 ~ 1
            criminal_events_w1 ~ j2*1
            parents_actions_w1 ~ 1
            interviewer_ratings_w1 ~ j4*1
            
            neighborhood_quality_w3 ~ 1
            criminal_events_w3 ~ j2*1
            parents_actions_w3 ~ 1
            interviewer_ratings_w3 ~ j4*1
                                  
            neighborhood_quality_w5 ~ 1
            criminal_events_w5 ~ j2*1
            parents_actions_w5 ~ 1
            interviewer_ratings_w5 ~ j4*1
                                  
            neighborhood_quality_w7 ~ 1
            criminal_events_w7 ~ j2*1
            interviewer_ratings_w7 ~ j4*1
                                  
            # Unique variances and covariances
            neighborhood_quality_w1 ~~ neighborhood_quality_w1
            criminal_events_w1 ~~ criminal_events_w1
            parents_actions_w1 ~~ parents_actions_w1
            interviewer_ratings_w1 ~~ interviewer_ratings_w1
                                  
            neighborhood_quality_w3 ~~ neighborhood_quality_w3
            criminal_events_w3 ~~ criminal_events_w3
            parents_actions_w3 ~~ parents_actions_w3
            interviewer_ratings_w3 ~~ interviewer_ratings_w3
                                  
            neighborhood_quality_w5 ~~ neighborhood_quality_w5
            criminal_events_w5 ~~ criminal_events_w5
            parents_actions_w5 ~~ parents_actions_w5
            interviewer_ratings_w5 ~~ interviewer_ratings_w5
                                  
            neighborhood_quality_w7 ~~ neighborhood_quality_w7
            criminal_events_w7 ~~ criminal_events_w7
            interviewer_ratings_w7 ~~ interviewer_ratings_w7
                                  
            neighborhood_quality_w1 ~~ neighborhood_quality_w3
            criminal_events_w1 ~~ criminal_events_w3
            parents_actions_w1 ~~ parents_actions_w3
            interviewer_ratings_w1 ~~ interviewer_ratings_w3
                      
            neighborhood_quality_w1 ~~ neighborhood_quality_w5
            criminal_events_w1 ~~ criminal_events_w5
            parents_actions_w1 ~~ parents_actions_w5
            interviewer_ratings_w1 ~~ interviewer_ratings_w5
                                  
            neighborhood_quality_w1 ~~ neighborhood_quality_w7
            criminal_events_w1 ~~ criminal_events_w7
            interviewer_ratings_w1 ~~ interviewer_ratings_w7
            
            neighborhood_quality_w3 ~~ neighborhood_quality_w5
            criminal_events_w3 ~~ criminal_events_w5
            parents_actions_w3 ~~ parents_actions_w5
            interviewer_ratings_w3 ~~ interviewer_ratings_w5
            
            neighborhood_quality_w3 ~~ neighborhood_quality_w7
            criminal_events_w3 ~~ criminal_events_w7
            interviewer_ratings_w3 ~~ interviewer_ratings_w7
            
            neighborhood_quality_w5 ~~ neighborhood_quality_w7
            criminal_events_w5 ~~ criminal_events_w7
            interviewer_ratings_w5 ~~ interviewer_ratings_w7
                                  
            # Latent variable means
            resources01_lat ~ 0*1
            resources03_lat ~ 0*1
            resources05_lat ~ 0*1
            resources07_lat ~ 0*1
                                  
            # Latent variable variances
            resources01_lat ~~ resources01_lat
            resources03_lat ~~ resources03_lat
            resources05_lat ~~ resources05_lat
            resources07_lat ~~ resources07_lat
                                  
            # Level factor loadings
            resources_level =~ 1*resources01_lat + 1*resources03_lat + 1*resources05_lat + 1*resources07_lat
            
            # Slope factor loadings
            resources_slope =~ 0*resources01_lat + 2*resources03_lat + 4*resources05_lat + 6*resources07_lat
            
            # Means
            resources_level ~ 0*1
            resources_slope ~ 1
                                  
            # Variances
            resources_level ~~ resources_level
            resources_level ~~ resources_slope
            resources_slope ~~ resources_slope
            
            # Bivariate
            resources_level ~~ fea_level_biv
            resources_slope ~~ fea_slope_biv
            resources_level ~~ fea_slope_biv
            fea_level_biv ~~ resources_slope'

fit_fea_institutionalresources_bivariate <- sem(fea_institutionalresources_bivariate, data=dat, missing = "ml")
summary(fit_fea_institutionalresources_bivariate, fit.measures=T, standardized = TRUE)

# Fear and Social Cohesion

fea_socialcohesion_bivariate <- '
            # Define factors
            cm01fea_lat_biv =~ 1*fea01_cmpar1 + lambda2*fea01_cmpar2 + lambda3*fea01_cmpar3
            cm03fea_lat_biv =~ 1*fea03_cmpar1 + lambda2*fea03_cmpar2 + lambda3*fea03_cmpar3
            cm05fea_lat_biv =~ 1*fea05_cmpar1 + lambda2*fea05_cmpar2 + lambda3*fea05_cmpar3
            cm07fea_lat_biv =~ 1*fea07_cmpar1 + lambda2*fea07_cmpar2 + lambda3*fea07_cmpar3
            
            # Intercepts
            fea01_cmpar1 ~ i1*1
            fea01_cmpar2 ~ i2*1
            fea01_cmpar3 ~ i3*1
            
            fea03_cmpar1 ~ i1*1
            fea03_cmpar2 ~ i2*1
            fea03_cmpar3 ~ i3*1
            
            fea05_cmpar1 ~ i1*1
            fea05_cmpar2 ~ i2*1
            fea05_cmpar3 ~ i3*1

            fea07_cmpar1 ~ i1*1
            fea07_cmpar2 ~ i2*1
            fea07_cmpar3 ~ i3*1

            # Unique variances and covariances
            fea01_cmpar1 ~~ fea01_cmpar1
            fea01_cmpar2 ~~ fea01_cmpar2
            fea01_cmpar3 ~~ fea01_cmpar3

            fea03_cmpar1 ~~ fea03_cmpar1
            fea03_cmpar2 ~~ fea03_cmpar2
            fea03_cmpar3 ~~ fea03_cmpar3

            fea05_cmpar1 ~~ fea05_cmpar1
            fea05_cmpar2 ~~ fea05_cmpar2
            fea05_cmpar3 ~~ fea05_cmpar3

            fea07_cmpar1 ~~ fea07_cmpar1
            fea07_cmpar2 ~~ fea07_cmpar2
            fea07_cmpar3 ~~ fea07_cmpar3

            fea01_cmpar1 ~~ fea03_cmpar1
            fea01_cmpar2 ~~ fea03_cmpar2
            fea01_cmpar3 ~~ fea03_cmpar3

            fea01_cmpar1 ~~ fea05_cmpar1
            fea01_cmpar2 ~~ fea05_cmpar2
            fea01_cmpar3 ~~ fea05_cmpar3

            fea01_cmpar1 ~~ fea07_cmpar1
            fea01_cmpar2 ~~ fea07_cmpar2
            fea01_cmpar3 ~~ fea07_cmpar3

            fea03_cmpar1 ~~ fea05_cmpar1
            fea03_cmpar2 ~~ fea05_cmpar2
            fea03_cmpar3 ~~ fea05_cmpar3

            fea03_cmpar1 ~~ fea07_cmpar1
            fea03_cmpar2 ~~ fea07_cmpar2
            fea03_cmpar3 ~~ fea07_cmpar3

            fea05_cmpar1 ~~ fea07_cmpar1
            fea05_cmpar2 ~~ fea07_cmpar2
            fea05_cmpar3 ~~ fea07_cmpar3

            # Latent variable means
            cm01fea_lat_biv ~ 0*1
            cm03fea_lat_biv ~ 0*1
            cm05fea_lat_biv ~ 0*1
            cm07fea_lat_biv ~ 0*1
            
            # Latent variable variances and covariances
            cm01fea_lat_biv ~~ cm01fea_lat_biv
            cm03fea_lat_biv ~~ cm03fea_lat_biv
            cm05fea_lat_biv ~~ cm05fea_lat_biv
            cm07fea_lat_biv ~~ cm07fea_lat_biv
            
            # Level factor loadings
            fea_level_biv =~ 1*cm01fea_lat_biv + 1*cm03fea_lat_biv + 1*cm05fea_lat_biv + 1*cm07fea_lat_biv
            
            # Slope factor loadings
            fea_slope_biv =~ 0*cm01fea_lat_biv + 2*cm03fea_lat_biv + 4*cm05fea_lat_biv + 6*cm07fea_lat_biv
            
            # Means
            fea_level_biv ~ 0*1
            fea_slope_biv ~ 1
            
            # Variances
            fea_level_biv ~~ fea_level_biv
            fea_level_biv ~~ fea_slope_biv
            fea_slope_biv ~~ fea_slope_biv

            ## Define factors
            social01_lat =~ 1*collective_efficacy_w1 + lambdaB*neighborhood_cohesion_w1 + lambdaC*reciprocated_exchange_w1 + lambdaD*proximity_family_w1 + lambdaE*good_neighbors_w1
            social03_lat =~ 1*collective_efficacy_w3 + lambdaB*neighborhood_cohesion_w3 + lambdaC*reciprocated_exchange_w3 + lambdaD*proximity_family_w3 + lambdaE*good_neighbors_w3
            social05_lat =~ 1*collective_efficacy_w5 + lambdaB*neighborhood_cohesion_w5 + lambdaC*reciprocated_exchange_w5 + lambdaD*proximity_family_w5 + lambdaE*good_neighbors_w5
            social07_lat =~ 1*collective_efficacy_w7 + lambdaE*good_neighbors_w7
                      
            # Intercepts
            collective_efficacy_w1 ~ j1*1
            neighborhood_cohesion_w1 ~ j2*1
            reciprocated_exchange_w1 ~ j3*1
            proximity_family_w1 ~ j4*1
            good_neighbors_w1 ~ 1
                      
            collective_efficacy_w3 ~ j1*1
            neighborhood_cohesion_w3 ~ j2*1
            reciprocated_exchange_w3 ~ j3*1
            proximity_family_w3 ~ j4*1
            good_neighbors_w3 ~ 1
                      
            collective_efficacy_w5 ~ j1*1
            neighborhood_cohesion_w5 ~ j2*1
            reciprocated_exchange_w5 ~ j3*1
            proximity_family_w5 ~ j4*1
            good_neighbors_w5 ~ 1
                      
            collective_efficacy_w7 ~ j1*1
            good_neighbors_w7 ~ 1
                      
            # Unique variances and covariances
            collective_efficacy_w1 ~~ collective_efficacy_w1
            neighborhood_cohesion_w1 ~~ neighborhood_cohesion_w1
            reciprocated_exchange_w1 ~~ reciprocated_exchange_w1
            proximity_family_w1 ~~ proximity_family_w1
            good_neighbors_w1 ~~ good_neighbors_w1
                      
            collective_efficacy_w3 ~~ collective_efficacy_w3
            neighborhood_cohesion_w3 ~~ neighborhood_cohesion_w3
            reciprocated_exchange_w3 ~~ reciprocated_exchange_w3
            proximity_family_w3 ~~ proximity_family_w3
            good_neighbors_w3 ~~ good_neighbors_w3
                      
            collective_efficacy_w5 ~~ collective_efficacy_w5
            neighborhood_cohesion_w5 ~~ neighborhood_cohesion_w5
            reciprocated_exchange_w5 ~~ reciprocated_exchange_w5
            proximity_family_w5 ~~ proximity_family_w5
            good_neighbors_w5 ~~ good_neighbors_w5
                      
            collective_efficacy_w7 ~~ collective_efficacy_w7
            good_neighbors_w7 ~~ good_neighbors_w7
                      
            collective_efficacy_w1 ~~ collective_efficacy_w3
            neighborhood_cohesion_w1 ~~ neighborhood_cohesion_w3
            reciprocated_exchange_w1 ~~ reciprocated_exchange_w3
            proximity_family_w1 ~~ proximity_family_w3
            good_neighbors_w1 ~~ good_neighbors_w3
                      
            collective_efficacy_w1 ~~ collective_efficacy_w5
            neighborhood_cohesion_w1 ~~ neighborhood_cohesion_w5
            reciprocated_exchange_w1 ~~ reciprocated_exchange_w5
            proximity_family_w1 ~~ proximity_family_w5
            good_neighbors_w1 ~~ good_neighbors_w5
                      
            collective_efficacy_w1 ~~ collective_efficacy_w7
            good_neighbors_w1 ~~ good_neighbors_w7
                      
            collective_efficacy_w3 ~~ collective_efficacy_w5
            neighborhood_cohesion_w3 ~~ neighborhood_cohesion_w5
            reciprocated_exchange_w3 ~~ reciprocated_exchange_w5
            proximity_family_w3 ~~ proximity_family_w5
            good_neighbors_w3 ~~ good_neighbors_w5
                      
            collective_efficacy_w3 ~~ collective_efficacy_w7
            good_neighbors_w3 ~~ good_neighbors_w7
                      
            collective_efficacy_w5 ~~ collective_efficacy_w7
            good_neighbors_w5 ~~ good_neighbors_w7
                      
            # Latent variable means
            social01_lat ~ 0*1
            social03_lat ~ 0*1
            social05_lat ~ 0*1
            social07_lat ~ 0*1
                      
            # Latent variable variances and covariances
            social01_lat ~~ social01_lat
            social03_lat ~~ social03_lat
            social05_lat ~~ social05_lat
            social07_lat ~~ social07_lat

            # Level factor loadings
            social_level =~ 1*social01_lat + 1*social03_lat + 1*social05_lat + 1*social07_lat

            # Slope factor loadings
            social_slope =~ 0*social01_lat + 2*social03_lat + 4*social05_lat + 6*social07_lat

            # Means
            social_level ~ 0*1
            social_slope ~ 1
                      
            # Variances
            social_level ~~ social_level
            social_level ~~ social_slope
            social_slope ~~ social_slope
            
            # Bivariate
            social_level ~~ fea_level_biv
            social_slope ~~ fea_slope_biv
            social_level ~~ fea_slope_biv
            fea_level_biv ~~ social_slope'

fit_fea_socialcohesion_bivariate <- sem(fea_socialcohesion_bivariate, data=dat, missing = "ml")
summary(fit_fea_socialcohesion_bivariate, fit.measures=T, standardized = TRUE)

# Frustration and Institutional Resources

fru_institutionalresources_bivariate <- '
            # Define factors
            cm01fru_lat_biv =~ 1*fru01_cmpar1 + lambda2*fru01_cmpar2 + lambda3*fru01_cmpar3
            cm03fru_lat_biv =~ 1*fru03_cmpar1 + lambda2*fru03_cmpar2 + lambda3*fru03_cmpar3
            cm05fru_lat_biv =~ 1*fru05_cmpar1 + lambda2*fru05_cmpar2 + lambda3*fru05_cmpar3
            cm07fru_lat_biv =~ 1*fru07_cmpar1 + lambda2*fru07_cmpar2 + lambda3*fru07_cmpar3
            
            # Intercepts
            fru01_cmpar1 ~ i1*1
            fru01_cmpar2 ~ 1
            fru01_cmpar3 ~ i3*1
            
            fru03_cmpar1 ~ i1*1
            fru03_cmpar2 ~ 1
            fru03_cmpar3 ~ i3*1
            
            fru05_cmpar1 ~ i1*1
            fru05_cmpar2 ~ 1
            fru05_cmpar3 ~ i3*1

            fru07_cmpar1 ~ i1*1
            fru07_cmpar2 ~ 1
            fru07_cmpar3 ~ i3*1

            # Unique variances and covariances
            fru01_cmpar1 ~~ fru01_cmpar1
            fru01_cmpar2 ~~ fru01_cmpar2
            fru01_cmpar3 ~~ fru01_cmpar3

            fru03_cmpar1 ~~ fru03_cmpar1
            fru03_cmpar2 ~~ fru03_cmpar2
            fru03_cmpar3 ~~ fru03_cmpar3

            fru05_cmpar1 ~~ fru05_cmpar1
            fru05_cmpar2 ~~ fru05_cmpar2
            fru05_cmpar3 ~~ fru05_cmpar3

            fru07_cmpar1 ~~ fru07_cmpar1
            fru07_cmpar2 ~~ fru07_cmpar2
            fru07_cmpar3 ~~ fru07_cmpar3

            fru01_cmpar1 ~~ fru03_cmpar1
            fru01_cmpar2 ~~ fru03_cmpar2
            fru01_cmpar3 ~~ fru03_cmpar3

            fru01_cmpar1 ~~ fru05_cmpar1
            fru01_cmpar2 ~~ fru05_cmpar2
            fru01_cmpar3 ~~ fru05_cmpar3

            fru01_cmpar1 ~~ fru07_cmpar1
            fru01_cmpar2 ~~ fru07_cmpar2
            fru01_cmpar3 ~~ fru07_cmpar3

            fru03_cmpar1 ~~ fru05_cmpar1
            fru03_cmpar2 ~~ fru05_cmpar2
            fru03_cmpar3 ~~ fru05_cmpar3

            fru03_cmpar1 ~~ fru07_cmpar1
            fru03_cmpar2 ~~ fru07_cmpar2
            fru03_cmpar3 ~~ fru07_cmpar3

            fru05_cmpar1 ~~ fru07_cmpar1
            fru05_cmpar2 ~~ fru07_cmpar2
            fru05_cmpar3 ~~ fru07_cmpar3

            # Latent variable means
            cm01fru_lat_biv ~ 0*1
            cm03fru_lat_biv ~ 0*1
            cm05fru_lat_biv ~ 0*1
            cm07fru_lat_biv ~ 0*1
            
            # Latent variable variances and covariances
            cm01fru_lat_biv ~~ cm01fru_lat_biv
            cm03fru_lat_biv ~~ cm03fru_lat_biv
            cm05fru_lat_biv ~~ cm05fru_lat_biv
            cm07fru_lat_biv ~~ cm07fru_lat_biv
            
            # Level factor loadings
            fru_level_biv =~ 1*cm01fru_lat_biv + 1*cm03fru_lat_biv + 1*cm05fru_lat_biv + 1*cm07fru_lat_biv
            
            # Slope factor loadings
            fru_slope_biv =~ 0*cm01fru_lat_biv + 2*cm03fru_lat_biv + 4*cm05fru_lat_biv + 6*cm07fru_lat_biv
            
            # Means
            fru_level_biv ~ 0*1
            fru_slope_biv ~ 1
            
            # Variances
            fru_level_biv ~~ fru_level_biv
            fru_level_biv ~~ fru_slope_biv
            fru_slope_biv ~~ fru_slope_biv
            
            ## Define factors
            resources01_lat =~ 1*neighborhood_quality_w1 + lambdaB*criminal_events_w1 + lambdaC*parents_actions_w1 + lambdaD*interviewer_ratings_w1
            resources03_lat =~ 1*neighborhood_quality_w3 + lambdaB*criminal_events_w3 + lambdaC*parents_actions_w3 + lambdaD*interviewer_ratings_w3
            resources05_lat =~ 1*neighborhood_quality_w5 + lambdaB*criminal_events_w5 + lambdaC*parents_actions_w5 + lambdaD*interviewer_ratings_w5
            resources07_lat =~ 1*neighborhood_quality_w7 + lambdaB*criminal_events_w7 + lambdaD*interviewer_ratings_w7
                                  
            # Intercepts
            neighborhood_quality_w1 ~ 1
            criminal_events_w1 ~ j2*1
            parents_actions_w1 ~ 1
            interviewer_ratings_w1 ~ j4*1
            
            neighborhood_quality_w3 ~ 1
            criminal_events_w3 ~ j2*1
            parents_actions_w3 ~ 1
            interviewer_ratings_w3 ~ j4*1
                                  
            neighborhood_quality_w5 ~ 1
            criminal_events_w5 ~ j2*1
            parents_actions_w5 ~ 1
            interviewer_ratings_w5 ~ j4*1
                                  
            neighborhood_quality_w7 ~ 1
            criminal_events_w7 ~ j2*1
            interviewer_ratings_w7 ~ j4*1
                                  
            # Unique variances and covariances
            neighborhood_quality_w1 ~~ neighborhood_quality_w1
            criminal_events_w1 ~~ criminal_events_w1
            parents_actions_w1 ~~ parents_actions_w1
            interviewer_ratings_w1 ~~ interviewer_ratings_w1
                                  
            neighborhood_quality_w3 ~~ neighborhood_quality_w3
            criminal_events_w3 ~~ criminal_events_w3
            parents_actions_w3 ~~ parents_actions_w3
            interviewer_ratings_w3 ~~ interviewer_ratings_w3
                                  
            neighborhood_quality_w5 ~~ neighborhood_quality_w5
            criminal_events_w5 ~~ criminal_events_w5
            parents_actions_w5 ~~ parents_actions_w5
            interviewer_ratings_w5 ~~ interviewer_ratings_w5
                                  
            neighborhood_quality_w7 ~~ neighborhood_quality_w7
            criminal_events_w7 ~~ criminal_events_w7
            interviewer_ratings_w7 ~~ interviewer_ratings_w7
                                  
            neighborhood_quality_w1 ~~ neighborhood_quality_w3
            criminal_events_w1 ~~ criminal_events_w3
            parents_actions_w1 ~~ parents_actions_w3
            interviewer_ratings_w1 ~~ interviewer_ratings_w3
                      
            neighborhood_quality_w1 ~~ neighborhood_quality_w5
            criminal_events_w1 ~~ criminal_events_w5
            parents_actions_w1 ~~ parents_actions_w5
            interviewer_ratings_w1 ~~ interviewer_ratings_w5
                                  
            neighborhood_quality_w1 ~~ neighborhood_quality_w7
            criminal_events_w1 ~~ criminal_events_w7
            interviewer_ratings_w1 ~~ interviewer_ratings_w7
            
            neighborhood_quality_w3 ~~ neighborhood_quality_w5
            criminal_events_w3 ~~ criminal_events_w5
            parents_actions_w3 ~~ parents_actions_w5
            interviewer_ratings_w3 ~~ interviewer_ratings_w5
            
            neighborhood_quality_w3 ~~ neighborhood_quality_w7
            criminal_events_w3 ~~ criminal_events_w7
            interviewer_ratings_w3 ~~ interviewer_ratings_w7
            
            neighborhood_quality_w5 ~~ neighborhood_quality_w7
            criminal_events_w5 ~~ criminal_events_w7
            interviewer_ratings_w5 ~~ interviewer_ratings_w7
                                  
            # Latent variable means
            resources01_lat ~ 0*1
            resources03_lat ~ 0*1
            resources05_lat ~ 0*1
            resources07_lat ~ 0*1
                                  
            # Latent variable variances
            resources01_lat ~~ resources01_lat
            resources03_lat ~~ resources03_lat
            resources05_lat ~~ resources05_lat
            resources07_lat ~~ resources07_lat
                                  
            # Level factor loadings
            resources_level =~ 1*resources01_lat + 1*resources03_lat + 1*resources05_lat + 1*resources07_lat
            
            # Slope factor loadings
            resources_slope =~ 0*resources01_lat + 2*resources03_lat + 4*resources05_lat + 6*resources07_lat
            
            # Means
            resources_level ~ 0*1
            resources_slope ~ 1
                                  
            # Variances
            resources_level ~~ resources_level
            resources_level ~~ resources_slope
            resources_slope ~~ resources_slope
            
            # Bivariate
            resources_level ~~ fru_level_biv
            resources_slope ~~ fru_slope_biv
            resources_level ~~ fru_slope_biv
            fru_level_biv ~~ resources_slope'

fit_fru_institutionalresources_bivariate <- sem(fru_institutionalresources_bivariate, data=dat, missing = "ml")
summary(fit_fru_institutionalresources_bivariate, fit.measures=T, standardized = TRUE)

# Frustration and Social Cohesion

fru_socialcohesion_bivariate <- '
            # Define factors
            cm01fru_lat_biv =~ 1*fru01_cmpar1 + lambda2*fru01_cmpar2 + lambda3*fru01_cmpar3
            cm03fru_lat_biv =~ 1*fru03_cmpar1 + lambda2*fru03_cmpar2 + lambda3*fru03_cmpar3
            cm05fru_lat_biv =~ 1*fru05_cmpar1 + lambda2*fru05_cmpar2 + lambda3*fru05_cmpar3
            cm07fru_lat_biv =~ 1*fru07_cmpar1 + lambda2*fru07_cmpar2 + lambda3*fru07_cmpar3
            
            # Intercepts
            fru01_cmpar1 ~ i1*1
            fru01_cmpar2 ~ 1
            fru01_cmpar3 ~ i3*1
            
            fru03_cmpar1 ~ i1*1
            fru03_cmpar2 ~ 1
            fru03_cmpar3 ~ i3*1
            
            fru05_cmpar1 ~ i1*1
            fru05_cmpar2 ~ 1
            fru05_cmpar3 ~ i3*1

            fru07_cmpar1 ~ i1*1
            fru07_cmpar2 ~ 1
            fru07_cmpar3 ~ i3*1

            # Unique variances and covariances
            fru01_cmpar1 ~~ fru01_cmpar1
            fru01_cmpar2 ~~ fru01_cmpar2
            fru01_cmpar3 ~~ fru01_cmpar3

            fru03_cmpar1 ~~ fru03_cmpar1
            fru03_cmpar2 ~~ fru03_cmpar2
            fru03_cmpar3 ~~ fru03_cmpar3

            fru05_cmpar1 ~~ fru05_cmpar1
            fru05_cmpar2 ~~ fru05_cmpar2
            fru05_cmpar3 ~~ fru05_cmpar3

            fru07_cmpar1 ~~ fru07_cmpar1
            fru07_cmpar2 ~~ fru07_cmpar2
            fru07_cmpar3 ~~ fru07_cmpar3

            fru01_cmpar1 ~~ fru03_cmpar1
            fru01_cmpar2 ~~ fru03_cmpar2
            fru01_cmpar3 ~~ fru03_cmpar3

            fru01_cmpar1 ~~ fru05_cmpar1
            fru01_cmpar2 ~~ fru05_cmpar2
            fru01_cmpar3 ~~ fru05_cmpar3

            fru01_cmpar1 ~~ fru07_cmpar1
            fru01_cmpar2 ~~ fru07_cmpar2
            fru01_cmpar3 ~~ fru07_cmpar3

            fru03_cmpar1 ~~ fru05_cmpar1
            fru03_cmpar2 ~~ fru05_cmpar2
            fru03_cmpar3 ~~ fru05_cmpar3

            fru03_cmpar1 ~~ fru07_cmpar1
            fru03_cmpar2 ~~ fru07_cmpar2
            fru03_cmpar3 ~~ fru07_cmpar3

            fru05_cmpar1 ~~ fru07_cmpar1
            fru05_cmpar2 ~~ fru07_cmpar2
            fru05_cmpar3 ~~ fru07_cmpar3

            # Latent variable means
            cm01fru_lat_biv ~ 0*1
            cm03fru_lat_biv ~ 0*1
            cm05fru_lat_biv ~ 0*1
            cm07fru_lat_biv ~ 0*1
            
            # Latent variable variances and covariances
            cm01fru_lat_biv ~~ cm01fru_lat_biv
            cm03fru_lat_biv ~~ cm03fru_lat_biv
            cm05fru_lat_biv ~~ cm05fru_lat_biv
            cm07fru_lat_biv ~~ cm07fru_lat_biv
            
            # Level factor loadings
            fru_level_biv =~ 1*cm01fru_lat_biv + 1*cm03fru_lat_biv + 1*cm05fru_lat_biv + 1*cm07fru_lat_biv
            
            # Slope factor loadings
            fru_slope_biv =~ 0*cm01fru_lat_biv + 2*cm03fru_lat_biv + 4*cm05fru_lat_biv + 6*cm07fru_lat_biv
            
            # Means
            fru_level_biv ~ 0*1
            fru_slope_biv ~ 1
            
            # Variances
            fru_level_biv ~~ fru_level_biv
            fru_level_biv ~~ fru_slope_biv
            fru_slope_biv ~~ fru_slope_biv

            ## Define factors
            social01_lat =~ 1*collective_efficacy_w1 + lambdaB*neighborhood_cohesion_w1 + lambdaC*reciprocated_exchange_w1 + lambdaD*proximity_family_w1 + lambdaE*good_neighbors_w1
            social03_lat =~ 1*collective_efficacy_w3 + lambdaB*neighborhood_cohesion_w3 + lambdaC*reciprocated_exchange_w3 + lambdaD*proximity_family_w3 + lambdaE*good_neighbors_w3
            social05_lat =~ 1*collective_efficacy_w5 + lambdaB*neighborhood_cohesion_w5 + lambdaC*reciprocated_exchange_w5 + lambdaD*proximity_family_w5 + lambdaE*good_neighbors_w5
            social07_lat =~ 1*collective_efficacy_w7 + lambdaE*good_neighbors_w7
                      
            # Intercepts
            collective_efficacy_w1 ~ j1*1
            neighborhood_cohesion_w1 ~ j2*1
            reciprocated_exchange_w1 ~ j3*1
            proximity_family_w1 ~ j4*1
            good_neighbors_w1 ~ 1
                      
            collective_efficacy_w3 ~ j1*1
            neighborhood_cohesion_w3 ~ j2*1
            reciprocated_exchange_w3 ~ j3*1
            proximity_family_w3 ~ j4*1
            good_neighbors_w3 ~ 1
                      
            collective_efficacy_w5 ~ j1*1
            neighborhood_cohesion_w5 ~ j2*1
            reciprocated_exchange_w5 ~ j3*1
            proximity_family_w5 ~ j4*1
            good_neighbors_w5 ~ 1
                      
            collective_efficacy_w7 ~ j1*1
            good_neighbors_w7 ~ 1
                      
            # Unique variances and covariances
            collective_efficacy_w1 ~~ collective_efficacy_w1
            neighborhood_cohesion_w1 ~~ neighborhood_cohesion_w1
            reciprocated_exchange_w1 ~~ reciprocated_exchange_w1
            proximity_family_w1 ~~ proximity_family_w1
            good_neighbors_w1 ~~ good_neighbors_w1
                      
            collective_efficacy_w3 ~~ collective_efficacy_w3
            neighborhood_cohesion_w3 ~~ neighborhood_cohesion_w3
            reciprocated_exchange_w3 ~~ reciprocated_exchange_w3
            proximity_family_w3 ~~ proximity_family_w3
            good_neighbors_w3 ~~ good_neighbors_w3
                      
            collective_efficacy_w5 ~~ collective_efficacy_w5
            neighborhood_cohesion_w5 ~~ neighborhood_cohesion_w5
            reciprocated_exchange_w5 ~~ reciprocated_exchange_w5
            proximity_family_w5 ~~ proximity_family_w5
            good_neighbors_w5 ~~ good_neighbors_w5
                      
            collective_efficacy_w7 ~~ collective_efficacy_w7
            good_neighbors_w7 ~~ good_neighbors_w7
                      
            collective_efficacy_w1 ~~ collective_efficacy_w3
            neighborhood_cohesion_w1 ~~ neighborhood_cohesion_w3
            reciprocated_exchange_w1 ~~ reciprocated_exchange_w3
            proximity_family_w1 ~~ proximity_family_w3
            good_neighbors_w1 ~~ good_neighbors_w3
                      
            collective_efficacy_w1 ~~ collective_efficacy_w5
            neighborhood_cohesion_w1 ~~ neighborhood_cohesion_w5
            reciprocated_exchange_w1 ~~ reciprocated_exchange_w5
            proximity_family_w1 ~~ proximity_family_w5
            good_neighbors_w1 ~~ good_neighbors_w5
                      
            collective_efficacy_w1 ~~ collective_efficacy_w7
            good_neighbors_w1 ~~ good_neighbors_w7
                      
            collective_efficacy_w3 ~~ collective_efficacy_w5
            neighborhood_cohesion_w3 ~~ neighborhood_cohesion_w5
            reciprocated_exchange_w3 ~~ reciprocated_exchange_w5
            proximity_family_w3 ~~ proximity_family_w5
            good_neighbors_w3 ~~ good_neighbors_w5
                      
            collective_efficacy_w3 ~~ collective_efficacy_w7
            good_neighbors_w3 ~~ good_neighbors_w7
                      
            collective_efficacy_w5 ~~ collective_efficacy_w7
            good_neighbors_w5 ~~ good_neighbors_w7
                      
            # Latent variable means
            social01_lat ~ 0*1
            social03_lat ~ 0*1
            social05_lat ~ 0*1
            social07_lat ~ 0*1
                      
            # Latent variable variances and covariances
            social01_lat ~~ social01_lat
            social03_lat ~~ social03_lat
            social05_lat ~~ social05_lat
            social07_lat ~~ social07_lat

            # Level factor loadings
            social_level =~ 1*social01_lat + 1*social03_lat + 1*social05_lat + 1*social07_lat

            # Slope factor loadings
            social_slope =~ 0*social01_lat + 2*social03_lat + 4*social05_lat + 6*social07_lat

            # Means
            social_level ~ 0*1
            social_slope ~ 1
                      
            # Variances
            social_level ~~ social_level
            social_level ~~ social_slope
            social_slope ~~ social_slope
            
            # Bivariate
            social_level ~~ fru_level_biv
            social_slope ~~ fru_slope_biv
            social_level ~~ fru_slope_biv
            fru_level_biv ~~ social_slope'

fit_fru_socialcohesion_bivariate <- sem(fru_socialcohesion_bivariate, data=dat, missing = "ml")
summary(fit_fru_socialcohesion_bivariate, fit.measures=T, standardized = TRUE)

# Aggression and Institutional Resources

agg_institutionalresources_bivariate <- '
            # Define factors
            cm01agg_lat_biv =~ 1*agg01_cmpar1 + lambda2*agg01_cmpar2 + lambda3*agg01_cmpar3
            cm03agg_lat_biv =~ 1*agg03_cmpar1 + lambda2*agg03_cmpar2 + lambda3*agg03_cmpar3
            cm05agg_lat_biv =~ 1*agg05_cmpar1 + lambda2*agg05_cmpar2 + lambda3*agg05_cmpar3
            cm07agg_lat_biv =~ 1*agg07_cmpar1 + lambda2*agg07_cmpar2 + lambda3*agg07_cmpar3
            
            # Intercepts
            agg01_cmpar1 ~ i1*1
            agg01_cmpar2 ~ i2*1
            agg01_cmpar3 ~ 1
            
            agg03_cmpar1 ~ i1*1
            agg03_cmpar2 ~ i2*1
            agg03_cmpar3 ~ 1
            
            agg05_cmpar1 ~ i1*1
            agg05_cmpar2 ~ i2*1
            agg05_cmpar3 ~ 1

            agg07_cmpar1 ~ i1*1
            agg07_cmpar2 ~ i2*1
            agg07_cmpar3 ~ 1

            # Unique variances and covariances
            agg01_cmpar1 ~~ agg01_cmpar1
            agg01_cmpar2 ~~ agg01_cmpar2
            agg01_cmpar3 ~~ agg01_cmpar3

            agg03_cmpar1 ~~ agg03_cmpar1
            agg03_cmpar2 ~~ agg03_cmpar2
            agg03_cmpar3 ~~ agg03_cmpar3

            agg05_cmpar1 ~~ agg05_cmpar1
            agg05_cmpar2 ~~ agg05_cmpar2
            agg05_cmpar3 ~~ agg05_cmpar3

            agg07_cmpar1 ~~ agg07_cmpar1
            agg07_cmpar2 ~~ agg07_cmpar2
            agg07_cmpar3 ~~ agg07_cmpar3

            agg01_cmpar1 ~~ agg03_cmpar1
            agg01_cmpar2 ~~ agg03_cmpar2
            agg01_cmpar3 ~~ agg03_cmpar3

            agg01_cmpar1 ~~ agg05_cmpar1
            agg01_cmpar2 ~~ agg05_cmpar2
            agg01_cmpar3 ~~ agg05_cmpar3

            agg01_cmpar1 ~~ agg07_cmpar1
            agg01_cmpar2 ~~ agg07_cmpar2
            agg01_cmpar3 ~~ agg07_cmpar3

            agg03_cmpar1 ~~ agg05_cmpar1
            agg03_cmpar2 ~~ agg05_cmpar2
            agg03_cmpar3 ~~ agg05_cmpar3

            agg03_cmpar1 ~~ agg07_cmpar1
            agg03_cmpar2 ~~ agg07_cmpar2
            agg03_cmpar3 ~~ agg07_cmpar3

            agg05_cmpar1 ~~ agg07_cmpar1
            agg05_cmpar2 ~~ agg07_cmpar2
            agg05_cmpar3 ~~ agg07_cmpar3

            # Latent variable means
            cm01agg_lat_biv ~ 0*1
            cm03agg_lat_biv ~ 0*1
            cm05agg_lat_biv ~ 0*1
            cm07agg_lat_biv ~ 0*1
            
            # Latent variable variances and covariances
            cm01agg_lat_biv ~~ cm01agg_lat_biv
            cm03agg_lat_biv ~~ cm03agg_lat_biv
            cm05agg_lat_biv ~~ cm05agg_lat_biv
            cm07agg_lat_biv ~~ cm07agg_lat_biv
            
            # Level factor loadings
            agg_level_biv =~ 1*cm01agg_lat_biv + 1*cm03agg_lat_biv + 1*cm05agg_lat_biv + 1*cm07agg_lat_biv
            
            # Means
            agg_level_biv ~ 0*1

            # Variances
            agg_level_biv ~~ agg_level_biv
            
            ## Define factors
            resources01_lat =~ 1*neighborhood_quality_w1 + lambdaB*criminal_events_w1 + lambdaC*parents_actions_w1 + lambdaD*interviewer_ratings_w1
            resources03_lat =~ 1*neighborhood_quality_w3 + lambdaB*criminal_events_w3 + lambdaC*parents_actions_w3 + lambdaD*interviewer_ratings_w3
            resources05_lat =~ 1*neighborhood_quality_w5 + lambdaB*criminal_events_w5 + lambdaC*parents_actions_w5 + lambdaD*interviewer_ratings_w5
            resources07_lat =~ 1*neighborhood_quality_w7 + lambdaB*criminal_events_w7 + lambdaD*interviewer_ratings_w7
                                  
            # Intercepts
            neighborhood_quality_w1 ~ 1
            criminal_events_w1 ~ j2*1
            parents_actions_w1 ~ 1
            interviewer_ratings_w1 ~ j4*1
            
            neighborhood_quality_w3 ~ 1
            criminal_events_w3 ~ j2*1
            parents_actions_w3 ~ 1
            interviewer_ratings_w3 ~ j4*1
                                  
            neighborhood_quality_w5 ~ 1
            criminal_events_w5 ~ j2*1
            parents_actions_w5 ~ 1
            interviewer_ratings_w5 ~ j4*1
                                  
            neighborhood_quality_w7 ~ 1
            criminal_events_w7 ~ j2*1
            interviewer_ratings_w7 ~ j4*1
                                  
            # Unique variances and covariances
            neighborhood_quality_w1 ~~ neighborhood_quality_w1
            criminal_events_w1 ~~ criminal_events_w1
            parents_actions_w1 ~~ parents_actions_w1
            interviewer_ratings_w1 ~~ interviewer_ratings_w1
                                  
            neighborhood_quality_w3 ~~ neighborhood_quality_w3
            criminal_events_w3 ~~ criminal_events_w3
            parents_actions_w3 ~~ parents_actions_w3
            interviewer_ratings_w3 ~~ interviewer_ratings_w3
                                  
            neighborhood_quality_w5 ~~ neighborhood_quality_w5
            criminal_events_w5 ~~ criminal_events_w5
            parents_actions_w5 ~~ parents_actions_w5
            interviewer_ratings_w5 ~~ interviewer_ratings_w5
                                  
            neighborhood_quality_w7 ~~ neighborhood_quality_w7
            criminal_events_w7 ~~ criminal_events_w7
            interviewer_ratings_w7 ~~ interviewer_ratings_w7
                                  
            neighborhood_quality_w1 ~~ neighborhood_quality_w3
            criminal_events_w1 ~~ criminal_events_w3
            parents_actions_w1 ~~ parents_actions_w3
            interviewer_ratings_w1 ~~ interviewer_ratings_w3
                      
            neighborhood_quality_w1 ~~ neighborhood_quality_w5
            criminal_events_w1 ~~ criminal_events_w5
            parents_actions_w1 ~~ parents_actions_w5
            interviewer_ratings_w1 ~~ interviewer_ratings_w5
                                  
            neighborhood_quality_w1 ~~ neighborhood_quality_w7
            criminal_events_w1 ~~ criminal_events_w7
            interviewer_ratings_w1 ~~ interviewer_ratings_w7
            
            neighborhood_quality_w3 ~~ neighborhood_quality_w5
            criminal_events_w3 ~~ criminal_events_w5
            parents_actions_w3 ~~ parents_actions_w5
            interviewer_ratings_w3 ~~ interviewer_ratings_w5
            
            neighborhood_quality_w3 ~~ neighborhood_quality_w7
            criminal_events_w3 ~~ criminal_events_w7
            interviewer_ratings_w3 ~~ interviewer_ratings_w7
            
            neighborhood_quality_w5 ~~ neighborhood_quality_w7
            criminal_events_w5 ~~ criminal_events_w7
            interviewer_ratings_w5 ~~ interviewer_ratings_w7
                                  
            # Latent variable means
            resources01_lat ~ 0*1
            resources03_lat ~ 0*1
            resources05_lat ~ 0*1
            resources07_lat ~ 0*1
                                  
            # Latent variable variances
            resources01_lat ~~ resources01_lat
            resources03_lat ~~ resources03_lat
            resources05_lat ~~ resources05_lat
            resources07_lat ~~ resources07_lat
                                  
            # Level factor loadings
            resources_level =~ 1*resources01_lat + 1*resources03_lat + 1*resources05_lat + 1*resources07_lat
            
            # Slope factor loadings
            resources_slope =~ 0*resources01_lat + 2*resources03_lat + 4*resources05_lat + 6*resources07_lat
            
            # Means
            resources_level ~ 0*1
            resources_slope ~ 1
                                  
            # Variances
            resources_level ~~ resources_level
            resources_level ~~ resources_slope
            resources_slope ~~ resources_slope
            
            # Bivariate
            resources_level ~~ agg_level_biv
            agg_level_biv ~~ resources_slope'

fit_agg_institutionalresources_bivariate <- sem(agg_institutionalresources_bivariate, data=dat, missing = "ml")
summary(fit_agg_institutionalresources_bivariate, fit.measures=T, standardized = TRUE)

# Aggression and Social Cohesion

agg_socialcohesion_bivariate <- '
            # Define factors
            cm01agg_lat_biv =~ 1*agg01_cmpar1 + lambda2*agg01_cmpar2 + lambda3*agg01_cmpar3
            cm03agg_lat_biv =~ 1*agg03_cmpar1 + lambda2*agg03_cmpar2 + lambda3*agg03_cmpar3
            cm05agg_lat_biv =~ 1*agg05_cmpar1 + lambda2*agg05_cmpar2 + lambda3*agg05_cmpar3
            cm07agg_lat_biv =~ 1*agg07_cmpar1 + lambda2*agg07_cmpar2 + lambda3*agg07_cmpar3
            
            # Intercepts
            agg01_cmpar1 ~ i1*1
            agg01_cmpar2 ~ i2*1
            agg01_cmpar3 ~ 1
            
            agg03_cmpar1 ~ i1*1
            agg03_cmpar2 ~ i2*1
            agg03_cmpar3 ~ 1
            
            agg05_cmpar1 ~ i1*1
            agg05_cmpar2 ~ i2*1
            agg05_cmpar3 ~ 1

            agg07_cmpar1 ~ i1*1
            agg07_cmpar2 ~ i2*1
            agg07_cmpar3 ~ 1

            # Unique variances and covariances
            agg01_cmpar1 ~~ agg01_cmpar1
            agg01_cmpar2 ~~ agg01_cmpar2
            agg01_cmpar3 ~~ agg01_cmpar3

            agg03_cmpar1 ~~ agg03_cmpar1
            agg03_cmpar2 ~~ agg03_cmpar2
            agg03_cmpar3 ~~ agg03_cmpar3

            agg05_cmpar1 ~~ agg05_cmpar1
            agg05_cmpar2 ~~ agg05_cmpar2
            agg05_cmpar3 ~~ agg05_cmpar3

            agg07_cmpar1 ~~ agg07_cmpar1
            agg07_cmpar2 ~~ agg07_cmpar2
            agg07_cmpar3 ~~ agg07_cmpar3

            agg01_cmpar1 ~~ agg03_cmpar1
            agg01_cmpar2 ~~ agg03_cmpar2
            agg01_cmpar3 ~~ agg03_cmpar3

            agg01_cmpar1 ~~ agg05_cmpar1
            agg01_cmpar2 ~~ agg05_cmpar2
            agg01_cmpar3 ~~ agg05_cmpar3

            agg01_cmpar1 ~~ agg07_cmpar1
            agg01_cmpar2 ~~ agg07_cmpar2
            agg01_cmpar3 ~~ agg07_cmpar3

            agg03_cmpar1 ~~ agg05_cmpar1
            agg03_cmpar2 ~~ agg05_cmpar2
            agg03_cmpar3 ~~ agg05_cmpar3

            agg03_cmpar1 ~~ agg07_cmpar1
            agg03_cmpar2 ~~ agg07_cmpar2
            agg03_cmpar3 ~~ agg07_cmpar3

            agg05_cmpar1 ~~ agg07_cmpar1
            agg05_cmpar2 ~~ agg07_cmpar2
            agg05_cmpar3 ~~ agg07_cmpar3

            # Latent variable means
            cm01agg_lat_biv ~ 0*1
            cm03agg_lat_biv ~ 0*1
            cm05agg_lat_biv ~ 0*1
            cm07agg_lat_biv ~ 0*1
            
            # Latent variable variances and covariances
            cm01agg_lat_biv ~~ cm01agg_lat_biv
            cm03agg_lat_biv ~~ cm03agg_lat_biv
            cm05agg_lat_biv ~~ cm05agg_lat_biv
            cm07agg_lat_biv ~~ cm07agg_lat_biv
            
            # Level factor loadings
            agg_level_biv =~ 1*cm01agg_lat_biv + 1*cm03agg_lat_biv + 1*cm05agg_lat_biv + 1*cm07agg_lat_biv
            
            # Means
            agg_level_biv ~ 0*1

            # Variances
            agg_level_biv ~~ agg_level_biv

            ## Define factors
            social01_lat =~ 1*collective_efficacy_w1 + lambdaB*neighborhood_cohesion_w1 + lambdaC*reciprocated_exchange_w1 + lambdaD*proximity_family_w1 + lambdaE*good_neighbors_w1
            social03_lat =~ 1*collective_efficacy_w3 + lambdaB*neighborhood_cohesion_w3 + lambdaC*reciprocated_exchange_w3 + lambdaD*proximity_family_w3 + lambdaE*good_neighbors_w3
            social05_lat =~ 1*collective_efficacy_w5 + lambdaB*neighborhood_cohesion_w5 + lambdaC*reciprocated_exchange_w5 + lambdaD*proximity_family_w5 + lambdaE*good_neighbors_w5
            social07_lat =~ 1*collective_efficacy_w7 + lambdaE*good_neighbors_w7
                      
            # Intercepts
            collective_efficacy_w1 ~ j1*1
            neighborhood_cohesion_w1 ~ j2*1
            reciprocated_exchange_w1 ~ j3*1
            proximity_family_w1 ~ j4*1
            good_neighbors_w1 ~ 1
                      
            collective_efficacy_w3 ~ j1*1
            neighborhood_cohesion_w3 ~ j2*1
            reciprocated_exchange_w3 ~ j3*1
            proximity_family_w3 ~ j4*1
            good_neighbors_w3 ~ 1
                      
            collective_efficacy_w5 ~ j1*1
            neighborhood_cohesion_w5 ~ j2*1
            reciprocated_exchange_w5 ~ j3*1
            proximity_family_w5 ~ j4*1
            good_neighbors_w5 ~ 1
                      
            collective_efficacy_w7 ~ j1*1
            good_neighbors_w7 ~ 1
                      
            # Unique variances and covariances
            collective_efficacy_w1 ~~ collective_efficacy_w1
            neighborhood_cohesion_w1 ~~ neighborhood_cohesion_w1
            reciprocated_exchange_w1 ~~ reciprocated_exchange_w1
            proximity_family_w1 ~~ proximity_family_w1
            good_neighbors_w1 ~~ good_neighbors_w1
                      
            collective_efficacy_w3 ~~ collective_efficacy_w3
            neighborhood_cohesion_w3 ~~ neighborhood_cohesion_w3
            reciprocated_exchange_w3 ~~ reciprocated_exchange_w3
            proximity_family_w3 ~~ proximity_family_w3
            good_neighbors_w3 ~~ good_neighbors_w3
                      
            collective_efficacy_w5 ~~ collective_efficacy_w5
            neighborhood_cohesion_w5 ~~ neighborhood_cohesion_w5
            reciprocated_exchange_w5 ~~ reciprocated_exchange_w5
            proximity_family_w5 ~~ proximity_family_w5
            good_neighbors_w5 ~~ good_neighbors_w5
                      
            collective_efficacy_w7 ~~ collective_efficacy_w7
            good_neighbors_w7 ~~ good_neighbors_w7
                      
            collective_efficacy_w1 ~~ collective_efficacy_w3
            neighborhood_cohesion_w1 ~~ neighborhood_cohesion_w3
            reciprocated_exchange_w1 ~~ reciprocated_exchange_w3
            proximity_family_w1 ~~ proximity_family_w3
            good_neighbors_w1 ~~ good_neighbors_w3
                      
            collective_efficacy_w1 ~~ collective_efficacy_w5
            neighborhood_cohesion_w1 ~~ neighborhood_cohesion_w5
            reciprocated_exchange_w1 ~~ reciprocated_exchange_w5
            proximity_family_w1 ~~ proximity_family_w5
            good_neighbors_w1 ~~ good_neighbors_w5
                      
            collective_efficacy_w1 ~~ collective_efficacy_w7
            good_neighbors_w1 ~~ good_neighbors_w7
                      
            collective_efficacy_w3 ~~ collective_efficacy_w5
            neighborhood_cohesion_w3 ~~ neighborhood_cohesion_w5
            reciprocated_exchange_w3 ~~ reciprocated_exchange_w5
            proximity_family_w3 ~~ proximity_family_w5
            good_neighbors_w3 ~~ good_neighbors_w5
                      
            collective_efficacy_w3 ~~ collective_efficacy_w7
            good_neighbors_w3 ~~ good_neighbors_w7
                      
            collective_efficacy_w5 ~~ collective_efficacy_w7
            good_neighbors_w5 ~~ good_neighbors_w7
                      
            # Latent variable means
            social01_lat ~ 0*1
            social03_lat ~ 0*1
            social05_lat ~ 0*1
            social07_lat ~ 0*1
                      
            # Latent variable variances and covariances
            social01_lat ~~ social01_lat
            social03_lat ~~ social03_lat
            social05_lat ~~ social05_lat
            social07_lat ~~ social07_lat

            # Level factor loadings
            social_level =~ 1*social01_lat + 1*social03_lat + 1*social05_lat + 1*social07_lat

            # Slope factor loadings
            social_slope =~ 0*social01_lat + 2*social03_lat + 4*social05_lat + 6*social07_lat

            # Means
            social_level ~ 0*1
            social_slope ~ 1
                      
            # Variances
            social_level ~~ social_level
            social_level ~~ social_slope
            social_slope ~~ social_slope
            
            # Bivariate
            social_level ~~ agg_level_biv
            agg_level_biv ~~ social_slope'

fit_agg_socialcohesion_bivariate <- sem(agg_socialcohesion_bivariate, data=dat, missing = "ml")
summary(fit_agg_socialcohesion_bivariate, fit.measures=T, standardized = TRUE)

# Depressed Mood and Institutional Resources

dep_institutionalresources_bivariate <- '
            # Define factors
            cm01dep_lat_biv =~ 1*dep01_cmpar1 + lambda2*dep01_cmpar2 + lambda3*dep01_cmpar3
            cm03dep_lat_biv =~ 1*dep03_cmpar1 + lambda2*dep03_cmpar2 + lambda3*dep03_cmpar3
            cm05dep_lat_biv =~ 1*dep05_cmpar1 + lambda2*dep05_cmpar2 + lambda3*dep05_cmpar3
            cm07dep_lat_biv =~ 1*dep07_cmpar1 + lambda2*dep07_cmpar2 + lambda3*dep07_cmpar3
            
            # Intercepts
            dep01_cmpar1 ~ i1*1
            dep01_cmpar2 ~ i2*1
            dep01_cmpar3 ~ 1
            
            dep03_cmpar1 ~ i1*1
            dep03_cmpar2 ~ i2*1
            dep03_cmpar3 ~ 1
            
            dep05_cmpar1 ~ i1*1
            dep05_cmpar2 ~ i2*1
            dep05_cmpar3 ~ 1

            dep07_cmpar1 ~ i1*1
            dep07_cmpar2 ~ i2*1
            dep07_cmpar3 ~ 1

            # Unique variances and covariances
            dep01_cmpar1 ~~ dep01_cmpar1
            dep01_cmpar2 ~~ dep01_cmpar2
            dep01_cmpar3 ~~ dep01_cmpar3

            dep03_cmpar1 ~~ dep03_cmpar1
            dep03_cmpar2 ~~ dep03_cmpar2
            dep03_cmpar3 ~~ dep03_cmpar3

            dep05_cmpar1 ~~ dep05_cmpar1
            dep05_cmpar2 ~~ dep05_cmpar2
            dep05_cmpar3 ~~ dep05_cmpar3

            dep07_cmpar1 ~~ dep07_cmpar1
            dep07_cmpar2 ~~ dep07_cmpar2
            dep07_cmpar3 ~~ dep07_cmpar3

            dep01_cmpar1 ~~ dep03_cmpar1
            dep01_cmpar2 ~~ dep03_cmpar2
            dep01_cmpar3 ~~ dep03_cmpar3

            dep01_cmpar1 ~~ dep05_cmpar1
            dep01_cmpar2 ~~ dep05_cmpar2
            dep01_cmpar3 ~~ dep05_cmpar3

            dep01_cmpar1 ~~ dep07_cmpar1
            dep01_cmpar2 ~~ dep07_cmpar2
            dep01_cmpar3 ~~ dep07_cmpar3

            dep03_cmpar1 ~~ dep05_cmpar1
            dep03_cmpar2 ~~ dep05_cmpar2
            dep03_cmpar3 ~~ dep05_cmpar3

            dep03_cmpar1 ~~ dep07_cmpar1
            dep03_cmpar2 ~~ dep07_cmpar2
            dep03_cmpar3 ~~ dep07_cmpar3

            dep05_cmpar1 ~~ dep07_cmpar1
            dep05_cmpar2 ~~ dep07_cmpar2
            dep05_cmpar3 ~~ dep07_cmpar3

            # Latent variable means
            cm01dep_lat_biv ~ 0*1
            cm03dep_lat_biv ~ 0*1
            cm05dep_lat_biv ~ 0*1
            cm07dep_lat_biv ~ 0*1
            
            # Latent variable variances and covariances
            cm01dep_lat_biv ~~ cm01dep_lat_biv
            cm03dep_lat_biv ~~ cm03dep_lat_biv
            cm05dep_lat_biv ~~ cm05dep_lat_biv
            cm07dep_lat_biv ~~ cm07dep_lat_biv
            
            # Level factor loadings
            dep_level_biv =~ 1*cm01dep_lat_biv + 1*cm03dep_lat_biv + 1*cm05dep_lat_biv + 1*cm07dep_lat_biv
            
            # Slope factor loadings
            dep_slope_biv =~ 0*cm01dep_lat_biv + 2*cm03dep_lat_biv + 4*cm05dep_lat_biv + 6*cm07dep_lat_biv
            
            # Means
            dep_level_biv ~ 0*1
            dep_slope_biv ~ 1
            
            # Variances
            dep_level_biv ~~ dep_level_biv
            dep_level_biv ~~ dep_slope_biv
            dep_slope_biv ~~ dep_slope_biv
            
            ## Define factors
            resources01_lat =~ 1*neighborhood_quality_w1 + lambdaB*criminal_events_w1 + lambdaC*parents_actions_w1 + lambdaD*interviewer_ratings_w1
            resources03_lat =~ 1*neighborhood_quality_w3 + lambdaB*criminal_events_w3 + lambdaC*parents_actions_w3 + lambdaD*interviewer_ratings_w3
            resources05_lat =~ 1*neighborhood_quality_w5 + lambdaB*criminal_events_w5 + lambdaC*parents_actions_w5 + lambdaD*interviewer_ratings_w5
            resources07_lat =~ 1*neighborhood_quality_w7 + lambdaB*criminal_events_w7 + lambdaD*interviewer_ratings_w7
                                  
            # Intercepts
            neighborhood_quality_w1 ~ 1
            criminal_events_w1 ~ j2*1
            parents_actions_w1 ~ 1
            interviewer_ratings_w1 ~ j4*1
            
            neighborhood_quality_w3 ~ 1
            criminal_events_w3 ~ j2*1
            parents_actions_w3 ~ 1
            interviewer_ratings_w3 ~ j4*1
                                  
            neighborhood_quality_w5 ~ 1
            criminal_events_w5 ~ j2*1
            parents_actions_w5 ~ 1
            interviewer_ratings_w5 ~ j4*1
                                  
            neighborhood_quality_w7 ~ 1
            criminal_events_w7 ~ j2*1
            interviewer_ratings_w7 ~ j4*1
                                  
            # Unique variances and covariances
            neighborhood_quality_w1 ~~ neighborhood_quality_w1
            criminal_events_w1 ~~ criminal_events_w1
            parents_actions_w1 ~~ parents_actions_w1
            interviewer_ratings_w1 ~~ interviewer_ratings_w1
                                  
            neighborhood_quality_w3 ~~ neighborhood_quality_w3
            criminal_events_w3 ~~ criminal_events_w3
            parents_actions_w3 ~~ parents_actions_w3
            interviewer_ratings_w3 ~~ interviewer_ratings_w3
                                  
            neighborhood_quality_w5 ~~ neighborhood_quality_w5
            criminal_events_w5 ~~ criminal_events_w5
            parents_actions_w5 ~~ parents_actions_w5
            interviewer_ratings_w5 ~~ interviewer_ratings_w5
                                  
            neighborhood_quality_w7 ~~ neighborhood_quality_w7
            criminal_events_w7 ~~ criminal_events_w7
            interviewer_ratings_w7 ~~ interviewer_ratings_w7
                                  
            neighborhood_quality_w1 ~~ neighborhood_quality_w3
            criminal_events_w1 ~~ criminal_events_w3
            parents_actions_w1 ~~ parents_actions_w3
            interviewer_ratings_w1 ~~ interviewer_ratings_w3
                      
            neighborhood_quality_w1 ~~ neighborhood_quality_w5
            criminal_events_w1 ~~ criminal_events_w5
            parents_actions_w1 ~~ parents_actions_w5
            interviewer_ratings_w1 ~~ interviewer_ratings_w5
                                  
            neighborhood_quality_w1 ~~ neighborhood_quality_w7
            criminal_events_w1 ~~ criminal_events_w7
            interviewer_ratings_w1 ~~ interviewer_ratings_w7
            
            neighborhood_quality_w3 ~~ neighborhood_quality_w5
            criminal_events_w3 ~~ criminal_events_w5
            parents_actions_w3 ~~ parents_actions_w5
            interviewer_ratings_w3 ~~ interviewer_ratings_w5
            
            neighborhood_quality_w3 ~~ neighborhood_quality_w7
            criminal_events_w3 ~~ criminal_events_w7
            interviewer_ratings_w3 ~~ interviewer_ratings_w7
            
            neighborhood_quality_w5 ~~ neighborhood_quality_w7
            criminal_events_w5 ~~ criminal_events_w7
            interviewer_ratings_w5 ~~ interviewer_ratings_w7
                                  
            # Latent variable means
            resources01_lat ~ 0*1
            resources03_lat ~ 0*1
            resources05_lat ~ 0*1
            resources07_lat ~ 0*1
                                  
            # Latent variable variances
            resources01_lat ~~ resources01_lat
            resources03_lat ~~ resources03_lat
            resources05_lat ~~ resources05_lat
            resources07_lat ~~ resources07_lat
                                  
            # Level factor loadings
            resources_level =~ 1*resources01_lat + 1*resources03_lat + 1*resources05_lat + 1*resources07_lat
            
            # Slope factor loadings
            resources_slope =~ 0*resources01_lat + 2*resources03_lat + 4*resources05_lat + 6*resources07_lat
            
            # Means
            resources_level ~ 0*1
            resources_slope ~ 1
                                  
            # Variances
            resources_level ~~ resources_level
            resources_level ~~ resources_slope
            resources_slope ~~ resources_slope
            
            # Bivariate
            resources_level ~~ dep_level_biv
            resources_slope ~~ dep_slope_biv
            resources_level ~~ dep_slope_biv
            dep_level_biv ~~ resources_slope'

fit_dep_institutionalresources_bivariate <- sem(dep_institutionalresources_bivariate, data=dat, missing = "ml")
summary(fit_dep_institutionalresources_bivariate, fit.measures=T, standardized = TRUE)

# Depressed Mood and Social Cohesion

dep_socialcohesion_bivariate <- '
            # Define factors
            cm01dep_lat_biv =~ 1*dep01_cmpar1 + lambda2*dep01_cmpar2 + lambda3*dep01_cmpar3
            cm03dep_lat_biv =~ 1*dep03_cmpar1 + lambda2*dep03_cmpar2 + lambda3*dep03_cmpar3
            cm05dep_lat_biv =~ 1*dep05_cmpar1 + lambda2*dep05_cmpar2 + lambda3*dep05_cmpar3
            cm07dep_lat_biv =~ 1*dep07_cmpar1 + lambda2*dep07_cmpar2 + lambda3*dep07_cmpar3
            
            # Intercepts
            dep01_cmpar1 ~ i1*1
            dep01_cmpar2 ~ i2*1
            dep01_cmpar3 ~ 1
            
            dep03_cmpar1 ~ i1*1
            dep03_cmpar2 ~ i2*1
            dep03_cmpar3 ~ 1
            
            dep05_cmpar1 ~ i1*1
            dep05_cmpar2 ~ i2*1
            dep05_cmpar3 ~ 1

            dep07_cmpar1 ~ i1*1
            dep07_cmpar2 ~ i2*1
            dep07_cmpar3 ~ 1

            # Unique variances and covariances
            dep01_cmpar1 ~~ dep01_cmpar1
            dep01_cmpar2 ~~ dep01_cmpar2
            dep01_cmpar3 ~~ dep01_cmpar3

            dep03_cmpar1 ~~ dep03_cmpar1
            dep03_cmpar2 ~~ dep03_cmpar2
            dep03_cmpar3 ~~ dep03_cmpar3

            dep05_cmpar1 ~~ dep05_cmpar1
            dep05_cmpar2 ~~ dep05_cmpar2
            dep05_cmpar3 ~~ dep05_cmpar3

            dep07_cmpar1 ~~ dep07_cmpar1
            dep07_cmpar2 ~~ dep07_cmpar2
            dep07_cmpar3 ~~ dep07_cmpar3

            dep01_cmpar1 ~~ dep03_cmpar1
            dep01_cmpar2 ~~ dep03_cmpar2
            dep01_cmpar3 ~~ dep03_cmpar3

            dep01_cmpar1 ~~ dep05_cmpar1
            dep01_cmpar2 ~~ dep05_cmpar2
            dep01_cmpar3 ~~ dep05_cmpar3

            dep01_cmpar1 ~~ dep07_cmpar1
            dep01_cmpar2 ~~ dep07_cmpar2
            dep01_cmpar3 ~~ dep07_cmpar3

            dep03_cmpar1 ~~ dep05_cmpar1
            dep03_cmpar2 ~~ dep05_cmpar2
            dep03_cmpar3 ~~ dep05_cmpar3

            dep03_cmpar1 ~~ dep07_cmpar1
            dep03_cmpar2 ~~ dep07_cmpar2
            dep03_cmpar3 ~~ dep07_cmpar3

            dep05_cmpar1 ~~ dep07_cmpar1
            dep05_cmpar2 ~~ dep07_cmpar2
            dep05_cmpar3 ~~ dep07_cmpar3

            # Latent variable means
            cm01dep_lat_biv ~ 0*1
            cm03dep_lat_biv ~ 0*1
            cm05dep_lat_biv ~ 0*1
            cm07dep_lat_biv ~ 0*1
            
            # Latent variable variances and covariances
            cm01dep_lat_biv ~~ cm01dep_lat_biv
            cm03dep_lat_biv ~~ cm03dep_lat_biv
            cm05dep_lat_biv ~~ cm05dep_lat_biv
            cm07dep_lat_biv ~~ cm07dep_lat_biv
            
            # Level factor loadings
            dep_level_biv =~ 1*cm01dep_lat_biv + 1*cm03dep_lat_biv + 1*cm05dep_lat_biv + 1*cm07dep_lat_biv
            
            # Slope factor loadings
            dep_slope_biv =~ 0*cm01dep_lat_biv + 2*cm03dep_lat_biv + 4*cm05dep_lat_biv + 6*cm07dep_lat_biv
            
            # Means
            dep_level_biv ~ 0*1
            dep_slope_biv ~ 1
            
            # Variances
            dep_level_biv ~~ dep_level_biv
            dep_level_biv ~~ dep_slope_biv
            dep_slope_biv ~~ dep_slope_biv

            ## Define factors
            social01_lat =~ 1*collective_efficacy_w1 + lambdaB*neighborhood_cohesion_w1 + lambdaC*reciprocated_exchange_w1 + lambdaD*proximity_family_w1 + lambdaE*good_neighbors_w1
            social03_lat =~ 1*collective_efficacy_w3 + lambdaB*neighborhood_cohesion_w3 + lambdaC*reciprocated_exchange_w3 + lambdaD*proximity_family_w3 + lambdaE*good_neighbors_w3
            social05_lat =~ 1*collective_efficacy_w5 + lambdaB*neighborhood_cohesion_w5 + lambdaC*reciprocated_exchange_w5 + lambdaD*proximity_family_w5 + lambdaE*good_neighbors_w5
            social07_lat =~ 1*collective_efficacy_w7 + lambdaE*good_neighbors_w7
                      
            # Intercepts
            collective_efficacy_w1 ~ j1*1
            neighborhood_cohesion_w1 ~ j2*1
            reciprocated_exchange_w1 ~ j3*1
            proximity_family_w1 ~ j4*1
            good_neighbors_w1 ~ 1
                      
            collective_efficacy_w3 ~ j1*1
            neighborhood_cohesion_w3 ~ j2*1
            reciprocated_exchange_w3 ~ j3*1
            proximity_family_w3 ~ j4*1
            good_neighbors_w3 ~ 1
                      
            collective_efficacy_w5 ~ j1*1
            neighborhood_cohesion_w5 ~ j2*1
            reciprocated_exchange_w5 ~ j3*1
            proximity_family_w5 ~ j4*1
            good_neighbors_w5 ~ 1
                      
            collective_efficacy_w7 ~ j1*1
            good_neighbors_w7 ~ 1
                      
            # Unique variances and covariances
            collective_efficacy_w1 ~~ collective_efficacy_w1
            neighborhood_cohesion_w1 ~~ neighborhood_cohesion_w1
            reciprocated_exchange_w1 ~~ reciprocated_exchange_w1
            proximity_family_w1 ~~ proximity_family_w1
            good_neighbors_w1 ~~ good_neighbors_w1
                      
            collective_efficacy_w3 ~~ collective_efficacy_w3
            neighborhood_cohesion_w3 ~~ neighborhood_cohesion_w3
            reciprocated_exchange_w3 ~~ reciprocated_exchange_w3
            proximity_family_w3 ~~ proximity_family_w3
            good_neighbors_w3 ~~ good_neighbors_w3
                      
            collective_efficacy_w5 ~~ collective_efficacy_w5
            neighborhood_cohesion_w5 ~~ neighborhood_cohesion_w5
            reciprocated_exchange_w5 ~~ reciprocated_exchange_w5
            proximity_family_w5 ~~ proximity_family_w5
            good_neighbors_w5 ~~ good_neighbors_w5
                      
            collective_efficacy_w7 ~~ collective_efficacy_w7
            good_neighbors_w7 ~~ good_neighbors_w7
                      
            collective_efficacy_w1 ~~ collective_efficacy_w3
            neighborhood_cohesion_w1 ~~ neighborhood_cohesion_w3
            reciprocated_exchange_w1 ~~ reciprocated_exchange_w3
            proximity_family_w1 ~~ proximity_family_w3
            good_neighbors_w1 ~~ good_neighbors_w3
                      
            collective_efficacy_w1 ~~ collective_efficacy_w5
            neighborhood_cohesion_w1 ~~ neighborhood_cohesion_w5
            reciprocated_exchange_w1 ~~ reciprocated_exchange_w5
            proximity_family_w1 ~~ proximity_family_w5
            good_neighbors_w1 ~~ good_neighbors_w5
                      
            collective_efficacy_w1 ~~ collective_efficacy_w7
            good_neighbors_w1 ~~ good_neighbors_w7
                      
            collective_efficacy_w3 ~~ collective_efficacy_w5
            neighborhood_cohesion_w3 ~~ neighborhood_cohesion_w5
            reciprocated_exchange_w3 ~~ reciprocated_exchange_w5
            proximity_family_w3 ~~ proximity_family_w5
            good_neighbors_w3 ~~ good_neighbors_w5
                      
            collective_efficacy_w3 ~~ collective_efficacy_w7
            good_neighbors_w3 ~~ good_neighbors_w7
                      
            collective_efficacy_w5 ~~ collective_efficacy_w7
            good_neighbors_w5 ~~ good_neighbors_w7
                      
            # Latent variable means
            social01_lat ~ 0*1
            social03_lat ~ 0*1
            social05_lat ~ 0*1
            social07_lat ~ 0*1
                      
            # Latent variable variances and covariances
            social01_lat ~~ social01_lat
            social03_lat ~~ social03_lat
            social05_lat ~~ social05_lat
            social07_lat ~~ social07_lat

            # Level factor loadings
            social_level =~ 1*social01_lat + 1*social03_lat + 1*social05_lat + 1*social07_lat

            # Slope factor loadings
            social_slope =~ 0*social01_lat + 2*social03_lat + 4*social05_lat + 6*social07_lat

            # Means
            social_level ~ 0*1
            social_slope ~ 1
                      
            # Variances
            social_level ~~ social_level
            social_level ~~ social_slope
            social_slope ~~ social_slope
            
            # Bivariate
            social_level ~~ dep_level_biv
            social_slope ~~ dep_slope_biv
            social_level ~~ dep_slope_biv
            dep_level_biv ~~ social_slope'

fit_dep_socialcohesion_bivariate <- sem(dep_socialcohesion_bivariate, data=dat, missing = "ml")
summary(fit_dep_socialcohesion_bivariate, fit.measures=T, standardized = TRUE)

# Shyness and Institutional Resources

shy_institutionalresources_bivariate <- '
            # Define factors
            cm01shy_lat_biv =~ 1*shy01_cmpar1 + lambda2*shy01_cmpar2 + lambda3*shy01_cmpar3
            cm03shy_lat_biv =~ 1*shy03_cmpar1 + lambda2*shy03_cmpar2 + lambda3*shy03_cmpar3
            cm05shy_lat_biv =~ 1*shy05_cmpar1 + lambda2*shy05_cmpar2 + lambda3*shy05_cmpar3
            cm07shy_lat_biv =~ 1*shy07_cmpar1 + lambda2*shy07_cmpar2 + lambda3*shy07_cmpar3
            
            # Intercepts
            shy01_cmpar1 ~ i1*1
            shy01_cmpar2 ~ 1
            shy01_cmpar3 ~ i3*1
            
            shy03_cmpar1 ~ i1*1
            shy03_cmpar2 ~ 1
            shy03_cmpar3 ~ i3*1
            
            shy05_cmpar1 ~ i1*1
            shy05_cmpar2 ~ 1
            shy05_cmpar3 ~ i3*1

            shy07_cmpar1 ~ i1*1
            shy07_cmpar2 ~ 1
            shy07_cmpar3 ~ i3*1

            # Unique variances and covariances
            shy01_cmpar1 ~~ shy01_cmpar1
            shy01_cmpar2 ~~ shy01_cmpar2
            shy01_cmpar3 ~~ shy01_cmpar3

            shy03_cmpar1 ~~ shy03_cmpar1
            shy03_cmpar2 ~~ shy03_cmpar2
            shy03_cmpar3 ~~ shy03_cmpar3

            shy05_cmpar1 ~~ shy05_cmpar1
            shy05_cmpar2 ~~ shy05_cmpar2
            shy05_cmpar3 ~~ shy05_cmpar3

            shy07_cmpar1 ~~ shy07_cmpar1
            shy07_cmpar2 ~~ shy07_cmpar2
            shy07_cmpar3 ~~ shy07_cmpar3

            shy01_cmpar1 ~~ shy03_cmpar1
            shy01_cmpar2 ~~ shy03_cmpar2
            shy01_cmpar3 ~~ shy03_cmpar3

            shy01_cmpar1 ~~ shy05_cmpar1
            shy01_cmpar2 ~~ shy05_cmpar2
            shy01_cmpar3 ~~ shy05_cmpar3

            shy01_cmpar1 ~~ shy07_cmpar1
            shy01_cmpar2 ~~ shy07_cmpar2
            shy01_cmpar3 ~~ shy07_cmpar3

            shy03_cmpar1 ~~ shy05_cmpar1
            shy03_cmpar2 ~~ shy05_cmpar2
            shy03_cmpar3 ~~ shy05_cmpar3

            shy03_cmpar1 ~~ shy07_cmpar1
            shy03_cmpar2 ~~ shy07_cmpar2
            shy03_cmpar3 ~~ shy07_cmpar3

            shy05_cmpar1 ~~ shy07_cmpar1
            shy05_cmpar2 ~~ shy07_cmpar2
            shy05_cmpar3 ~~ shy07_cmpar3

            # Latent variable means
            cm01shy_lat_biv ~ 0*1
            cm03shy_lat_biv ~ 0*1
            cm05shy_lat_biv ~ 0*1
            cm07shy_lat_biv ~ 0*1
            
            # Latent variable variances and covariances
            cm01shy_lat_biv ~~ cm01shy_lat_biv
            cm03shy_lat_biv ~~ cm03shy_lat_biv
            cm05shy_lat_biv ~~ cm05shy_lat_biv
            cm07shy_lat_biv ~~ cm07shy_lat_biv
            
            # Level factor loadings
            shy_level_biv =~ 1*cm01shy_lat_biv + 1*cm03shy_lat_biv + 1*cm05shy_lat_biv + 1*cm07shy_lat_biv
            
            # Slope factor loadings
            shy_slope_biv =~ 0*cm01shy_lat_biv + 2*cm03shy_lat_biv + 4*cm05shy_lat_biv + 6*cm07shy_lat_biv
            
            # Means
            shy_level_biv ~ 0*1
            shy_slope_biv ~ 1
            
            # Variances
            shy_level_biv ~~ shy_level_biv
            shy_level_biv ~~ shy_slope_biv
            shy_slope_biv ~~ shy_slope_biv
            
            ## Define factors
            resources01_lat =~ 1*neighborhood_quality_w1 + lambdaB*criminal_events_w1 + lambdaC*parents_actions_w1 + lambdaD*interviewer_ratings_w1
            resources03_lat =~ 1*neighborhood_quality_w3 + lambdaB*criminal_events_w3 + lambdaC*parents_actions_w3 + lambdaD*interviewer_ratings_w3
            resources05_lat =~ 1*neighborhood_quality_w5 + lambdaB*criminal_events_w5 + lambdaC*parents_actions_w5 + lambdaD*interviewer_ratings_w5
            resources07_lat =~ 1*neighborhood_quality_w7 + lambdaB*criminal_events_w7 + lambdaD*interviewer_ratings_w7
                                  
            # Intercepts
            neighborhood_quality_w1 ~ 1
            criminal_events_w1 ~ j2*1
            parents_actions_w1 ~ 1
            interviewer_ratings_w1 ~ j4*1
            
            neighborhood_quality_w3 ~ 1
            criminal_events_w3 ~ j2*1
            parents_actions_w3 ~ 1
            interviewer_ratings_w3 ~ j4*1
                                  
            neighborhood_quality_w5 ~ 1
            criminal_events_w5 ~ j2*1
            parents_actions_w5 ~ 1
            interviewer_ratings_w5 ~ j4*1
                                  
            neighborhood_quality_w7 ~ 1
            criminal_events_w7 ~ j2*1
            interviewer_ratings_w7 ~ j4*1
                                  
            # Unique variances and covariances
            neighborhood_quality_w1 ~~ neighborhood_quality_w1
            criminal_events_w1 ~~ criminal_events_w1
            parents_actions_w1 ~~ parents_actions_w1
            interviewer_ratings_w1 ~~ interviewer_ratings_w1
                                  
            neighborhood_quality_w3 ~~ neighborhood_quality_w3
            criminal_events_w3 ~~ criminal_events_w3
            parents_actions_w3 ~~ parents_actions_w3
            interviewer_ratings_w3 ~~ interviewer_ratings_w3
                                  
            neighborhood_quality_w5 ~~ neighborhood_quality_w5
            criminal_events_w5 ~~ criminal_events_w5
            parents_actions_w5 ~~ parents_actions_w5
            interviewer_ratings_w5 ~~ interviewer_ratings_w5
                                  
            neighborhood_quality_w7 ~~ neighborhood_quality_w7
            criminal_events_w7 ~~ criminal_events_w7
            interviewer_ratings_w7 ~~ interviewer_ratings_w7
                                  
            neighborhood_quality_w1 ~~ neighborhood_quality_w3
            criminal_events_w1 ~~ criminal_events_w3
            parents_actions_w1 ~~ parents_actions_w3
            interviewer_ratings_w1 ~~ interviewer_ratings_w3
                      
            neighborhood_quality_w1 ~~ neighborhood_quality_w5
            criminal_events_w1 ~~ criminal_events_w5
            parents_actions_w1 ~~ parents_actions_w5
            interviewer_ratings_w1 ~~ interviewer_ratings_w5
                                  
            neighborhood_quality_w1 ~~ neighborhood_quality_w7
            criminal_events_w1 ~~ criminal_events_w7
            interviewer_ratings_w1 ~~ interviewer_ratings_w7
            
            neighborhood_quality_w3 ~~ neighborhood_quality_w5
            criminal_events_w3 ~~ criminal_events_w5
            parents_actions_w3 ~~ parents_actions_w5
            interviewer_ratings_w3 ~~ interviewer_ratings_w5
            
            neighborhood_quality_w3 ~~ neighborhood_quality_w7
            criminal_events_w3 ~~ criminal_events_w7
            interviewer_ratings_w3 ~~ interviewer_ratings_w7
            
            neighborhood_quality_w5 ~~ neighborhood_quality_w7
            criminal_events_w5 ~~ criminal_events_w7
            interviewer_ratings_w5 ~~ interviewer_ratings_w7
                                  
            # Latent variable means
            resources01_lat ~ 0*1
            resources03_lat ~ 0*1
            resources05_lat ~ 0*1
            resources07_lat ~ 0*1
                                  
            # Latent variable variances
            resources01_lat ~~ resources01_lat
            resources03_lat ~~ resources03_lat
            resources05_lat ~~ resources05_lat
            resources07_lat ~~ resources07_lat
                                  
            # Level factor loadings
            resources_level =~ 1*resources01_lat + 1*resources03_lat + 1*resources05_lat + 1*resources07_lat
            
            # Slope factor loadings
            resources_slope =~ 0*resources01_lat + 2*resources03_lat + 4*resources05_lat + 6*resources07_lat
            
            # Means
            resources_level ~ 0*1
            resources_slope ~ 1
                                  
            # Variances
            resources_level ~~ resources_level
            resources_level ~~ resources_slope
            resources_slope ~~ resources_slope
            
            # Bivariate
            resources_level ~~ shy_level_biv
            resources_slope ~~ shy_slope_biv
            resources_level ~~ shy_slope_biv
            shy_level_biv ~~ resources_slope'

fit_shy_institutionalresources_bivariate <- sem(shy_institutionalresources_bivariate, data=dat, missing = "ml")
summary(fit_shy_institutionalresources_bivariate, fit.measures=T, standardized = TRUE)

# Shyness and Social Cohesion

shy_socialcohesion_bivariate <- '
            # Define factors
            cm01shy_lat_biv =~ 1*shy01_cmpar1 + lambda2*shy01_cmpar2 + lambda3*shy01_cmpar3
            cm03shy_lat_biv =~ 1*shy03_cmpar1 + lambda2*shy03_cmpar2 + lambda3*shy03_cmpar3
            cm05shy_lat_biv =~ 1*shy05_cmpar1 + lambda2*shy05_cmpar2 + lambda3*shy05_cmpar3
            cm07shy_lat_biv =~ 1*shy07_cmpar1 + lambda2*shy07_cmpar2 + lambda3*shy07_cmpar3
            
            # Intercepts
            shy01_cmpar1 ~ i1*1
            shy01_cmpar2 ~ 1
            shy01_cmpar3 ~ i3*1
            
            shy03_cmpar1 ~ i1*1
            shy03_cmpar2 ~ 1
            shy03_cmpar3 ~ i3*1
            
            shy05_cmpar1 ~ i1*1
            shy05_cmpar2 ~ 1
            shy05_cmpar3 ~ i3*1

            shy07_cmpar1 ~ i1*1
            shy07_cmpar2 ~ 1
            shy07_cmpar3 ~ i3*1

            # Unique variances and covariances
            shy01_cmpar1 ~~ shy01_cmpar1
            shy01_cmpar2 ~~ shy01_cmpar2
            shy01_cmpar3 ~~ shy01_cmpar3

            shy03_cmpar1 ~~ shy03_cmpar1
            shy03_cmpar2 ~~ shy03_cmpar2
            shy03_cmpar3 ~~ shy03_cmpar3

            shy05_cmpar1 ~~ shy05_cmpar1
            shy05_cmpar2 ~~ shy05_cmpar2
            shy05_cmpar3 ~~ shy05_cmpar3

            shy07_cmpar1 ~~ shy07_cmpar1
            shy07_cmpar2 ~~ shy07_cmpar2
            shy07_cmpar3 ~~ shy07_cmpar3

            shy01_cmpar1 ~~ shy03_cmpar1
            shy01_cmpar2 ~~ shy03_cmpar2
            shy01_cmpar3 ~~ shy03_cmpar3

            shy01_cmpar1 ~~ shy05_cmpar1
            shy01_cmpar2 ~~ shy05_cmpar2
            shy01_cmpar3 ~~ shy05_cmpar3

            shy01_cmpar1 ~~ shy07_cmpar1
            shy01_cmpar2 ~~ shy07_cmpar2
            shy01_cmpar3 ~~ shy07_cmpar3

            shy03_cmpar1 ~~ shy05_cmpar1
            shy03_cmpar2 ~~ shy05_cmpar2
            shy03_cmpar3 ~~ shy05_cmpar3

            shy03_cmpar1 ~~ shy07_cmpar1
            shy03_cmpar2 ~~ shy07_cmpar2
            shy03_cmpar3 ~~ shy07_cmpar3

            shy05_cmpar1 ~~ shy07_cmpar1
            shy05_cmpar2 ~~ shy07_cmpar2
            shy05_cmpar3 ~~ shy07_cmpar3

            # Latent variable means
            cm01shy_lat_biv ~ 0*1
            cm03shy_lat_biv ~ 0*1
            cm05shy_lat_biv ~ 0*1
            cm07shy_lat_biv ~ 0*1
            
            # Latent variable variances and covariances
            cm01shy_lat_biv ~~ cm01shy_lat_biv
            cm03shy_lat_biv ~~ cm03shy_lat_biv
            cm05shy_lat_biv ~~ cm05shy_lat_biv
            cm07shy_lat_biv ~~ cm07shy_lat_biv
            
            # Level factor loadings
            shy_level_biv =~ 1*cm01shy_lat_biv + 1*cm03shy_lat_biv + 1*cm05shy_lat_biv + 1*cm07shy_lat_biv
            
            # Slope factor loadings
            shy_slope_biv =~ 0*cm01shy_lat_biv + 2*cm03shy_lat_biv + 4*cm05shy_lat_biv + 6*cm07shy_lat_biv
            
            # Means
            shy_level_biv ~ 0*1
            shy_slope_biv ~ 1
            
            # Variances
            shy_level_biv ~~ shy_level_biv
            shy_level_biv ~~ shy_slope_biv
            shy_slope_biv ~~ shy_slope_biv

            ## Define factors
            social01_lat =~ 1*collective_efficacy_w1 + lambdaB*neighborhood_cohesion_w1 + lambdaC*reciprocated_exchange_w1 + lambdaD*proximity_family_w1 + lambdaE*good_neighbors_w1
            social03_lat =~ 1*collective_efficacy_w3 + lambdaB*neighborhood_cohesion_w3 + lambdaC*reciprocated_exchange_w3 + lambdaD*proximity_family_w3 + lambdaE*good_neighbors_w3
            social05_lat =~ 1*collective_efficacy_w5 + lambdaB*neighborhood_cohesion_w5 + lambdaC*reciprocated_exchange_w5 + lambdaD*proximity_family_w5 + lambdaE*good_neighbors_w5
            social07_lat =~ 1*collective_efficacy_w7 + lambdaE*good_neighbors_w7
                      
            # Intercepts
            collective_efficacy_w1 ~ j1*1
            neighborhood_cohesion_w1 ~ j2*1
            reciprocated_exchange_w1 ~ j3*1
            proximity_family_w1 ~ j4*1
            good_neighbors_w1 ~ 1
                      
            collective_efficacy_w3 ~ j1*1
            neighborhood_cohesion_w3 ~ j2*1
            reciprocated_exchange_w3 ~ j3*1
            proximity_family_w3 ~ j4*1
            good_neighbors_w3 ~ 1
                      
            collective_efficacy_w5 ~ j1*1
            neighborhood_cohesion_w5 ~ j2*1
            reciprocated_exchange_w5 ~ j3*1
            proximity_family_w5 ~ j4*1
            good_neighbors_w5 ~ 1
                      
            collective_efficacy_w7 ~ j1*1
            good_neighbors_w7 ~ 1
                      
            # Unique variances and covariances
            collective_efficacy_w1 ~~ collective_efficacy_w1
            neighborhood_cohesion_w1 ~~ neighborhood_cohesion_w1
            reciprocated_exchange_w1 ~~ reciprocated_exchange_w1
            proximity_family_w1 ~~ proximity_family_w1
            good_neighbors_w1 ~~ good_neighbors_w1
                      
            collective_efficacy_w3 ~~ collective_efficacy_w3
            neighborhood_cohesion_w3 ~~ neighborhood_cohesion_w3
            reciprocated_exchange_w3 ~~ reciprocated_exchange_w3
            proximity_family_w3 ~~ proximity_family_w3
            good_neighbors_w3 ~~ good_neighbors_w3
                      
            collective_efficacy_w5 ~~ collective_efficacy_w5
            neighborhood_cohesion_w5 ~~ neighborhood_cohesion_w5
            reciprocated_exchange_w5 ~~ reciprocated_exchange_w5
            proximity_family_w5 ~~ proximity_family_w5
            good_neighbors_w5 ~~ good_neighbors_w5
                      
            collective_efficacy_w7 ~~ collective_efficacy_w7
            good_neighbors_w7 ~~ good_neighbors_w7
                      
            collective_efficacy_w1 ~~ collective_efficacy_w3
            neighborhood_cohesion_w1 ~~ neighborhood_cohesion_w3
            reciprocated_exchange_w1 ~~ reciprocated_exchange_w3
            proximity_family_w1 ~~ proximity_family_w3
            good_neighbors_w1 ~~ good_neighbors_w3
                      
            collective_efficacy_w1 ~~ collective_efficacy_w5
            neighborhood_cohesion_w1 ~~ neighborhood_cohesion_w5
            reciprocated_exchange_w1 ~~ reciprocated_exchange_w5
            proximity_family_w1 ~~ proximity_family_w5
            good_neighbors_w1 ~~ good_neighbors_w5
                      
            collective_efficacy_w1 ~~ collective_efficacy_w7
            good_neighbors_w1 ~~ good_neighbors_w7
                      
            collective_efficacy_w3 ~~ collective_efficacy_w5
            neighborhood_cohesion_w3 ~~ neighborhood_cohesion_w5
            reciprocated_exchange_w3 ~~ reciprocated_exchange_w5
            proximity_family_w3 ~~ proximity_family_w5
            good_neighbors_w3 ~~ good_neighbors_w5
                      
            collective_efficacy_w3 ~~ collective_efficacy_w7
            good_neighbors_w3 ~~ good_neighbors_w7
                      
            collective_efficacy_w5 ~~ collective_efficacy_w7
            good_neighbors_w5 ~~ good_neighbors_w7
                      
            # Latent variable means
            social01_lat ~ 0*1
            social03_lat ~ 0*1
            social05_lat ~ 0*1
            social07_lat ~ 0*1
                      
            # Latent variable variances and covariances
            social01_lat ~~ social01_lat
            social03_lat ~~ social03_lat
            social05_lat ~~ social05_lat
            social07_lat ~~ social07_lat

            # Level factor loadings
            social_level =~ 1*social01_lat + 1*social03_lat + 1*social05_lat + 1*social07_lat

            # Slope factor loadings
            social_slope =~ 0*social01_lat + 2*social03_lat + 4*social05_lat + 6*social07_lat

            # Means
            social_level ~ 0*1
            social_slope ~ 1
                      
            # Variances
            social_level ~~ social_level
            social_level ~~ social_slope
            social_slope ~~ social_slope
            
            # Bivariate
            social_level ~~ shy_level_biv
            social_slope ~~ shy_slope_biv
            social_level ~~ shy_slope_biv
            shy_level_biv ~~ social_slope'

fit_shy_socialcohesion_bivariate <- sem(shy_socialcohesion_bivariate, data=dat, missing = "ml")
summary(fit_shy_socialcohesion_bivariate, fit.measures=T, standardized = TRUE)

# Surgency and Institutional Resources

sur_institutionalresources_bivariate <- '
             # Define factors
             cm03sur_lat_biv =~ 1*sur03_cmpar1 + lambda2*sur03_cmpar2 + lambda3*sur03_cmpar3
             cm05sur_lat_biv =~ 1*sur05_cmpar1 + lambda2*sur05_cmpar2 + lambda3*sur05_cmpar3
             cm07sur_lat_biv =~ 1*sur07_cmpar1 + lambda2*sur07_cmpar2 + lambda3*sur07_cmpar3
             
             # Intercepts
             sur03_cmpar1 ~ i1*1
             sur03_cmpar2 ~ i2*1
             sur03_cmpar3 ~ 1

             sur05_cmpar1 ~ i1*1
             sur05_cmpar2 ~ i2*1
             sur05_cmpar3 ~ 1

             sur07_cmpar1 ~ i1*1
             sur07_cmpar2 ~ i2*1
             sur07_cmpar3 ~ 1

             # Unique variances and covariances
             sur03_cmpar1 ~~ sur03_cmpar1
             sur03_cmpar2 ~~ sur03_cmpar2
             sur03_cmpar3 ~~ sur03_cmpar3

             sur05_cmpar1 ~~ sur05_cmpar1
             sur05_cmpar2 ~~ sur05_cmpar2
             sur05_cmpar3 ~~ sur05_cmpar3

             sur07_cmpar1 ~~ sur07_cmpar1
             sur07_cmpar2 ~~ sur07_cmpar2
             sur07_cmpar3 ~~ sur07_cmpar3

             sur03_cmpar1 ~~ sur05_cmpar1
             sur03_cmpar2 ~~ sur05_cmpar2
             sur03_cmpar3 ~~ sur05_cmpar3

             sur03_cmpar1 ~~ sur07_cmpar1
             sur03_cmpar2 ~~ sur07_cmpar2
             sur03_cmpar3 ~~ sur07_cmpar3

             sur05_cmpar1 ~~ sur07_cmpar1
             sur05_cmpar2 ~~ sur07_cmpar2
             sur05_cmpar3 ~~ sur07_cmpar3

             # Latent variable means
             cm03sur_lat_biv ~ 0*1
             cm05sur_lat_biv ~ 0*1
             cm07sur_lat_biv ~ 0*1
             
             # Latent variable variances and covariances
             cm03sur_lat_biv ~~ cm03sur_lat_biv
             cm05sur_lat_biv ~~ cm05sur_lat_biv
             cm07sur_lat_biv ~~ cm07sur_lat_biv
             
             # Level factor loadings
             sur_level_biv =~ 1*cm03sur_lat_biv + 1*cm05sur_lat_biv + 1*cm07sur_lat_biv
             
             # Slope factor loadings
             sur_slope_biv =~ 0*cm03sur_lat_biv + 2*cm05sur_lat_biv + 4*cm07sur_lat_biv
             
             # Means
             sur_level_biv ~ 0*1
             sur_slope_biv ~ 1
             
             # Variances
             sur_level_biv ~~ sur_level_biv
             sur_level_biv ~~ sur_slope_biv
             sur_slope_biv ~~ sur_slope_biv

            ## Define factors
            resources03_lat =~ 1*neighborhood_quality_w3 + lambdaB*criminal_events_w3 + lambdaC*parents_actions_w3 + lambdaD*interviewer_ratings_w3
            resources05_lat =~ 1*neighborhood_quality_w5 + lambdaB*criminal_events_w5 + lambdaC*parents_actions_w5 + lambdaD*interviewer_ratings_w5
            resources07_lat =~ 1*neighborhood_quality_w7 + lambdaB*criminal_events_w7 + lambdaD*interviewer_ratings_w7
                                  
            # Intercepts
            neighborhood_quality_w3 ~ 1
            criminal_events_w3 ~ j2*1
            parents_actions_w3 ~ 1
            interviewer_ratings_w3 ~ j4*1
                                  
            neighborhood_quality_w5 ~ 1
            criminal_events_w5 ~ j2*1
            parents_actions_w5 ~ 1
            interviewer_ratings_w5 ~ j4*1
                                  
            neighborhood_quality_w7 ~ 1
            criminal_events_w7 ~ j2*1
            interviewer_ratings_w7 ~ j4*1
                                  
            # Unique variances and covariances
            neighborhood_quality_w3 ~~ neighborhood_quality_w3
            criminal_events_w3 ~~ criminal_events_w3
            parents_actions_w3 ~~ parents_actions_w3
            interviewer_ratings_w3 ~~ interviewer_ratings_w3
                                  
            neighborhood_quality_w5 ~~ neighborhood_quality_w5
            criminal_events_w5 ~~ criminal_events_w5
            parents_actions_w5 ~~ parents_actions_w5
            interviewer_ratings_w5 ~~ interviewer_ratings_w5
                                  
            neighborhood_quality_w7 ~~ neighborhood_quality_w7
            criminal_events_w7 ~~ criminal_events_w7
            interviewer_ratings_w7 ~~ interviewer_ratings_w7
                                  
            neighborhood_quality_w3 ~~ neighborhood_quality_w5
            criminal_events_w3 ~~ criminal_events_w5
            parents_actions_w3 ~~ parents_actions_w5
            interviewer_ratings_w3 ~~ interviewer_ratings_w5
            
            neighborhood_quality_w3 ~~ neighborhood_quality_w7
            criminal_events_w3 ~~ criminal_events_w7
            interviewer_ratings_w3 ~~ interviewer_ratings_w7
            
            neighborhood_quality_w5 ~~ neighborhood_quality_w7
            criminal_events_w5 ~~ criminal_events_w7
            interviewer_ratings_w5 ~~ interviewer_ratings_w7
                                  
            # Latent variable means
            resources03_lat ~ 0*1
            resources05_lat ~ 0*1
            resources07_lat ~ 0*1
                                  
            # Latent variable variances
            resources03_lat ~~ resources03_lat
            resources05_lat ~~ resources05_lat
            resources07_lat ~~ 0*resources07_lat
                                  
            # Level factor loadings
            resources_level =~ 1*resources03_lat + 1*resources05_lat + 1*resources07_lat
            
            # Slope factor loadings
            resources_slope =~ 0*resources03_lat + 2*resources05_lat + 4*resources07_lat
            
            # Means
            resources_level ~ 0*1
            resources_slope ~ 1
                                  
            # Variances
            resources_level ~~ resources_level
            resources_level ~~ resources_slope
            resources_slope ~~ resources_slope
            
            # Bivariate
            resources_level ~~ sur_level_biv
            resources_slope ~~ sur_slope_biv
            resources_level ~~ sur_slope_biv
            sur_level_biv ~~ resources_slope'

fit_sur_institutionalresources_bivariate <- sem(sur_institutionalresources_bivariate, data=dat, missing = "ml")
summary(fit_sur_institutionalresources_bivariate, fit.measures=T, standardized = TRUE)

# Surgency and Social Cohesion

# Surgency and Institutional Resources

sur_socialcohesion_bivariate <- '
             # Define factors
             cm03sur_lat_biv =~ 1*sur03_cmpar1 + lambda2*sur03_cmpar2 + lambda3*sur03_cmpar3
             cm05sur_lat_biv =~ 1*sur05_cmpar1 + lambda2*sur05_cmpar2 + lambda3*sur05_cmpar3
             cm07sur_lat_biv =~ 1*sur07_cmpar1 + lambda2*sur07_cmpar2 + lambda3*sur07_cmpar3
             
             # Intercepts
             sur03_cmpar1 ~ i1*1
             sur03_cmpar2 ~ i2*1
             sur03_cmpar3 ~ 1

             sur05_cmpar1 ~ i1*1
             sur05_cmpar2 ~ i2*1
             sur05_cmpar3 ~ 1

             sur07_cmpar1 ~ i1*1
             sur07_cmpar2 ~ i2*1
             sur07_cmpar3 ~ 1

             # Unique variances and covariances
             sur03_cmpar1 ~~ sur03_cmpar1
             sur03_cmpar2 ~~ sur03_cmpar2
             sur03_cmpar3 ~~ sur03_cmpar3

             sur05_cmpar1 ~~ sur05_cmpar1
             sur05_cmpar2 ~~ sur05_cmpar2
             sur05_cmpar3 ~~ sur05_cmpar3

             sur07_cmpar1 ~~ sur07_cmpar1
             sur07_cmpar2 ~~ sur07_cmpar2
             sur07_cmpar3 ~~ sur07_cmpar3

             sur03_cmpar1 ~~ sur05_cmpar1
             sur03_cmpar2 ~~ sur05_cmpar2
             sur03_cmpar3 ~~ sur05_cmpar3

             sur03_cmpar1 ~~ sur07_cmpar1
             sur03_cmpar2 ~~ sur07_cmpar2
             sur03_cmpar3 ~~ sur07_cmpar3

             sur05_cmpar1 ~~ sur07_cmpar1
             sur05_cmpar2 ~~ sur07_cmpar2
             sur05_cmpar3 ~~ sur07_cmpar3

             # Latent variable means
             cm03sur_lat_biv ~ 0*1
             cm05sur_lat_biv ~ 0*1
             cm07sur_lat_biv ~ 0*1
             
             # Latent variable variances and covariances
             cm03sur_lat_biv ~~ cm03sur_lat_biv
             cm05sur_lat_biv ~~ cm05sur_lat_biv
             cm07sur_lat_biv ~~ cm07sur_lat_biv
             
             # Level factor loadings
             sur_level_biv =~ 1*cm03sur_lat_biv + 1*cm05sur_lat_biv + 1*cm07sur_lat_biv
             
             # Slope factor loadings
             sur_slope_biv =~ 0*cm03sur_lat_biv + 2*cm05sur_lat_biv + 4*cm07sur_lat_biv
             
             # Means
             sur_level_biv ~ 0*1
             sur_slope_biv ~ 1
             
             # Variances
             sur_level_biv ~~ sur_level_biv
             sur_level_biv ~~ sur_slope_biv
             sur_slope_biv ~~ sur_slope_biv

            ## Define factors
            social03_lat =~ 1*collective_efficacy_w3 + lambdaB*neighborhood_cohesion_w3 + lambdaC*reciprocated_exchange_w3 + lambdaD*proximity_family_w3 + lambdaE*good_neighbors_w3
            social05_lat =~ 1*collective_efficacy_w5 + lambdaB*neighborhood_cohesion_w5 + lambdaC*reciprocated_exchange_w5 + lambdaD*proximity_family_w5 + lambdaE*good_neighbors_w5
            social07_lat =~ 1*collective_efficacy_w7 + lambdaE*good_neighbors_w7
            
            # Intercepts
            collective_efficacy_w3 ~ j1*1
            neighborhood_cohesion_w3 ~ j2*1
            reciprocated_exchange_w3 ~ j3*1
            proximity_family_w3 ~ j4*1
            good_neighbors_w3 ~ 1
            
            collective_efficacy_w5 ~ j1*1
            neighborhood_cohesion_w5 ~ j2*1
            reciprocated_exchange_w5 ~ j3*1
            proximity_family_w5 ~ j4*1
            good_neighbors_w5 ~ 1
            
            collective_efficacy_w7 ~ j1*1
            good_neighbors_w7 ~ 1
            
            # Unique variances and covariances
            collective_efficacy_w3 ~~ collective_efficacy_w3
            neighborhood_cohesion_w3 ~~ neighborhood_cohesion_w3
            reciprocated_exchange_w3 ~~ reciprocated_exchange_w3
            proximity_family_w3 ~~ proximity_family_w3
            good_neighbors_w3 ~~ good_neighbors_w3
            
            collective_efficacy_w5 ~~ collective_efficacy_w5
            neighborhood_cohesion_w5 ~~ neighborhood_cohesion_w5
            reciprocated_exchange_w5 ~~ reciprocated_exchange_w5
            proximity_family_w5 ~~ proximity_family_w5
            good_neighbors_w5 ~~ good_neighbors_w5
            
            collective_efficacy_w7 ~~ collective_efficacy_w7
            good_neighbors_w7 ~~ good_neighbors_w7
            
            collective_efficacy_w3 ~~ collective_efficacy_w5
            neighborhood_cohesion_w3 ~~ neighborhood_cohesion_w5
            reciprocated_exchange_w3 ~~ reciprocated_exchange_w5
            proximity_family_w3 ~~ proximity_family_w5
            good_neighbors_w3 ~~ good_neighbors_w5
            
            collective_efficacy_w3 ~~ collective_efficacy_w7
            good_neighbors_w3 ~~ good_neighbors_w7
            
            collective_efficacy_w5 ~~ collective_efficacy_w7
            good_neighbors_w5 ~~ good_neighbors_w7
            
            # Latent variable means
            social03_lat ~ 0*1
            social05_lat ~ 0*1
            social07_lat ~ 0*1
            
            # Latent variable variances and covariances
            social03_lat ~~ social03_lat
            social05_lat ~~ social05_lat
            social07_lat ~~ social07_lat
            
            # Level factor loadings
            social_level =~ 1*social03_lat + 1*social05_lat + 1*social07_lat
            
            # Slope factor loadings
            social_slope =~ 0*social03_lat + 2*social05_lat + 4*social07_lat
            
            # Means
            social_level ~ 0*1
            social_slope ~ 1
            
            # Variances
            social_level ~~ social_level
            social_level ~~ social_slope
            social_slope ~~ social_slope
            
            # Bivariate
            social_level ~~ sur_level_biv
            social_slope ~~ sur_slope_biv
            social_level ~~ sur_slope_biv
            sur_level_biv ~~ social_slope'

fit_sur_socialcohesion_bivariate <- sem(sur_socialcohesion_bivariate, data=dat, missing = "ml")
summary(fit_sur_socialcohesion_bivariate, fit.measures=T, standardized = TRUE)

# Affiliation and Institutional Resources

aff_institutionalresources_bivariate <- '
             # Define factors
             cm01aff_lat_biv =~ 1*aff01_cmpar1 + lambda2*aff01_cmpar2 + lambda3*aff01_cmpar3
             cm03aff_lat_biv =~ 1*aff03_cmpar1 + lambda2*aff03_cmpar2 + lambda3*aff03_cmpar3
             cm05aff_lat_biv =~ 1*aff05_cmpar1 + lambda2*aff05_cmpar2 + lambda3*aff05_cmpar3
             cm07aff_lat_biv =~ 1*aff07_cmpar1 + lambda2*aff07_cmpar2 + lambda3*aff07_cmpar3
             
             # Intercepts
             aff01_cmpar1 ~ i1*1
             aff01_cmpar2 ~ i2*1
             aff01_cmpar3 ~ 1

             aff03_cmpar1 ~ i1*1
             aff03_cmpar2 ~ i2*1
             aff03_cmpar3 ~ 1

             aff05_cmpar1 ~ i1*1
             aff05_cmpar2 ~ i2*1
             aff05_cmpar3 ~ 1

             aff07_cmpar1 ~ i1*1
             aff07_cmpar2 ~ i2*1
             aff07_cmpar3 ~ 1

             # Unique variances and covariances
             aff01_cmpar1 ~~ aff01_cmpar1
             aff01_cmpar2 ~~ aff01_cmpar2
             aff01_cmpar3 ~~ aff01_cmpar3

             aff03_cmpar1 ~~ aff03_cmpar1
             aff03_cmpar2 ~~ aff03_cmpar2
             aff03_cmpar3 ~~ aff03_cmpar3

             aff05_cmpar1 ~~ aff05_cmpar1
             aff05_cmpar2 ~~ aff05_cmpar2
             aff05_cmpar3 ~~ aff05_cmpar3

             aff07_cmpar1 ~~ aff07_cmpar1
             aff07_cmpar2 ~~ aff07_cmpar2
             aff07_cmpar3 ~~ aff07_cmpar3

             aff01_cmpar1 ~~ aff03_cmpar1
             aff01_cmpar2 ~~ aff03_cmpar2
             aff01_cmpar3 ~~ aff03_cmpar3

             aff01_cmpar1 ~~ aff05_cmpar1
             aff01_cmpar2 ~~ aff05_cmpar2
             aff01_cmpar3 ~~ aff05_cmpar3

             aff01_cmpar1 ~~ aff07_cmpar1
             aff01_cmpar2 ~~ aff07_cmpar2
             aff01_cmpar3 ~~ aff07_cmpar3

             aff03_cmpar1 ~~ aff05_cmpar1
             aff03_cmpar2 ~~ aff05_cmpar2
             aff03_cmpar3 ~~ aff05_cmpar3

             aff03_cmpar1 ~~ aff07_cmpar1
             aff03_cmpar2 ~~ aff07_cmpar2
             aff03_cmpar3 ~~ aff07_cmpar3

             aff05_cmpar1 ~~ aff07_cmpar1
             aff05_cmpar2 ~~ aff07_cmpar2
             aff05_cmpar3 ~~ aff07_cmpar3

             # Latent variable means
             cm01aff_lat_biv ~ 0*1
             cm03aff_lat_biv ~ 0*1
             cm05aff_lat_biv ~ 0*1
             cm07aff_lat_biv ~ 0*1
             
             # Latent variable variances and covariances
             cm01aff_lat_biv ~~ cm01aff_lat_biv
             cm03aff_lat_biv ~~ cm03aff_lat_biv
             cm05aff_lat_biv ~~ cm05aff_lat_biv
             cm07aff_lat_biv ~~ cm07aff_lat_biv
             
             # Level factor loadings
             aff_level_biv =~ 1*cm01aff_lat_biv + 1*cm03aff_lat_biv + 1*cm05aff_lat_biv + 1*cm07aff_lat_biv
             
             # Slope factor loadings
             aff_slope_biv =~ 0*cm01aff_lat_biv + 2*cm03aff_lat_biv + 4*cm05aff_lat_biv + 6*cm07aff_lat_biv
             
             # Means
             aff_level_biv ~ 0*1
             aff_slope_biv ~ 1
             
             # Variances
             aff_level_biv ~~ aff_level_biv
             aff_level_biv ~~ aff_slope_biv
             aff_slope_biv ~~ aff_slope_biv
            
            ## Define factors
            resources01_lat =~ 1*neighborhood_quality_w1 + lambdaB*criminal_events_w1 + lambdaC*parents_actions_w1 + lambdaD*interviewer_ratings_w1
            resources03_lat =~ 1*neighborhood_quality_w3 + lambdaB*criminal_events_w3 + lambdaC*parents_actions_w3 + lambdaD*interviewer_ratings_w3
            resources05_lat =~ 1*neighborhood_quality_w5 + lambdaB*criminal_events_w5 + lambdaC*parents_actions_w5 + lambdaD*interviewer_ratings_w5
            resources07_lat =~ 1*neighborhood_quality_w7 + lambdaB*criminal_events_w7 + lambdaD*interviewer_ratings_w7
                                  
            # Intercepts
            neighborhood_quality_w1 ~ 1
            criminal_events_w1 ~ j2*1
            parents_actions_w1 ~ 1
            interviewer_ratings_w1 ~ j4*1
            
            neighborhood_quality_w3 ~ 1
            criminal_events_w3 ~ j2*1
            parents_actions_w3 ~ 1
            interviewer_ratings_w3 ~ j4*1
                                  
            neighborhood_quality_w5 ~ 1
            criminal_events_w5 ~ j2*1
            parents_actions_w5 ~ 1
            interviewer_ratings_w5 ~ j4*1
                                  
            neighborhood_quality_w7 ~ 1
            criminal_events_w7 ~ j2*1
            interviewer_ratings_w7 ~ j4*1
                                  
            # Unique variances and covariances
            neighborhood_quality_w1 ~~ neighborhood_quality_w1
            criminal_events_w1 ~~ criminal_events_w1
            parents_actions_w1 ~~ parents_actions_w1
            interviewer_ratings_w1 ~~ interviewer_ratings_w1
                                  
            neighborhood_quality_w3 ~~ neighborhood_quality_w3
            criminal_events_w3 ~~ criminal_events_w3
            parents_actions_w3 ~~ parents_actions_w3
            interviewer_ratings_w3 ~~ interviewer_ratings_w3
                                  
            neighborhood_quality_w5 ~~ neighborhood_quality_w5
            criminal_events_w5 ~~ criminal_events_w5
            parents_actions_w5 ~~ parents_actions_w5
            interviewer_ratings_w5 ~~ interviewer_ratings_w5
                                  
            neighborhood_quality_w7 ~~ neighborhood_quality_w7
            criminal_events_w7 ~~ criminal_events_w7
            interviewer_ratings_w7 ~~ interviewer_ratings_w7
                                  
            neighborhood_quality_w1 ~~ neighborhood_quality_w3
            criminal_events_w1 ~~ criminal_events_w3
            parents_actions_w1 ~~ parents_actions_w3
            interviewer_ratings_w1 ~~ interviewer_ratings_w3
                      
            neighborhood_quality_w1 ~~ neighborhood_quality_w5
            criminal_events_w1 ~~ criminal_events_w5
            parents_actions_w1 ~~ parents_actions_w5
            interviewer_ratings_w1 ~~ interviewer_ratings_w5
                                  
            neighborhood_quality_w1 ~~ neighborhood_quality_w7
            criminal_events_w1 ~~ criminal_events_w7
            interviewer_ratings_w1 ~~ interviewer_ratings_w7
            
            neighborhood_quality_w3 ~~ neighborhood_quality_w5
            criminal_events_w3 ~~ criminal_events_w5
            parents_actions_w3 ~~ parents_actions_w5
            interviewer_ratings_w3 ~~ interviewer_ratings_w5
            
            neighborhood_quality_w3 ~~ neighborhood_quality_w7
            criminal_events_w3 ~~ criminal_events_w7
            interviewer_ratings_w3 ~~ interviewer_ratings_w7
            
            neighborhood_quality_w5 ~~ neighborhood_quality_w7
            criminal_events_w5 ~~ criminal_events_w7
            interviewer_ratings_w5 ~~ interviewer_ratings_w7
                                  
            # Latent variable means
            resources01_lat ~ 0*1
            resources03_lat ~ 0*1
            resources05_lat ~ 0*1
            resources07_lat ~ 0*1
                                  
            # Latent variable variances
            resources01_lat ~~ resources01_lat
            resources03_lat ~~ resources03_lat
            resources05_lat ~~ resources05_lat
            resources07_lat ~~ resources07_lat
                                  
            # Level factor loadings
            resources_level =~ 1*resources01_lat + 1*resources03_lat + 1*resources05_lat + 1*resources07_lat
            
            # Slope factor loadings
            resources_slope =~ 0*resources01_lat + 2*resources03_lat + 4*resources05_lat + 6*resources07_lat
            
            # Means
            resources_level ~ 0*1
            resources_slope ~ 1
                                  
            # Variances
            resources_level ~~ resources_level
            resources_level ~~ resources_slope
            resources_slope ~~ resources_slope
            
            # Bivariate
            resources_level ~~ aff_level_biv
            resources_slope ~~ aff_slope_biv
            resources_level ~~ aff_slope_biv
            aff_level_biv ~~ resources_slope'

fit_aff_institutionalresources_bivariate <- sem(aff_institutionalresources_bivariate, data=dat, missing = "ml")
summary(fit_aff_institutionalresources_bivariate, fit.measures=T, standardized = TRUE)

# Affiliation and Social Cohesion

aff_socialcohesion_bivariate <- '
             # Define factors
             cm01aff_lat_biv =~ 1*aff01_cmpar1 + lambda2*aff01_cmpar2 + lambda3*aff01_cmpar3
             cm03aff_lat_biv =~ 1*aff03_cmpar1 + lambda2*aff03_cmpar2 + lambda3*aff03_cmpar3
             cm05aff_lat_biv =~ 1*aff05_cmpar1 + lambda2*aff05_cmpar2 + lambda3*aff05_cmpar3
             cm07aff_lat_biv =~ 1*aff07_cmpar1 + lambda2*aff07_cmpar2 + lambda3*aff07_cmpar3
             
             # Intercepts
             aff01_cmpar1 ~ i1*1
             aff01_cmpar2 ~ i2*1
             aff01_cmpar3 ~ 1

             aff03_cmpar1 ~ i1*1
             aff03_cmpar2 ~ i2*1
             aff03_cmpar3 ~ 1

             aff05_cmpar1 ~ i1*1
             aff05_cmpar2 ~ i2*1
             aff05_cmpar3 ~ 1

             aff07_cmpar1 ~ i1*1
             aff07_cmpar2 ~ i2*1
             aff07_cmpar3 ~ 1

             # Unique variances and covariances
             aff01_cmpar1 ~~ aff01_cmpar1
             aff01_cmpar2 ~~ aff01_cmpar2
             aff01_cmpar3 ~~ aff01_cmpar3

             aff03_cmpar1 ~~ aff03_cmpar1
             aff03_cmpar2 ~~ aff03_cmpar2
             aff03_cmpar3 ~~ aff03_cmpar3

             aff05_cmpar1 ~~ aff05_cmpar1
             aff05_cmpar2 ~~ aff05_cmpar2
             aff05_cmpar3 ~~ aff05_cmpar3

             aff07_cmpar1 ~~ aff07_cmpar1
             aff07_cmpar2 ~~ aff07_cmpar2
             aff07_cmpar3 ~~ aff07_cmpar3

             aff01_cmpar1 ~~ aff03_cmpar1
             aff01_cmpar2 ~~ aff03_cmpar2
             aff01_cmpar3 ~~ aff03_cmpar3

             aff01_cmpar1 ~~ aff05_cmpar1
             aff01_cmpar2 ~~ aff05_cmpar2
             aff01_cmpar3 ~~ aff05_cmpar3

             aff01_cmpar1 ~~ aff07_cmpar1
             aff01_cmpar2 ~~ aff07_cmpar2
             aff01_cmpar3 ~~ aff07_cmpar3

             aff03_cmpar1 ~~ aff05_cmpar1
             aff03_cmpar2 ~~ aff05_cmpar2
             aff03_cmpar3 ~~ aff05_cmpar3

             aff03_cmpar1 ~~ aff07_cmpar1
             aff03_cmpar2 ~~ aff07_cmpar2
             aff03_cmpar3 ~~ aff07_cmpar3

             aff05_cmpar1 ~~ aff07_cmpar1
             aff05_cmpar2 ~~ aff07_cmpar2
             aff05_cmpar3 ~~ aff07_cmpar3

             # Latent variable means
             cm01aff_lat_biv ~ 0*1
             cm03aff_lat_biv ~ 0*1
             cm05aff_lat_biv ~ 0*1
             cm07aff_lat_biv ~ 0*1
             
             # Latent variable variances and covariances
             cm01aff_lat_biv ~~ cm01aff_lat_biv
             cm03aff_lat_biv ~~ cm03aff_lat_biv
             cm05aff_lat_biv ~~ cm05aff_lat_biv
             cm07aff_lat_biv ~~ cm07aff_lat_biv
             
             # Level factor loadings
             aff_level_biv =~ 1*cm01aff_lat_biv + 1*cm03aff_lat_biv + 1*cm05aff_lat_biv + 1*cm07aff_lat_biv
             
             # Slope factor loadings
             aff_slope_biv =~ 0*cm01aff_lat_biv + 2*cm03aff_lat_biv + 4*cm05aff_lat_biv + 6*cm07aff_lat_biv
             
             # Means
             aff_level_biv ~ 0*1
             aff_slope_biv ~ 1
             
             # Variances
             aff_level_biv ~~ aff_level_biv
             aff_level_biv ~~ aff_slope_biv
             aff_slope_biv ~~ aff_slope_biv
            
            ## Define factors
            social01_lat =~ 1*collective_efficacy_w1 + lambdaB*neighborhood_cohesion_w1 + lambdaC*reciprocated_exchange_w1 + lambdaD*proximity_family_w1 + lambdaE*good_neighbors_w1
            social03_lat =~ 1*collective_efficacy_w3 + lambdaB*neighborhood_cohesion_w3 + lambdaC*reciprocated_exchange_w3 + lambdaD*proximity_family_w3 + lambdaE*good_neighbors_w3
            social05_lat =~ 1*collective_efficacy_w5 + lambdaB*neighborhood_cohesion_w5 + lambdaC*reciprocated_exchange_w5 + lambdaD*proximity_family_w5 + lambdaE*good_neighbors_w5
            social07_lat =~ 1*collective_efficacy_w7 + lambdaE*good_neighbors_w7
            
            # Intercepts
            collective_efficacy_w1 ~ j1*1
            neighborhood_cohesion_w1 ~ j2*1
            reciprocated_exchange_w1 ~ j3*1
            proximity_family_w1 ~ j4*1
            good_neighbors_w1 ~ 1
            
            collective_efficacy_w3 ~ j1*1
            neighborhood_cohesion_w3 ~ j2*1
            reciprocated_exchange_w3 ~ j3*1
            proximity_family_w3 ~ j4*1
            good_neighbors_w3 ~ 1
            
            collective_efficacy_w5 ~ j1*1
            neighborhood_cohesion_w5 ~ j2*1
            reciprocated_exchange_w5 ~ j3*1
            proximity_family_w5 ~ j4*1
            good_neighbors_w5 ~ 1
            
            collective_efficacy_w7 ~ j1*1
            good_neighbors_w7 ~ 1
            
            # Unique variances and covariances
            collective_efficacy_w1 ~~ collective_efficacy_w1
            neighborhood_cohesion_w1 ~~ neighborhood_cohesion_w1
            reciprocated_exchange_w1 ~~ reciprocated_exchange_w1
            proximity_family_w1 ~~ proximity_family_w1
            good_neighbors_w1 ~~ good_neighbors_w1
            
            collective_efficacy_w3 ~~ collective_efficacy_w3
            neighborhood_cohesion_w3 ~~ neighborhood_cohesion_w3
            reciprocated_exchange_w3 ~~ reciprocated_exchange_w3
            proximity_family_w3 ~~ proximity_family_w3
            good_neighbors_w3 ~~ good_neighbors_w3
            
            collective_efficacy_w5 ~~ collective_efficacy_w5
            neighborhood_cohesion_w5 ~~ neighborhood_cohesion_w5
            reciprocated_exchange_w5 ~~ reciprocated_exchange_w5
            proximity_family_w5 ~~ proximity_family_w5
            good_neighbors_w5 ~~ good_neighbors_w5
            
            collective_efficacy_w7 ~~ collective_efficacy_w7
            good_neighbors_w7 ~~ good_neighbors_w7
            
            collective_efficacy_w1 ~~ collective_efficacy_w3
            neighborhood_cohesion_w1 ~~ neighborhood_cohesion_w3
            reciprocated_exchange_w1 ~~ reciprocated_exchange_w3
            proximity_family_w1 ~~ proximity_family_w3
            good_neighbors_w1 ~~ good_neighbors_w3
            
            collective_efficacy_w1 ~~ collective_efficacy_w5
            neighborhood_cohesion_w1 ~~ neighborhood_cohesion_w5
            reciprocated_exchange_w1 ~~ reciprocated_exchange_w5
            proximity_family_w1 ~~ proximity_family_w5
            good_neighbors_w1 ~~ good_neighbors_w5
            
            collective_efficacy_w1 ~~ collective_efficacy_w7
            good_neighbors_w1 ~~ good_neighbors_w7
            
            collective_efficacy_w3 ~~ collective_efficacy_w5
            neighborhood_cohesion_w3 ~~ neighborhood_cohesion_w5
            reciprocated_exchange_w3 ~~ reciprocated_exchange_w5
            proximity_family_w3 ~~ proximity_family_w5
            good_neighbors_w3 ~~ good_neighbors_w5
            
            collective_efficacy_w3 ~~ collective_efficacy_w7
            good_neighbors_w3 ~~ good_neighbors_w7
            
            collective_efficacy_w5 ~~ collective_efficacy_w7
            good_neighbors_w5 ~~ good_neighbors_w7
            
            # Latent variable means
            social01_lat ~ 0*1
            social03_lat ~ 0*1
            social05_lat ~ 0*1
            social07_lat ~ 0*1
            
            # Latent variable variances and covariances
            social01_lat ~~ social01_lat
            social03_lat ~~ social03_lat
            social05_lat ~~ social05_lat
            social07_lat ~~ social07_lat
            
            # Level factor loadings
            social_level =~ 1*social01_lat + 1*social03_lat + 1*social05_lat + 1*social07_lat
            
            # Slope factor loadings
            social_slope =~ 0*social01_lat + 2*social03_lat + 4*social05_lat + 6*social07_lat
            
            # Means
            social_level ~ 0*1
            social_slope ~ 1
            
            # Variances
            social_level ~~ social_level
            social_level ~~ social_slope
            social_slope ~~ social_slope
            
            # Bivariate
            social_level ~~ aff_level_biv
            social_slope ~~ aff_slope_biv
            social_level ~~ aff_slope_biv
            aff_level_biv ~~ social_slope'

fit_aff_socialcohesion_bivariate <- sem(aff_socialcohesion_bivariate, data=dat, missing = "ml")
summary(fit_aff_socialcohesion_bivariate, fit.measures=T, standardized = TRUE)

##### RESEARCH QUESTION 6: GENDER AND NATIVITY AS MODERATORS #####################################################################

##### Gender Moderator ===========================================================================================================
 
# Effortful Control and Institutional Resources

# Parameters free model

ec_institutionalresources_bivariate_gender_free <- '
            # Define factors
            cm01ec_lat_biv =~ 1*ec01_cmpar1 + lambda2*ec01_cmpar2 + lambda3*ec01_cmpar3 + lambda4*ec01_cmpar4
            cm03ec_lat_biv =~ 1*ec03_cmpar1 + lambda2*ec03_cmpar2 + lambda3*ec03_cmpar3 + lambda4*ec03_cmpar4
            cm05ec_lat_biv =~ 1*ec05_cmpar1 + lambda2*ec05_cmpar2 + lambda3*ec05_cmpar3 + lambda4*ec05_cmpar4
            cm07ec_lat_biv =~ 1*ec07_cmpar1 + lambda2*ec07_cmpar2 + lambda3*ec07_cmpar3 + lambda4*ec07_cmpar4
            
            # Intercepts
            ec01_cmpar1 ~ i1*1
            ec01_cmpar2 ~ i2*1
            ec01_cmpar3 ~ 1
            ec01_cmpar4 ~ i4*1
            
            ec03_cmpar1 ~ i1*1
            ec03_cmpar2 ~ i2*1
            ec03_cmpar3 ~ 1
            ec03_cmpar4 ~ i4*1
            
            ec05_cmpar1 ~ i1*1
            ec05_cmpar2 ~ i2*1
            ec05_cmpar3 ~ 1
            ec05_cmpar4 ~ i4*1
            
            ec07_cmpar1 ~ i1*1
            ec07_cmpar2 ~ i2*1
            ec07_cmpar3 ~ 1
            ec07_cmpar4 ~ i4*1
            
            # Unique variances and covariances
            ec01_cmpar1 ~~ ec01_cmpar1
            ec01_cmpar2 ~~ ec01_cmpar2
            ec01_cmpar3 ~~ ec01_cmpar3
            ec01_cmpar4 ~~ ec01_cmpar4
            
            ec03_cmpar1 ~~ ec03_cmpar1
            ec03_cmpar2 ~~ ec03_cmpar2
            ec03_cmpar3 ~~ ec03_cmpar3
            ec03_cmpar4 ~~ ec03_cmpar4
            
            ec05_cmpar1 ~~ ec05_cmpar1
            ec05_cmpar2 ~~ ec05_cmpar2
            ec05_cmpar3 ~~ ec05_cmpar3
            ec05_cmpar4 ~~ ec05_cmpar4
            
            ec07_cmpar1 ~~ ec07_cmpar1
            ec07_cmpar2 ~~ ec07_cmpar2
            ec07_cmpar3 ~~ ec07_cmpar3
            ec07_cmpar4 ~~ ec07_cmpar4
            
            ec01_cmpar1 ~~ ec03_cmpar1
            ec01_cmpar2 ~~ ec03_cmpar2
            ec01_cmpar3 ~~ ec03_cmpar3
            ec01_cmpar4 ~~ ec03_cmpar4
            
            ec01_cmpar1 ~~ ec05_cmpar1
            ec01_cmpar2 ~~ ec05_cmpar2
            ec01_cmpar3 ~~ ec05_cmpar3
            ec01_cmpar4 ~~ ec05_cmpar4
            
            ec01_cmpar1 ~~ ec07_cmpar1
            ec01_cmpar2 ~~ ec07_cmpar2
            ec01_cmpar3 ~~ ec07_cmpar3
            ec01_cmpar4 ~~ ec07_cmpar4
            
            ec03_cmpar1 ~~ ec05_cmpar1
            ec03_cmpar2 ~~ ec05_cmpar2
            ec03_cmpar3 ~~ ec05_cmpar3
            ec03_cmpar4 ~~ ec05_cmpar4
            
            ec03_cmpar1 ~~ ec07_cmpar1
            ec03_cmpar2 ~~ ec07_cmpar2
            ec03_cmpar3 ~~ ec07_cmpar3
            ec03_cmpar4 ~~ ec07_cmpar4
            
            ec05_cmpar1 ~~ ec07_cmpar1
            ec05_cmpar2 ~~ ec07_cmpar2
            ec05_cmpar3 ~~ ec07_cmpar3
            ec05_cmpar4 ~~ ec07_cmpar4
            
            # Latent variable means
            cm01ec_lat_biv ~ 0*1
            cm03ec_lat_biv ~ 0*1
            cm05ec_lat_biv ~ 0*1
            cm07ec_lat_biv ~ 0*1
            
            # Latent variable variances and covariances
            cm01ec_lat_biv ~~ cm01ec_lat_biv
            cm03ec_lat_biv ~~ cm03ec_lat_biv
            cm05ec_lat_biv ~~ cm05ec_lat_biv
            cm07ec_lat_biv ~~ cm07ec_lat_biv
            
            # Level factor loadings
            ec_level_biv =~ 1*cm01ec_lat_biv + 1*cm03ec_lat_biv + 1*cm05ec_lat_biv + 1*cm07ec_lat_biv
            
            # Slope factor loadings
            ec_slope_biv =~ 0*cm01ec_lat_biv + 2*cm03ec_lat_biv + 4*cm05ec_lat_biv + 6*cm07ec_lat_biv
            
            # Means
            ec_level_biv ~ 0*1
            ec_slope_biv ~ 1
            
            # Variances
            ec_level_biv ~~ ec_level_biv
            ec_level_biv ~~ ec_slope_biv
            ec_slope_biv ~~ ec_slope_biv
            
            ## Define factors
            resources01_lat =~ 1*neighborhood_quality_w1 + lambdaB*criminal_events_w1 + lambdaC*parents_actions_w1 + lambdaD*interviewer_ratings_w1
            resources03_lat =~ 1*neighborhood_quality_w3 + lambdaB*criminal_events_w3 + lambdaC*parents_actions_w3 + lambdaD*interviewer_ratings_w3
            resources05_lat =~ 1*neighborhood_quality_w5 + lambdaB*criminal_events_w5 + lambdaC*parents_actions_w5 + lambdaD*interviewer_ratings_w5
            resources07_lat =~ 1*neighborhood_quality_w7 + lambdaB*criminal_events_w7 + lambdaD*interviewer_ratings_w7
                                  
            # Intercepts
            neighborhood_quality_w1 ~ 1
            criminal_events_w1 ~ j2*1
            parents_actions_w1 ~ 1
            interviewer_ratings_w1 ~ j4*1
            
            neighborhood_quality_w3 ~ 1
            criminal_events_w3 ~ j2*1
            parents_actions_w3 ~ 1
            interviewer_ratings_w3 ~ j4*1
                                  
            neighborhood_quality_w5 ~ 1
            criminal_events_w5 ~ j2*1
            parents_actions_w5 ~ 1
            interviewer_ratings_w5 ~ j4*1
                                  
            neighborhood_quality_w7 ~ 1
            criminal_events_w7 ~ j2*1
            interviewer_ratings_w7 ~ j4*1
                                  
            # Unique variances and covariances
            neighborhood_quality_w1 ~~ neighborhood_quality_w1
            criminal_events_w1 ~~ criminal_events_w1
            parents_actions_w1 ~~ parents_actions_w1
            interviewer_ratings_w1 ~~ interviewer_ratings_w1
                                  
            neighborhood_quality_w3 ~~ neighborhood_quality_w3
            criminal_events_w3 ~~ criminal_events_w3
            parents_actions_w3 ~~ parents_actions_w3
            interviewer_ratings_w3 ~~ interviewer_ratings_w3
                                  
            neighborhood_quality_w5 ~~ neighborhood_quality_w5
            criminal_events_w5 ~~ criminal_events_w5
            parents_actions_w5 ~~ parents_actions_w5
            interviewer_ratings_w5 ~~ interviewer_ratings_w5
                                  
            neighborhood_quality_w7 ~~ neighborhood_quality_w7
            criminal_events_w7 ~~ criminal_events_w7
            interviewer_ratings_w7 ~~ interviewer_ratings_w7
                                  
            neighborhood_quality_w1 ~~ neighborhood_quality_w3
            criminal_events_w1 ~~ criminal_events_w3
            parents_actions_w1 ~~ parents_actions_w3
            interviewer_ratings_w1 ~~ interviewer_ratings_w3
                      
            neighborhood_quality_w1 ~~ neighborhood_quality_w5
            criminal_events_w1 ~~ criminal_events_w5
            parents_actions_w1 ~~ parents_actions_w5
            interviewer_ratings_w1 ~~ interviewer_ratings_w5
                                  
            neighborhood_quality_w1 ~~ neighborhood_quality_w7
            criminal_events_w1 ~~ criminal_events_w7
            interviewer_ratings_w1 ~~ interviewer_ratings_w7
            
            neighborhood_quality_w3 ~~ neighborhood_quality_w5
            criminal_events_w3 ~~ criminal_events_w5
            parents_actions_w3 ~~ parents_actions_w5
            interviewer_ratings_w3 ~~ interviewer_ratings_w5
            
            neighborhood_quality_w3 ~~ neighborhood_quality_w7
            criminal_events_w3 ~~ criminal_events_w7
            interviewer_ratings_w3 ~~ interviewer_ratings_w7
            
            neighborhood_quality_w5 ~~ neighborhood_quality_w7
            criminal_events_w5 ~~ criminal_events_w7
            interviewer_ratings_w5 ~~ interviewer_ratings_w7
                                  
            # Latent variable means
            resources01_lat ~ 0*1
            resources03_lat ~ 0*1
            resources05_lat ~ 0*1
            resources07_lat ~ 0*1
                                  
            # Latent variable variances
            resources01_lat ~~ resources01_lat
            resources03_lat ~~ resources03_lat
            resources05_lat ~~ resources05_lat
            resources07_lat ~~ 0*resources07_lat
                                  
            # Level factor loadings
            resources_level =~ 1*resources01_lat + 1*resources03_lat + 1*resources05_lat + 1*resources07_lat
            
            # Slope factor loadings
            resources_slope =~ 0*resources01_lat + 2*resources03_lat + 4*resources05_lat + 6*resources07_lat
            
            # Means
            resources_level ~ 0*1
            resources_slope ~ 1
                                  
            # Variances
            resources_level ~~ resources_level
            resources_level ~~ resources_slope
            resources_slope ~~ resources_slope
            
            # Bivariate
            resources_level ~~ ec_level_biv
            resources_slope ~~ ec_slope_biv
            resources_level ~~ ec_slope_biv
            ec_level_biv ~~ resources_slope'

fit_ec_institutionalresources_bivariate_gender_free <- sem(ec_institutionalresources_bivariate_gender_free, data=dat, group = "c00gender", missing = "ml")
summary(fit_ec_institutionalresources_bivariate_gender_free, fit.measures=T, standardized = TRUE)

# Parameters free model

ec_institutionalresources_bivariate_gender_constrained <- '
            # Define factors
            cm01ec_lat_biv =~ 1*ec01_cmpar1 + lambda2*ec01_cmpar2 + lambda3*ec01_cmpar3 + lambda4*ec01_cmpar4
            cm03ec_lat_biv =~ 1*ec03_cmpar1 + lambda2*ec03_cmpar2 + lambda3*ec03_cmpar3 + lambda4*ec03_cmpar4
            cm05ec_lat_biv =~ 1*ec05_cmpar1 + lambda2*ec05_cmpar2 + lambda3*ec05_cmpar3 + lambda4*ec05_cmpar4
            cm07ec_lat_biv =~ 1*ec07_cmpar1 + lambda2*ec07_cmpar2 + lambda3*ec07_cmpar3 + lambda4*ec07_cmpar4
            
            # Intercepts
            ec01_cmpar1 ~ i1*1
            ec01_cmpar2 ~ i2*1
            ec01_cmpar3 ~ 1
            ec01_cmpar4 ~ i4*1
            
            ec03_cmpar1 ~ i1*1
            ec03_cmpar2 ~ i2*1
            ec03_cmpar3 ~ 1
            ec03_cmpar4 ~ i4*1
            
            ec05_cmpar1 ~ i1*1
            ec05_cmpar2 ~ i2*1
            ec05_cmpar3 ~ 1
            ec05_cmpar4 ~ i4*1
            
            ec07_cmpar1 ~ i1*1
            ec07_cmpar2 ~ i2*1
            ec07_cmpar3 ~ 1
            ec07_cmpar4 ~ i4*1
            
            # Unique variances and covariances
            ec01_cmpar1 ~~ ec01_cmpar1
            ec01_cmpar2 ~~ ec01_cmpar2
            ec01_cmpar3 ~~ ec01_cmpar3
            ec01_cmpar4 ~~ ec01_cmpar4
            
            ec03_cmpar1 ~~ ec03_cmpar1
            ec03_cmpar2 ~~ ec03_cmpar2
            ec03_cmpar3 ~~ ec03_cmpar3
            ec03_cmpar4 ~~ ec03_cmpar4
            
            ec05_cmpar1 ~~ ec05_cmpar1
            ec05_cmpar2 ~~ ec05_cmpar2
            ec05_cmpar3 ~~ ec05_cmpar3
            ec05_cmpar4 ~~ ec05_cmpar4
            
            ec07_cmpar1 ~~ ec07_cmpar1
            ec07_cmpar2 ~~ ec07_cmpar2
            ec07_cmpar3 ~~ ec07_cmpar3
            ec07_cmpar4 ~~ ec07_cmpar4
            
            ec01_cmpar1 ~~ ec03_cmpar1
            ec01_cmpar2 ~~ ec03_cmpar2
            ec01_cmpar3 ~~ ec03_cmpar3
            ec01_cmpar4 ~~ ec03_cmpar4
            
            ec01_cmpar1 ~~ ec05_cmpar1
            ec01_cmpar2 ~~ ec05_cmpar2
            ec01_cmpar3 ~~ ec05_cmpar3
            ec01_cmpar4 ~~ ec05_cmpar4
            
            ec01_cmpar1 ~~ ec07_cmpar1
            ec01_cmpar2 ~~ ec07_cmpar2
            ec01_cmpar3 ~~ ec07_cmpar3
            ec01_cmpar4 ~~ ec07_cmpar4
            
            ec03_cmpar1 ~~ ec05_cmpar1
            ec03_cmpar2 ~~ ec05_cmpar2
            ec03_cmpar3 ~~ ec05_cmpar3
            ec03_cmpar4 ~~ ec05_cmpar4
            
            ec03_cmpar1 ~~ ec07_cmpar1
            ec03_cmpar2 ~~ ec07_cmpar2
            ec03_cmpar3 ~~ ec07_cmpar3
            ec03_cmpar4 ~~ ec07_cmpar4
            
            ec05_cmpar1 ~~ ec07_cmpar1
            ec05_cmpar2 ~~ ec07_cmpar2
            ec05_cmpar3 ~~ ec07_cmpar3
            ec05_cmpar4 ~~ ec07_cmpar4
            
            # Latent variable means
            cm01ec_lat_biv ~ 0*1
            cm03ec_lat_biv ~ 0*1
            cm05ec_lat_biv ~ 0*1
            cm07ec_lat_biv ~ 0*1
            
            # Latent variable variances and covariances
            cm01ec_lat_biv ~~ cm01ec_lat_biv
            cm03ec_lat_biv ~~ cm03ec_lat_biv
            cm05ec_lat_biv ~~ cm05ec_lat_biv
            cm07ec_lat_biv ~~ cm07ec_lat_biv
            
            # Level factor loadings
            ec_level_biv =~ 1*cm01ec_lat_biv + 1*cm03ec_lat_biv + 1*cm05ec_lat_biv + 1*cm07ec_lat_biv
            
            # Slope factor loadings
            ec_slope_biv =~ 0*cm01ec_lat_biv + 2*cm03ec_lat_biv + 4*cm05ec_lat_biv + 6*cm07ec_lat_biv
            
            # Means
            ec_level_biv ~ 0*1
            ec_slope_biv ~ 1
            
            # Variances
            ec_level_biv ~~ ec_level_biv
            ec_level_biv ~~ ec_slope_biv
            ec_slope_biv ~~ ec_slope_biv
            
            ## Define factors
            resources01_lat =~ 1*neighborhood_quality_w1 + lambdaB*criminal_events_w1 + lambdaC*parents_actions_w1 + lambdaD*interviewer_ratings_w1
            resources03_lat =~ 1*neighborhood_quality_w3 + lambdaB*criminal_events_w3 + lambdaC*parents_actions_w3 + lambdaD*interviewer_ratings_w3
            resources05_lat =~ 1*neighborhood_quality_w5 + lambdaB*criminal_events_w5 + lambdaC*parents_actions_w5 + lambdaD*interviewer_ratings_w5
            resources07_lat =~ 1*neighborhood_quality_w7 + lambdaB*criminal_events_w7 + lambdaD*interviewer_ratings_w7
                                  
            # Intercepts
            neighborhood_quality_w1 ~ 1
            criminal_events_w1 ~ j2*1
            parents_actions_w1 ~ 1
            interviewer_ratings_w1 ~ j4*1
            
            neighborhood_quality_w3 ~ 1
            criminal_events_w3 ~ j2*1
            parents_actions_w3 ~ 1
            interviewer_ratings_w3 ~ j4*1
                                  
            neighborhood_quality_w5 ~ 1
            criminal_events_w5 ~ j2*1
            parents_actions_w5 ~ 1
            interviewer_ratings_w5 ~ j4*1
                                  
            neighborhood_quality_w7 ~ 1
            criminal_events_w7 ~ j2*1
            interviewer_ratings_w7 ~ j4*1
                                  
            # Unique variances and covariances
            neighborhood_quality_w1 ~~ neighborhood_quality_w1
            criminal_events_w1 ~~ criminal_events_w1
            parents_actions_w1 ~~ parents_actions_w1
            interviewer_ratings_w1 ~~ interviewer_ratings_w1
                                  
            neighborhood_quality_w3 ~~ neighborhood_quality_w3
            criminal_events_w3 ~~ criminal_events_w3
            parents_actions_w3 ~~ parents_actions_w3
            interviewer_ratings_w3 ~~ interviewer_ratings_w3
                                  
            neighborhood_quality_w5 ~~ neighborhood_quality_w5
            criminal_events_w5 ~~ criminal_events_w5
            parents_actions_w5 ~~ parents_actions_w5
            interviewer_ratings_w5 ~~ interviewer_ratings_w5
                                  
            neighborhood_quality_w7 ~~ neighborhood_quality_w7
            criminal_events_w7 ~~ criminal_events_w7
            interviewer_ratings_w7 ~~ interviewer_ratings_w7
                                  
            neighborhood_quality_w1 ~~ neighborhood_quality_w3
            criminal_events_w1 ~~ criminal_events_w3
            parents_actions_w1 ~~ parents_actions_w3
            interviewer_ratings_w1 ~~ interviewer_ratings_w3
                      
            neighborhood_quality_w1 ~~ neighborhood_quality_w5
            criminal_events_w1 ~~ criminal_events_w5
            parents_actions_w1 ~~ parents_actions_w5
            interviewer_ratings_w1 ~~ interviewer_ratings_w5
                                  
            neighborhood_quality_w1 ~~ neighborhood_quality_w7
            criminal_events_w1 ~~ criminal_events_w7
            interviewer_ratings_w1 ~~ interviewer_ratings_w7
            
            neighborhood_quality_w3 ~~ neighborhood_quality_w5
            criminal_events_w3 ~~ criminal_events_w5
            parents_actions_w3 ~~ parents_actions_w5
            interviewer_ratings_w3 ~~ interviewer_ratings_w5
            
            neighborhood_quality_w3 ~~ neighborhood_quality_w7
            criminal_events_w3 ~~ criminal_events_w7
            interviewer_ratings_w3 ~~ interviewer_ratings_w7
            
            neighborhood_quality_w5 ~~ neighborhood_quality_w7
            criminal_events_w5 ~~ criminal_events_w7
            interviewer_ratings_w5 ~~ interviewer_ratings_w7
                                  
            # Latent variable means
            resources01_lat ~ 0*1
            resources03_lat ~ 0*1
            resources05_lat ~ 0*1
            resources07_lat ~ 0*1
                                  
            # Latent variable variances
            resources01_lat ~~ resources01_lat
            resources03_lat ~~ resources03_lat
            resources05_lat ~~ resources05_lat
            resources07_lat ~~ 0*resources07_lat
                                  
            # Level factor loadings
            resources_level =~ 1*resources01_lat + 1*resources03_lat + 1*resources05_lat + 1*resources07_lat
            
            # Slope factor loadings
            resources_slope =~ 0*resources01_lat + 2*resources03_lat + 4*resources05_lat + 6*resources07_lat
            
            # Means
            resources_level ~ 0*1
            resources_slope ~ 1
                                  
            # Variances
            resources_level ~~ resources_level
            resources_level ~~ resources_slope
            resources_slope ~~ resources_slope
            
            # Bivariate
            resources_level ~~ c(LL, LL)*ec_level_biv
            resources_slope ~~ c(SS, SS)*ec_slope_biv
            resources_level ~~ c(LS, LS)*ec_slope_biv
            ec_level_biv ~~ c(SL, SL)*resources_slope'

fit_ec_institutionalresources_bivariate_gender_constrained <- sem(ec_institutionalresources_bivariate_gender_constrained, data=dat, group = "c00gender", missing = "ml")
summary(fit_ec_institutionalresources_bivariate_gender_constrained, fit.measures=T, standardized = TRUE)

# Effortful Control and Social Cohesion

ec_socialcohesion_bivariate_gender_free <- '
            # Define factors
            cm01ec_lat_biv =~ 1*ec01_cmpar1 + lambda2*ec01_cmpar2 + lambda3*ec01_cmpar3 + lambda4*ec01_cmpar4
            cm03ec_lat_biv =~ 1*ec03_cmpar1 + lambda2*ec03_cmpar2 + lambda3*ec03_cmpar3 + lambda4*ec03_cmpar4
            cm05ec_lat_biv =~ 1*ec05_cmpar1 + lambda2*ec05_cmpar2 + lambda3*ec05_cmpar3 + lambda4*ec05_cmpar4
            cm07ec_lat_biv =~ 1*ec07_cmpar1 + lambda2*ec07_cmpar2 + lambda3*ec07_cmpar3 + lambda4*ec07_cmpar4
            
            # Intercepts
            ec01_cmpar1 ~ i1*1
            ec01_cmpar2 ~ i2*1
            ec01_cmpar3 ~ 1
            ec01_cmpar4 ~ i4*1
            
            ec03_cmpar1 ~ i1*1
            ec03_cmpar2 ~ i2*1
            ec03_cmpar3 ~ 1
            ec03_cmpar4 ~ i4*1
            
            ec05_cmpar1 ~ i1*1
            ec05_cmpar2 ~ i2*1
            ec05_cmpar3 ~ 1
            ec05_cmpar4 ~ i4*1
            
            ec07_cmpar1 ~ i1*1
            ec07_cmpar2 ~ i2*1
            ec07_cmpar3 ~ 1
            ec07_cmpar4 ~ i4*1
            
            # Unique variances and covariances
            ec01_cmpar1 ~~ ec01_cmpar1
            ec01_cmpar2 ~~ ec01_cmpar2
            ec01_cmpar3 ~~ ec01_cmpar3
            ec01_cmpar4 ~~ ec01_cmpar4
            
            ec03_cmpar1 ~~ ec03_cmpar1
            ec03_cmpar2 ~~ ec03_cmpar2
            ec03_cmpar3 ~~ ec03_cmpar3
            ec03_cmpar4 ~~ ec03_cmpar4
            
            ec05_cmpar1 ~~ ec05_cmpar1
            ec05_cmpar2 ~~ ec05_cmpar2
            ec05_cmpar3 ~~ ec05_cmpar3
            ec05_cmpar4 ~~ ec05_cmpar4
            
            ec07_cmpar1 ~~ ec07_cmpar1
            ec07_cmpar2 ~~ ec07_cmpar2
            ec07_cmpar3 ~~ ec07_cmpar3
            ec07_cmpar4 ~~ ec07_cmpar4
            
            ec01_cmpar1 ~~ ec03_cmpar1
            ec01_cmpar2 ~~ ec03_cmpar2
            ec01_cmpar3 ~~ ec03_cmpar3
            ec01_cmpar4 ~~ ec03_cmpar4
            
            ec01_cmpar1 ~~ ec05_cmpar1
            ec01_cmpar2 ~~ ec05_cmpar2
            ec01_cmpar3 ~~ ec05_cmpar3
            ec01_cmpar4 ~~ ec05_cmpar4
            
            ec01_cmpar1 ~~ ec07_cmpar1
            ec01_cmpar2 ~~ ec07_cmpar2
            ec01_cmpar3 ~~ ec07_cmpar3
            ec01_cmpar4 ~~ ec07_cmpar4
            
            ec03_cmpar1 ~~ ec05_cmpar1
            ec03_cmpar2 ~~ ec05_cmpar2
            ec03_cmpar3 ~~ ec05_cmpar3
            ec03_cmpar4 ~~ ec05_cmpar4
            
            ec03_cmpar1 ~~ ec07_cmpar1
            ec03_cmpar2 ~~ ec07_cmpar2
            ec03_cmpar3 ~~ ec07_cmpar3
            ec03_cmpar4 ~~ ec07_cmpar4
            
            ec05_cmpar1 ~~ ec07_cmpar1
            ec05_cmpar2 ~~ ec07_cmpar2
            ec05_cmpar3 ~~ ec07_cmpar3
            ec05_cmpar4 ~~ ec07_cmpar4
            
            # Latent variable means
            cm01ec_lat_biv ~ 0*1
            cm03ec_lat_biv ~ 0*1
            cm05ec_lat_biv ~ 0*1
            cm07ec_lat_biv ~ 0*1
            
            # Latent variable variances and covariances
            cm01ec_lat_biv ~~ cm01ec_lat_biv
            cm03ec_lat_biv ~~ cm03ec_lat_biv
            cm05ec_lat_biv ~~ cm05ec_lat_biv
            cm07ec_lat_biv ~~ cm07ec_lat_biv
            
            # Level factor loadings
            ec_level_biv =~ 1*cm01ec_lat_biv + 1*cm03ec_lat_biv + 1*cm05ec_lat_biv + 1*cm07ec_lat_biv
            
            # Slope factor loadings
            ec_slope_biv =~ 0*cm01ec_lat_biv + 2*cm03ec_lat_biv + 4*cm05ec_lat_biv + 6*cm07ec_lat_biv
            
            # Means
            ec_level_biv ~ 0*1
            ec_slope_biv ~ 1
            
            # Variances
            ec_level_biv ~~ ec_level_biv
            ec_level_biv ~~ ec_slope_biv
            ec_slope_biv ~~ ec_slope_biv
            
            ## Define factors
            social01_lat =~ 1*collective_efficacy_w1 + lambdaB*neighborhood_cohesion_w1 + lambdaC*reciprocated_exchange_w1 + lambdaD*proximity_family_w1 + lambdaE*good_neighbors_w1
            social03_lat =~ 1*collective_efficacy_w3 + lambdaB*neighborhood_cohesion_w3 + lambdaC*reciprocated_exchange_w3 + lambdaD*proximity_family_w3 + lambdaE*good_neighbors_w3
            social05_lat =~ 1*collective_efficacy_w5 + lambdaB*neighborhood_cohesion_w5 + lambdaC*reciprocated_exchange_w5 + lambdaD*proximity_family_w5 + lambdaE*good_neighbors_w5
            social07_lat =~ 1*collective_efficacy_w7 + lambdaE*good_neighbors_w7
                      
            # Intercepts
            collective_efficacy_w1 ~ j1*1
            neighborhood_cohesion_w1 ~ j2*1
            reciprocated_exchange_w1 ~ j3*1
            proximity_family_w1 ~ j4*1
            good_neighbors_w1 ~ 1
                      
            collective_efficacy_w3 ~ j1*1
            neighborhood_cohesion_w3 ~ j2*1
            reciprocated_exchange_w3 ~ j3*1
            proximity_family_w3 ~ j4*1
            good_neighbors_w3 ~ 1
                      
            collective_efficacy_w5 ~ j1*1
            neighborhood_cohesion_w5 ~ j2*1
            reciprocated_exchange_w5 ~ j3*1
            proximity_family_w5 ~ j4*1
            good_neighbors_w5 ~ 1
                      
            collective_efficacy_w7 ~ j1*1
            good_neighbors_w7 ~ 1
                      
            # Unique variances and covariances
            collective_efficacy_w1 ~~ collective_efficacy_w1
            neighborhood_cohesion_w1 ~~ neighborhood_cohesion_w1
            reciprocated_exchange_w1 ~~ reciprocated_exchange_w1
            proximity_family_w1 ~~ proximity_family_w1
            good_neighbors_w1 ~~ good_neighbors_w1
                      
            collective_efficacy_w3 ~~ collective_efficacy_w3
            neighborhood_cohesion_w3 ~~ neighborhood_cohesion_w3
            reciprocated_exchange_w3 ~~ reciprocated_exchange_w3
            proximity_family_w3 ~~ proximity_family_w3
            good_neighbors_w3 ~~ good_neighbors_w3
                      
            collective_efficacy_w5 ~~ collective_efficacy_w5
            neighborhood_cohesion_w5 ~~ neighborhood_cohesion_w5
            reciprocated_exchange_w5 ~~ reciprocated_exchange_w5
            proximity_family_w5 ~~ proximity_family_w5
            good_neighbors_w5 ~~ good_neighbors_w5
                      
            collective_efficacy_w7 ~~ collective_efficacy_w7
            good_neighbors_w7 ~~ good_neighbors_w7
                      
            collective_efficacy_w1 ~~ collective_efficacy_w3
            neighborhood_cohesion_w1 ~~ neighborhood_cohesion_w3
            reciprocated_exchange_w1 ~~ reciprocated_exchange_w3
            proximity_family_w1 ~~ proximity_family_w3
            good_neighbors_w1 ~~ good_neighbors_w3
                      
            collective_efficacy_w1 ~~ collective_efficacy_w5
            neighborhood_cohesion_w1 ~~ neighborhood_cohesion_w5
            reciprocated_exchange_w1 ~~ reciprocated_exchange_w5
            proximity_family_w1 ~~ proximity_family_w5
            good_neighbors_w1 ~~ good_neighbors_w5
                      
            collective_efficacy_w1 ~~ collective_efficacy_w7
            good_neighbors_w1 ~~ good_neighbors_w7
                      
            collective_efficacy_w3 ~~ collective_efficacy_w5
            neighborhood_cohesion_w3 ~~ neighborhood_cohesion_w5
            reciprocated_exchange_w3 ~~ reciprocated_exchange_w5
            proximity_family_w3 ~~ proximity_family_w5
            good_neighbors_w3 ~~ good_neighbors_w5
                      
            collective_efficacy_w3 ~~ collective_efficacy_w7
            good_neighbors_w3 ~~ good_neighbors_w7
                      
            collective_efficacy_w5 ~~ collective_efficacy_w7
            good_neighbors_w5 ~~ good_neighbors_w7
                      
            # Latent variable means
            social01_lat ~ 0*1
            social03_lat ~ 0*1
            social05_lat ~ 0*1
            social07_lat ~ 0*1
                      
            # Latent variable variances and covariances
            social01_lat ~~ social01_lat
            social03_lat ~~ social03_lat
            social05_lat ~~ social05_lat
            social07_lat ~~ 0*social07_lat

            # Level factor loadings
            social_level =~ 1*social01_lat + 1*social03_lat + 1*social05_lat + 1*social07_lat

            # Slope factor loadings
            social_slope =~ 0*social01_lat + 2*social03_lat + 4*social05_lat + 6*social07_lat

            # Means
            social_level ~ 0*1
            social_slope ~ 1
                      
            # Variances
            social_level ~~ social_level
            social_level ~~ social_slope
            social_slope ~~ social_slope
            
            # Bivariate
            social_level ~~ ec_level_biv
            social_slope ~~ ec_slope_biv
            social_level ~~ ec_slope_biv
            ec_level_biv ~~ social_slope'

fit_ec_socialcohesion_bivariate_gender_free <- sem(ec_socialcohesion_bivariate_gender_free, data=dat, group = "c00gender", missing = "ml")
summary(fit_ec_socialcohesion_bivariate_gender_free, fit.measures=T, standardized = TRUE)

ec_socialcohesion_bivariate_gender_constrained <- '
            # Define factors
            cm01ec_lat_biv =~ 1*ec01_cmpar1 + lambda2*ec01_cmpar2 + lambda3*ec01_cmpar3 + lambda4*ec01_cmpar4
            cm03ec_lat_biv =~ 1*ec03_cmpar1 + lambda2*ec03_cmpar2 + lambda3*ec03_cmpar3 + lambda4*ec03_cmpar4
            cm05ec_lat_biv =~ 1*ec05_cmpar1 + lambda2*ec05_cmpar2 + lambda3*ec05_cmpar3 + lambda4*ec05_cmpar4
            cm07ec_lat_biv =~ 1*ec07_cmpar1 + lambda2*ec07_cmpar2 + lambda3*ec07_cmpar3 + lambda4*ec07_cmpar4
            
            # Intercepts
            ec01_cmpar1 ~ i1*1
            ec01_cmpar2 ~ i2*1
            ec01_cmpar3 ~ 1
            ec01_cmpar4 ~ i4*1
            
            ec03_cmpar1 ~ i1*1
            ec03_cmpar2 ~ i2*1
            ec03_cmpar3 ~ 1
            ec03_cmpar4 ~ i4*1
            
            ec05_cmpar1 ~ i1*1
            ec05_cmpar2 ~ i2*1
            ec05_cmpar3 ~ 1
            ec05_cmpar4 ~ i4*1
            
            ec07_cmpar1 ~ i1*1
            ec07_cmpar2 ~ i2*1
            ec07_cmpar3 ~ 1
            ec07_cmpar4 ~ i4*1
            
            # Unique variances and covariances
            ec01_cmpar1 ~~ ec01_cmpar1
            ec01_cmpar2 ~~ ec01_cmpar2
            ec01_cmpar3 ~~ ec01_cmpar3
            ec01_cmpar4 ~~ ec01_cmpar4
            
            ec03_cmpar1 ~~ ec03_cmpar1
            ec03_cmpar2 ~~ ec03_cmpar2
            ec03_cmpar3 ~~ ec03_cmpar3
            ec03_cmpar4 ~~ ec03_cmpar4
            
            ec05_cmpar1 ~~ ec05_cmpar1
            ec05_cmpar2 ~~ ec05_cmpar2
            ec05_cmpar3 ~~ ec05_cmpar3
            ec05_cmpar4 ~~ ec05_cmpar4
            
            ec07_cmpar1 ~~ ec07_cmpar1
            ec07_cmpar2 ~~ ec07_cmpar2
            ec07_cmpar3 ~~ ec07_cmpar3
            ec07_cmpar4 ~~ ec07_cmpar4
            
            ec01_cmpar1 ~~ ec03_cmpar1
            ec01_cmpar2 ~~ ec03_cmpar2
            ec01_cmpar3 ~~ ec03_cmpar3
            ec01_cmpar4 ~~ ec03_cmpar4
            
            ec01_cmpar1 ~~ ec05_cmpar1
            ec01_cmpar2 ~~ ec05_cmpar2
            ec01_cmpar3 ~~ ec05_cmpar3
            ec01_cmpar4 ~~ ec05_cmpar4
            
            ec01_cmpar1 ~~ ec07_cmpar1
            ec01_cmpar2 ~~ ec07_cmpar2
            ec01_cmpar3 ~~ ec07_cmpar3
            ec01_cmpar4 ~~ ec07_cmpar4
            
            ec03_cmpar1 ~~ ec05_cmpar1
            ec03_cmpar2 ~~ ec05_cmpar2
            ec03_cmpar3 ~~ ec05_cmpar3
            ec03_cmpar4 ~~ ec05_cmpar4
            
            ec03_cmpar1 ~~ ec07_cmpar1
            ec03_cmpar2 ~~ ec07_cmpar2
            ec03_cmpar3 ~~ ec07_cmpar3
            ec03_cmpar4 ~~ ec07_cmpar4
            
            ec05_cmpar1 ~~ ec07_cmpar1
            ec05_cmpar2 ~~ ec07_cmpar2
            ec05_cmpar3 ~~ ec07_cmpar3
            ec05_cmpar4 ~~ ec07_cmpar4
            
            # Latent variable means
            cm01ec_lat_biv ~ 0*1
            cm03ec_lat_biv ~ 0*1
            cm05ec_lat_biv ~ 0*1
            cm07ec_lat_biv ~ 0*1
            
            # Latent variable variances and covariances
            cm01ec_lat_biv ~~ cm01ec_lat_biv
            cm03ec_lat_biv ~~ cm03ec_lat_biv
            cm05ec_lat_biv ~~ cm05ec_lat_biv
            cm07ec_lat_biv ~~ cm07ec_lat_biv
            
            # Level factor loadings
            ec_level_biv =~ 1*cm01ec_lat_biv + 1*cm03ec_lat_biv + 1*cm05ec_lat_biv + 1*cm07ec_lat_biv
            
            # Slope factor loadings
            ec_slope_biv =~ 0*cm01ec_lat_biv + 2*cm03ec_lat_biv + 4*cm05ec_lat_biv + 6*cm07ec_lat_biv
            
            # Means
            ec_level_biv ~ 0*1
            ec_slope_biv ~ 1
            
            # Variances
            ec_level_biv ~~ ec_level_biv
            ec_level_biv ~~ ec_slope_biv
            ec_slope_biv ~~ ec_slope_biv
            
            ## Define factors
            social01_lat =~ 1*collective_efficacy_w1 + lambdaB*neighborhood_cohesion_w1 + lambdaC*reciprocated_exchange_w1 + lambdaD*proximity_family_w1 + lambdaE*good_neighbors_w1
            social03_lat =~ 1*collective_efficacy_w3 + lambdaB*neighborhood_cohesion_w3 + lambdaC*reciprocated_exchange_w3 + lambdaD*proximity_family_w3 + lambdaE*good_neighbors_w3
            social05_lat =~ 1*collective_efficacy_w5 + lambdaB*neighborhood_cohesion_w5 + lambdaC*reciprocated_exchange_w5 + lambdaD*proximity_family_w5 + lambdaE*good_neighbors_w5
            social07_lat =~ 1*collective_efficacy_w7 + lambdaE*good_neighbors_w7
                      
            # Intercepts
            collective_efficacy_w1 ~ j1*1
            neighborhood_cohesion_w1 ~ j2*1
            reciprocated_exchange_w1 ~ j3*1
            proximity_family_w1 ~ j4*1
            good_neighbors_w1 ~ 1
                      
            collective_efficacy_w3 ~ j1*1
            neighborhood_cohesion_w3 ~ j2*1
            reciprocated_exchange_w3 ~ j3*1
            proximity_family_w3 ~ j4*1
            good_neighbors_w3 ~ 1
                      
            collective_efficacy_w5 ~ j1*1
            neighborhood_cohesion_w5 ~ j2*1
            reciprocated_exchange_w5 ~ j3*1
            proximity_family_w5 ~ j4*1
            good_neighbors_w5 ~ 1
                      
            collective_efficacy_w7 ~ j1*1
            good_neighbors_w7 ~ 1
                      
            # Unique variances and covariances
            collective_efficacy_w1 ~~ collective_efficacy_w1
            neighborhood_cohesion_w1 ~~ neighborhood_cohesion_w1
            reciprocated_exchange_w1 ~~ reciprocated_exchange_w1
            proximity_family_w1 ~~ proximity_family_w1
            good_neighbors_w1 ~~ good_neighbors_w1
                      
            collective_efficacy_w3 ~~ collective_efficacy_w3
            neighborhood_cohesion_w3 ~~ neighborhood_cohesion_w3
            reciprocated_exchange_w3 ~~ reciprocated_exchange_w3
            proximity_family_w3 ~~ proximity_family_w3
            good_neighbors_w3 ~~ good_neighbors_w3
                      
            collective_efficacy_w5 ~~ collective_efficacy_w5
            neighborhood_cohesion_w5 ~~ neighborhood_cohesion_w5
            reciprocated_exchange_w5 ~~ reciprocated_exchange_w5
            proximity_family_w5 ~~ proximity_family_w5
            good_neighbors_w5 ~~ good_neighbors_w5
                      
            collective_efficacy_w7 ~~ collective_efficacy_w7
            good_neighbors_w7 ~~ good_neighbors_w7
                      
            collective_efficacy_w1 ~~ collective_efficacy_w3
            neighborhood_cohesion_w1 ~~ neighborhood_cohesion_w3
            reciprocated_exchange_w1 ~~ reciprocated_exchange_w3
            proximity_family_w1 ~~ proximity_family_w3
            good_neighbors_w1 ~~ good_neighbors_w3
                      
            collective_efficacy_w1 ~~ collective_efficacy_w5
            neighborhood_cohesion_w1 ~~ neighborhood_cohesion_w5
            reciprocated_exchange_w1 ~~ reciprocated_exchange_w5
            proximity_family_w1 ~~ proximity_family_w5
            good_neighbors_w1 ~~ good_neighbors_w5
                      
            collective_efficacy_w1 ~~ collective_efficacy_w7
            good_neighbors_w1 ~~ good_neighbors_w7
                      
            collective_efficacy_w3 ~~ collective_efficacy_w5
            neighborhood_cohesion_w3 ~~ neighborhood_cohesion_w5
            reciprocated_exchange_w3 ~~ reciprocated_exchange_w5
            proximity_family_w3 ~~ proximity_family_w5
            good_neighbors_w3 ~~ good_neighbors_w5
                      
            collective_efficacy_w3 ~~ collective_efficacy_w7
            good_neighbors_w3 ~~ good_neighbors_w7
                      
            collective_efficacy_w5 ~~ collective_efficacy_w7
            good_neighbors_w5 ~~ good_neighbors_w7
                      
            # Latent variable means
            social01_lat ~ 0*1
            social03_lat ~ 0*1
            social05_lat ~ 0*1
            social07_lat ~ 0*1
                      
            # Latent variable variances and covariances
            social01_lat ~~ social01_lat
            social03_lat ~~ social03_lat
            social05_lat ~~ social05_lat
            social07_lat ~~ 0*social07_lat

            # Level factor loadings
            social_level =~ 1*social01_lat + 1*social03_lat + 1*social05_lat + 1*social07_lat

            # Slope factor loadings
            social_slope =~ 0*social01_lat + 2*social03_lat + 4*social05_lat + 6*social07_lat

            # Means
            social_level ~ 0*1
            social_slope ~ 1
                      
            # Variances
            social_level ~~ social_level
            social_level ~~ social_slope
            social_slope ~~ social_slope
            
            # Bivariate
            social_level ~~ c(LL, LL)*ec_level_biv
            social_slope ~~ c(SS, SS)*ec_slope_biv
            social_level ~~ c(LS, LS)*ec_slope_biv
            ec_level_biv ~~ c(SL, SL)*social_slope'

fit_ec_socialcohesion_bivariate_gender_constrained <- sem(ec_socialcohesion_bivariate_gender_constrained, data=dat, group = "c00gender", missing = "ml")
summary(fit_ec_socialcohesion_bivariate_gender_constrained, fit.measures=T, standardized = TRUE)

# Negative Emotionality and Institutional Resources

ne_institutionalresources_bivariate_gender_free <- '
            # Define factors
            cm01nebeh_lat_biv =~ 1*nebeh01_cmpar1 + lambda2*nebeh01_cmpar2 + lambda3*nebeh01_cmpar3 + lambda4*nebeh01_cmpar4
            cm03nebeh_lat_biv =~ 1*nebeh03_cmpar1 + lambda2*nebeh03_cmpar2 + lambda3*nebeh03_cmpar3 + lambda4*nebeh03_cmpar4
            cm05nebeh_lat_biv =~ 1*nebeh05_cmpar1 + lambda2*nebeh05_cmpar2 + lambda3*nebeh05_cmpar3 + lambda4*nebeh05_cmpar4
            cm07nebeh_lat_biv =~ 1*nebeh07_cmpar1 + lambda2*nebeh07_cmpar2 + lambda3*nebeh07_cmpar3 + lambda4*nebeh07_cmpar4
            
            # Intercepts
            nebeh01_cmpar1 ~ i1*1
            nebeh01_cmpar2 ~ 1
            nebeh01_cmpar3 ~ i3*1
            nebeh01_cmpar4 ~ i4*1
            
            nebeh03_cmpar1 ~ i1*1
            nebeh03_cmpar2 ~ 1
            nebeh03_cmpar3 ~ i3*1
            nebeh03_cmpar4 ~ i4*1
            
            nebeh05_cmpar1 ~ i1*1
            nebeh05_cmpar2 ~ 1
            nebeh05_cmpar3 ~ i3*1
            nebeh05_cmpar4 ~ i4*1
            
            nebeh07_cmpar1 ~ i1*1
            nebeh07_cmpar2 ~ 1
            nebeh07_cmpar3 ~ i3*1
            nebeh07_cmpar4 ~ i4*1
            
            # Unique variances and covariances
            nebeh01_cmpar1 ~~ nebeh01_cmpar1
            nebeh01_cmpar2 ~~ nebeh01_cmpar2
            nebeh01_cmpar3 ~~ nebeh01_cmpar3
            nebeh01_cmpar4 ~~ nebeh01_cmpar4
            
            nebeh03_cmpar1 ~~ nebeh03_cmpar1
            nebeh03_cmpar2 ~~ nebeh03_cmpar2
            nebeh03_cmpar3 ~~ nebeh03_cmpar3
            nebeh03_cmpar4 ~~ nebeh03_cmpar4
            
            nebeh05_cmpar1 ~~ nebeh05_cmpar1
            nebeh05_cmpar2 ~~ nebeh05_cmpar2
            nebeh05_cmpar3 ~~ nebeh05_cmpar3
            nebeh05_cmpar4 ~~ nebeh05_cmpar4
            
            nebeh07_cmpar1 ~~ nebeh07_cmpar1
            nebeh07_cmpar2 ~~ nebeh07_cmpar2
            nebeh07_cmpar3 ~~ nebeh07_cmpar3
            nebeh07_cmpar4 ~~ nebeh07_cmpar4
            
            nebeh01_cmpar1 ~~ nebeh03_cmpar1
            nebeh01_cmpar2 ~~ nebeh03_cmpar2
            nebeh01_cmpar3 ~~ nebeh03_cmpar3
            nebeh01_cmpar4 ~~ nebeh03_cmpar4
            
            nebeh01_cmpar1 ~~ nebeh05_cmpar1
            nebeh01_cmpar2 ~~ nebeh05_cmpar2
            nebeh01_cmpar3 ~~ nebeh05_cmpar3
            nebeh01_cmpar4 ~~ nebeh05_cmpar4
            
            nebeh01_cmpar1 ~~ nebeh07_cmpar1
            nebeh01_cmpar2 ~~ nebeh07_cmpar2
            nebeh01_cmpar3 ~~ nebeh07_cmpar3
            nebeh01_cmpar4 ~~ nebeh07_cmpar4
            
            nebeh03_cmpar1 ~~ nebeh05_cmpar1
            nebeh03_cmpar2 ~~ nebeh05_cmpar2
            nebeh03_cmpar3 ~~ nebeh05_cmpar3
            nebeh03_cmpar4 ~~ nebeh05_cmpar4
            
            nebeh03_cmpar1 ~~ nebeh07_cmpar1
            nebeh03_cmpar2 ~~ nebeh07_cmpar2
            nebeh03_cmpar3 ~~ nebeh07_cmpar3
            nebeh03_cmpar4 ~~ nebeh07_cmpar4
            
            nebeh05_cmpar1 ~~ nebeh07_cmpar1
            nebeh05_cmpar2 ~~ nebeh07_cmpar2
            nebeh05_cmpar3 ~~ nebeh07_cmpar3
            nebeh05_cmpar4 ~~ nebeh07_cmpar4
            
            # Latent variable means
            cm01nebeh_lat_biv ~ 0*1
            cm03nebeh_lat_biv ~ 0*1
            cm05nebeh_lat_biv ~ 0*1
            cm07nebeh_lat_biv ~ 0*1
            
            # Latent variable variances and covariances
            cm01nebeh_lat_biv ~~ cm01nebeh_lat_biv
            cm03nebeh_lat_biv ~~ cm03nebeh_lat_biv
            cm05nebeh_lat_biv ~~ cm05nebeh_lat_biv
            cm07nebeh_lat_biv ~~ cm07nebeh_lat_biv
            
            # Level factor loadings
            nebeh_level_biv =~ 1*cm01nebeh_lat_biv + 1*cm03nebeh_lat_biv + 1*cm05nebeh_lat_biv + 1*cm07nebeh_lat_biv
            
            # Slope factor loadings
            nebeh_slope_biv =~ 0*cm01nebeh_lat_biv + 2*cm03nebeh_lat_biv + 4*cm05nebeh_lat_biv + 6*cm07nebeh_lat_biv
            
            # Means
            nebeh_level_biv ~ 0*1
            nebeh_slope_biv ~ 1
            
            # Variances
            nebeh_level_biv ~~ nebeh_level_biv
            nebeh_level_biv ~~ nebeh_slope_biv
            nebeh_slope_biv ~~ nebeh_slope_biv
            
            ## Define factors
            resources01_lat =~ 1*neighborhood_quality_w1 + lambdaB*criminal_events_w1 + lambdaC*parents_actions_w1 + lambdaD*interviewer_ratings_w1
            resources03_lat =~ 1*neighborhood_quality_w3 + lambdaB*criminal_events_w3 + lambdaC*parents_actions_w3 + lambdaD*interviewer_ratings_w3
            resources05_lat =~ 1*neighborhood_quality_w5 + lambdaB*criminal_events_w5 + lambdaC*parents_actions_w5 + lambdaD*interviewer_ratings_w5
            resources07_lat =~ 1*neighborhood_quality_w7 + lambdaB*criminal_events_w7 + lambdaD*interviewer_ratings_w7
                                  
            # Intercepts
            neighborhood_quality_w1 ~ 1
            criminal_events_w1 ~ j2*1
            parents_actions_w1 ~ 1
            interviewer_ratings_w1 ~ j4*1
            
            neighborhood_quality_w3 ~ 1
            criminal_events_w3 ~ j2*1
            parents_actions_w3 ~ 1
            interviewer_ratings_w3 ~ j4*1
                                  
            neighborhood_quality_w5 ~ 1
            criminal_events_w5 ~ j2*1
            parents_actions_w5 ~ 1
            interviewer_ratings_w5 ~ j4*1
                                  
            neighborhood_quality_w7 ~ 1
            criminal_events_w7 ~ j2*1
            interviewer_ratings_w7 ~ j4*1
                                  
            # Unique variances and covariances
            neighborhood_quality_w1 ~~ neighborhood_quality_w1
            criminal_events_w1 ~~ criminal_events_w1
            parents_actions_w1 ~~ parents_actions_w1
            interviewer_ratings_w1 ~~ interviewer_ratings_w1
                                  
            neighborhood_quality_w3 ~~ neighborhood_quality_w3
            criminal_events_w3 ~~ criminal_events_w3
            parents_actions_w3 ~~ parents_actions_w3
            interviewer_ratings_w3 ~~ interviewer_ratings_w3
                                  
            neighborhood_quality_w5 ~~ neighborhood_quality_w5
            criminal_events_w5 ~~ criminal_events_w5
            parents_actions_w5 ~~ parents_actions_w5
            interviewer_ratings_w5 ~~ interviewer_ratings_w5
                                  
            neighborhood_quality_w7 ~~ neighborhood_quality_w7
            criminal_events_w7 ~~ criminal_events_w7
            interviewer_ratings_w7 ~~ interviewer_ratings_w7
                                  
            neighborhood_quality_w1 ~~ neighborhood_quality_w3
            criminal_events_w1 ~~ criminal_events_w3
            parents_actions_w1 ~~ parents_actions_w3
            interviewer_ratings_w1 ~~ interviewer_ratings_w3
                      
            neighborhood_quality_w1 ~~ neighborhood_quality_w5
            criminal_events_w1 ~~ criminal_events_w5
            parents_actions_w1 ~~ parents_actions_w5
            interviewer_ratings_w1 ~~ interviewer_ratings_w5
                                  
            neighborhood_quality_w1 ~~ neighborhood_quality_w7
            criminal_events_w1 ~~ criminal_events_w7
            interviewer_ratings_w1 ~~ interviewer_ratings_w7
            
            neighborhood_quality_w3 ~~ neighborhood_quality_w5
            criminal_events_w3 ~~ criminal_events_w5
            parents_actions_w3 ~~ parents_actions_w5
            interviewer_ratings_w3 ~~ interviewer_ratings_w5
            
            neighborhood_quality_w3 ~~ neighborhood_quality_w7
            criminal_events_w3 ~~ criminal_events_w7
            interviewer_ratings_w3 ~~ interviewer_ratings_w7
            
            neighborhood_quality_w5 ~~ neighborhood_quality_w7
            criminal_events_w5 ~~ criminal_events_w7
            interviewer_ratings_w5 ~~ interviewer_ratings_w7
                                  
            # Latent variable means
            resources01_lat ~ 0*1
            resources03_lat ~ 0*1
            resources05_lat ~ 0*1
            resources07_lat ~ 0*1
                                  
            # Latent variable variances
            resources01_lat ~~ resources01_lat
            resources03_lat ~~ resources03_lat
            resources05_lat ~~ resources05_lat
            resources07_lat ~~ 0*resources07_lat
                                  
            # Level factor loadings
            resources_level =~ 1*resources01_lat + 1*resources03_lat + 1*resources05_lat + 1*resources07_lat
            
            # Slope factor loadings
            resources_slope =~ 0*resources01_lat + 2*resources03_lat + 4*resources05_lat + 6*resources07_lat
            
            # Means
            resources_level ~ 0*1
            resources_slope ~ 1
                                  
            # Variances
            resources_level ~~ resources_level
            resources_level ~~ resources_slope
            resources_slope ~~ resources_slope
            
            # Bivariate
            resources_level ~~ nebeh_level_biv
            resources_slope ~~ nebeh_slope_biv
            resources_level ~~ nebeh_slope_biv
            nebeh_level_biv ~~ resources_slope'

fit_ne_institutionalresources_bivariate_gender_free <- sem(ne_institutionalresources_bivariate_gender_free, data=dat, group = "c00gender", missing = "ml")
summary(fit_ne_institutionalresources_bivariate_gender_free, fit.measures=T, standardized = TRUE)

ne_institutionalresources_bivariate_gender_constrained <- '
            # Define factors
            cm01nebeh_lat_biv =~ 1*nebeh01_cmpar1 + lambda2*nebeh01_cmpar2 + lambda3*nebeh01_cmpar3 + lambda4*nebeh01_cmpar4
            cm03nebeh_lat_biv =~ 1*nebeh03_cmpar1 + lambda2*nebeh03_cmpar2 + lambda3*nebeh03_cmpar3 + lambda4*nebeh03_cmpar4
            cm05nebeh_lat_biv =~ 1*nebeh05_cmpar1 + lambda2*nebeh05_cmpar2 + lambda3*nebeh05_cmpar3 + lambda4*nebeh05_cmpar4
            cm07nebeh_lat_biv =~ 1*nebeh07_cmpar1 + lambda2*nebeh07_cmpar2 + lambda3*nebeh07_cmpar3 + lambda4*nebeh07_cmpar4
            
            # Intercepts
            nebeh01_cmpar1 ~ i1*1
            nebeh01_cmpar2 ~ 1
            nebeh01_cmpar3 ~ i3*1
            nebeh01_cmpar4 ~ i4*1
            
            nebeh03_cmpar1 ~ i1*1
            nebeh03_cmpar2 ~ 1
            nebeh03_cmpar3 ~ i3*1
            nebeh03_cmpar4 ~ i4*1
            
            nebeh05_cmpar1 ~ i1*1
            nebeh05_cmpar2 ~ 1
            nebeh05_cmpar3 ~ i3*1
            nebeh05_cmpar4 ~ i4*1
            
            nebeh07_cmpar1 ~ i1*1
            nebeh07_cmpar2 ~ 1
            nebeh07_cmpar3 ~ i3*1
            nebeh07_cmpar4 ~ i4*1
            
            # Unique variances and covariances
            nebeh01_cmpar1 ~~ nebeh01_cmpar1
            nebeh01_cmpar2 ~~ nebeh01_cmpar2
            nebeh01_cmpar3 ~~ nebeh01_cmpar3
            nebeh01_cmpar4 ~~ nebeh01_cmpar4
            
            nebeh03_cmpar1 ~~ nebeh03_cmpar1
            nebeh03_cmpar2 ~~ nebeh03_cmpar2
            nebeh03_cmpar3 ~~ nebeh03_cmpar3
            nebeh03_cmpar4 ~~ nebeh03_cmpar4
            
            nebeh05_cmpar1 ~~ nebeh05_cmpar1
            nebeh05_cmpar2 ~~ nebeh05_cmpar2
            nebeh05_cmpar3 ~~ nebeh05_cmpar3
            nebeh05_cmpar4 ~~ nebeh05_cmpar4
            
            nebeh07_cmpar1 ~~ nebeh07_cmpar1
            nebeh07_cmpar2 ~~ nebeh07_cmpar2
            nebeh07_cmpar3 ~~ nebeh07_cmpar3
            nebeh07_cmpar4 ~~ nebeh07_cmpar4
            
            nebeh01_cmpar1 ~~ nebeh03_cmpar1
            nebeh01_cmpar2 ~~ nebeh03_cmpar2
            nebeh01_cmpar3 ~~ nebeh03_cmpar3
            nebeh01_cmpar4 ~~ nebeh03_cmpar4
            
            nebeh01_cmpar1 ~~ nebeh05_cmpar1
            nebeh01_cmpar2 ~~ nebeh05_cmpar2
            nebeh01_cmpar3 ~~ nebeh05_cmpar3
            nebeh01_cmpar4 ~~ nebeh05_cmpar4
            
            nebeh01_cmpar1 ~~ nebeh07_cmpar1
            nebeh01_cmpar2 ~~ nebeh07_cmpar2
            nebeh01_cmpar3 ~~ nebeh07_cmpar3
            nebeh01_cmpar4 ~~ nebeh07_cmpar4
            
            nebeh03_cmpar1 ~~ nebeh05_cmpar1
            nebeh03_cmpar2 ~~ nebeh05_cmpar2
            nebeh03_cmpar3 ~~ nebeh05_cmpar3
            nebeh03_cmpar4 ~~ nebeh05_cmpar4
            
            nebeh03_cmpar1 ~~ nebeh07_cmpar1
            nebeh03_cmpar2 ~~ nebeh07_cmpar2
            nebeh03_cmpar3 ~~ nebeh07_cmpar3
            nebeh03_cmpar4 ~~ nebeh07_cmpar4
            
            nebeh05_cmpar1 ~~ nebeh07_cmpar1
            nebeh05_cmpar2 ~~ nebeh07_cmpar2
            nebeh05_cmpar3 ~~ nebeh07_cmpar3
            nebeh05_cmpar4 ~~ nebeh07_cmpar4
            
            # Latent variable means
            cm01nebeh_lat_biv ~ 0*1
            cm03nebeh_lat_biv ~ 0*1
            cm05nebeh_lat_biv ~ 0*1
            cm07nebeh_lat_biv ~ 0*1
            
            # Latent variable variances and covariances
            cm01nebeh_lat_biv ~~ cm01nebeh_lat_biv
            cm03nebeh_lat_biv ~~ cm03nebeh_lat_biv
            cm05nebeh_lat_biv ~~ cm05nebeh_lat_biv
            cm07nebeh_lat_biv ~~ cm07nebeh_lat_biv
            
            # Level factor loadings
            nebeh_level_biv =~ 1*cm01nebeh_lat_biv + 1*cm03nebeh_lat_biv + 1*cm05nebeh_lat_biv + 1*cm07nebeh_lat_biv
            
            # Slope factor loadings
            nebeh_slope_biv =~ 0*cm01nebeh_lat_biv + 2*cm03nebeh_lat_biv + 4*cm05nebeh_lat_biv + 6*cm07nebeh_lat_biv
            
            # Means
            nebeh_level_biv ~ 0*1
            nebeh_slope_biv ~ 1
            
            # Variances
            nebeh_level_biv ~~ nebeh_level_biv
            nebeh_level_biv ~~ nebeh_slope_biv
            nebeh_slope_biv ~~ nebeh_slope_biv
            
            ## Define factors
            resources01_lat =~ 1*neighborhood_quality_w1 + lambdaB*criminal_events_w1 + lambdaC*parents_actions_w1 + lambdaD*interviewer_ratings_w1
            resources03_lat =~ 1*neighborhood_quality_w3 + lambdaB*criminal_events_w3 + lambdaC*parents_actions_w3 + lambdaD*interviewer_ratings_w3
            resources05_lat =~ 1*neighborhood_quality_w5 + lambdaB*criminal_events_w5 + lambdaC*parents_actions_w5 + lambdaD*interviewer_ratings_w5
            resources07_lat =~ 1*neighborhood_quality_w7 + lambdaB*criminal_events_w7 + lambdaD*interviewer_ratings_w7
                                  
            # Intercepts
            neighborhood_quality_w1 ~ 1
            criminal_events_w1 ~ j2*1
            parents_actions_w1 ~ 1
            interviewer_ratings_w1 ~ j4*1
            
            neighborhood_quality_w3 ~ 1
            criminal_events_w3 ~ j2*1
            parents_actions_w3 ~ 1
            interviewer_ratings_w3 ~ j4*1
                                  
            neighborhood_quality_w5 ~ 1
            criminal_events_w5 ~ j2*1
            parents_actions_w5 ~ 1
            interviewer_ratings_w5 ~ j4*1
                                  
            neighborhood_quality_w7 ~ 1
            criminal_events_w7 ~ j2*1
            interviewer_ratings_w7 ~ j4*1
                                  
            # Unique variances and covariances
            neighborhood_quality_w1 ~~ neighborhood_quality_w1
            criminal_events_w1 ~~ criminal_events_w1
            parents_actions_w1 ~~ parents_actions_w1
            interviewer_ratings_w1 ~~ interviewer_ratings_w1
                                  
            neighborhood_quality_w3 ~~ neighborhood_quality_w3
            criminal_events_w3 ~~ criminal_events_w3
            parents_actions_w3 ~~ parents_actions_w3
            interviewer_ratings_w3 ~~ interviewer_ratings_w3
                                  
            neighborhood_quality_w5 ~~ neighborhood_quality_w5
            criminal_events_w5 ~~ criminal_events_w5
            parents_actions_w5 ~~ parents_actions_w5
            interviewer_ratings_w5 ~~ interviewer_ratings_w5
                                  
            neighborhood_quality_w7 ~~ neighborhood_quality_w7
            criminal_events_w7 ~~ criminal_events_w7
            interviewer_ratings_w7 ~~ interviewer_ratings_w7
                                  
            neighborhood_quality_w1 ~~ neighborhood_quality_w3
            criminal_events_w1 ~~ criminal_events_w3
            parents_actions_w1 ~~ parents_actions_w3
            interviewer_ratings_w1 ~~ interviewer_ratings_w3
                      
            neighborhood_quality_w1 ~~ neighborhood_quality_w5
            criminal_events_w1 ~~ criminal_events_w5
            parents_actions_w1 ~~ parents_actions_w5
            interviewer_ratings_w1 ~~ interviewer_ratings_w5
                                  
            neighborhood_quality_w1 ~~ neighborhood_quality_w7
            criminal_events_w1 ~~ criminal_events_w7
            interviewer_ratings_w1 ~~ interviewer_ratings_w7
            
            neighborhood_quality_w3 ~~ neighborhood_quality_w5
            criminal_events_w3 ~~ criminal_events_w5
            parents_actions_w3 ~~ parents_actions_w5
            interviewer_ratings_w3 ~~ interviewer_ratings_w5
            
            neighborhood_quality_w3 ~~ neighborhood_quality_w7
            criminal_events_w3 ~~ criminal_events_w7
            interviewer_ratings_w3 ~~ interviewer_ratings_w7
            
            neighborhood_quality_w5 ~~ neighborhood_quality_w7
            criminal_events_w5 ~~ criminal_events_w7
            interviewer_ratings_w5 ~~ interviewer_ratings_w7
                                  
            # Latent variable means
            resources01_lat ~ 0*1
            resources03_lat ~ 0*1
            resources05_lat ~ 0*1
            resources07_lat ~ 0*1
                                  
            # Latent variable variances
            resources01_lat ~~ resources01_lat
            resources03_lat ~~ resources03_lat
            resources05_lat ~~ resources05_lat
            resources07_lat ~~ 0*resources07_lat
                                  
            # Level factor loadings
            resources_level =~ 1*resources01_lat + 1*resources03_lat + 1*resources05_lat + 1*resources07_lat
            
            # Slope factor loadings
            resources_slope =~ 0*resources01_lat + 2*resources03_lat + 4*resources05_lat + 6*resources07_lat
            
            # Means
            resources_level ~ 0*1
            resources_slope ~ 1
                                  
            # Variances
            resources_level ~~ resources_level
            resources_level ~~ resources_slope
            resources_slope ~~ resources_slope
            
            # Bivariate
            resources_level ~~ c(LL, LL)*nebeh_level_biv
            resources_slope ~~ c(SS, SS)*nebeh_slope_biv
            resources_level ~~ c(LS, LS)*nebeh_slope_biv
            nebeh_level_biv ~~ c(SL, SL)*resources_slope'

fit_ne_institutionalresources_bivariate_gender_constrained <- sem(ne_institutionalresources_bivariate_gender_constrained, data=dat, group = "c00gender", missing = "ml")
summary(fit_ne_institutionalresources_bivariate_gender_constrained, fit.measures=T, standardized = TRUE)

# Negative Emotionality and Social Cohesion

ne_socialcohesion_bivariate_gender_free <- '
            # Define factors
            cm01nebeh_lat_biv =~ 1*nebeh01_cmpar1 + lambda2*nebeh01_cmpar2 + lambda3*nebeh01_cmpar3 + lambda4*nebeh01_cmpar4
            cm03nebeh_lat_biv =~ 1*nebeh03_cmpar1 + lambda2*nebeh03_cmpar2 + lambda3*nebeh03_cmpar3 + lambda4*nebeh03_cmpar4
            cm05nebeh_lat_biv =~ 1*nebeh05_cmpar1 + lambda2*nebeh05_cmpar2 + lambda3*nebeh05_cmpar3 + lambda4*nebeh05_cmpar4
            cm07nebeh_lat_biv =~ 1*nebeh07_cmpar1 + lambda2*nebeh07_cmpar2 + lambda3*nebeh07_cmpar3 + lambda4*nebeh07_cmpar4
            
            # Intercepts
            nebeh01_cmpar1 ~ i1*1
            nebeh01_cmpar2 ~ 1
            nebeh01_cmpar3 ~ i3*1
            nebeh01_cmpar4 ~ i4*1
            
            nebeh03_cmpar1 ~ i1*1
            nebeh03_cmpar2 ~ 1
            nebeh03_cmpar3 ~ i3*1
            nebeh03_cmpar4 ~ i4*1
            
            nebeh05_cmpar1 ~ i1*1
            nebeh05_cmpar2 ~ 1
            nebeh05_cmpar3 ~ i3*1
            nebeh05_cmpar4 ~ i4*1
            
            nebeh07_cmpar1 ~ i1*1
            nebeh07_cmpar2 ~ 1
            nebeh07_cmpar3 ~ i3*1
            nebeh07_cmpar4 ~ i4*1
            
            # Unique variances and covariances
            nebeh01_cmpar1 ~~ nebeh01_cmpar1
            nebeh01_cmpar2 ~~ nebeh01_cmpar2
            nebeh01_cmpar3 ~~ nebeh01_cmpar3
            nebeh01_cmpar4 ~~ nebeh01_cmpar4
            
            nebeh03_cmpar1 ~~ nebeh03_cmpar1
            nebeh03_cmpar2 ~~ nebeh03_cmpar2
            nebeh03_cmpar3 ~~ nebeh03_cmpar3
            nebeh03_cmpar4 ~~ nebeh03_cmpar4
            
            nebeh05_cmpar1 ~~ nebeh05_cmpar1
            nebeh05_cmpar2 ~~ nebeh05_cmpar2
            nebeh05_cmpar3 ~~ nebeh05_cmpar3
            nebeh05_cmpar4 ~~ nebeh05_cmpar4
            
            nebeh07_cmpar1 ~~ nebeh07_cmpar1
            nebeh07_cmpar2 ~~ nebeh07_cmpar2
            nebeh07_cmpar3 ~~ nebeh07_cmpar3
            nebeh07_cmpar4 ~~ nebeh07_cmpar4
            
            nebeh01_cmpar1 ~~ nebeh03_cmpar1
            nebeh01_cmpar2 ~~ nebeh03_cmpar2
            nebeh01_cmpar3 ~~ nebeh03_cmpar3
            nebeh01_cmpar4 ~~ nebeh03_cmpar4
            
            nebeh01_cmpar1 ~~ nebeh05_cmpar1
            nebeh01_cmpar2 ~~ nebeh05_cmpar2
            nebeh01_cmpar3 ~~ nebeh05_cmpar3
            nebeh01_cmpar4 ~~ nebeh05_cmpar4
            
            nebeh01_cmpar1 ~~ nebeh07_cmpar1
            nebeh01_cmpar2 ~~ nebeh07_cmpar2
            nebeh01_cmpar3 ~~ nebeh07_cmpar3
            nebeh01_cmpar4 ~~ nebeh07_cmpar4
            
            nebeh03_cmpar1 ~~ nebeh05_cmpar1
            nebeh03_cmpar2 ~~ nebeh05_cmpar2
            nebeh03_cmpar3 ~~ nebeh05_cmpar3
            nebeh03_cmpar4 ~~ nebeh05_cmpar4
            
            nebeh03_cmpar1 ~~ nebeh07_cmpar1
            nebeh03_cmpar2 ~~ nebeh07_cmpar2
            nebeh03_cmpar3 ~~ nebeh07_cmpar3
            nebeh03_cmpar4 ~~ nebeh07_cmpar4
            
            nebeh05_cmpar1 ~~ nebeh07_cmpar1
            nebeh05_cmpar2 ~~ nebeh07_cmpar2
            nebeh05_cmpar3 ~~ nebeh07_cmpar3
            nebeh05_cmpar4 ~~ nebeh07_cmpar4
            
            # Latent variable means
            cm01nebeh_lat_biv ~ 0*1
            cm03nebeh_lat_biv ~ 0*1
            cm05nebeh_lat_biv ~ 0*1
            cm07nebeh_lat_biv ~ 0*1
            
            # Latent variable variances and covariances
            cm01nebeh_lat_biv ~~ cm01nebeh_lat_biv
            cm03nebeh_lat_biv ~~ cm03nebeh_lat_biv
            cm05nebeh_lat_biv ~~ cm05nebeh_lat_biv
            cm07nebeh_lat_biv ~~ cm07nebeh_lat_biv
            
            # Level factor loadings
            nebeh_level_biv =~ 1*cm01nebeh_lat_biv + 1*cm03nebeh_lat_biv + 1*cm05nebeh_lat_biv + 1*cm07nebeh_lat_biv
            
            # Slope factor loadings
            nebeh_slope_biv =~ 0*cm01nebeh_lat_biv + 2*cm03nebeh_lat_biv + 4*cm05nebeh_lat_biv + 6*cm07nebeh_lat_biv
            
            # Means
            nebeh_level_biv ~ 0*1
            nebeh_slope_biv ~ 1
            
            # Variances
            nebeh_level_biv ~~ nebeh_level_biv
            nebeh_level_biv ~~ nebeh_slope_biv
            nebeh_slope_biv ~~ nebeh_slope_biv

            ## Define factors
            social01_lat =~ 1*collective_efficacy_w1 + lambdaB*neighborhood_cohesion_w1 + lambdaC*reciprocated_exchange_w1 + lambdaD*proximity_family_w1 + lambdaE*good_neighbors_w1
            social03_lat =~ 1*collective_efficacy_w3 + lambdaB*neighborhood_cohesion_w3 + lambdaC*reciprocated_exchange_w3 + lambdaD*proximity_family_w3 + lambdaE*good_neighbors_w3
            social05_lat =~ 1*collective_efficacy_w5 + lambdaB*neighborhood_cohesion_w5 + lambdaC*reciprocated_exchange_w5 + lambdaD*proximity_family_w5 + lambdaE*good_neighbors_w5
            social07_lat =~ 1*collective_efficacy_w7 + lambdaE*good_neighbors_w7
            
            # Intercepts
            collective_efficacy_w1 ~ j1*1
            neighborhood_cohesion_w1 ~ j2*1
            reciprocated_exchange_w1 ~ j3*1
            proximity_family_w1 ~ j4*1
            good_neighbors_w1 ~ 1
            
            collective_efficacy_w3 ~ j1*1
            neighborhood_cohesion_w3 ~ j2*1
            reciprocated_exchange_w3 ~ j3*1
            proximity_family_w3 ~ j4*1
            good_neighbors_w3 ~ 1
            
            collective_efficacy_w5 ~ j1*1
            neighborhood_cohesion_w5 ~ j2*1
            reciprocated_exchange_w5 ~ j3*1
            proximity_family_w5 ~ j4*1
            good_neighbors_w5 ~ 1
            
            collective_efficacy_w7 ~ j1*1
            good_neighbors_w7 ~ 1
            
            # Unique variances and covariances
            collective_efficacy_w1 ~~ collective_efficacy_w1
            neighborhood_cohesion_w1 ~~ neighborhood_cohesion_w1
            reciprocated_exchange_w1 ~~ reciprocated_exchange_w1
            proximity_family_w1 ~~ proximity_family_w1
            good_neighbors_w1 ~~ good_neighbors_w1
            
            collective_efficacy_w3 ~~ collective_efficacy_w3
            neighborhood_cohesion_w3 ~~ neighborhood_cohesion_w3
            reciprocated_exchange_w3 ~~ reciprocated_exchange_w3
            proximity_family_w3 ~~ proximity_family_w3
            good_neighbors_w3 ~~ good_neighbors_w3
            
            collective_efficacy_w5 ~~ collective_efficacy_w5
            neighborhood_cohesion_w5 ~~ neighborhood_cohesion_w5
            reciprocated_exchange_w5 ~~ reciprocated_exchange_w5
            proximity_family_w5 ~~ proximity_family_w5
            good_neighbors_w5 ~~ good_neighbors_w5
            
            collective_efficacy_w7 ~~ collective_efficacy_w7
            good_neighbors_w7 ~~ good_neighbors_w7
            
            collective_efficacy_w1 ~~ collective_efficacy_w3
            neighborhood_cohesion_w1 ~~ neighborhood_cohesion_w3
            reciprocated_exchange_w1 ~~ reciprocated_exchange_w3
            proximity_family_w1 ~~ proximity_family_w3
            good_neighbors_w1 ~~ good_neighbors_w3
            
            collective_efficacy_w1 ~~ collective_efficacy_w5
            neighborhood_cohesion_w1 ~~ neighborhood_cohesion_w5
            reciprocated_exchange_w1 ~~ reciprocated_exchange_w5
            proximity_family_w1 ~~ proximity_family_w5
            good_neighbors_w1 ~~ good_neighbors_w5
            
            collective_efficacy_w1 ~~ collective_efficacy_w7
            good_neighbors_w1 ~~ good_neighbors_w7
            
            collective_efficacy_w3 ~~ collective_efficacy_w5
            neighborhood_cohesion_w3 ~~ neighborhood_cohesion_w5
            reciprocated_exchange_w3 ~~ reciprocated_exchange_w5
            proximity_family_w3 ~~ proximity_family_w5
            good_neighbors_w3 ~~ good_neighbors_w5
            
            collective_efficacy_w3 ~~ collective_efficacy_w7
            good_neighbors_w3 ~~ good_neighbors_w7
            
            collective_efficacy_w5 ~~ collective_efficacy_w7
            good_neighbors_w5 ~~ good_neighbors_w7
            
            # Latent variable means
            social01_lat ~ 0*1
            social03_lat ~ 0*1
            social05_lat ~ 0*1
            social07_lat ~ 0*1
            
            # Latent variable variances and covariances
            social01_lat ~~ social01_lat
            social03_lat ~~ social03_lat
            social05_lat ~~ social05_lat
            social07_lat ~~ 0*social07_lat
            
            # Level factor loadings
            social_level =~ 1*social01_lat + 1*social03_lat + 1*social05_lat + 1*social07_lat
            
            # Slope factor loadings
            social_slope =~ 0*social01_lat + 2*social03_lat + 4*social05_lat + 6*social07_lat
            
            # Means
            social_level ~ 0*1
            social_slope ~ 1
            
            # Variances
            social_level ~~ social_level
            social_level ~~ social_slope
            social_slope ~~ social_slope
            
            # Bivariate
            social_level ~~ nebeh_level_biv
            social_slope ~~ nebeh_slope_biv
            social_level ~~ nebeh_slope_biv
            nebeh_level_biv ~~ social_slope'

fit_ne_socialcohesion_bivariate_gender_free <- sem(ne_socialcohesion_bivariate_gender_free, data=dat, group = "c00gender", missing = "ml")
summary(fit_ne_socialcohesion_bivariate_gender_free, fit.measures=T, standardized = TRUE)

ne_socialcohesion_bivariate_gender_constrained <- '
            # Define factors
            cm01nebeh_lat_biv =~ 1*nebeh01_cmpar1 + lambda2*nebeh01_cmpar2 + lambda3*nebeh01_cmpar3 + lambda4*nebeh01_cmpar4
            cm03nebeh_lat_biv =~ 1*nebeh03_cmpar1 + lambda2*nebeh03_cmpar2 + lambda3*nebeh03_cmpar3 + lambda4*nebeh03_cmpar4
            cm05nebeh_lat_biv =~ 1*nebeh05_cmpar1 + lambda2*nebeh05_cmpar2 + lambda3*nebeh05_cmpar3 + lambda4*nebeh05_cmpar4
            cm07nebeh_lat_biv =~ 1*nebeh07_cmpar1 + lambda2*nebeh07_cmpar2 + lambda3*nebeh07_cmpar3 + lambda4*nebeh07_cmpar4
            
            # Intercepts
            nebeh01_cmpar1 ~ i1*1
            nebeh01_cmpar2 ~ 1
            nebeh01_cmpar3 ~ i3*1
            nebeh01_cmpar4 ~ i4*1
            
            nebeh03_cmpar1 ~ i1*1
            nebeh03_cmpar2 ~ 1
            nebeh03_cmpar3 ~ i3*1
            nebeh03_cmpar4 ~ i4*1
            
            nebeh05_cmpar1 ~ i1*1
            nebeh05_cmpar2 ~ 1
            nebeh05_cmpar3 ~ i3*1
            nebeh05_cmpar4 ~ i4*1
            
            nebeh07_cmpar1 ~ i1*1
            nebeh07_cmpar2 ~ 1
            nebeh07_cmpar3 ~ i3*1
            nebeh07_cmpar4 ~ i4*1
            
            # Unique variances and covariances
            nebeh01_cmpar1 ~~ nebeh01_cmpar1
            nebeh01_cmpar2 ~~ nebeh01_cmpar2
            nebeh01_cmpar3 ~~ nebeh01_cmpar3
            nebeh01_cmpar4 ~~ nebeh01_cmpar4
            
            nebeh03_cmpar1 ~~ nebeh03_cmpar1
            nebeh03_cmpar2 ~~ nebeh03_cmpar2
            nebeh03_cmpar3 ~~ nebeh03_cmpar3
            nebeh03_cmpar4 ~~ nebeh03_cmpar4
            
            nebeh05_cmpar1 ~~ nebeh05_cmpar1
            nebeh05_cmpar2 ~~ nebeh05_cmpar2
            nebeh05_cmpar3 ~~ nebeh05_cmpar3
            nebeh05_cmpar4 ~~ nebeh05_cmpar4
            
            nebeh07_cmpar1 ~~ nebeh07_cmpar1
            nebeh07_cmpar2 ~~ nebeh07_cmpar2
            nebeh07_cmpar3 ~~ nebeh07_cmpar3
            nebeh07_cmpar4 ~~ nebeh07_cmpar4
            
            nebeh01_cmpar1 ~~ nebeh03_cmpar1
            nebeh01_cmpar2 ~~ nebeh03_cmpar2
            nebeh01_cmpar3 ~~ nebeh03_cmpar3
            nebeh01_cmpar4 ~~ nebeh03_cmpar4
            
            nebeh01_cmpar1 ~~ nebeh05_cmpar1
            nebeh01_cmpar2 ~~ nebeh05_cmpar2
            nebeh01_cmpar3 ~~ nebeh05_cmpar3
            nebeh01_cmpar4 ~~ nebeh05_cmpar4
            
            nebeh01_cmpar1 ~~ nebeh07_cmpar1
            nebeh01_cmpar2 ~~ nebeh07_cmpar2
            nebeh01_cmpar3 ~~ nebeh07_cmpar3
            nebeh01_cmpar4 ~~ nebeh07_cmpar4
            
            nebeh03_cmpar1 ~~ nebeh05_cmpar1
            nebeh03_cmpar2 ~~ nebeh05_cmpar2
            nebeh03_cmpar3 ~~ nebeh05_cmpar3
            nebeh03_cmpar4 ~~ nebeh05_cmpar4
            
            nebeh03_cmpar1 ~~ nebeh07_cmpar1
            nebeh03_cmpar2 ~~ nebeh07_cmpar2
            nebeh03_cmpar3 ~~ nebeh07_cmpar3
            nebeh03_cmpar4 ~~ nebeh07_cmpar4
            
            nebeh05_cmpar1 ~~ nebeh07_cmpar1
            nebeh05_cmpar2 ~~ nebeh07_cmpar2
            nebeh05_cmpar3 ~~ nebeh07_cmpar3
            nebeh05_cmpar4 ~~ nebeh07_cmpar4
            
            # Latent variable means
            cm01nebeh_lat_biv ~ 0*1
            cm03nebeh_lat_biv ~ 0*1
            cm05nebeh_lat_biv ~ 0*1
            cm07nebeh_lat_biv ~ 0*1
            
            # Latent variable variances and covariances
            cm01nebeh_lat_biv ~~ cm01nebeh_lat_biv
            cm03nebeh_lat_biv ~~ cm03nebeh_lat_biv
            cm05nebeh_lat_biv ~~ cm05nebeh_lat_biv
            cm07nebeh_lat_biv ~~ cm07nebeh_lat_biv
            
            # Level factor loadings
            nebeh_level_biv =~ 1*cm01nebeh_lat_biv + 1*cm03nebeh_lat_biv + 1*cm05nebeh_lat_biv + 1*cm07nebeh_lat_biv
            
            # Slope factor loadings
            nebeh_slope_biv =~ 0*cm01nebeh_lat_biv + 2*cm03nebeh_lat_biv + 4*cm05nebeh_lat_biv + 6*cm07nebeh_lat_biv
            
            # Means
            nebeh_level_biv ~ 0*1
            nebeh_slope_biv ~ 1
            
            # Variances
            nebeh_level_biv ~~ nebeh_level_biv
            nebeh_level_biv ~~ nebeh_slope_biv
            nebeh_slope_biv ~~ nebeh_slope_biv

            ## Define factors
            social01_lat =~ 1*collective_efficacy_w1 + lambdaB*neighborhood_cohesion_w1 + lambdaC*reciprocated_exchange_w1 + lambdaD*proximity_family_w1 + lambdaE*good_neighbors_w1
            social03_lat =~ 1*collective_efficacy_w3 + lambdaB*neighborhood_cohesion_w3 + lambdaC*reciprocated_exchange_w3 + lambdaD*proximity_family_w3 + lambdaE*good_neighbors_w3
            social05_lat =~ 1*collective_efficacy_w5 + lambdaB*neighborhood_cohesion_w5 + lambdaC*reciprocated_exchange_w5 + lambdaD*proximity_family_w5 + lambdaE*good_neighbors_w5
            social07_lat =~ 1*collective_efficacy_w7 + lambdaE*good_neighbors_w7
            
            # Intercepts
            collective_efficacy_w1 ~ j1*1
            neighborhood_cohesion_w1 ~ j2*1
            reciprocated_exchange_w1 ~ j3*1
            proximity_family_w1 ~ j4*1
            good_neighbors_w1 ~ 1
            
            collective_efficacy_w3 ~ j1*1
            neighborhood_cohesion_w3 ~ j2*1
            reciprocated_exchange_w3 ~ j3*1
            proximity_family_w3 ~ j4*1
            good_neighbors_w3 ~ 1
            
            collective_efficacy_w5 ~ j1*1
            neighborhood_cohesion_w5 ~ j2*1
            reciprocated_exchange_w5 ~ j3*1
            proximity_family_w5 ~ j4*1
            good_neighbors_w5 ~ 1
            
            collective_efficacy_w7 ~ j1*1
            good_neighbors_w7 ~ 1
            
            # Unique variances and covariances
            collective_efficacy_w1 ~~ collective_efficacy_w1
            neighborhood_cohesion_w1 ~~ neighborhood_cohesion_w1
            reciprocated_exchange_w1 ~~ reciprocated_exchange_w1
            proximity_family_w1 ~~ proximity_family_w1
            good_neighbors_w1 ~~ good_neighbors_w1
            
            collective_efficacy_w3 ~~ collective_efficacy_w3
            neighborhood_cohesion_w3 ~~ neighborhood_cohesion_w3
            reciprocated_exchange_w3 ~~ reciprocated_exchange_w3
            proximity_family_w3 ~~ proximity_family_w3
            good_neighbors_w3 ~~ good_neighbors_w3
            
            collective_efficacy_w5 ~~ collective_efficacy_w5
            neighborhood_cohesion_w5 ~~ neighborhood_cohesion_w5
            reciprocated_exchange_w5 ~~ reciprocated_exchange_w5
            proximity_family_w5 ~~ proximity_family_w5
            good_neighbors_w5 ~~ good_neighbors_w5
            
            collective_efficacy_w7 ~~ collective_efficacy_w7
            good_neighbors_w7 ~~ good_neighbors_w7
            
            collective_efficacy_w1 ~~ collective_efficacy_w3
            neighborhood_cohesion_w1 ~~ neighborhood_cohesion_w3
            reciprocated_exchange_w1 ~~ reciprocated_exchange_w3
            proximity_family_w1 ~~ proximity_family_w3
            good_neighbors_w1 ~~ good_neighbors_w3
            
            collective_efficacy_w1 ~~ collective_efficacy_w5
            neighborhood_cohesion_w1 ~~ neighborhood_cohesion_w5
            reciprocated_exchange_w1 ~~ reciprocated_exchange_w5
            proximity_family_w1 ~~ proximity_family_w5
            good_neighbors_w1 ~~ good_neighbors_w5
            
            collective_efficacy_w1 ~~ collective_efficacy_w7
            good_neighbors_w1 ~~ good_neighbors_w7
            
            collective_efficacy_w3 ~~ collective_efficacy_w5
            neighborhood_cohesion_w3 ~~ neighborhood_cohesion_w5
            reciprocated_exchange_w3 ~~ reciprocated_exchange_w5
            proximity_family_w3 ~~ proximity_family_w5
            good_neighbors_w3 ~~ good_neighbors_w5
            
            collective_efficacy_w3 ~~ collective_efficacy_w7
            good_neighbors_w3 ~~ good_neighbors_w7
            
            collective_efficacy_w5 ~~ collective_efficacy_w7
            good_neighbors_w5 ~~ good_neighbors_w7
            
            # Latent variable means
            social01_lat ~ 0*1
            social03_lat ~ 0*1
            social05_lat ~ 0*1
            social07_lat ~ 0*1
            
            # Latent variable variances and covariances
            social01_lat ~~ social01_lat
            social03_lat ~~ social03_lat
            social05_lat ~~ social05_lat
            social07_lat ~~ 0*social07_lat
            
            # Level factor loadings
            social_level =~ 1*social01_lat + 1*social03_lat + 1*social05_lat + 1*social07_lat
            
            # Slope factor loadings
            social_slope =~ 0*social01_lat + 2*social03_lat + 4*social05_lat + 6*social07_lat
            
            # Means
            social_level ~ 0*1
            social_slope ~ 1
            
            # Variances
            social_level ~~ social_level
            social_level ~~ social_slope
            social_slope ~~ social_slope
            
            # Bivariate
            social_level ~~ c(LL, LL)*nebeh_level_biv
            social_slope ~~ c(SS, SS)*nebeh_slope_biv
            social_level ~~ c(LS, LS)*nebeh_slope_biv
            nebeh_level_biv ~~ c(SL, SL)*social_slope'

fit_ne_socialcohesion_bivariate_gender_constrained <- sem(ne_socialcohesion_bivariate_gender_constrained, data=dat, group = "c00gender", missing = "ml")
summary(fit_ne_socialcohesion_bivariate_gender_constrained, fit.measures=T, standardized = TRUE)

# Surgency and Institutional Resources

sur_institutionalresources_bivariate_gender_free <- '
             # Define factors
             cm03sur_lat_biv =~ 1*sur03_cmpar1 + lambda2*sur03_cmpar2 + lambda3*sur03_cmpar3
             cm05sur_lat_biv =~ 1*sur05_cmpar1 + lambda2*sur05_cmpar2 + lambda3*sur05_cmpar3
             cm07sur_lat_biv =~ 1*sur07_cmpar1 + lambda2*sur07_cmpar2 + lambda3*sur07_cmpar3
             
             # Intercepts
             sur03_cmpar1 ~ i1*1
             sur03_cmpar2 ~ i2*1
             sur03_cmpar3 ~ 1

             sur05_cmpar1 ~ i1*1
             sur05_cmpar2 ~ i2*1
             sur05_cmpar3 ~ 1

             sur07_cmpar1 ~ i1*1
             sur07_cmpar2 ~ i2*1
             sur07_cmpar3 ~ 1

             # Unique variances and covariances
             sur03_cmpar1 ~~ sur03_cmpar1
             sur03_cmpar2 ~~ sur03_cmpar2
             sur03_cmpar3 ~~ sur03_cmpar3

             sur05_cmpar1 ~~ sur05_cmpar1
             sur05_cmpar2 ~~ sur05_cmpar2
             sur05_cmpar3 ~~ sur05_cmpar3

             sur07_cmpar1 ~~ sur07_cmpar1
             sur07_cmpar2 ~~ sur07_cmpar2
             sur07_cmpar3 ~~ sur07_cmpar3

             sur03_cmpar1 ~~ sur05_cmpar1
             sur03_cmpar2 ~~ sur05_cmpar2
             sur03_cmpar3 ~~ sur05_cmpar3

             sur03_cmpar1 ~~ sur07_cmpar1
             sur03_cmpar2 ~~ sur07_cmpar2
             sur03_cmpar3 ~~ sur07_cmpar3

             sur05_cmpar1 ~~ sur07_cmpar1
             sur05_cmpar2 ~~ sur07_cmpar2
             sur05_cmpar3 ~~ sur07_cmpar3

             # Latent variable means
             cm03sur_lat_biv ~ 0*1
             cm05sur_lat_biv ~ 0*1
             cm07sur_lat_biv ~ 0*1
             
             # Latent variable variances and covariances
             cm03sur_lat_biv ~~ cm03sur_lat_biv
             cm05sur_lat_biv ~~ cm05sur_lat_biv
             cm07sur_lat_biv ~~ cm07sur_lat_biv
             
             # Level factor loadings
             sur_level_biv =~ 1*cm03sur_lat_biv + 1*cm05sur_lat_biv + 1*cm07sur_lat_biv
             
             # Slope factor loadings
             sur_slope_biv =~ 0*cm03sur_lat_biv + 2*cm05sur_lat_biv + 4*cm07sur_lat_biv
             
             # Means
             sur_level_biv ~ 0*1
             sur_slope_biv ~ 1
             
             # Variances
             sur_level_biv ~~ sur_level_biv
             sur_level_biv ~~ sur_slope_biv
             sur_slope_biv ~~ sur_slope_biv

            ## Define factors
            resources03_lat =~ 1*neighborhood_quality_w3 + lambdaB*criminal_events_w3 + lambdaC*parents_actions_w3 + lambdaD*interviewer_ratings_w3
            resources05_lat =~ 1*neighborhood_quality_w5 + lambdaB*criminal_events_w5 + lambdaC*parents_actions_w5 + lambdaD*interviewer_ratings_w5
            resources07_lat =~ 1*neighborhood_quality_w7 + lambdaB*criminal_events_w7 + lambdaD*interviewer_ratings_w7
                                  
            # Intercepts
            neighborhood_quality_w3 ~ 1
            criminal_events_w3 ~ j2*1
            parents_actions_w3 ~ 1
            interviewer_ratings_w3 ~ j4*1
                                  
            neighborhood_quality_w5 ~ 1
            criminal_events_w5 ~ j2*1
            parents_actions_w5 ~ 1
            interviewer_ratings_w5 ~ j4*1
                                  
            neighborhood_quality_w7 ~ 1
            criminal_events_w7 ~ j2*1
            interviewer_ratings_w7 ~ j4*1
                                  
            # Unique variances and covariances
            neighborhood_quality_w3 ~~ neighborhood_quality_w3
            criminal_events_w3 ~~ criminal_events_w3
            parents_actions_w3 ~~ parents_actions_w3
            interviewer_ratings_w3 ~~ interviewer_ratings_w3
                                  
            neighborhood_quality_w5 ~~ neighborhood_quality_w5
            criminal_events_w5 ~~ criminal_events_w5
            parents_actions_w5 ~~ parents_actions_w5
            interviewer_ratings_w5 ~~ interviewer_ratings_w5
                                  
            neighborhood_quality_w7 ~~ neighborhood_quality_w7
            criminal_events_w7 ~~ criminal_events_w7
            interviewer_ratings_w7 ~~ interviewer_ratings_w7
                                  
            neighborhood_quality_w3 ~~ neighborhood_quality_w5
            criminal_events_w3 ~~ criminal_events_w5
            parents_actions_w3 ~~ parents_actions_w5
            interviewer_ratings_w3 ~~ interviewer_ratings_w5
            
            neighborhood_quality_w3 ~~ neighborhood_quality_w7
            criminal_events_w3 ~~ criminal_events_w7
            interviewer_ratings_w3 ~~ interviewer_ratings_w7
            
            neighborhood_quality_w5 ~~ neighborhood_quality_w7
            criminal_events_w5 ~~ criminal_events_w7
            interviewer_ratings_w5 ~~ interviewer_ratings_w7
                                  
            # Latent variable means
            resources03_lat ~ 0*1
            resources05_lat ~ 0*1
            resources07_lat ~ 0*1
                                  
            # Latent variable variances
            resources03_lat ~~ resources03_lat
            resources05_lat ~~ resources05_lat
            resources07_lat ~~ 0*resources07_lat
                                  
            # Level factor loadings
            resources_level =~ 1*resources03_lat + 1*resources05_lat + 1*resources07_lat
            
            # Slope factor loadings
            resources_slope =~ 0*resources03_lat + 2*resources05_lat + 4*resources07_lat
            
            # Means
            resources_level ~ 0*1
            resources_slope ~ 1
                                  
            # Variances
            resources_level ~~ resources_level
            resources_level ~~ resources_slope
            resources_slope ~~ resources_slope
            
            # Bivariate
            resources_level ~~ sur_level_biv
            resources_slope ~~ sur_slope_biv
            resources_level ~~ sur_slope_biv
            sur_level_biv ~~ resources_slope'

fit_sur_institutionalresources_bivariate_gender_free <- sem(sur_institutionalresources_bivariate_gender_free, data=dat, group = "c00gender", missing = "ml")
summary(fit_sur_institutionalresources_bivariate_gender_free, fit.measures=T, standardized = TRUE)

sur_institutionalresources_bivariate_gender_constrained <- '
             # Define factors
             cm03sur_lat_biv =~ 1*sur03_cmpar1 + lambda2*sur03_cmpar2 + lambda3*sur03_cmpar3
             cm05sur_lat_biv =~ 1*sur05_cmpar1 + lambda2*sur05_cmpar2 + lambda3*sur05_cmpar3
             cm07sur_lat_biv =~ 1*sur07_cmpar1 + lambda2*sur07_cmpar2 + lambda3*sur07_cmpar3
             
             # Intercepts
             sur03_cmpar1 ~ i1*1
             sur03_cmpar2 ~ i2*1
             sur03_cmpar3 ~ 1

             sur05_cmpar1 ~ i1*1
             sur05_cmpar2 ~ i2*1
             sur05_cmpar3 ~ 1

             sur07_cmpar1 ~ i1*1
             sur07_cmpar2 ~ i2*1
             sur07_cmpar3 ~ 1

             # Unique variances and covariances
             sur03_cmpar1 ~~ sur03_cmpar1
             sur03_cmpar2 ~~ sur03_cmpar2
             sur03_cmpar3 ~~ sur03_cmpar3

             sur05_cmpar1 ~~ sur05_cmpar1
             sur05_cmpar2 ~~ sur05_cmpar2
             sur05_cmpar3 ~~ sur05_cmpar3

             sur07_cmpar1 ~~ sur07_cmpar1
             sur07_cmpar2 ~~ sur07_cmpar2
             sur07_cmpar3 ~~ sur07_cmpar3

             sur03_cmpar1 ~~ sur05_cmpar1
             sur03_cmpar2 ~~ sur05_cmpar2
             sur03_cmpar3 ~~ sur05_cmpar3

             sur03_cmpar1 ~~ sur07_cmpar1
             sur03_cmpar2 ~~ sur07_cmpar2
             sur03_cmpar3 ~~ sur07_cmpar3

             sur05_cmpar1 ~~ sur07_cmpar1
             sur05_cmpar2 ~~ sur07_cmpar2
             sur05_cmpar3 ~~ sur07_cmpar3

             # Latent variable means
             cm03sur_lat_biv ~ 0*1
             cm05sur_lat_biv ~ 0*1
             cm07sur_lat_biv ~ 0*1
             
             # Latent variable variances and covariances
             cm03sur_lat_biv ~~ cm03sur_lat_biv
             cm05sur_lat_biv ~~ cm05sur_lat_biv
             cm07sur_lat_biv ~~ cm07sur_lat_biv
             
             # Level factor loadings
             sur_level_biv =~ 1*cm03sur_lat_biv + 1*cm05sur_lat_biv + 1*cm07sur_lat_biv
             
             # Slope factor loadings
             sur_slope_biv =~ 0*cm03sur_lat_biv + 2*cm05sur_lat_biv + 4*cm07sur_lat_biv
             
             # Means
             sur_level_biv ~ 0*1
             sur_slope_biv ~ 1
             
             # Variances
             sur_level_biv ~~ sur_level_biv
             sur_level_biv ~~ sur_slope_biv
             sur_slope_biv ~~ sur_slope_biv

            ## Define factors
            resources03_lat =~ 1*neighborhood_quality_w3 + lambdaB*criminal_events_w3 + lambdaC*parents_actions_w3 + lambdaD*interviewer_ratings_w3
            resources05_lat =~ 1*neighborhood_quality_w5 + lambdaB*criminal_events_w5 + lambdaC*parents_actions_w5 + lambdaD*interviewer_ratings_w5
            resources07_lat =~ 1*neighborhood_quality_w7 + lambdaB*criminal_events_w7 + lambdaD*interviewer_ratings_w7
                                  
            # Intercepts
            neighborhood_quality_w3 ~ 1
            criminal_events_w3 ~ j2*1
            parents_actions_w3 ~ 1
            interviewer_ratings_w3 ~ j4*1
                                  
            neighborhood_quality_w5 ~ 1
            criminal_events_w5 ~ j2*1
            parents_actions_w5 ~ 1
            interviewer_ratings_w5 ~ j4*1
                                  
            neighborhood_quality_w7 ~ 1
            criminal_events_w7 ~ j2*1
            interviewer_ratings_w7 ~ j4*1
                                  
            # Unique variances and covariances
            neighborhood_quality_w3 ~~ neighborhood_quality_w3
            criminal_events_w3 ~~ criminal_events_w3
            parents_actions_w3 ~~ parents_actions_w3
            interviewer_ratings_w3 ~~ interviewer_ratings_w3
                                  
            neighborhood_quality_w5 ~~ neighborhood_quality_w5
            criminal_events_w5 ~~ criminal_events_w5
            parents_actions_w5 ~~ parents_actions_w5
            interviewer_ratings_w5 ~~ interviewer_ratings_w5
                                  
            neighborhood_quality_w7 ~~ neighborhood_quality_w7
            criminal_events_w7 ~~ criminal_events_w7
            interviewer_ratings_w7 ~~ interviewer_ratings_w7
                                  
            neighborhood_quality_w3 ~~ neighborhood_quality_w5
            criminal_events_w3 ~~ criminal_events_w5
            parents_actions_w3 ~~ parents_actions_w5
            interviewer_ratings_w3 ~~ interviewer_ratings_w5
            
            neighborhood_quality_w3 ~~ neighborhood_quality_w7
            criminal_events_w3 ~~ criminal_events_w7
            interviewer_ratings_w3 ~~ interviewer_ratings_w7
            
            neighborhood_quality_w5 ~~ neighborhood_quality_w7
            criminal_events_w5 ~~ criminal_events_w7
            interviewer_ratings_w5 ~~ interviewer_ratings_w7
                                  
            # Latent variable means
            resources03_lat ~ 0*1
            resources05_lat ~ 0*1
            resources07_lat ~ 0*1
                                  
            # Latent variable variances
            resources03_lat ~~ resources03_lat
            resources05_lat ~~ resources05_lat
            resources07_lat ~~ 0*resources07_lat
                                  
            # Level factor loadings
            resources_level =~ 1*resources03_lat + 1*resources05_lat + 1*resources07_lat
            
            # Slope factor loadings
            resources_slope =~ 0*resources03_lat + 2*resources05_lat + 4*resources07_lat
            
            # Means
            resources_level ~ 0*1
            resources_slope ~ 1
                                  
            # Variances
            resources_level ~~ resources_level
            resources_level ~~ resources_slope
            resources_slope ~~ resources_slope
            
            # Bivariate
            resources_level ~~ c(LL, LL)*sur_level_biv
            resources_slope ~~ c(SS, SS)*sur_slope_biv
            resources_level ~~ c(LS, LS)*sur_slope_biv
            sur_level_biv ~~ c(SL, SL)*resources_slope'

fit_sur_institutionalresources_bivariate_gender_constrained <- sem(sur_institutionalresources_bivariate_gender_constrained, data=dat, group = "c00gender", missing = "ml")
summary(fit_sur_institutionalresources_bivariate_gender_constrained, fit.measures=T, standardized = TRUE)

# Surgency and Social Cohesion

sur_socialcohesion_bivariate_gender_free <- '
             # Define factors
             cm03sur_lat_biv =~ 1*sur03_cmpar1 + lambda2*sur03_cmpar2 + lambda3*sur03_cmpar3
             cm05sur_lat_biv =~ 1*sur05_cmpar1 + lambda2*sur05_cmpar2 + lambda3*sur05_cmpar3
             cm07sur_lat_biv =~ 1*sur07_cmpar1 + lambda2*sur07_cmpar2 + lambda3*sur07_cmpar3
             
             # Intercepts
             sur03_cmpar1 ~ i1*1
             sur03_cmpar2 ~ i2*1
             sur03_cmpar3 ~ 1

             sur05_cmpar1 ~ i1*1
             sur05_cmpar2 ~ i2*1
             sur05_cmpar3 ~ 1

             sur07_cmpar1 ~ i1*1
             sur07_cmpar2 ~ i2*1
             sur07_cmpar3 ~ 1

             # Unique variances and covariances
             sur03_cmpar1 ~~ sur03_cmpar1
             sur03_cmpar2 ~~ sur03_cmpar2
             sur03_cmpar3 ~~ sur03_cmpar3

             sur05_cmpar1 ~~ sur05_cmpar1
             sur05_cmpar2 ~~ sur05_cmpar2
             sur05_cmpar3 ~~ sur05_cmpar3

             sur07_cmpar1 ~~ sur07_cmpar1
             sur07_cmpar2 ~~ sur07_cmpar2
             sur07_cmpar3 ~~ sur07_cmpar3

             sur03_cmpar1 ~~ sur05_cmpar1
             sur03_cmpar2 ~~ sur05_cmpar2
             sur03_cmpar3 ~~ sur05_cmpar3

             sur03_cmpar1 ~~ sur07_cmpar1
             sur03_cmpar2 ~~ sur07_cmpar2
             sur03_cmpar3 ~~ sur07_cmpar3

             sur05_cmpar1 ~~ sur07_cmpar1
             sur05_cmpar2 ~~ sur07_cmpar2
             sur05_cmpar3 ~~ sur07_cmpar3

             # Latent variable means
             cm03sur_lat_biv ~ 0*1
             cm05sur_lat_biv ~ 0*1
             cm07sur_lat_biv ~ 0*1
             
             # Latent variable variances and covariances
             cm03sur_lat_biv ~~ cm03sur_lat_biv
             cm05sur_lat_biv ~~ cm05sur_lat_biv
             cm07sur_lat_biv ~~ cm07sur_lat_biv
             
             # Level factor loadings
             sur_level_biv =~ 1*cm03sur_lat_biv + 1*cm05sur_lat_biv + 1*cm07sur_lat_biv
             
             # Slope factor loadings
             sur_slope_biv =~ 0*cm03sur_lat_biv + 2*cm05sur_lat_biv + 4*cm07sur_lat_biv
             
             # Means
             sur_level_biv ~ 0*1
             sur_slope_biv ~ 1
             
             # Variances
             sur_level_biv ~~ sur_level_biv
             sur_level_biv ~~ sur_slope_biv
             sur_slope_biv ~~ sur_slope_biv

            ## Define factors
            social03_lat =~ 1*collective_efficacy_w3 + lambdaB*neighborhood_cohesion_w3 + lambdaC*reciprocated_exchange_w3 + lambdaD*proximity_family_w3 + lambdaE*good_neighbors_w3
            social05_lat =~ 1*collective_efficacy_w5 + lambdaB*neighborhood_cohesion_w5 + lambdaC*reciprocated_exchange_w5 + lambdaD*proximity_family_w5 + lambdaE*good_neighbors_w5
            social07_lat =~ 1*collective_efficacy_w7 + lambdaE*good_neighbors_w7
            
            # Intercepts
            collective_efficacy_w3 ~ j1*1
            neighborhood_cohesion_w3 ~ j2*1
            reciprocated_exchange_w3 ~ j3*1
            proximity_family_w3 ~ j4*1
            good_neighbors_w3 ~ 1
            
            collective_efficacy_w5 ~ j1*1
            neighborhood_cohesion_w5 ~ j2*1
            reciprocated_exchange_w5 ~ j3*1
            proximity_family_w5 ~ j4*1
            good_neighbors_w5 ~ 1
            
            collective_efficacy_w7 ~ j1*1
            good_neighbors_w7 ~ 1
            
            # Unique variances and covariances
            collective_efficacy_w3 ~~ collective_efficacy_w3
            neighborhood_cohesion_w3 ~~ neighborhood_cohesion_w3
            reciprocated_exchange_w3 ~~ reciprocated_exchange_w3
            proximity_family_w3 ~~ proximity_family_w3
            good_neighbors_w3 ~~ good_neighbors_w3
            
            collective_efficacy_w5 ~~ collective_efficacy_w5
            neighborhood_cohesion_w5 ~~ neighborhood_cohesion_w5
            reciprocated_exchange_w5 ~~ reciprocated_exchange_w5
            proximity_family_w5 ~~ proximity_family_w5
            good_neighbors_w5 ~~ good_neighbors_w5
            
            collective_efficacy_w7 ~~ collective_efficacy_w7
            good_neighbors_w7 ~~ good_neighbors_w7
            
            collective_efficacy_w3 ~~ collective_efficacy_w5
            neighborhood_cohesion_w3 ~~ neighborhood_cohesion_w5
            reciprocated_exchange_w3 ~~ reciprocated_exchange_w5
            proximity_family_w3 ~~ proximity_family_w5
            good_neighbors_w3 ~~ good_neighbors_w5
            
            collective_efficacy_w3 ~~ collective_efficacy_w7
            good_neighbors_w3 ~~ good_neighbors_w7
            
            collective_efficacy_w5 ~~ collective_efficacy_w7
            good_neighbors_w5 ~~ good_neighbors_w7
            
            # Latent variable means
            social03_lat ~ 0*1
            social05_lat ~ 0*1
            social07_lat ~ 0*1
            
            # Latent variable variances and covariances
            social03_lat ~~ social03_lat
            social05_lat ~~ social05_lat
            social07_lat ~~ 0*social07_lat
            
            # Level factor loadings
            social_level =~ 1*social03_lat + 1*social05_lat + 1*social07_lat
            
            # Slope factor loadings
            social_slope =~ 0*social03_lat + 2*social05_lat + 4*social07_lat
            
            # Means
            social_level ~ 0*1
            social_slope ~ 1
            
            # Variances
            social_level ~~ social_level
            social_level ~~ social_slope
            social_slope ~~ social_slope
            
            # Bivariate
            social_level ~~ sur_level_biv
            social_slope ~~ sur_slope_biv
            social_level ~~ sur_slope_biv
            sur_level_biv ~~ social_slope'

fit_sur_socialcohesion_bivariate_gender_free <- sem(sur_socialcohesion_bivariate_gender_free, data=dat, group = "c00gender", missing = "ml")
summary(fit_sur_socialcohesion_bivariate_gender_free, fit.measures=T, standardized = TRUE)

sur_socialcohesion_bivariate_gender_constrained <- '
             # Define factors
             cm03sur_lat_biv =~ 1*sur03_cmpar1 + lambda2*sur03_cmpar2 + lambda3*sur03_cmpar3
             cm05sur_lat_biv =~ 1*sur05_cmpar1 + lambda2*sur05_cmpar2 + lambda3*sur05_cmpar3
             cm07sur_lat_biv =~ 1*sur07_cmpar1 + lambda2*sur07_cmpar2 + lambda3*sur07_cmpar3
             
             # Intercepts
             sur03_cmpar1 ~ i1*1
             sur03_cmpar2 ~ i2*1
             sur03_cmpar3 ~ 1

             sur05_cmpar1 ~ i1*1
             sur05_cmpar2 ~ i2*1
             sur05_cmpar3 ~ 1

             sur07_cmpar1 ~ i1*1
             sur07_cmpar2 ~ i2*1
             sur07_cmpar3 ~ 1

             # Unique variances and covariances
             sur03_cmpar1 ~~ sur03_cmpar1
             sur03_cmpar2 ~~ sur03_cmpar2
             sur03_cmpar3 ~~ sur03_cmpar3

             sur05_cmpar1 ~~ sur05_cmpar1
             sur05_cmpar2 ~~ sur05_cmpar2
             sur05_cmpar3 ~~ sur05_cmpar3

             sur07_cmpar1 ~~ sur07_cmpar1
             sur07_cmpar2 ~~ sur07_cmpar2
             sur07_cmpar3 ~~ sur07_cmpar3

             sur03_cmpar1 ~~ sur05_cmpar1
             sur03_cmpar2 ~~ sur05_cmpar2
             sur03_cmpar3 ~~ sur05_cmpar3

             sur03_cmpar1 ~~ sur07_cmpar1
             sur03_cmpar2 ~~ sur07_cmpar2
             sur03_cmpar3 ~~ sur07_cmpar3

             sur05_cmpar1 ~~ sur07_cmpar1
             sur05_cmpar2 ~~ sur07_cmpar2
             sur05_cmpar3 ~~ sur07_cmpar3

             # Latent variable means
             cm03sur_lat_biv ~ 0*1
             cm05sur_lat_biv ~ 0*1
             cm07sur_lat_biv ~ 0*1
             
             # Latent variable variances and covariances
             cm03sur_lat_biv ~~ cm03sur_lat_biv
             cm05sur_lat_biv ~~ cm05sur_lat_biv
             cm07sur_lat_biv ~~ cm07sur_lat_biv
             
             # Level factor loadings
             sur_level_biv =~ 1*cm03sur_lat_biv + 1*cm05sur_lat_biv + 1*cm07sur_lat_biv
             
             # Slope factor loadings
             sur_slope_biv =~ 0*cm03sur_lat_biv + 2*cm05sur_lat_biv + 4*cm07sur_lat_biv
             
             # Means
             sur_level_biv ~ 0*1
             sur_slope_biv ~ 1
             
             # Variances
             sur_level_biv ~~ sur_level_biv
             sur_level_biv ~~ sur_slope_biv
             sur_slope_biv ~~ sur_slope_biv

            ## Define factors
            social03_lat =~ 1*collective_efficacy_w3 + lambdaB*neighborhood_cohesion_w3 + lambdaC*reciprocated_exchange_w3 + lambdaD*proximity_family_w3 + lambdaE*good_neighbors_w3
            social05_lat =~ 1*collective_efficacy_w5 + lambdaB*neighborhood_cohesion_w5 + lambdaC*reciprocated_exchange_w5 + lambdaD*proximity_family_w5 + lambdaE*good_neighbors_w5
            social07_lat =~ 1*collective_efficacy_w7 + lambdaE*good_neighbors_w7
            
            # Intercepts
            collective_efficacy_w3 ~ j1*1
            neighborhood_cohesion_w3 ~ j2*1
            reciprocated_exchange_w3 ~ j3*1
            proximity_family_w3 ~ j4*1
            good_neighbors_w3 ~ 1
            
            collective_efficacy_w5 ~ j1*1
            neighborhood_cohesion_w5 ~ j2*1
            reciprocated_exchange_w5 ~ j3*1
            proximity_family_w5 ~ j4*1
            good_neighbors_w5 ~ 1
            
            collective_efficacy_w7 ~ j1*1
            good_neighbors_w7 ~ 1
            
            # Unique variances and covariances
            collective_efficacy_w3 ~~ collective_efficacy_w3
            neighborhood_cohesion_w3 ~~ neighborhood_cohesion_w3
            reciprocated_exchange_w3 ~~ reciprocated_exchange_w3
            proximity_family_w3 ~~ proximity_family_w3
            good_neighbors_w3 ~~ good_neighbors_w3
            
            collective_efficacy_w5 ~~ collective_efficacy_w5
            neighborhood_cohesion_w5 ~~ neighborhood_cohesion_w5
            reciprocated_exchange_w5 ~~ reciprocated_exchange_w5
            proximity_family_w5 ~~ proximity_family_w5
            good_neighbors_w5 ~~ good_neighbors_w5
            
            collective_efficacy_w7 ~~ collective_efficacy_w7
            good_neighbors_w7 ~~ good_neighbors_w7
            
            collective_efficacy_w3 ~~ collective_efficacy_w5
            neighborhood_cohesion_w3 ~~ neighborhood_cohesion_w5
            reciprocated_exchange_w3 ~~ reciprocated_exchange_w5
            proximity_family_w3 ~~ proximity_family_w5
            good_neighbors_w3 ~~ good_neighbors_w5
            
            collective_efficacy_w3 ~~ collective_efficacy_w7
            good_neighbors_w3 ~~ good_neighbors_w7
            
            collective_efficacy_w5 ~~ collective_efficacy_w7
            good_neighbors_w5 ~~ good_neighbors_w7
            
            # Latent variable means
            social03_lat ~ 0*1
            social05_lat ~ 0*1
            social07_lat ~ 0*1
            
            # Latent variable variances and covariances
            social03_lat ~~ social03_lat
            social05_lat ~~ social05_lat
            social07_lat ~~ 0*social07_lat
            
            # Level factor loadings
            social_level =~ 1*social03_lat + 1*social05_lat + 1*social07_lat
            
            # Slope factor loadings
            social_slope =~ 0*social03_lat + 2*social05_lat + 4*social07_lat
            
            # Means
            social_level ~ 0*1
            social_slope ~ 1
            
            # Variances
            social_level ~~ social_level
            social_level ~~ social_slope
            social_slope ~~ social_slope
            
            # Bivariate
            social_level ~~ c(LL, LL)*sur_level_biv
            social_slope ~~ c(SS, SS)*sur_slope_biv
            social_level ~~ c(LS, LS)*sur_slope_biv
            sur_level_biv ~~ c(SL, SL)*social_slope'

fit_sur_socialcohesion_bivariate_gender_constrained <- sem(sur_socialcohesion_bivariate_gender_constrained, data=dat, group = "c00gender", missing = "ml")
summary(fit_sur_socialcohesion_bivariate_gender_constrained, fit.measures=T, standardized = TRUE)

# Affiliation and Institutional Resources

aff_institutionalresources_bivariate_gender_free <- '
             # Define factors
             cm01aff_lat_biv =~ 1*aff01_cmpar1 + lambda2*aff01_cmpar2 + lambda3*aff01_cmpar3
             cm03aff_lat_biv =~ 1*aff03_cmpar1 + lambda2*aff03_cmpar2 + lambda3*aff03_cmpar3
             cm05aff_lat_biv =~ 1*aff05_cmpar1 + lambda2*aff05_cmpar2 + lambda3*aff05_cmpar3
             cm07aff_lat_biv =~ 1*aff07_cmpar1 + lambda2*aff07_cmpar2 + lambda3*aff07_cmpar3
             
             # Intercepts
             aff01_cmpar1 ~ i1*1
             aff01_cmpar2 ~ i2*1
             aff01_cmpar3 ~ 1

             aff03_cmpar1 ~ i1*1
             aff03_cmpar2 ~ i2*1
             aff03_cmpar3 ~ 1

             aff05_cmpar1 ~ i1*1
             aff05_cmpar2 ~ i2*1
             aff05_cmpar3 ~ 1

             aff07_cmpar1 ~ i1*1
             aff07_cmpar2 ~ i2*1
             aff07_cmpar3 ~ 1

             # Unique variances and covariances
             aff01_cmpar1 ~~ aff01_cmpar1
             aff01_cmpar2 ~~ aff01_cmpar2
             aff01_cmpar3 ~~ aff01_cmpar3

             aff03_cmpar1 ~~ aff03_cmpar1
             aff03_cmpar2 ~~ aff03_cmpar2
             aff03_cmpar3 ~~ aff03_cmpar3

             aff05_cmpar1 ~~ aff05_cmpar1
             aff05_cmpar2 ~~ aff05_cmpar2
             aff05_cmpar3 ~~ aff05_cmpar3

             aff07_cmpar1 ~~ aff07_cmpar1
             aff07_cmpar2 ~~ aff07_cmpar2
             aff07_cmpar3 ~~ aff07_cmpar3

             aff01_cmpar1 ~~ aff03_cmpar1
             aff01_cmpar2 ~~ aff03_cmpar2
             aff01_cmpar3 ~~ aff03_cmpar3

             aff01_cmpar1 ~~ aff05_cmpar1
             aff01_cmpar2 ~~ aff05_cmpar2
             aff01_cmpar3 ~~ aff05_cmpar3

             aff01_cmpar1 ~~ aff07_cmpar1
             aff01_cmpar2 ~~ aff07_cmpar2
             aff01_cmpar3 ~~ aff07_cmpar3

             aff03_cmpar1 ~~ aff05_cmpar1
             aff03_cmpar2 ~~ aff05_cmpar2
             aff03_cmpar3 ~~ aff05_cmpar3

             aff03_cmpar1 ~~ aff07_cmpar1
             aff03_cmpar2 ~~ aff07_cmpar2
             aff03_cmpar3 ~~ aff07_cmpar3

             aff05_cmpar1 ~~ aff07_cmpar1
             aff05_cmpar2 ~~ aff07_cmpar2
             aff05_cmpar3 ~~ aff07_cmpar3

             # Latent variable means
             cm01aff_lat_biv ~ 0*1
             cm03aff_lat_biv ~ 0*1
             cm05aff_lat_biv ~ 0*1
             cm07aff_lat_biv ~ 0*1
             
             # Latent variable variances and covariances
             cm01aff_lat_biv ~~ cm01aff_lat_biv
             cm03aff_lat_biv ~~ cm03aff_lat_biv
             cm05aff_lat_biv ~~ cm05aff_lat_biv
             cm07aff_lat_biv ~~ cm07aff_lat_biv
             
             # Level factor loadings
             aff_level_biv =~ 1*cm01aff_lat_biv + 1*cm03aff_lat_biv + 1*cm05aff_lat_biv + 1*cm07aff_lat_biv
             
             # Slope factor loadings
             aff_slope_biv =~ 0*cm01aff_lat_biv + 2*cm03aff_lat_biv + 4*cm05aff_lat_biv + 6*cm07aff_lat_biv
             
             # Means
             aff_level_biv ~ 0*1
             aff_slope_biv ~ 1
             
             # Variances
             aff_level_biv ~~ aff_level_biv
             aff_level_biv ~~ aff_slope_biv
             aff_slope_biv ~~ aff_slope_biv
            
            ## Define factors
            resources01_lat =~ 1*neighborhood_quality_w1 + lambdaB*criminal_events_w1 + lambdaC*parents_actions_w1 + lambdaD*interviewer_ratings_w1
            resources03_lat =~ 1*neighborhood_quality_w3 + lambdaB*criminal_events_w3 + lambdaC*parents_actions_w3 + lambdaD*interviewer_ratings_w3
            resources05_lat =~ 1*neighborhood_quality_w5 + lambdaB*criminal_events_w5 + lambdaC*parents_actions_w5 + lambdaD*interviewer_ratings_w5
            resources07_lat =~ 1*neighborhood_quality_w7 + lambdaB*criminal_events_w7 + lambdaD*interviewer_ratings_w7
                                  
            # Intercepts
            neighborhood_quality_w1 ~ 1
            criminal_events_w1 ~ j2*1
            parents_actions_w1 ~ 1
            interviewer_ratings_w1 ~ j4*1
            
            neighborhood_quality_w3 ~ 1
            criminal_events_w3 ~ j2*1
            parents_actions_w3 ~ 1
            interviewer_ratings_w3 ~ j4*1
                                  
            neighborhood_quality_w5 ~ 1
            criminal_events_w5 ~ j2*1
            parents_actions_w5 ~ 1
            interviewer_ratings_w5 ~ j4*1
                                  
            neighborhood_quality_w7 ~ 1
            criminal_events_w7 ~ j2*1
            interviewer_ratings_w7 ~ j4*1
                                  
            # Unique variances and covariances
            neighborhood_quality_w1 ~~ neighborhood_quality_w1
            criminal_events_w1 ~~ criminal_events_w1
            parents_actions_w1 ~~ parents_actions_w1
            interviewer_ratings_w1 ~~ interviewer_ratings_w1
                                  
            neighborhood_quality_w3 ~~ neighborhood_quality_w3
            criminal_events_w3 ~~ criminal_events_w3
            parents_actions_w3 ~~ parents_actions_w3
            interviewer_ratings_w3 ~~ interviewer_ratings_w3
                                  
            neighborhood_quality_w5 ~~ neighborhood_quality_w5
            criminal_events_w5 ~~ criminal_events_w5
            parents_actions_w5 ~~ parents_actions_w5
            interviewer_ratings_w5 ~~ interviewer_ratings_w5
                                  
            neighborhood_quality_w7 ~~ neighborhood_quality_w7
            criminal_events_w7 ~~ criminal_events_w7
            interviewer_ratings_w7 ~~ interviewer_ratings_w7
                                  
            neighborhood_quality_w1 ~~ neighborhood_quality_w3
            criminal_events_w1 ~~ criminal_events_w3
            parents_actions_w1 ~~ parents_actions_w3
            interviewer_ratings_w1 ~~ interviewer_ratings_w3
                      
            neighborhood_quality_w1 ~~ neighborhood_quality_w5
            criminal_events_w1 ~~ criminal_events_w5
            parents_actions_w1 ~~ parents_actions_w5
            interviewer_ratings_w1 ~~ interviewer_ratings_w5
                                  
            neighborhood_quality_w1 ~~ neighborhood_quality_w7
            criminal_events_w1 ~~ criminal_events_w7
            interviewer_ratings_w1 ~~ interviewer_ratings_w7
            
            neighborhood_quality_w3 ~~ neighborhood_quality_w5
            criminal_events_w3 ~~ criminal_events_w5
            parents_actions_w3 ~~ parents_actions_w5
            interviewer_ratings_w3 ~~ interviewer_ratings_w5
            
            neighborhood_quality_w3 ~~ neighborhood_quality_w7
            criminal_events_w3 ~~ criminal_events_w7
            interviewer_ratings_w3 ~~ interviewer_ratings_w7
            
            neighborhood_quality_w5 ~~ neighborhood_quality_w7
            criminal_events_w5 ~~ criminal_events_w7
            interviewer_ratings_w5 ~~ interviewer_ratings_w7
                                  
            # Latent variable means
            resources01_lat ~ 0*1
            resources03_lat ~ 0*1
            resources05_lat ~ 0*1
            resources07_lat ~ 0*1
                                  
            # Latent variable variances
            resources01_lat ~~ resources01_lat
            resources03_lat ~~ resources03_lat
            resources05_lat ~~ resources05_lat
            resources07_lat ~~ 0*resources07_lat
                                  
            # Level factor loadings
            resources_level =~ 1*resources01_lat + 1*resources03_lat + 1*resources05_lat + 1*resources07_lat
            
            # Slope factor loadings
            resources_slope =~ 0*resources01_lat + 2*resources03_lat + 4*resources05_lat + 6*resources07_lat
            
            # Means
            resources_level ~ 0*1
            resources_slope ~ 1
                                  
            # Variances
            resources_level ~~ resources_level
            resources_level ~~ resources_slope
            resources_slope ~~ resources_slope
            
            # Bivariate
            resources_level ~~ aff_level_biv
            resources_slope ~~ aff_slope_biv
            resources_level ~~ aff_slope_biv
            aff_level_biv ~~ resources_slope'

fit_aff_institutionalresources_bivariate_gender_free <- sem(aff_institutionalresources_bivariate_gender_free, data=dat, group = "c00gender", missing = "ml")
summary(fit_aff_institutionalresources_bivariate_gender_free, fit.measures=T, standardized = TRUE)

aff_institutionalresources_bivariate_gender_constrained <- '
             # Define factors
             cm01aff_lat_biv =~ 1*aff01_cmpar1 + lambda2*aff01_cmpar2 + lambda3*aff01_cmpar3
             cm03aff_lat_biv =~ 1*aff03_cmpar1 + lambda2*aff03_cmpar2 + lambda3*aff03_cmpar3
             cm05aff_lat_biv =~ 1*aff05_cmpar1 + lambda2*aff05_cmpar2 + lambda3*aff05_cmpar3
             cm07aff_lat_biv =~ 1*aff07_cmpar1 + lambda2*aff07_cmpar2 + lambda3*aff07_cmpar3
             
             # Intercepts
             aff01_cmpar1 ~ i1*1
             aff01_cmpar2 ~ i2*1
             aff01_cmpar3 ~ 1

             aff03_cmpar1 ~ i1*1
             aff03_cmpar2 ~ i2*1
             aff03_cmpar3 ~ 1

             aff05_cmpar1 ~ i1*1
             aff05_cmpar2 ~ i2*1
             aff05_cmpar3 ~ 1

             aff07_cmpar1 ~ i1*1
             aff07_cmpar2 ~ i2*1
             aff07_cmpar3 ~ 1

             # Unique variances and covariances
             aff01_cmpar1 ~~ aff01_cmpar1
             aff01_cmpar2 ~~ aff01_cmpar2
             aff01_cmpar3 ~~ aff01_cmpar3

             aff03_cmpar1 ~~ aff03_cmpar1
             aff03_cmpar2 ~~ aff03_cmpar2
             aff03_cmpar3 ~~ aff03_cmpar3

             aff05_cmpar1 ~~ aff05_cmpar1
             aff05_cmpar2 ~~ aff05_cmpar2
             aff05_cmpar3 ~~ aff05_cmpar3

             aff07_cmpar1 ~~ aff07_cmpar1
             aff07_cmpar2 ~~ aff07_cmpar2
             aff07_cmpar3 ~~ aff07_cmpar3

             aff01_cmpar1 ~~ aff03_cmpar1
             aff01_cmpar2 ~~ aff03_cmpar2
             aff01_cmpar3 ~~ aff03_cmpar3

             aff01_cmpar1 ~~ aff05_cmpar1
             aff01_cmpar2 ~~ aff05_cmpar2
             aff01_cmpar3 ~~ aff05_cmpar3

             aff01_cmpar1 ~~ aff07_cmpar1
             aff01_cmpar2 ~~ aff07_cmpar2
             aff01_cmpar3 ~~ aff07_cmpar3

             aff03_cmpar1 ~~ aff05_cmpar1
             aff03_cmpar2 ~~ aff05_cmpar2
             aff03_cmpar3 ~~ aff05_cmpar3

             aff03_cmpar1 ~~ aff07_cmpar1
             aff03_cmpar2 ~~ aff07_cmpar2
             aff03_cmpar3 ~~ aff07_cmpar3

             aff05_cmpar1 ~~ aff07_cmpar1
             aff05_cmpar2 ~~ aff07_cmpar2
             aff05_cmpar3 ~~ aff07_cmpar3

             # Latent variable means
             cm01aff_lat_biv ~ 0*1
             cm03aff_lat_biv ~ 0*1
             cm05aff_lat_biv ~ 0*1
             cm07aff_lat_biv ~ 0*1
             
             # Latent variable variances and covariances
             cm01aff_lat_biv ~~ cm01aff_lat_biv
             cm03aff_lat_biv ~~ cm03aff_lat_biv
             cm05aff_lat_biv ~~ cm05aff_lat_biv
             cm07aff_lat_biv ~~ cm07aff_lat_biv
             
             # Level factor loadings
             aff_level_biv =~ 1*cm01aff_lat_biv + 1*cm03aff_lat_biv + 1*cm05aff_lat_biv + 1*cm07aff_lat_biv
             
             # Slope factor loadings
             aff_slope_biv =~ 0*cm01aff_lat_biv + 2*cm03aff_lat_biv + 4*cm05aff_lat_biv + 6*cm07aff_lat_biv
             
             # Means
             aff_level_biv ~ 0*1
             aff_slope_biv ~ 1
             
             # Variances
             aff_level_biv ~~ aff_level_biv
             aff_level_biv ~~ aff_slope_biv
             aff_slope_biv ~~ aff_slope_biv
            
            ## Define factors
            resources01_lat =~ 1*neighborhood_quality_w1 + lambdaB*criminal_events_w1 + lambdaC*parents_actions_w1 + lambdaD*interviewer_ratings_w1
            resources03_lat =~ 1*neighborhood_quality_w3 + lambdaB*criminal_events_w3 + lambdaC*parents_actions_w3 + lambdaD*interviewer_ratings_w3
            resources05_lat =~ 1*neighborhood_quality_w5 + lambdaB*criminal_events_w5 + lambdaC*parents_actions_w5 + lambdaD*interviewer_ratings_w5
            resources07_lat =~ 1*neighborhood_quality_w7 + lambdaB*criminal_events_w7 + lambdaD*interviewer_ratings_w7
                                  
            # Intercepts
            neighborhood_quality_w1 ~ 1
            criminal_events_w1 ~ j2*1
            parents_actions_w1 ~ 1
            interviewer_ratings_w1 ~ j4*1
            
            neighborhood_quality_w3 ~ 1
            criminal_events_w3 ~ j2*1
            parents_actions_w3 ~ 1
            interviewer_ratings_w3 ~ j4*1
                                  
            neighborhood_quality_w5 ~ 1
            criminal_events_w5 ~ j2*1
            parents_actions_w5 ~ 1
            interviewer_ratings_w5 ~ j4*1
                                  
            neighborhood_quality_w7 ~ 1
            criminal_events_w7 ~ j2*1
            interviewer_ratings_w7 ~ j4*1
                                  
            # Unique variances and covariances
            neighborhood_quality_w1 ~~ neighborhood_quality_w1
            criminal_events_w1 ~~ criminal_events_w1
            parents_actions_w1 ~~ parents_actions_w1
            interviewer_ratings_w1 ~~ interviewer_ratings_w1
                                  
            neighborhood_quality_w3 ~~ neighborhood_quality_w3
            criminal_events_w3 ~~ criminal_events_w3
            parents_actions_w3 ~~ parents_actions_w3
            interviewer_ratings_w3 ~~ interviewer_ratings_w3
                                  
            neighborhood_quality_w5 ~~ neighborhood_quality_w5
            criminal_events_w5 ~~ criminal_events_w5
            parents_actions_w5 ~~ parents_actions_w5
            interviewer_ratings_w5 ~~ interviewer_ratings_w5
                                  
            neighborhood_quality_w7 ~~ neighborhood_quality_w7
            criminal_events_w7 ~~ criminal_events_w7
            interviewer_ratings_w7 ~~ interviewer_ratings_w7
                                  
            neighborhood_quality_w1 ~~ neighborhood_quality_w3
            criminal_events_w1 ~~ criminal_events_w3
            parents_actions_w1 ~~ parents_actions_w3
            interviewer_ratings_w1 ~~ interviewer_ratings_w3
                      
            neighborhood_quality_w1 ~~ neighborhood_quality_w5
            criminal_events_w1 ~~ criminal_events_w5
            parents_actions_w1 ~~ parents_actions_w5
            interviewer_ratings_w1 ~~ interviewer_ratings_w5
                                  
            neighborhood_quality_w1 ~~ neighborhood_quality_w7
            criminal_events_w1 ~~ criminal_events_w7
            interviewer_ratings_w1 ~~ interviewer_ratings_w7
            
            neighborhood_quality_w3 ~~ neighborhood_quality_w5
            criminal_events_w3 ~~ criminal_events_w5
            parents_actions_w3 ~~ parents_actions_w5
            interviewer_ratings_w3 ~~ interviewer_ratings_w5
            
            neighborhood_quality_w3 ~~ neighborhood_quality_w7
            criminal_events_w3 ~~ criminal_events_w7
            interviewer_ratings_w3 ~~ interviewer_ratings_w7
            
            neighborhood_quality_w5 ~~ neighborhood_quality_w7
            criminal_events_w5 ~~ criminal_events_w7
            interviewer_ratings_w5 ~~ interviewer_ratings_w7
                                  
            # Latent variable means
            resources01_lat ~ 0*1
            resources03_lat ~ 0*1
            resources05_lat ~ 0*1
            resources07_lat ~ 0*1
                                  
            # Latent variable variances
            resources01_lat ~~ resources01_lat
            resources03_lat ~~ resources03_lat
            resources05_lat ~~ resources05_lat
            resources07_lat ~~ 0*resources07_lat
                                  
            # Level factor loadings
            resources_level =~ 1*resources01_lat + 1*resources03_lat + 1*resources05_lat + 1*resources07_lat
            
            # Slope factor loadings
            resources_slope =~ 0*resources01_lat + 2*resources03_lat + 4*resources05_lat + 6*resources07_lat
            
            # Means
            resources_level ~ 0*1
            resources_slope ~ 1
                                  
            # Variances
            resources_level ~~ resources_level
            resources_level ~~ resources_slope
            resources_slope ~~ resources_slope
            
            # Bivariate
            resources_level ~~ c(LL, LL)*aff_level_biv
            resources_slope ~~ c(SS, SS)*aff_slope_biv
            resources_level ~~ c(LS, LS)*aff_slope_biv
            aff_level_biv ~~ c(SL, SL)*resources_slope'

fit_aff_institutionalresources_bivariate_gender_constrained <- sem(aff_institutionalresources_bivariate_gender_constrained, data=dat, group = "c00gender", missing = "ml")
summary(fit_aff_institutionalresources_bivariate_gender_constrained, fit.measures=T, standardized = TRUE)

# Affiliation and Social Cohesion

aff_socialcohesion_bivariate_gender_free <- '
             # Define factors
             cm01aff_lat_biv =~ 1*aff01_cmpar1 + lambda2*aff01_cmpar2 + lambda3*aff01_cmpar3
             cm03aff_lat_biv =~ 1*aff03_cmpar1 + lambda2*aff03_cmpar2 + lambda3*aff03_cmpar3
             cm05aff_lat_biv =~ 1*aff05_cmpar1 + lambda2*aff05_cmpar2 + lambda3*aff05_cmpar3
             cm07aff_lat_biv =~ 1*aff07_cmpar1 + lambda2*aff07_cmpar2 + lambda3*aff07_cmpar3
             
             # Intercepts
             aff01_cmpar1 ~ i1*1
             aff01_cmpar2 ~ i2*1
             aff01_cmpar3 ~ 1

             aff03_cmpar1 ~ i1*1
             aff03_cmpar2 ~ i2*1
             aff03_cmpar3 ~ 1

             aff05_cmpar1 ~ i1*1
             aff05_cmpar2 ~ i2*1
             aff05_cmpar3 ~ 1

             aff07_cmpar1 ~ i1*1
             aff07_cmpar2 ~ i2*1
             aff07_cmpar3 ~ 1

             # Unique variances and covariances
             aff01_cmpar1 ~~ aff01_cmpar1
             aff01_cmpar2 ~~ aff01_cmpar2
             aff01_cmpar3 ~~ aff01_cmpar3

             aff03_cmpar1 ~~ aff03_cmpar1
             aff03_cmpar2 ~~ aff03_cmpar2
             aff03_cmpar3 ~~ aff03_cmpar3

             aff05_cmpar1 ~~ aff05_cmpar1
             aff05_cmpar2 ~~ aff05_cmpar2
             aff05_cmpar3 ~~ aff05_cmpar3

             aff07_cmpar1 ~~ aff07_cmpar1
             aff07_cmpar2 ~~ aff07_cmpar2
             aff07_cmpar3 ~~ aff07_cmpar3

             aff01_cmpar1 ~~ aff03_cmpar1
             aff01_cmpar2 ~~ aff03_cmpar2
             aff01_cmpar3 ~~ aff03_cmpar3

             aff01_cmpar1 ~~ aff05_cmpar1
             aff01_cmpar2 ~~ aff05_cmpar2
             aff01_cmpar3 ~~ aff05_cmpar3

             aff01_cmpar1 ~~ aff07_cmpar1
             aff01_cmpar2 ~~ aff07_cmpar2
             aff01_cmpar3 ~~ aff07_cmpar3

             aff03_cmpar1 ~~ aff05_cmpar1
             aff03_cmpar2 ~~ aff05_cmpar2
             aff03_cmpar3 ~~ aff05_cmpar3

             aff03_cmpar1 ~~ aff07_cmpar1
             aff03_cmpar2 ~~ aff07_cmpar2
             aff03_cmpar3 ~~ aff07_cmpar3

             aff05_cmpar1 ~~ aff07_cmpar1
             aff05_cmpar2 ~~ aff07_cmpar2
             aff05_cmpar3 ~~ aff07_cmpar3

             # Latent variable means
             cm01aff_lat_biv ~ 0*1
             cm03aff_lat_biv ~ 0*1
             cm05aff_lat_biv ~ 0*1
             cm07aff_lat_biv ~ 0*1
             
             # Latent variable variances and covariances
             cm01aff_lat_biv ~~ cm01aff_lat_biv
             cm03aff_lat_biv ~~ cm03aff_lat_biv
             cm05aff_lat_biv ~~ cm05aff_lat_biv
             cm07aff_lat_biv ~~ cm07aff_lat_biv
             
             # Level factor loadings
             aff_level_biv =~ 1*cm01aff_lat_biv + 1*cm03aff_lat_biv + 1*cm05aff_lat_biv + 1*cm07aff_lat_biv
             
             # Slope factor loadings
             aff_slope_biv =~ 0*cm01aff_lat_biv + 2*cm03aff_lat_biv + 4*cm05aff_lat_biv + 6*cm07aff_lat_biv
             
             # Means
             aff_level_biv ~ 0*1
             aff_slope_biv ~ 1
             
             # Variances
             aff_level_biv ~~ aff_level_biv
             aff_level_biv ~~ aff_slope_biv
             aff_slope_biv ~~ aff_slope_biv
            
            ## Define factors
            social01_lat =~ 1*collective_efficacy_w1 + lambdaB*neighborhood_cohesion_w1 + lambdaC*reciprocated_exchange_w1 + lambdaD*proximity_family_w1 + lambdaE*good_neighbors_w1
            social03_lat =~ 1*collective_efficacy_w3 + lambdaB*neighborhood_cohesion_w3 + lambdaC*reciprocated_exchange_w3 + lambdaD*proximity_family_w3 + lambdaE*good_neighbors_w3
            social05_lat =~ 1*collective_efficacy_w5 + lambdaB*neighborhood_cohesion_w5 + lambdaC*reciprocated_exchange_w5 + lambdaD*proximity_family_w5 + lambdaE*good_neighbors_w5
            social07_lat =~ 1*collective_efficacy_w7 + lambdaE*good_neighbors_w7
            
            # Intercepts
            collective_efficacy_w1 ~ j1*1
            neighborhood_cohesion_w1 ~ j2*1
            reciprocated_exchange_w1 ~ j3*1
            proximity_family_w1 ~ j4*1
            good_neighbors_w1 ~ 1
            
            collective_efficacy_w3 ~ j1*1
            neighborhood_cohesion_w3 ~ j2*1
            reciprocated_exchange_w3 ~ j3*1
            proximity_family_w3 ~ j4*1
            good_neighbors_w3 ~ 1
            
            collective_efficacy_w5 ~ j1*1
            neighborhood_cohesion_w5 ~ j2*1
            reciprocated_exchange_w5 ~ j3*1
            proximity_family_w5 ~ j4*1
            good_neighbors_w5 ~ 1
            
            collective_efficacy_w7 ~ j1*1
            good_neighbors_w7 ~ 1
            
            # Unique variances and covariances
            collective_efficacy_w1 ~~ collective_efficacy_w1
            neighborhood_cohesion_w1 ~~ neighborhood_cohesion_w1
            reciprocated_exchange_w1 ~~ reciprocated_exchange_w1
            proximity_family_w1 ~~ proximity_family_w1
            good_neighbors_w1 ~~ good_neighbors_w1
            
            collective_efficacy_w3 ~~ collective_efficacy_w3
            neighborhood_cohesion_w3 ~~ neighborhood_cohesion_w3
            reciprocated_exchange_w3 ~~ reciprocated_exchange_w3
            proximity_family_w3 ~~ proximity_family_w3
            good_neighbors_w3 ~~ good_neighbors_w3
            
            collective_efficacy_w5 ~~ collective_efficacy_w5
            neighborhood_cohesion_w5 ~~ neighborhood_cohesion_w5
            reciprocated_exchange_w5 ~~ reciprocated_exchange_w5
            proximity_family_w5 ~~ proximity_family_w5
            good_neighbors_w5 ~~ good_neighbors_w5
            
            collective_efficacy_w7 ~~ collective_efficacy_w7
            good_neighbors_w7 ~~ good_neighbors_w7
            
            collective_efficacy_w1 ~~ collective_efficacy_w3
            neighborhood_cohesion_w1 ~~ neighborhood_cohesion_w3
            reciprocated_exchange_w1 ~~ reciprocated_exchange_w3
            proximity_family_w1 ~~ proximity_family_w3
            good_neighbors_w1 ~~ good_neighbors_w3
            
            collective_efficacy_w1 ~~ collective_efficacy_w5
            neighborhood_cohesion_w1 ~~ neighborhood_cohesion_w5
            reciprocated_exchange_w1 ~~ reciprocated_exchange_w5
            proximity_family_w1 ~~ proximity_family_w5
            good_neighbors_w1 ~~ good_neighbors_w5
            
            collective_efficacy_w1 ~~ collective_efficacy_w7
            good_neighbors_w1 ~~ good_neighbors_w7
            
            collective_efficacy_w3 ~~ collective_efficacy_w5
            neighborhood_cohesion_w3 ~~ neighborhood_cohesion_w5
            reciprocated_exchange_w3 ~~ reciprocated_exchange_w5
            proximity_family_w3 ~~ proximity_family_w5
            good_neighbors_w3 ~~ good_neighbors_w5
            
            collective_efficacy_w3 ~~ collective_efficacy_w7
            good_neighbors_w3 ~~ good_neighbors_w7
            
            collective_efficacy_w5 ~~ collective_efficacy_w7
            good_neighbors_w5 ~~ good_neighbors_w7
            
            # Latent variable means
            social01_lat ~ 0*1
            social03_lat ~ 0*1
            social05_lat ~ 0*1
            social07_lat ~ 0*1
            
            # Latent variable variances and covariances
            social01_lat ~~ social01_lat
            social03_lat ~~ social03_lat
            social05_lat ~~ social05_lat
            social07_lat ~~ 0*social07_lat
            
            # Level factor loadings
            social_level =~ 1*social01_lat + 1*social03_lat + 1*social05_lat + 1*social07_lat
            
            # Slope factor loadings
            social_slope =~ 0*social01_lat + 2*social03_lat + 4*social05_lat + 6*social07_lat
            
            # Means
            social_level ~ 0*1
            social_slope ~ 1
            
            # Variances
            social_level ~~ social_level
            social_level ~~ social_slope
            social_slope ~~ social_slope
            
            # Bivariate
            social_level ~~ aff_level_biv
            social_slope ~~ aff_slope_biv
            social_level ~~ aff_slope_biv
            aff_level_biv ~~ social_slope'

fit_aff_socialcohesion_bivariate_gender_free <- sem(aff_socialcohesion_bivariate_gender_free, data=dat, group = "c00gender", missing = "ml")
summary(fit_aff_socialcohesion_bivariate_gender_free, fit.measures=T, standardized = TRUE)

aff_socialcohesion_bivariate_gender_constrained <- '
             # Define factors
             cm01aff_lat_biv =~ 1*aff01_cmpar1 + lambda2*aff01_cmpar2 + lambda3*aff01_cmpar3
             cm03aff_lat_biv =~ 1*aff03_cmpar1 + lambda2*aff03_cmpar2 + lambda3*aff03_cmpar3
             cm05aff_lat_biv =~ 1*aff05_cmpar1 + lambda2*aff05_cmpar2 + lambda3*aff05_cmpar3
             cm07aff_lat_biv =~ 1*aff07_cmpar1 + lambda2*aff07_cmpar2 + lambda3*aff07_cmpar3
             
             # Intercepts
             aff01_cmpar1 ~ i1*1
             aff01_cmpar2 ~ i2*1
             aff01_cmpar3 ~ 1

             aff03_cmpar1 ~ i1*1
             aff03_cmpar2 ~ i2*1
             aff03_cmpar3 ~ 1

             aff05_cmpar1 ~ i1*1
             aff05_cmpar2 ~ i2*1
             aff05_cmpar3 ~ 1

             aff07_cmpar1 ~ i1*1
             aff07_cmpar2 ~ i2*1
             aff07_cmpar3 ~ 1

             # Unique variances and covariances
             aff01_cmpar1 ~~ aff01_cmpar1
             aff01_cmpar2 ~~ aff01_cmpar2
             aff01_cmpar3 ~~ aff01_cmpar3

             aff03_cmpar1 ~~ aff03_cmpar1
             aff03_cmpar2 ~~ aff03_cmpar2
             aff03_cmpar3 ~~ aff03_cmpar3

             aff05_cmpar1 ~~ aff05_cmpar1
             aff05_cmpar2 ~~ aff05_cmpar2
             aff05_cmpar3 ~~ aff05_cmpar3

             aff07_cmpar1 ~~ aff07_cmpar1
             aff07_cmpar2 ~~ aff07_cmpar2
             aff07_cmpar3 ~~ aff07_cmpar3

             aff01_cmpar1 ~~ aff03_cmpar1
             aff01_cmpar2 ~~ aff03_cmpar2
             aff01_cmpar3 ~~ aff03_cmpar3

             aff01_cmpar1 ~~ aff05_cmpar1
             aff01_cmpar2 ~~ aff05_cmpar2
             aff01_cmpar3 ~~ aff05_cmpar3

             aff01_cmpar1 ~~ aff07_cmpar1
             aff01_cmpar2 ~~ aff07_cmpar2
             aff01_cmpar3 ~~ aff07_cmpar3

             aff03_cmpar1 ~~ aff05_cmpar1
             aff03_cmpar2 ~~ aff05_cmpar2
             aff03_cmpar3 ~~ aff05_cmpar3

             aff03_cmpar1 ~~ aff07_cmpar1
             aff03_cmpar2 ~~ aff07_cmpar2
             aff03_cmpar3 ~~ aff07_cmpar3

             aff05_cmpar1 ~~ aff07_cmpar1
             aff05_cmpar2 ~~ aff07_cmpar2
             aff05_cmpar3 ~~ aff07_cmpar3

             # Latent variable means
             cm01aff_lat_biv ~ 0*1
             cm03aff_lat_biv ~ 0*1
             cm05aff_lat_biv ~ 0*1
             cm07aff_lat_biv ~ 0*1
             
             # Latent variable variances and covariances
             cm01aff_lat_biv ~~ cm01aff_lat_biv
             cm03aff_lat_biv ~~ cm03aff_lat_biv
             cm05aff_lat_biv ~~ cm05aff_lat_biv
             cm07aff_lat_biv ~~ cm07aff_lat_biv
             
             # Level factor loadings
             aff_level_biv =~ 1*cm01aff_lat_biv + 1*cm03aff_lat_biv + 1*cm05aff_lat_biv + 1*cm07aff_lat_biv
             
             # Slope factor loadings
             aff_slope_biv =~ 0*cm01aff_lat_biv + 2*cm03aff_lat_biv + 4*cm05aff_lat_biv + 6*cm07aff_lat_biv
             
             # Means
             aff_level_biv ~ 0*1
             aff_slope_biv ~ 1
             
             # Variances
             aff_level_biv ~~ aff_level_biv
             aff_level_biv ~~ aff_slope_biv
             aff_slope_biv ~~ aff_slope_biv
            
            ## Define factors
            social01_lat =~ 1*collective_efficacy_w1 + lambdaB*neighborhood_cohesion_w1 + lambdaC*reciprocated_exchange_w1 + lambdaD*proximity_family_w1 + lambdaE*good_neighbors_w1
            social03_lat =~ 1*collective_efficacy_w3 + lambdaB*neighborhood_cohesion_w3 + lambdaC*reciprocated_exchange_w3 + lambdaD*proximity_family_w3 + lambdaE*good_neighbors_w3
            social05_lat =~ 1*collective_efficacy_w5 + lambdaB*neighborhood_cohesion_w5 + lambdaC*reciprocated_exchange_w5 + lambdaD*proximity_family_w5 + lambdaE*good_neighbors_w5
            social07_lat =~ 1*collective_efficacy_w7 + lambdaE*good_neighbors_w7
            
            # Intercepts
            collective_efficacy_w1 ~ j1*1
            neighborhood_cohesion_w1 ~ j2*1
            reciprocated_exchange_w1 ~ j3*1
            proximity_family_w1 ~ j4*1
            good_neighbors_w1 ~ 1
            
            collective_efficacy_w3 ~ j1*1
            neighborhood_cohesion_w3 ~ j2*1
            reciprocated_exchange_w3 ~ j3*1
            proximity_family_w3 ~ j4*1
            good_neighbors_w3 ~ 1
            
            collective_efficacy_w5 ~ j1*1
            neighborhood_cohesion_w5 ~ j2*1
            reciprocated_exchange_w5 ~ j3*1
            proximity_family_w5 ~ j4*1
            good_neighbors_w5 ~ 1
            
            collective_efficacy_w7 ~ j1*1
            good_neighbors_w7 ~ 1
            
            # Unique variances and covariances
            collective_efficacy_w1 ~~ collective_efficacy_w1
            neighborhood_cohesion_w1 ~~ neighborhood_cohesion_w1
            reciprocated_exchange_w1 ~~ reciprocated_exchange_w1
            proximity_family_w1 ~~ proximity_family_w1
            good_neighbors_w1 ~~ good_neighbors_w1
            
            collective_efficacy_w3 ~~ collective_efficacy_w3
            neighborhood_cohesion_w3 ~~ neighborhood_cohesion_w3
            reciprocated_exchange_w3 ~~ reciprocated_exchange_w3
            proximity_family_w3 ~~ proximity_family_w3
            good_neighbors_w3 ~~ good_neighbors_w3
            
            collective_efficacy_w5 ~~ collective_efficacy_w5
            neighborhood_cohesion_w5 ~~ neighborhood_cohesion_w5
            reciprocated_exchange_w5 ~~ reciprocated_exchange_w5
            proximity_family_w5 ~~ proximity_family_w5
            good_neighbors_w5 ~~ good_neighbors_w5
            
            collective_efficacy_w7 ~~ collective_efficacy_w7
            good_neighbors_w7 ~~ good_neighbors_w7
            
            collective_efficacy_w1 ~~ collective_efficacy_w3
            neighborhood_cohesion_w1 ~~ neighborhood_cohesion_w3
            reciprocated_exchange_w1 ~~ reciprocated_exchange_w3
            proximity_family_w1 ~~ proximity_family_w3
            good_neighbors_w1 ~~ good_neighbors_w3
            
            collective_efficacy_w1 ~~ collective_efficacy_w5
            neighborhood_cohesion_w1 ~~ neighborhood_cohesion_w5
            reciprocated_exchange_w1 ~~ reciprocated_exchange_w5
            proximity_family_w1 ~~ proximity_family_w5
            good_neighbors_w1 ~~ good_neighbors_w5
            
            collective_efficacy_w1 ~~ collective_efficacy_w7
            good_neighbors_w1 ~~ good_neighbors_w7
            
            collective_efficacy_w3 ~~ collective_efficacy_w5
            neighborhood_cohesion_w3 ~~ neighborhood_cohesion_w5
            reciprocated_exchange_w3 ~~ reciprocated_exchange_w5
            proximity_family_w3 ~~ proximity_family_w5
            good_neighbors_w3 ~~ good_neighbors_w5
            
            collective_efficacy_w3 ~~ collective_efficacy_w7
            good_neighbors_w3 ~~ good_neighbors_w7
            
            collective_efficacy_w5 ~~ collective_efficacy_w7
            good_neighbors_w5 ~~ good_neighbors_w7
            
            # Latent variable means
            social01_lat ~ 0*1
            social03_lat ~ 0*1
            social05_lat ~ 0*1
            social07_lat ~ 0*1
            
            # Latent variable variances and covariances
            social01_lat ~~ social01_lat
            social03_lat ~~ social03_lat
            social05_lat ~~ social05_lat
            social07_lat ~~ 0*social07_lat
            
            # Level factor loadings
            social_level =~ 1*social01_lat + 1*social03_lat + 1*social05_lat + 1*social07_lat
            
            # Slope factor loadings
            social_slope =~ 0*social01_lat + 2*social03_lat + 4*social05_lat + 6*social07_lat
            
            # Means
            social_level ~ 0*1
            social_slope ~ 1
            
            # Variances
            social_level ~~ social_level
            social_level ~~ social_slope
            social_slope ~~ social_slope
            
            # Bivariate
            social_level ~~ c(LL, LL)*aff_level_biv
            social_slope ~~ c(SS, SS)*aff_slope_biv
            social_level ~~ c(LS, LS)*aff_slope_biv
            aff_level_biv ~~ c(SL, SL)*social_slope'

fit_aff_socialcohesion_bivariate_gender_constrained <- sem(aff_socialcohesion_bivariate_gender_constrained, data=dat, group = "c00gender", missing = "ml")
summary(fit_aff_socialcohesion_bivariate_gender_constrained, fit.measures=T, standardized = TRUE)


##### Nativity Moderator ===========================================================================================================

# Effortful Control and Institutional Resources

# Parameters free model

ec_institutionalresources_bivariate_nativity_free <- '
            # Define factors
            cm01ec_lat_biv =~ 1*ec01_cmpar1 + lambda2*ec01_cmpar2 + lambda3*ec01_cmpar3 + lambda4*ec01_cmpar4
            cm03ec_lat_biv =~ 1*ec03_cmpar1 + lambda2*ec03_cmpar2 + lambda3*ec03_cmpar3 + lambda4*ec03_cmpar4
            cm05ec_lat_biv =~ 1*ec05_cmpar1 + lambda2*ec05_cmpar2 + lambda3*ec05_cmpar3 + lambda4*ec05_cmpar4
            cm07ec_lat_biv =~ 1*ec07_cmpar1 + lambda2*ec07_cmpar2 + lambda3*ec07_cmpar3 + lambda4*ec07_cmpar4
            
            # Intercepts
            ec01_cmpar1 ~ i1*1
            ec01_cmpar2 ~ i2*1
            ec01_cmpar3 ~ 1
            ec01_cmpar4 ~ i4*1
            
            ec03_cmpar1 ~ i1*1
            ec03_cmpar2 ~ i2*1
            ec03_cmpar3 ~ 1
            ec03_cmpar4 ~ i4*1
            
            ec05_cmpar1 ~ i1*1
            ec05_cmpar2 ~ i2*1
            ec05_cmpar3 ~ 1
            ec05_cmpar4 ~ i4*1
            
            ec07_cmpar1 ~ i1*1
            ec07_cmpar2 ~ i2*1
            ec07_cmpar3 ~ 1
            ec07_cmpar4 ~ i4*1
            
            # Unique variances and covariances
            ec01_cmpar1 ~~ ec01_cmpar1
            ec01_cmpar2 ~~ ec01_cmpar2
            ec01_cmpar3 ~~ ec01_cmpar3
            ec01_cmpar4 ~~ ec01_cmpar4
            
            ec03_cmpar1 ~~ ec03_cmpar1
            ec03_cmpar2 ~~ ec03_cmpar2
            ec03_cmpar3 ~~ ec03_cmpar3
            ec03_cmpar4 ~~ ec03_cmpar4
            
            ec05_cmpar1 ~~ ec05_cmpar1
            ec05_cmpar2 ~~ ec05_cmpar2
            ec05_cmpar3 ~~ ec05_cmpar3
            ec05_cmpar4 ~~ ec05_cmpar4
            
            ec07_cmpar1 ~~ ec07_cmpar1
            ec07_cmpar2 ~~ ec07_cmpar2
            ec07_cmpar3 ~~ ec07_cmpar3
            ec07_cmpar4 ~~ ec07_cmpar4
            
            ec01_cmpar1 ~~ ec03_cmpar1
            ec01_cmpar2 ~~ ec03_cmpar2
            ec01_cmpar3 ~~ ec03_cmpar3
            ec01_cmpar4 ~~ ec03_cmpar4
            
            ec01_cmpar1 ~~ ec05_cmpar1
            ec01_cmpar2 ~~ ec05_cmpar2
            ec01_cmpar3 ~~ ec05_cmpar3
            ec01_cmpar4 ~~ ec05_cmpar4
            
            ec01_cmpar1 ~~ ec07_cmpar1
            ec01_cmpar2 ~~ ec07_cmpar2
            ec01_cmpar3 ~~ ec07_cmpar3
            ec01_cmpar4 ~~ ec07_cmpar4
            
            ec03_cmpar1 ~~ ec05_cmpar1
            ec03_cmpar2 ~~ ec05_cmpar2
            ec03_cmpar3 ~~ ec05_cmpar3
            ec03_cmpar4 ~~ ec05_cmpar4
            
            ec03_cmpar1 ~~ ec07_cmpar1
            ec03_cmpar2 ~~ ec07_cmpar2
            ec03_cmpar3 ~~ ec07_cmpar3
            ec03_cmpar4 ~~ ec07_cmpar4
            
            ec05_cmpar1 ~~ ec07_cmpar1
            ec05_cmpar2 ~~ ec07_cmpar2
            ec05_cmpar3 ~~ ec07_cmpar3
            ec05_cmpar4 ~~ ec07_cmpar4
            
            # Latent variable means
            cm01ec_lat_biv ~ 0*1
            cm03ec_lat_biv ~ 0*1
            cm05ec_lat_biv ~ 0*1
            cm07ec_lat_biv ~ 0*1
            
            # Latent variable variances and covariances
            cm01ec_lat_biv ~~ cm01ec_lat_biv
            cm03ec_lat_biv ~~ cm03ec_lat_biv
            cm05ec_lat_biv ~~ cm05ec_lat_biv
            cm07ec_lat_biv ~~ cm07ec_lat_biv
            
            # Level factor loadings
            ec_level_biv =~ 1*cm01ec_lat_biv + 1*cm03ec_lat_biv + 1*cm05ec_lat_biv + 1*cm07ec_lat_biv
            
            # Slope factor loadings
            ec_slope_biv =~ 0*cm01ec_lat_biv + 2*cm03ec_lat_biv + 4*cm05ec_lat_biv + 6*cm07ec_lat_biv
            
            # Means
            ec_level_biv ~ 0*1
            ec_slope_biv ~ 1
            
            # Variances
            ec_level_biv ~~ ec_level_biv
            ec_level_biv ~~ ec_slope_biv
            ec_slope_biv ~~ ec_slope_biv
            
            ## Define factors
            resources01_lat =~ 1*neighborhood_quality_w1 + lambdaB*criminal_events_w1 + lambdaC*parents_actions_w1 + lambdaD*interviewer_ratings_w1
            resources03_lat =~ 1*neighborhood_quality_w3 + lambdaB*criminal_events_w3 + lambdaC*parents_actions_w3 + lambdaD*interviewer_ratings_w3
            resources05_lat =~ 1*neighborhood_quality_w5 + lambdaB*criminal_events_w5 + lambdaC*parents_actions_w5 + lambdaD*interviewer_ratings_w5
            resources07_lat =~ 1*neighborhood_quality_w7 + lambdaB*criminal_events_w7 + lambdaD*interviewer_ratings_w7
                                  
            # Intercepts
            neighborhood_quality_w1 ~ 1
            criminal_events_w1 ~ j2*1
            parents_actions_w1 ~ 1
            interviewer_ratings_w1 ~ j4*1
            
            neighborhood_quality_w3 ~ 1
            criminal_events_w3 ~ j2*1
            parents_actions_w3 ~ 1
            interviewer_ratings_w3 ~ j4*1
                                  
            neighborhood_quality_w5 ~ 1
            criminal_events_w5 ~ j2*1
            parents_actions_w5 ~ 1
            interviewer_ratings_w5 ~ j4*1
                                  
            neighborhood_quality_w7 ~ 1
            criminal_events_w7 ~ j2*1
            interviewer_ratings_w7 ~ j4*1
                                  
            # Unique variances and covariances
            neighborhood_quality_w1 ~~ neighborhood_quality_w1
            criminal_events_w1 ~~ criminal_events_w1
            parents_actions_w1 ~~ parents_actions_w1
            interviewer_ratings_w1 ~~ interviewer_ratings_w1
                                  
            neighborhood_quality_w3 ~~ neighborhood_quality_w3
            criminal_events_w3 ~~ criminal_events_w3
            parents_actions_w3 ~~ parents_actions_w3
            interviewer_ratings_w3 ~~ interviewer_ratings_w3
                                  
            neighborhood_quality_w5 ~~ neighborhood_quality_w5
            criminal_events_w5 ~~ criminal_events_w5
            parents_actions_w5 ~~ parents_actions_w5
            interviewer_ratings_w5 ~~ interviewer_ratings_w5
                                  
            neighborhood_quality_w7 ~~ neighborhood_quality_w7
            criminal_events_w7 ~~ criminal_events_w7
            interviewer_ratings_w7 ~~ interviewer_ratings_w7
                                  
            neighborhood_quality_w1 ~~ neighborhood_quality_w3
            criminal_events_w1 ~~ criminal_events_w3
            parents_actions_w1 ~~ parents_actions_w3
            interviewer_ratings_w1 ~~ interviewer_ratings_w3
                      
            neighborhood_quality_w1 ~~ neighborhood_quality_w5
            criminal_events_w1 ~~ criminal_events_w5
            parents_actions_w1 ~~ parents_actions_w5
            interviewer_ratings_w1 ~~ interviewer_ratings_w5
                                  
            neighborhood_quality_w1 ~~ neighborhood_quality_w7
            criminal_events_w1 ~~ criminal_events_w7
            interviewer_ratings_w1 ~~ interviewer_ratings_w7
            
            neighborhood_quality_w3 ~~ neighborhood_quality_w5
            criminal_events_w3 ~~ criminal_events_w5
            parents_actions_w3 ~~ parents_actions_w5
            interviewer_ratings_w3 ~~ interviewer_ratings_w5
            
            neighborhood_quality_w3 ~~ neighborhood_quality_w7
            criminal_events_w3 ~~ criminal_events_w7
            interviewer_ratings_w3 ~~ interviewer_ratings_w7
            
            neighborhood_quality_w5 ~~ neighborhood_quality_w7
            criminal_events_w5 ~~ criminal_events_w7
            interviewer_ratings_w5 ~~ interviewer_ratings_w7
                                  
            # Latent variable means
            resources01_lat ~ 0*1
            resources03_lat ~ 0*1
            resources05_lat ~ 0*1
            resources07_lat ~ 0*1
                                  
            # Latent variable variances
            resources01_lat ~~ resources01_lat
            resources03_lat ~~ resources03_lat
            resources05_lat ~~ resources05_lat
            resources07_lat ~~ 0*resources07_lat
                                  
            # Level factor loadings
            resources_level =~ 1*resources01_lat + 1*resources03_lat + 1*resources05_lat + 1*resources07_lat
            
            # Slope factor loadings
            resources_slope =~ 0*resources01_lat + 2*resources03_lat + 4*resources05_lat + 6*resources07_lat
            
            # Means
            resources_level ~ 0*1
            resources_slope ~ 1
                                  
            # Variances
            resources_level ~~ resources_level
            resources_level ~~ resources_slope
            resources_slope ~~ resources_slope
            
            # Bivariate
            resources_level ~~ ec_level_biv
            resources_slope ~~ ec_slope_biv
            resources_level ~~ ec_slope_biv
            ec_level_biv ~~ resources_slope'

fit_ec_institutionalresources_bivariate_nativity_free <- sem(ec_institutionalresources_bivariate_nativity_free, data=dat, group = "c00nativity", missing = "ml")
summary(fit_ec_institutionalresources_bivariate_nativity_free, fit.measures=T, standardized = TRUE)

# Parameters free model

ec_institutionalresources_bivariate_nativity_constrained <- '
            # Define factors
            cm01ec_lat_biv =~ 1*ec01_cmpar1 + lambda2*ec01_cmpar2 + lambda3*ec01_cmpar3 + lambda4*ec01_cmpar4
            cm03ec_lat_biv =~ 1*ec03_cmpar1 + lambda2*ec03_cmpar2 + lambda3*ec03_cmpar3 + lambda4*ec03_cmpar4
            cm05ec_lat_biv =~ 1*ec05_cmpar1 + lambda2*ec05_cmpar2 + lambda3*ec05_cmpar3 + lambda4*ec05_cmpar4
            cm07ec_lat_biv =~ 1*ec07_cmpar1 + lambda2*ec07_cmpar2 + lambda3*ec07_cmpar3 + lambda4*ec07_cmpar4
            
            # Intercepts
            ec01_cmpar1 ~ i1*1
            ec01_cmpar2 ~ i2*1
            ec01_cmpar3 ~ 1
            ec01_cmpar4 ~ i4*1
            
            ec03_cmpar1 ~ i1*1
            ec03_cmpar2 ~ i2*1
            ec03_cmpar3 ~ 1
            ec03_cmpar4 ~ i4*1
            
            ec05_cmpar1 ~ i1*1
            ec05_cmpar2 ~ i2*1
            ec05_cmpar3 ~ 1
            ec05_cmpar4 ~ i4*1
            
            ec07_cmpar1 ~ i1*1
            ec07_cmpar2 ~ i2*1
            ec07_cmpar3 ~ 1
            ec07_cmpar4 ~ i4*1
            
            # Unique variances and covariances
            ec01_cmpar1 ~~ ec01_cmpar1
            ec01_cmpar2 ~~ ec01_cmpar2
            ec01_cmpar3 ~~ ec01_cmpar3
            ec01_cmpar4 ~~ ec01_cmpar4
            
            ec03_cmpar1 ~~ ec03_cmpar1
            ec03_cmpar2 ~~ ec03_cmpar2
            ec03_cmpar3 ~~ ec03_cmpar3
            ec03_cmpar4 ~~ ec03_cmpar4
            
            ec05_cmpar1 ~~ ec05_cmpar1
            ec05_cmpar2 ~~ ec05_cmpar2
            ec05_cmpar3 ~~ ec05_cmpar3
            ec05_cmpar4 ~~ ec05_cmpar4
            
            ec07_cmpar1 ~~ ec07_cmpar1
            ec07_cmpar2 ~~ ec07_cmpar2
            ec07_cmpar3 ~~ ec07_cmpar3
            ec07_cmpar4 ~~ ec07_cmpar4
            
            ec01_cmpar1 ~~ ec03_cmpar1
            ec01_cmpar2 ~~ ec03_cmpar2
            ec01_cmpar3 ~~ ec03_cmpar3
            ec01_cmpar4 ~~ ec03_cmpar4
            
            ec01_cmpar1 ~~ ec05_cmpar1
            ec01_cmpar2 ~~ ec05_cmpar2
            ec01_cmpar3 ~~ ec05_cmpar3
            ec01_cmpar4 ~~ ec05_cmpar4
            
            ec01_cmpar1 ~~ ec07_cmpar1
            ec01_cmpar2 ~~ ec07_cmpar2
            ec01_cmpar3 ~~ ec07_cmpar3
            ec01_cmpar4 ~~ ec07_cmpar4
            
            ec03_cmpar1 ~~ ec05_cmpar1
            ec03_cmpar2 ~~ ec05_cmpar2
            ec03_cmpar3 ~~ ec05_cmpar3
            ec03_cmpar4 ~~ ec05_cmpar4
            
            ec03_cmpar1 ~~ ec07_cmpar1
            ec03_cmpar2 ~~ ec07_cmpar2
            ec03_cmpar3 ~~ ec07_cmpar3
            ec03_cmpar4 ~~ ec07_cmpar4
            
            ec05_cmpar1 ~~ ec07_cmpar1
            ec05_cmpar2 ~~ ec07_cmpar2
            ec05_cmpar3 ~~ ec07_cmpar3
            ec05_cmpar4 ~~ ec07_cmpar4
            
            # Latent variable means
            cm01ec_lat_biv ~ 0*1
            cm03ec_lat_biv ~ 0*1
            cm05ec_lat_biv ~ 0*1
            cm07ec_lat_biv ~ 0*1
            
            # Latent variable variances and covariances
            cm01ec_lat_biv ~~ cm01ec_lat_biv
            cm03ec_lat_biv ~~ cm03ec_lat_biv
            cm05ec_lat_biv ~~ cm05ec_lat_biv
            cm07ec_lat_biv ~~ cm07ec_lat_biv
            
            # Level factor loadings
            ec_level_biv =~ 1*cm01ec_lat_biv + 1*cm03ec_lat_biv + 1*cm05ec_lat_biv + 1*cm07ec_lat_biv
            
            # Slope factor loadings
            ec_slope_biv =~ 0*cm01ec_lat_biv + 2*cm03ec_lat_biv + 4*cm05ec_lat_biv + 6*cm07ec_lat_biv
            
            # Means
            ec_level_biv ~ 0*1
            ec_slope_biv ~ 1
            
            # Variances
            ec_level_biv ~~ ec_level_biv
            ec_level_biv ~~ ec_slope_biv
            ec_slope_biv ~~ ec_slope_biv
            
            ## Define factors
            resources01_lat =~ 1*neighborhood_quality_w1 + lambdaB*criminal_events_w1 + lambdaC*parents_actions_w1 + lambdaD*interviewer_ratings_w1
            resources03_lat =~ 1*neighborhood_quality_w3 + lambdaB*criminal_events_w3 + lambdaC*parents_actions_w3 + lambdaD*interviewer_ratings_w3
            resources05_lat =~ 1*neighborhood_quality_w5 + lambdaB*criminal_events_w5 + lambdaC*parents_actions_w5 + lambdaD*interviewer_ratings_w5
            resources07_lat =~ 1*neighborhood_quality_w7 + lambdaB*criminal_events_w7 + lambdaD*interviewer_ratings_w7
                                  
            # Intercepts
            neighborhood_quality_w1 ~ 1
            criminal_events_w1 ~ j2*1
            parents_actions_w1 ~ 1
            interviewer_ratings_w1 ~ j4*1
            
            neighborhood_quality_w3 ~ 1
            criminal_events_w3 ~ j2*1
            parents_actions_w3 ~ 1
            interviewer_ratings_w3 ~ j4*1
                                  
            neighborhood_quality_w5 ~ 1
            criminal_events_w5 ~ j2*1
            parents_actions_w5 ~ 1
            interviewer_ratings_w5 ~ j4*1
                                  
            neighborhood_quality_w7 ~ 1
            criminal_events_w7 ~ j2*1
            interviewer_ratings_w7 ~ j4*1
                                  
            # Unique variances and covariances
            neighborhood_quality_w1 ~~ neighborhood_quality_w1
            criminal_events_w1 ~~ criminal_events_w1
            parents_actions_w1 ~~ parents_actions_w1
            interviewer_ratings_w1 ~~ interviewer_ratings_w1
                                  
            neighborhood_quality_w3 ~~ neighborhood_quality_w3
            criminal_events_w3 ~~ criminal_events_w3
            parents_actions_w3 ~~ parents_actions_w3
            interviewer_ratings_w3 ~~ interviewer_ratings_w3
                                  
            neighborhood_quality_w5 ~~ neighborhood_quality_w5
            criminal_events_w5 ~~ criminal_events_w5
            parents_actions_w5 ~~ parents_actions_w5
            interviewer_ratings_w5 ~~ interviewer_ratings_w5
                                  
            neighborhood_quality_w7 ~~ neighborhood_quality_w7
            criminal_events_w7 ~~ criminal_events_w7
            interviewer_ratings_w7 ~~ interviewer_ratings_w7
                                  
            neighborhood_quality_w1 ~~ neighborhood_quality_w3
            criminal_events_w1 ~~ criminal_events_w3
            parents_actions_w1 ~~ parents_actions_w3
            interviewer_ratings_w1 ~~ interviewer_ratings_w3
                      
            neighborhood_quality_w1 ~~ neighborhood_quality_w5
            criminal_events_w1 ~~ criminal_events_w5
            parents_actions_w1 ~~ parents_actions_w5
            interviewer_ratings_w1 ~~ interviewer_ratings_w5
                                  
            neighborhood_quality_w1 ~~ neighborhood_quality_w7
            criminal_events_w1 ~~ criminal_events_w7
            interviewer_ratings_w1 ~~ interviewer_ratings_w7
            
            neighborhood_quality_w3 ~~ neighborhood_quality_w5
            criminal_events_w3 ~~ criminal_events_w5
            parents_actions_w3 ~~ parents_actions_w5
            interviewer_ratings_w3 ~~ interviewer_ratings_w5
            
            neighborhood_quality_w3 ~~ neighborhood_quality_w7
            criminal_events_w3 ~~ criminal_events_w7
            interviewer_ratings_w3 ~~ interviewer_ratings_w7
            
            neighborhood_quality_w5 ~~ neighborhood_quality_w7
            criminal_events_w5 ~~ criminal_events_w7
            interviewer_ratings_w5 ~~ interviewer_ratings_w7
                                  
            # Latent variable means
            resources01_lat ~ 0*1
            resources03_lat ~ 0*1
            resources05_lat ~ 0*1
            resources07_lat ~ 0*1
                                  
            # Latent variable variances
            resources01_lat ~~ resources01_lat
            resources03_lat ~~ resources03_lat
            resources05_lat ~~ resources05_lat
            resources07_lat ~~ 0*resources07_lat
                                  
            # Level factor loadings
            resources_level =~ 1*resources01_lat + 1*resources03_lat + 1*resources05_lat + 1*resources07_lat
            
            # Slope factor loadings
            resources_slope =~ 0*resources01_lat + 2*resources03_lat + 4*resources05_lat + 6*resources07_lat
            
            # Means
            resources_level ~ 0*1
            resources_slope ~ 1
                                  
            # Variances
            resources_level ~~ resources_level
            resources_level ~~ resources_slope
            resources_slope ~~ resources_slope
            
            # Bivariate
            resources_level ~~ c(LL, LL)*ec_level_biv
            resources_slope ~~ c(SS, SS)*ec_slope_biv
            resources_level ~~ c(LS, LS)*ec_slope_biv
            ec_level_biv ~~ c(SL, SL)*resources_slope'

fit_ec_institutionalresources_bivariate_nativity_constrained <- sem(ec_institutionalresources_bivariate_nativity_constrained, data=dat, group = "c00nativity", missing = "ml")
summary(fit_ec_institutionalresources_bivariate_nativity_constrained, fit.measures=T, standardized = TRUE)

# Effortful Control and Social Cohesion

ec_socialcohesion_bivariate_nativity_free <- '
            # Define factors
            cm01ec_lat_biv =~ 1*ec01_cmpar1 + lambda2*ec01_cmpar2 + lambda3*ec01_cmpar3 + lambda4*ec01_cmpar4
            cm03ec_lat_biv =~ 1*ec03_cmpar1 + lambda2*ec03_cmpar2 + lambda3*ec03_cmpar3 + lambda4*ec03_cmpar4
            cm05ec_lat_biv =~ 1*ec05_cmpar1 + lambda2*ec05_cmpar2 + lambda3*ec05_cmpar3 + lambda4*ec05_cmpar4
            cm07ec_lat_biv =~ 1*ec07_cmpar1 + lambda2*ec07_cmpar2 + lambda3*ec07_cmpar3 + lambda4*ec07_cmpar4
            
            # Intercepts
            ec01_cmpar1 ~ i1*1
            ec01_cmpar2 ~ i2*1
            ec01_cmpar3 ~ 1
            ec01_cmpar4 ~ i4*1
            
            ec03_cmpar1 ~ i1*1
            ec03_cmpar2 ~ i2*1
            ec03_cmpar3 ~ 1
            ec03_cmpar4 ~ i4*1
            
            ec05_cmpar1 ~ i1*1
            ec05_cmpar2 ~ i2*1
            ec05_cmpar3 ~ 1
            ec05_cmpar4 ~ i4*1
            
            ec07_cmpar1 ~ i1*1
            ec07_cmpar2 ~ i2*1
            ec07_cmpar3 ~ 1
            ec07_cmpar4 ~ i4*1
            
            # Unique variances and covariances
            ec01_cmpar1 ~~ ec01_cmpar1
            ec01_cmpar2 ~~ ec01_cmpar2
            ec01_cmpar3 ~~ ec01_cmpar3
            ec01_cmpar4 ~~ ec01_cmpar4
            
            ec03_cmpar1 ~~ ec03_cmpar1
            ec03_cmpar2 ~~ ec03_cmpar2
            ec03_cmpar3 ~~ ec03_cmpar3
            ec03_cmpar4 ~~ ec03_cmpar4
            
            ec05_cmpar1 ~~ ec05_cmpar1
            ec05_cmpar2 ~~ ec05_cmpar2
            ec05_cmpar3 ~~ ec05_cmpar3
            ec05_cmpar4 ~~ ec05_cmpar4
            
            ec07_cmpar1 ~~ ec07_cmpar1
            ec07_cmpar2 ~~ ec07_cmpar2
            ec07_cmpar3 ~~ ec07_cmpar3
            ec07_cmpar4 ~~ ec07_cmpar4
            
            ec01_cmpar1 ~~ ec03_cmpar1
            ec01_cmpar2 ~~ ec03_cmpar2
            ec01_cmpar3 ~~ ec03_cmpar3
            ec01_cmpar4 ~~ ec03_cmpar4
            
            ec01_cmpar1 ~~ ec05_cmpar1
            ec01_cmpar2 ~~ ec05_cmpar2
            ec01_cmpar3 ~~ ec05_cmpar3
            ec01_cmpar4 ~~ ec05_cmpar4
            
            ec01_cmpar1 ~~ ec07_cmpar1
            ec01_cmpar2 ~~ ec07_cmpar2
            ec01_cmpar3 ~~ ec07_cmpar3
            ec01_cmpar4 ~~ ec07_cmpar4
            
            ec03_cmpar1 ~~ ec05_cmpar1
            ec03_cmpar2 ~~ ec05_cmpar2
            ec03_cmpar3 ~~ ec05_cmpar3
            ec03_cmpar4 ~~ ec05_cmpar4
            
            ec03_cmpar1 ~~ ec07_cmpar1
            ec03_cmpar2 ~~ ec07_cmpar2
            ec03_cmpar3 ~~ ec07_cmpar3
            ec03_cmpar4 ~~ ec07_cmpar4
            
            ec05_cmpar1 ~~ ec07_cmpar1
            ec05_cmpar2 ~~ ec07_cmpar2
            ec05_cmpar3 ~~ ec07_cmpar3
            ec05_cmpar4 ~~ ec07_cmpar4
            
            # Latent variable means
            cm01ec_lat_biv ~ 0*1
            cm03ec_lat_biv ~ 0*1
            cm05ec_lat_biv ~ 0*1
            cm07ec_lat_biv ~ 0*1
            
            # Latent variable variances and covariances
            cm01ec_lat_biv ~~ cm01ec_lat_biv
            cm03ec_lat_biv ~~ cm03ec_lat_biv
            cm05ec_lat_biv ~~ cm05ec_lat_biv
            cm07ec_lat_biv ~~ cm07ec_lat_biv
            
            # Level factor loadings
            ec_level_biv =~ 1*cm01ec_lat_biv + 1*cm03ec_lat_biv + 1*cm05ec_lat_biv + 1*cm07ec_lat_biv
            
            # Slope factor loadings
            ec_slope_biv =~ 0*cm01ec_lat_biv + 2*cm03ec_lat_biv + 4*cm05ec_lat_biv + 6*cm07ec_lat_biv
            
            # Means
            ec_level_biv ~ 0*1
            ec_slope_biv ~ 1
            
            # Variances
            ec_level_biv ~~ ec_level_biv
            ec_level_biv ~~ ec_slope_biv
            ec_slope_biv ~~ ec_slope_biv
            
            ## Define factors
            social01_lat =~ 1*collective_efficacy_w1 + lambdaB*neighborhood_cohesion_w1 + lambdaC*reciprocated_exchange_w1 + lambdaD*proximity_family_w1 + lambdaE*good_neighbors_w1
            social03_lat =~ 1*collective_efficacy_w3 + lambdaB*neighborhood_cohesion_w3 + lambdaC*reciprocated_exchange_w3 + lambdaD*proximity_family_w3 + lambdaE*good_neighbors_w3
            social05_lat =~ 1*collective_efficacy_w5 + lambdaB*neighborhood_cohesion_w5 + lambdaC*reciprocated_exchange_w5 + lambdaD*proximity_family_w5 + lambdaE*good_neighbors_w5
            social07_lat =~ 1*collective_efficacy_w7 + lambdaE*good_neighbors_w7
                      
            # Intercepts
            collective_efficacy_w1 ~ j1*1
            neighborhood_cohesion_w1 ~ j2*1
            reciprocated_exchange_w1 ~ j3*1
            proximity_family_w1 ~ j4*1
            good_neighbors_w1 ~ 1
                      
            collective_efficacy_w3 ~ j1*1
            neighborhood_cohesion_w3 ~ j2*1
            reciprocated_exchange_w3 ~ j3*1
            proximity_family_w3 ~ j4*1
            good_neighbors_w3 ~ 1
                      
            collective_efficacy_w5 ~ j1*1
            neighborhood_cohesion_w5 ~ j2*1
            reciprocated_exchange_w5 ~ j3*1
            proximity_family_w5 ~ j4*1
            good_neighbors_w5 ~ 1
                      
            collective_efficacy_w7 ~ j1*1
            good_neighbors_w7 ~ 1
                      
            # Unique variances and covariances
            collective_efficacy_w1 ~~ collective_efficacy_w1
            neighborhood_cohesion_w1 ~~ neighborhood_cohesion_w1
            reciprocated_exchange_w1 ~~ reciprocated_exchange_w1
            proximity_family_w1 ~~ proximity_family_w1
            good_neighbors_w1 ~~ good_neighbors_w1
                      
            collective_efficacy_w3 ~~ collective_efficacy_w3
            neighborhood_cohesion_w3 ~~ neighborhood_cohesion_w3
            reciprocated_exchange_w3 ~~ reciprocated_exchange_w3
            proximity_family_w3 ~~ proximity_family_w3
            good_neighbors_w3 ~~ good_neighbors_w3
                      
            collective_efficacy_w5 ~~ collective_efficacy_w5
            neighborhood_cohesion_w5 ~~ neighborhood_cohesion_w5
            reciprocated_exchange_w5 ~~ reciprocated_exchange_w5
            proximity_family_w5 ~~ proximity_family_w5
            good_neighbors_w5 ~~ good_neighbors_w5
                      
            collective_efficacy_w7 ~~ collective_efficacy_w7
            good_neighbors_w7 ~~ good_neighbors_w7
                      
            collective_efficacy_w1 ~~ collective_efficacy_w3
            neighborhood_cohesion_w1 ~~ neighborhood_cohesion_w3
            reciprocated_exchange_w1 ~~ reciprocated_exchange_w3
            proximity_family_w1 ~~ proximity_family_w3
            good_neighbors_w1 ~~ good_neighbors_w3
                      
            collective_efficacy_w1 ~~ collective_efficacy_w5
            neighborhood_cohesion_w1 ~~ neighborhood_cohesion_w5
            reciprocated_exchange_w1 ~~ reciprocated_exchange_w5
            proximity_family_w1 ~~ proximity_family_w5
            good_neighbors_w1 ~~ good_neighbors_w5
                      
            collective_efficacy_w1 ~~ collective_efficacy_w7
            good_neighbors_w1 ~~ good_neighbors_w7
                      
            collective_efficacy_w3 ~~ collective_efficacy_w5
            neighborhood_cohesion_w3 ~~ neighborhood_cohesion_w5
            reciprocated_exchange_w3 ~~ reciprocated_exchange_w5
            proximity_family_w3 ~~ proximity_family_w5
            good_neighbors_w3 ~~ good_neighbors_w5
                      
            collective_efficacy_w3 ~~ collective_efficacy_w7
            good_neighbors_w3 ~~ good_neighbors_w7
                      
            collective_efficacy_w5 ~~ collective_efficacy_w7
            good_neighbors_w5 ~~ good_neighbors_w7
                      
            # Latent variable means
            social01_lat ~ 0*1
            social03_lat ~ 0*1
            social05_lat ~ 0*1
            social07_lat ~ 0*1
                      
            # Latent variable variances and covariances
            social01_lat ~~ social01_lat
            social03_lat ~~ social03_lat
            social05_lat ~~ social05_lat
            social07_lat ~~ 0*social07_lat

            # Level factor loadings
            social_level =~ 1*social01_lat + 1*social03_lat + 1*social05_lat + 1*social07_lat

            # Slope factor loadings
            social_slope =~ 0*social01_lat + 2*social03_lat + 4*social05_lat + 6*social07_lat

            # Means
            social_level ~ 0*1
            social_slope ~ 1
                      
            # Variances
            social_level ~~ social_level
            social_level ~~ social_slope
            social_slope ~~ social_slope
            
            # Bivariate
            social_level ~~ ec_level_biv
            social_slope ~~ ec_slope_biv
            social_level ~~ ec_slope_biv
            ec_level_biv ~~ social_slope'

fit_ec_socialcohesion_bivariate_nativity_free <- sem(ec_socialcohesion_bivariate_nativity_free, data=dat, group = "c00nativity", missing = "ml")
summary(fit_ec_socialcohesion_bivariate_nativity_free, fit.measures=T, standardized = TRUE)

ec_socialcohesion_bivariate_nativity_constrained <- '
            # Define factors
            cm01ec_lat_biv =~ 1*ec01_cmpar1 + lambda2*ec01_cmpar2 + lambda3*ec01_cmpar3 + lambda4*ec01_cmpar4
            cm03ec_lat_biv =~ 1*ec03_cmpar1 + lambda2*ec03_cmpar2 + lambda3*ec03_cmpar3 + lambda4*ec03_cmpar4
            cm05ec_lat_biv =~ 1*ec05_cmpar1 + lambda2*ec05_cmpar2 + lambda3*ec05_cmpar3 + lambda4*ec05_cmpar4
            cm07ec_lat_biv =~ 1*ec07_cmpar1 + lambda2*ec07_cmpar2 + lambda3*ec07_cmpar3 + lambda4*ec07_cmpar4
            
            # Intercepts
            ec01_cmpar1 ~ i1*1
            ec01_cmpar2 ~ i2*1
            ec01_cmpar3 ~ 1
            ec01_cmpar4 ~ i4*1
            
            ec03_cmpar1 ~ i1*1
            ec03_cmpar2 ~ i2*1
            ec03_cmpar3 ~ 1
            ec03_cmpar4 ~ i4*1
            
            ec05_cmpar1 ~ i1*1
            ec05_cmpar2 ~ i2*1
            ec05_cmpar3 ~ 1
            ec05_cmpar4 ~ i4*1
            
            ec07_cmpar1 ~ i1*1
            ec07_cmpar2 ~ i2*1
            ec07_cmpar3 ~ 1
            ec07_cmpar4 ~ i4*1
            
            # Unique variances and covariances
            ec01_cmpar1 ~~ ec01_cmpar1
            ec01_cmpar2 ~~ ec01_cmpar2
            ec01_cmpar3 ~~ ec01_cmpar3
            ec01_cmpar4 ~~ ec01_cmpar4
            
            ec03_cmpar1 ~~ ec03_cmpar1
            ec03_cmpar2 ~~ ec03_cmpar2
            ec03_cmpar3 ~~ ec03_cmpar3
            ec03_cmpar4 ~~ ec03_cmpar4
            
            ec05_cmpar1 ~~ ec05_cmpar1
            ec05_cmpar2 ~~ ec05_cmpar2
            ec05_cmpar3 ~~ ec05_cmpar3
            ec05_cmpar4 ~~ ec05_cmpar4
            
            ec07_cmpar1 ~~ ec07_cmpar1
            ec07_cmpar2 ~~ ec07_cmpar2
            ec07_cmpar3 ~~ ec07_cmpar3
            ec07_cmpar4 ~~ ec07_cmpar4
            
            ec01_cmpar1 ~~ ec03_cmpar1
            ec01_cmpar2 ~~ ec03_cmpar2
            ec01_cmpar3 ~~ ec03_cmpar3
            ec01_cmpar4 ~~ ec03_cmpar4
            
            ec01_cmpar1 ~~ ec05_cmpar1
            ec01_cmpar2 ~~ ec05_cmpar2
            ec01_cmpar3 ~~ ec05_cmpar3
            ec01_cmpar4 ~~ ec05_cmpar4
            
            ec01_cmpar1 ~~ ec07_cmpar1
            ec01_cmpar2 ~~ ec07_cmpar2
            ec01_cmpar3 ~~ ec07_cmpar3
            ec01_cmpar4 ~~ ec07_cmpar4
            
            ec03_cmpar1 ~~ ec05_cmpar1
            ec03_cmpar2 ~~ ec05_cmpar2
            ec03_cmpar3 ~~ ec05_cmpar3
            ec03_cmpar4 ~~ ec05_cmpar4
            
            ec03_cmpar1 ~~ ec07_cmpar1
            ec03_cmpar2 ~~ ec07_cmpar2
            ec03_cmpar3 ~~ ec07_cmpar3
            ec03_cmpar4 ~~ ec07_cmpar4
            
            ec05_cmpar1 ~~ ec07_cmpar1
            ec05_cmpar2 ~~ ec07_cmpar2
            ec05_cmpar3 ~~ ec07_cmpar3
            ec05_cmpar4 ~~ ec07_cmpar4
            
            # Latent variable means
            cm01ec_lat_biv ~ 0*1
            cm03ec_lat_biv ~ 0*1
            cm05ec_lat_biv ~ 0*1
            cm07ec_lat_biv ~ 0*1
            
            # Latent variable variances and covariances
            cm01ec_lat_biv ~~ cm01ec_lat_biv
            cm03ec_lat_biv ~~ cm03ec_lat_biv
            cm05ec_lat_biv ~~ cm05ec_lat_biv
            cm07ec_lat_biv ~~ cm07ec_lat_biv
            
            # Level factor loadings
            ec_level_biv =~ 1*cm01ec_lat_biv + 1*cm03ec_lat_biv + 1*cm05ec_lat_biv + 1*cm07ec_lat_biv
            
            # Slope factor loadings
            ec_slope_biv =~ 0*cm01ec_lat_biv + 2*cm03ec_lat_biv + 4*cm05ec_lat_biv + 6*cm07ec_lat_biv
            
            # Means
            ec_level_biv ~ 0*1
            ec_slope_biv ~ 1
            
            # Variances
            ec_level_biv ~~ ec_level_biv
            ec_level_biv ~~ ec_slope_biv
            ec_slope_biv ~~ ec_slope_biv
            
            ## Define factors
            social01_lat =~ 1*collective_efficacy_w1 + lambdaB*neighborhood_cohesion_w1 + lambdaC*reciprocated_exchange_w1 + lambdaD*proximity_family_w1 + lambdaE*good_neighbors_w1
            social03_lat =~ 1*collective_efficacy_w3 + lambdaB*neighborhood_cohesion_w3 + lambdaC*reciprocated_exchange_w3 + lambdaD*proximity_family_w3 + lambdaE*good_neighbors_w3
            social05_lat =~ 1*collective_efficacy_w5 + lambdaB*neighborhood_cohesion_w5 + lambdaC*reciprocated_exchange_w5 + lambdaD*proximity_family_w5 + lambdaE*good_neighbors_w5
            social07_lat =~ 1*collective_efficacy_w7 + lambdaE*good_neighbors_w7
                      
            # Intercepts
            collective_efficacy_w1 ~ j1*1
            neighborhood_cohesion_w1 ~ j2*1
            reciprocated_exchange_w1 ~ j3*1
            proximity_family_w1 ~ j4*1
            good_neighbors_w1 ~ 1
                      
            collective_efficacy_w3 ~ j1*1
            neighborhood_cohesion_w3 ~ j2*1
            reciprocated_exchange_w3 ~ j3*1
            proximity_family_w3 ~ j4*1
            good_neighbors_w3 ~ 1
                      
            collective_efficacy_w5 ~ j1*1
            neighborhood_cohesion_w5 ~ j2*1
            reciprocated_exchange_w5 ~ j3*1
            proximity_family_w5 ~ j4*1
            good_neighbors_w5 ~ 1
                      
            collective_efficacy_w7 ~ j1*1
            good_neighbors_w7 ~ 1
                      
            # Unique variances and covariances
            collective_efficacy_w1 ~~ collective_efficacy_w1
            neighborhood_cohesion_w1 ~~ neighborhood_cohesion_w1
            reciprocated_exchange_w1 ~~ reciprocated_exchange_w1
            proximity_family_w1 ~~ proximity_family_w1
            good_neighbors_w1 ~~ good_neighbors_w1
                      
            collective_efficacy_w3 ~~ collective_efficacy_w3
            neighborhood_cohesion_w3 ~~ neighborhood_cohesion_w3
            reciprocated_exchange_w3 ~~ reciprocated_exchange_w3
            proximity_family_w3 ~~ proximity_family_w3
            good_neighbors_w3 ~~ good_neighbors_w3
                      
            collective_efficacy_w5 ~~ collective_efficacy_w5
            neighborhood_cohesion_w5 ~~ neighborhood_cohesion_w5
            reciprocated_exchange_w5 ~~ reciprocated_exchange_w5
            proximity_family_w5 ~~ proximity_family_w5
            good_neighbors_w5 ~~ good_neighbors_w5
                      
            collective_efficacy_w7 ~~ collective_efficacy_w7
            good_neighbors_w7 ~~ good_neighbors_w7
                      
            collective_efficacy_w1 ~~ collective_efficacy_w3
            neighborhood_cohesion_w1 ~~ neighborhood_cohesion_w3
            reciprocated_exchange_w1 ~~ reciprocated_exchange_w3
            proximity_family_w1 ~~ proximity_family_w3
            good_neighbors_w1 ~~ good_neighbors_w3
                      
            collective_efficacy_w1 ~~ collective_efficacy_w5
            neighborhood_cohesion_w1 ~~ neighborhood_cohesion_w5
            reciprocated_exchange_w1 ~~ reciprocated_exchange_w5
            proximity_family_w1 ~~ proximity_family_w5
            good_neighbors_w1 ~~ good_neighbors_w5
                      
            collective_efficacy_w1 ~~ collective_efficacy_w7
            good_neighbors_w1 ~~ good_neighbors_w7
                      
            collective_efficacy_w3 ~~ collective_efficacy_w5
            neighborhood_cohesion_w3 ~~ neighborhood_cohesion_w5
            reciprocated_exchange_w3 ~~ reciprocated_exchange_w5
            proximity_family_w3 ~~ proximity_family_w5
            good_neighbors_w3 ~~ good_neighbors_w5
                      
            collective_efficacy_w3 ~~ collective_efficacy_w7
            good_neighbors_w3 ~~ good_neighbors_w7
                      
            collective_efficacy_w5 ~~ collective_efficacy_w7
            good_neighbors_w5 ~~ good_neighbors_w7
                      
            # Latent variable means
            social01_lat ~ 0*1
            social03_lat ~ 0*1
            social05_lat ~ 0*1
            social07_lat ~ 0*1
                      
            # Latent variable variances and covariances
            social01_lat ~~ social01_lat
            social03_lat ~~ social03_lat
            social05_lat ~~ social05_lat
            social07_lat ~~ 0*social07_lat

            # Level factor loadings
            social_level =~ 1*social01_lat + 1*social03_lat + 1*social05_lat + 1*social07_lat

            # Slope factor loadings
            social_slope =~ 0*social01_lat + 2*social03_lat + 4*social05_lat + 6*social07_lat

            # Means
            social_level ~ 0*1
            social_slope ~ 1
                      
            # Variances
            social_level ~~ social_level
            social_level ~~ social_slope
            social_slope ~~ social_slope
            
            # Bivariate
            social_level ~~ c(LL, LL)*ec_level_biv
            social_slope ~~ c(SS, SS)*ec_slope_biv
            social_level ~~ c(LS, LS)*ec_slope_biv
            ec_level_biv ~~ c(SL, SL)*social_slope'

fit_ec_socialcohesion_bivariate_nativity_constrained <- sem(ec_socialcohesion_bivariate_nativity_constrained, data=dat, group = "c00nativity", missing = "ml")
summary(fit_ec_socialcohesion_bivariate_nativity_constrained, fit.measures=T, standardized = TRUE)

# Negative Emotionality and Institutional Resources

ne_institutionalresources_bivariate_nativity_free <- '
            # Define factors
            cm01nebeh_lat_biv =~ 1*nebeh01_cmpar1 + lambda2*nebeh01_cmpar2 + lambda3*nebeh01_cmpar3 + lambda4*nebeh01_cmpar4
            cm03nebeh_lat_biv =~ 1*nebeh03_cmpar1 + lambda2*nebeh03_cmpar2 + lambda3*nebeh03_cmpar3 + lambda4*nebeh03_cmpar4
            cm05nebeh_lat_biv =~ 1*nebeh05_cmpar1 + lambda2*nebeh05_cmpar2 + lambda3*nebeh05_cmpar3 + lambda4*nebeh05_cmpar4
            cm07nebeh_lat_biv =~ 1*nebeh07_cmpar1 + lambda2*nebeh07_cmpar2 + lambda3*nebeh07_cmpar3 + lambda4*nebeh07_cmpar4
            
            # Intercepts
            nebeh01_cmpar1 ~ i1*1
            nebeh01_cmpar2 ~ 1
            nebeh01_cmpar3 ~ i3*1
            nebeh01_cmpar4 ~ i4*1
            
            nebeh03_cmpar1 ~ i1*1
            nebeh03_cmpar2 ~ 1
            nebeh03_cmpar3 ~ i3*1
            nebeh03_cmpar4 ~ i4*1
            
            nebeh05_cmpar1 ~ i1*1
            nebeh05_cmpar2 ~ 1
            nebeh05_cmpar3 ~ i3*1
            nebeh05_cmpar4 ~ i4*1
            
            nebeh07_cmpar1 ~ i1*1
            nebeh07_cmpar2 ~ 1
            nebeh07_cmpar3 ~ i3*1
            nebeh07_cmpar4 ~ i4*1
            
            # Unique variances and covariances
            nebeh01_cmpar1 ~~ nebeh01_cmpar1
            nebeh01_cmpar2 ~~ nebeh01_cmpar2
            nebeh01_cmpar3 ~~ nebeh01_cmpar3
            nebeh01_cmpar4 ~~ nebeh01_cmpar4
            
            nebeh03_cmpar1 ~~ nebeh03_cmpar1
            nebeh03_cmpar2 ~~ nebeh03_cmpar2
            nebeh03_cmpar3 ~~ nebeh03_cmpar3
            nebeh03_cmpar4 ~~ nebeh03_cmpar4
            
            nebeh05_cmpar1 ~~ nebeh05_cmpar1
            nebeh05_cmpar2 ~~ nebeh05_cmpar2
            nebeh05_cmpar3 ~~ nebeh05_cmpar3
            nebeh05_cmpar4 ~~ nebeh05_cmpar4
            
            nebeh07_cmpar1 ~~ nebeh07_cmpar1
            nebeh07_cmpar2 ~~ nebeh07_cmpar2
            nebeh07_cmpar3 ~~ nebeh07_cmpar3
            nebeh07_cmpar4 ~~ nebeh07_cmpar4
            
            nebeh01_cmpar1 ~~ nebeh03_cmpar1
            nebeh01_cmpar2 ~~ nebeh03_cmpar2
            nebeh01_cmpar3 ~~ nebeh03_cmpar3
            nebeh01_cmpar4 ~~ nebeh03_cmpar4
            
            nebeh01_cmpar1 ~~ nebeh05_cmpar1
            nebeh01_cmpar2 ~~ nebeh05_cmpar2
            nebeh01_cmpar3 ~~ nebeh05_cmpar3
            nebeh01_cmpar4 ~~ nebeh05_cmpar4
            
            nebeh01_cmpar1 ~~ nebeh07_cmpar1
            nebeh01_cmpar2 ~~ nebeh07_cmpar2
            nebeh01_cmpar3 ~~ nebeh07_cmpar3
            nebeh01_cmpar4 ~~ nebeh07_cmpar4
            
            nebeh03_cmpar1 ~~ nebeh05_cmpar1
            nebeh03_cmpar2 ~~ nebeh05_cmpar2
            nebeh03_cmpar3 ~~ nebeh05_cmpar3
            nebeh03_cmpar4 ~~ nebeh05_cmpar4
            
            nebeh03_cmpar1 ~~ nebeh07_cmpar1
            nebeh03_cmpar2 ~~ nebeh07_cmpar2
            nebeh03_cmpar3 ~~ nebeh07_cmpar3
            nebeh03_cmpar4 ~~ nebeh07_cmpar4
            
            nebeh05_cmpar1 ~~ nebeh07_cmpar1
            nebeh05_cmpar2 ~~ nebeh07_cmpar2
            nebeh05_cmpar3 ~~ nebeh07_cmpar3
            nebeh05_cmpar4 ~~ nebeh07_cmpar4
            
            # Latent variable means
            cm01nebeh_lat_biv ~ 0*1
            cm03nebeh_lat_biv ~ 0*1
            cm05nebeh_lat_biv ~ 0*1
            cm07nebeh_lat_biv ~ 0*1
            
            # Latent variable variances and covariances
            cm01nebeh_lat_biv ~~ cm01nebeh_lat_biv
            cm03nebeh_lat_biv ~~ cm03nebeh_lat_biv
            cm05nebeh_lat_biv ~~ cm05nebeh_lat_biv
            cm07nebeh_lat_biv ~~ cm07nebeh_lat_biv
            
            # Level factor loadings
            nebeh_level_biv =~ 1*cm01nebeh_lat_biv + 1*cm03nebeh_lat_biv + 1*cm05nebeh_lat_biv + 1*cm07nebeh_lat_biv
            
            # Slope factor loadings
            nebeh_slope_biv =~ 0*cm01nebeh_lat_biv + 2*cm03nebeh_lat_biv + 4*cm05nebeh_lat_biv + 6*cm07nebeh_lat_biv
            
            # Means
            nebeh_level_biv ~ 0*1
            nebeh_slope_biv ~ 1
            
            # Variances
            nebeh_level_biv ~~ nebeh_level_biv
            nebeh_level_biv ~~ nebeh_slope_biv
            nebeh_slope_biv ~~ nebeh_slope_biv
            
            ## Define factors
            resources01_lat =~ 1*neighborhood_quality_w1 + lambdaB*criminal_events_w1 + lambdaC*parents_actions_w1 + lambdaD*interviewer_ratings_w1
            resources03_lat =~ 1*neighborhood_quality_w3 + lambdaB*criminal_events_w3 + lambdaC*parents_actions_w3 + lambdaD*interviewer_ratings_w3
            resources05_lat =~ 1*neighborhood_quality_w5 + lambdaB*criminal_events_w5 + lambdaC*parents_actions_w5 + lambdaD*interviewer_ratings_w5
            resources07_lat =~ 1*neighborhood_quality_w7 + lambdaB*criminal_events_w7 + lambdaD*interviewer_ratings_w7
                                  
            # Intercepts
            neighborhood_quality_w1 ~ 1
            criminal_events_w1 ~ j2*1
            parents_actions_w1 ~ 1
            interviewer_ratings_w1 ~ j4*1
            
            neighborhood_quality_w3 ~ 1
            criminal_events_w3 ~ j2*1
            parents_actions_w3 ~ 1
            interviewer_ratings_w3 ~ j4*1
                                  
            neighborhood_quality_w5 ~ 1
            criminal_events_w5 ~ j2*1
            parents_actions_w5 ~ 1
            interviewer_ratings_w5 ~ j4*1
                                  
            neighborhood_quality_w7 ~ 1
            criminal_events_w7 ~ j2*1
            interviewer_ratings_w7 ~ j4*1
                                  
            # Unique variances and covariances
            neighborhood_quality_w1 ~~ neighborhood_quality_w1
            criminal_events_w1 ~~ criminal_events_w1
            parents_actions_w1 ~~ parents_actions_w1
            interviewer_ratings_w1 ~~ interviewer_ratings_w1
                                  
            neighborhood_quality_w3 ~~ neighborhood_quality_w3
            criminal_events_w3 ~~ criminal_events_w3
            parents_actions_w3 ~~ parents_actions_w3
            interviewer_ratings_w3 ~~ interviewer_ratings_w3
                                  
            neighborhood_quality_w5 ~~ neighborhood_quality_w5
            criminal_events_w5 ~~ criminal_events_w5
            parents_actions_w5 ~~ parents_actions_w5
            interviewer_ratings_w5 ~~ interviewer_ratings_w5
                                  
            neighborhood_quality_w7 ~~ neighborhood_quality_w7
            criminal_events_w7 ~~ criminal_events_w7
            interviewer_ratings_w7 ~~ interviewer_ratings_w7
                                  
            neighborhood_quality_w1 ~~ neighborhood_quality_w3
            criminal_events_w1 ~~ criminal_events_w3
            parents_actions_w1 ~~ parents_actions_w3
            interviewer_ratings_w1 ~~ interviewer_ratings_w3
                      
            neighborhood_quality_w1 ~~ neighborhood_quality_w5
            criminal_events_w1 ~~ criminal_events_w5
            parents_actions_w1 ~~ parents_actions_w5
            interviewer_ratings_w1 ~~ interviewer_ratings_w5
                                  
            neighborhood_quality_w1 ~~ neighborhood_quality_w7
            criminal_events_w1 ~~ criminal_events_w7
            interviewer_ratings_w1 ~~ interviewer_ratings_w7
            
            neighborhood_quality_w3 ~~ neighborhood_quality_w5
            criminal_events_w3 ~~ criminal_events_w5
            parents_actions_w3 ~~ parents_actions_w5
            interviewer_ratings_w3 ~~ interviewer_ratings_w5
            
            neighborhood_quality_w3 ~~ neighborhood_quality_w7
            criminal_events_w3 ~~ criminal_events_w7
            interviewer_ratings_w3 ~~ interviewer_ratings_w7
            
            neighborhood_quality_w5 ~~ neighborhood_quality_w7
            criminal_events_w5 ~~ criminal_events_w7
            interviewer_ratings_w5 ~~ interviewer_ratings_w7
                                  
            # Latent variable means
            resources01_lat ~ 0*1
            resources03_lat ~ 0*1
            resources05_lat ~ 0*1
            resources07_lat ~ 0*1
                                  
            # Latent variable variances
            resources01_lat ~~ resources01_lat
            resources03_lat ~~ resources03_lat
            resources05_lat ~~ resources05_lat
            resources07_lat ~~ 0*resources07_lat
                                  
            # Level factor loadings
            resources_level =~ 1*resources01_lat + 1*resources03_lat + 1*resources05_lat + 1*resources07_lat
            
            # Slope factor loadings
            resources_slope =~ 0*resources01_lat + 2*resources03_lat + 4*resources05_lat + 6*resources07_lat
            
            # Means
            resources_level ~ 0*1
            resources_slope ~ 1
                                  
            # Variances
            resources_level ~~ resources_level
            resources_level ~~ resources_slope
            resources_slope ~~ resources_slope
            
            # Bivariate
            resources_level ~~ nebeh_level_biv
            resources_slope ~~ nebeh_slope_biv
            resources_level ~~ nebeh_slope_biv
            nebeh_level_biv ~~ resources_slope'

fit_ne_institutionalresources_bivariate_nativity_free <- sem(ne_institutionalresources_bivariate_nativity_free, data=dat, group = "c00nativity", missing = "ml")
summary(fit_ne_institutionalresources_bivariate_nativity_free, fit.measures=T, standardized = TRUE)

ne_institutionalresources_bivariate_nativity_constrained <- '
            # Define factors
            cm01nebeh_lat_biv =~ 1*nebeh01_cmpar1 + lambda2*nebeh01_cmpar2 + lambda3*nebeh01_cmpar3 + lambda4*nebeh01_cmpar4
            cm03nebeh_lat_biv =~ 1*nebeh03_cmpar1 + lambda2*nebeh03_cmpar2 + lambda3*nebeh03_cmpar3 + lambda4*nebeh03_cmpar4
            cm05nebeh_lat_biv =~ 1*nebeh05_cmpar1 + lambda2*nebeh05_cmpar2 + lambda3*nebeh05_cmpar3 + lambda4*nebeh05_cmpar4
            cm07nebeh_lat_biv =~ 1*nebeh07_cmpar1 + lambda2*nebeh07_cmpar2 + lambda3*nebeh07_cmpar3 + lambda4*nebeh07_cmpar4
            
            # Intercepts
            nebeh01_cmpar1 ~ i1*1
            nebeh01_cmpar2 ~ 1
            nebeh01_cmpar3 ~ i3*1
            nebeh01_cmpar4 ~ i4*1
            
            nebeh03_cmpar1 ~ i1*1
            nebeh03_cmpar2 ~ 1
            nebeh03_cmpar3 ~ i3*1
            nebeh03_cmpar4 ~ i4*1
            
            nebeh05_cmpar1 ~ i1*1
            nebeh05_cmpar2 ~ 1
            nebeh05_cmpar3 ~ i3*1
            nebeh05_cmpar4 ~ i4*1
            
            nebeh07_cmpar1 ~ i1*1
            nebeh07_cmpar2 ~ 1
            nebeh07_cmpar3 ~ i3*1
            nebeh07_cmpar4 ~ i4*1
            
            # Unique variances and covariances
            nebeh01_cmpar1 ~~ nebeh01_cmpar1
            nebeh01_cmpar2 ~~ nebeh01_cmpar2
            nebeh01_cmpar3 ~~ nebeh01_cmpar3
            nebeh01_cmpar4 ~~ nebeh01_cmpar4
            
            nebeh03_cmpar1 ~~ nebeh03_cmpar1
            nebeh03_cmpar2 ~~ nebeh03_cmpar2
            nebeh03_cmpar3 ~~ nebeh03_cmpar3
            nebeh03_cmpar4 ~~ nebeh03_cmpar4
            
            nebeh05_cmpar1 ~~ nebeh05_cmpar1
            nebeh05_cmpar2 ~~ nebeh05_cmpar2
            nebeh05_cmpar3 ~~ nebeh05_cmpar3
            nebeh05_cmpar4 ~~ nebeh05_cmpar4
            
            nebeh07_cmpar1 ~~ nebeh07_cmpar1
            nebeh07_cmpar2 ~~ nebeh07_cmpar2
            nebeh07_cmpar3 ~~ nebeh07_cmpar3
            nebeh07_cmpar4 ~~ nebeh07_cmpar4
            
            nebeh01_cmpar1 ~~ nebeh03_cmpar1
            nebeh01_cmpar2 ~~ nebeh03_cmpar2
            nebeh01_cmpar3 ~~ nebeh03_cmpar3
            nebeh01_cmpar4 ~~ nebeh03_cmpar4
            
            nebeh01_cmpar1 ~~ nebeh05_cmpar1
            nebeh01_cmpar2 ~~ nebeh05_cmpar2
            nebeh01_cmpar3 ~~ nebeh05_cmpar3
            nebeh01_cmpar4 ~~ nebeh05_cmpar4
            
            nebeh01_cmpar1 ~~ nebeh07_cmpar1
            nebeh01_cmpar2 ~~ nebeh07_cmpar2
            nebeh01_cmpar3 ~~ nebeh07_cmpar3
            nebeh01_cmpar4 ~~ nebeh07_cmpar4
            
            nebeh03_cmpar1 ~~ nebeh05_cmpar1
            nebeh03_cmpar2 ~~ nebeh05_cmpar2
            nebeh03_cmpar3 ~~ nebeh05_cmpar3
            nebeh03_cmpar4 ~~ nebeh05_cmpar4
            
            nebeh03_cmpar1 ~~ nebeh07_cmpar1
            nebeh03_cmpar2 ~~ nebeh07_cmpar2
            nebeh03_cmpar3 ~~ nebeh07_cmpar3
            nebeh03_cmpar4 ~~ nebeh07_cmpar4
            
            nebeh05_cmpar1 ~~ nebeh07_cmpar1
            nebeh05_cmpar2 ~~ nebeh07_cmpar2
            nebeh05_cmpar3 ~~ nebeh07_cmpar3
            nebeh05_cmpar4 ~~ nebeh07_cmpar4
            
            # Latent variable means
            cm01nebeh_lat_biv ~ 0*1
            cm03nebeh_lat_biv ~ 0*1
            cm05nebeh_lat_biv ~ 0*1
            cm07nebeh_lat_biv ~ 0*1
            
            # Latent variable variances and covariances
            cm01nebeh_lat_biv ~~ cm01nebeh_lat_biv
            cm03nebeh_lat_biv ~~ cm03nebeh_lat_biv
            cm05nebeh_lat_biv ~~ cm05nebeh_lat_biv
            cm07nebeh_lat_biv ~~ cm07nebeh_lat_biv
            
            # Level factor loadings
            nebeh_level_biv =~ 1*cm01nebeh_lat_biv + 1*cm03nebeh_lat_biv + 1*cm05nebeh_lat_biv + 1*cm07nebeh_lat_biv
            
            # Slope factor loadings
            nebeh_slope_biv =~ 0*cm01nebeh_lat_biv + 2*cm03nebeh_lat_biv + 4*cm05nebeh_lat_biv + 6*cm07nebeh_lat_biv
            
            # Means
            nebeh_level_biv ~ 0*1
            nebeh_slope_biv ~ 1
            
            # Variances
            nebeh_level_biv ~~ nebeh_level_biv
            nebeh_level_biv ~~ nebeh_slope_biv
            nebeh_slope_biv ~~ nebeh_slope_biv
            
            ## Define factors
            resources01_lat =~ 1*neighborhood_quality_w1 + lambdaB*criminal_events_w1 + lambdaC*parents_actions_w1 + lambdaD*interviewer_ratings_w1
            resources03_lat =~ 1*neighborhood_quality_w3 + lambdaB*criminal_events_w3 + lambdaC*parents_actions_w3 + lambdaD*interviewer_ratings_w3
            resources05_lat =~ 1*neighborhood_quality_w5 + lambdaB*criminal_events_w5 + lambdaC*parents_actions_w5 + lambdaD*interviewer_ratings_w5
            resources07_lat =~ 1*neighborhood_quality_w7 + lambdaB*criminal_events_w7 + lambdaD*interviewer_ratings_w7
                                  
            # Intercepts
            neighborhood_quality_w1 ~ 1
            criminal_events_w1 ~ j2*1
            parents_actions_w1 ~ 1
            interviewer_ratings_w1 ~ j4*1
            
            neighborhood_quality_w3 ~ 1
            criminal_events_w3 ~ j2*1
            parents_actions_w3 ~ 1
            interviewer_ratings_w3 ~ j4*1
                                  
            neighborhood_quality_w5 ~ 1
            criminal_events_w5 ~ j2*1
            parents_actions_w5 ~ 1
            interviewer_ratings_w5 ~ j4*1
                                  
            neighborhood_quality_w7 ~ 1
            criminal_events_w7 ~ j2*1
            interviewer_ratings_w7 ~ j4*1
                                  
            # Unique variances and covariances
            neighborhood_quality_w1 ~~ neighborhood_quality_w1
            criminal_events_w1 ~~ criminal_events_w1
            parents_actions_w1 ~~ parents_actions_w1
            interviewer_ratings_w1 ~~ interviewer_ratings_w1
                                  
            neighborhood_quality_w3 ~~ neighborhood_quality_w3
            criminal_events_w3 ~~ criminal_events_w3
            parents_actions_w3 ~~ parents_actions_w3
            interviewer_ratings_w3 ~~ interviewer_ratings_w3
                                  
            neighborhood_quality_w5 ~~ neighborhood_quality_w5
            criminal_events_w5 ~~ criminal_events_w5
            parents_actions_w5 ~~ parents_actions_w5
            interviewer_ratings_w5 ~~ interviewer_ratings_w5
                                  
            neighborhood_quality_w7 ~~ neighborhood_quality_w7
            criminal_events_w7 ~~ criminal_events_w7
            interviewer_ratings_w7 ~~ interviewer_ratings_w7
                                  
            neighborhood_quality_w1 ~~ neighborhood_quality_w3
            criminal_events_w1 ~~ criminal_events_w3
            parents_actions_w1 ~~ parents_actions_w3
            interviewer_ratings_w1 ~~ interviewer_ratings_w3
                      
            neighborhood_quality_w1 ~~ neighborhood_quality_w5
            criminal_events_w1 ~~ criminal_events_w5
            parents_actions_w1 ~~ parents_actions_w5
            interviewer_ratings_w1 ~~ interviewer_ratings_w5
                                  
            neighborhood_quality_w1 ~~ neighborhood_quality_w7
            criminal_events_w1 ~~ criminal_events_w7
            interviewer_ratings_w1 ~~ interviewer_ratings_w7
            
            neighborhood_quality_w3 ~~ neighborhood_quality_w5
            criminal_events_w3 ~~ criminal_events_w5
            parents_actions_w3 ~~ parents_actions_w5
            interviewer_ratings_w3 ~~ interviewer_ratings_w5
            
            neighborhood_quality_w3 ~~ neighborhood_quality_w7
            criminal_events_w3 ~~ criminal_events_w7
            interviewer_ratings_w3 ~~ interviewer_ratings_w7
            
            neighborhood_quality_w5 ~~ neighborhood_quality_w7
            criminal_events_w5 ~~ criminal_events_w7
            interviewer_ratings_w5 ~~ interviewer_ratings_w7
                                  
            # Latent variable means
            resources01_lat ~ 0*1
            resources03_lat ~ 0*1
            resources05_lat ~ 0*1
            resources07_lat ~ 0*1
                                  
            # Latent variable variances
            resources01_lat ~~ resources01_lat
            resources03_lat ~~ resources03_lat
            resources05_lat ~~ resources05_lat
            resources07_lat ~~ 0*resources07_lat
                                  
            # Level factor loadings
            resources_level =~ 1*resources01_lat + 1*resources03_lat + 1*resources05_lat + 1*resources07_lat
            
            # Slope factor loadings
            resources_slope =~ 0*resources01_lat + 2*resources03_lat + 4*resources05_lat + 6*resources07_lat
            
            # Means
            resources_level ~ 0*1
            resources_slope ~ 1
                                  
            # Variances
            resources_level ~~ resources_level
            resources_level ~~ resources_slope
            resources_slope ~~ resources_slope
            
            # Bivariate
            resources_level ~~ c(LL, LL)*nebeh_level_biv
            resources_slope ~~ c(SS, SS)*nebeh_slope_biv
            resources_level ~~ c(LS, LS)*nebeh_slope_biv
            nebeh_level_biv ~~ c(SL, SL)*resources_slope'

fit_ne_institutionalresources_bivariate_nativity_constrained <- sem(ne_institutionalresources_bivariate_nativity_constrained, data=dat, group = "c00nativity", missing = "ml")
summary(fit_ne_institutionalresources_bivariate_nativity_constrained, fit.measures=T, standardized = TRUE)

# Negative Emotionality and Social Cohesion

ne_socialcohesion_bivariate_nativity_free <- '
            # Define factors
            cm01nebeh_lat_biv =~ 1*nebeh01_cmpar1 + lambda2*nebeh01_cmpar2 + lambda3*nebeh01_cmpar3 + lambda4*nebeh01_cmpar4
            cm03nebeh_lat_biv =~ 1*nebeh03_cmpar1 + lambda2*nebeh03_cmpar2 + lambda3*nebeh03_cmpar3 + lambda4*nebeh03_cmpar4
            cm05nebeh_lat_biv =~ 1*nebeh05_cmpar1 + lambda2*nebeh05_cmpar2 + lambda3*nebeh05_cmpar3 + lambda4*nebeh05_cmpar4
            cm07nebeh_lat_biv =~ 1*nebeh07_cmpar1 + lambda2*nebeh07_cmpar2 + lambda3*nebeh07_cmpar3 + lambda4*nebeh07_cmpar4
            
            # Intercepts
            nebeh01_cmpar1 ~ i1*1
            nebeh01_cmpar2 ~ 1
            nebeh01_cmpar3 ~ i3*1
            nebeh01_cmpar4 ~ i4*1
            
            nebeh03_cmpar1 ~ i1*1
            nebeh03_cmpar2 ~ 1
            nebeh03_cmpar3 ~ i3*1
            nebeh03_cmpar4 ~ i4*1
            
            nebeh05_cmpar1 ~ i1*1
            nebeh05_cmpar2 ~ 1
            nebeh05_cmpar3 ~ i3*1
            nebeh05_cmpar4 ~ i4*1
            
            nebeh07_cmpar1 ~ i1*1
            nebeh07_cmpar2 ~ 1
            nebeh07_cmpar3 ~ i3*1
            nebeh07_cmpar4 ~ i4*1
            
            # Unique variances and covariances
            nebeh01_cmpar1 ~~ nebeh01_cmpar1
            nebeh01_cmpar2 ~~ nebeh01_cmpar2
            nebeh01_cmpar3 ~~ nebeh01_cmpar3
            nebeh01_cmpar4 ~~ nebeh01_cmpar4
            
            nebeh03_cmpar1 ~~ nebeh03_cmpar1
            nebeh03_cmpar2 ~~ nebeh03_cmpar2
            nebeh03_cmpar3 ~~ nebeh03_cmpar3
            nebeh03_cmpar4 ~~ nebeh03_cmpar4
            
            nebeh05_cmpar1 ~~ nebeh05_cmpar1
            nebeh05_cmpar2 ~~ nebeh05_cmpar2
            nebeh05_cmpar3 ~~ nebeh05_cmpar3
            nebeh05_cmpar4 ~~ nebeh05_cmpar4
            
            nebeh07_cmpar1 ~~ nebeh07_cmpar1
            nebeh07_cmpar2 ~~ nebeh07_cmpar2
            nebeh07_cmpar3 ~~ nebeh07_cmpar3
            nebeh07_cmpar4 ~~ nebeh07_cmpar4
            
            nebeh01_cmpar1 ~~ nebeh03_cmpar1
            nebeh01_cmpar2 ~~ nebeh03_cmpar2
            nebeh01_cmpar3 ~~ nebeh03_cmpar3
            nebeh01_cmpar4 ~~ nebeh03_cmpar4
            
            nebeh01_cmpar1 ~~ nebeh05_cmpar1
            nebeh01_cmpar2 ~~ nebeh05_cmpar2
            nebeh01_cmpar3 ~~ nebeh05_cmpar3
            nebeh01_cmpar4 ~~ nebeh05_cmpar4
            
            nebeh01_cmpar1 ~~ nebeh07_cmpar1
            nebeh01_cmpar2 ~~ nebeh07_cmpar2
            nebeh01_cmpar3 ~~ nebeh07_cmpar3
            nebeh01_cmpar4 ~~ nebeh07_cmpar4
            
            nebeh03_cmpar1 ~~ nebeh05_cmpar1
            nebeh03_cmpar2 ~~ nebeh05_cmpar2
            nebeh03_cmpar3 ~~ nebeh05_cmpar3
            nebeh03_cmpar4 ~~ nebeh05_cmpar4
            
            nebeh03_cmpar1 ~~ nebeh07_cmpar1
            nebeh03_cmpar2 ~~ nebeh07_cmpar2
            nebeh03_cmpar3 ~~ nebeh07_cmpar3
            nebeh03_cmpar4 ~~ nebeh07_cmpar4
            
            nebeh05_cmpar1 ~~ nebeh07_cmpar1
            nebeh05_cmpar2 ~~ nebeh07_cmpar2
            nebeh05_cmpar3 ~~ nebeh07_cmpar3
            nebeh05_cmpar4 ~~ nebeh07_cmpar4
            
            # Latent variable means
            cm01nebeh_lat_biv ~ 0*1
            cm03nebeh_lat_biv ~ 0*1
            cm05nebeh_lat_biv ~ 0*1
            cm07nebeh_lat_biv ~ 0*1
            
            # Latent variable variances and covariances
            cm01nebeh_lat_biv ~~ cm01nebeh_lat_biv
            cm03nebeh_lat_biv ~~ cm03nebeh_lat_biv
            cm05nebeh_lat_biv ~~ cm05nebeh_lat_biv
            cm07nebeh_lat_biv ~~ cm07nebeh_lat_biv
            
            # Level factor loadings
            nebeh_level_biv =~ 1*cm01nebeh_lat_biv + 1*cm03nebeh_lat_biv + 1*cm05nebeh_lat_biv + 1*cm07nebeh_lat_biv
            
            # Slope factor loadings
            nebeh_slope_biv =~ 0*cm01nebeh_lat_biv + 2*cm03nebeh_lat_biv + 4*cm05nebeh_lat_biv + 6*cm07nebeh_lat_biv
            
            # Means
            nebeh_level_biv ~ 0*1
            nebeh_slope_biv ~ 1
            
            # Variances
            nebeh_level_biv ~~ nebeh_level_biv
            nebeh_level_biv ~~ nebeh_slope_biv
            nebeh_slope_biv ~~ nebeh_slope_biv

            ## Define factors
            social01_lat =~ 1*collective_efficacy_w1 + lambdaB*neighborhood_cohesion_w1 + lambdaC*reciprocated_exchange_w1 + lambdaD*proximity_family_w1 + lambdaE*good_neighbors_w1
            social03_lat =~ 1*collective_efficacy_w3 + lambdaB*neighborhood_cohesion_w3 + lambdaC*reciprocated_exchange_w3 + lambdaD*proximity_family_w3 + lambdaE*good_neighbors_w3
            social05_lat =~ 1*collective_efficacy_w5 + lambdaB*neighborhood_cohesion_w5 + lambdaC*reciprocated_exchange_w5 + lambdaD*proximity_family_w5 + lambdaE*good_neighbors_w5
            social07_lat =~ 1*collective_efficacy_w7 + lambdaE*good_neighbors_w7
            
            # Intercepts
            collective_efficacy_w1 ~ j1*1
            neighborhood_cohesion_w1 ~ j2*1
            reciprocated_exchange_w1 ~ j3*1
            proximity_family_w1 ~ j4*1
            good_neighbors_w1 ~ 1
            
            collective_efficacy_w3 ~ j1*1
            neighborhood_cohesion_w3 ~ j2*1
            reciprocated_exchange_w3 ~ j3*1
            proximity_family_w3 ~ j4*1
            good_neighbors_w3 ~ 1
            
            collective_efficacy_w5 ~ j1*1
            neighborhood_cohesion_w5 ~ j2*1
            reciprocated_exchange_w5 ~ j3*1
            proximity_family_w5 ~ j4*1
            good_neighbors_w5 ~ 1
            
            collective_efficacy_w7 ~ j1*1
            good_neighbors_w7 ~ 1
            
            # Unique variances and covariances
            collective_efficacy_w1 ~~ collective_efficacy_w1
            neighborhood_cohesion_w1 ~~ neighborhood_cohesion_w1
            reciprocated_exchange_w1 ~~ reciprocated_exchange_w1
            proximity_family_w1 ~~ proximity_family_w1
            good_neighbors_w1 ~~ good_neighbors_w1
            
            collective_efficacy_w3 ~~ collective_efficacy_w3
            neighborhood_cohesion_w3 ~~ neighborhood_cohesion_w3
            reciprocated_exchange_w3 ~~ reciprocated_exchange_w3
            proximity_family_w3 ~~ proximity_family_w3
            good_neighbors_w3 ~~ good_neighbors_w3
            
            collective_efficacy_w5 ~~ collective_efficacy_w5
            neighborhood_cohesion_w5 ~~ neighborhood_cohesion_w5
            reciprocated_exchange_w5 ~~ reciprocated_exchange_w5
            proximity_family_w5 ~~ proximity_family_w5
            good_neighbors_w5 ~~ good_neighbors_w5
            
            collective_efficacy_w7 ~~ collective_efficacy_w7
            good_neighbors_w7 ~~ good_neighbors_w7
            
            collective_efficacy_w1 ~~ collective_efficacy_w3
            neighborhood_cohesion_w1 ~~ neighborhood_cohesion_w3
            reciprocated_exchange_w1 ~~ reciprocated_exchange_w3
            proximity_family_w1 ~~ proximity_family_w3
            good_neighbors_w1 ~~ good_neighbors_w3
            
            collective_efficacy_w1 ~~ collective_efficacy_w5
            neighborhood_cohesion_w1 ~~ neighborhood_cohesion_w5
            reciprocated_exchange_w1 ~~ reciprocated_exchange_w5
            proximity_family_w1 ~~ proximity_family_w5
            good_neighbors_w1 ~~ good_neighbors_w5
            
            collective_efficacy_w1 ~~ collective_efficacy_w7
            good_neighbors_w1 ~~ good_neighbors_w7
            
            collective_efficacy_w3 ~~ collective_efficacy_w5
            neighborhood_cohesion_w3 ~~ neighborhood_cohesion_w5
            reciprocated_exchange_w3 ~~ reciprocated_exchange_w5
            proximity_family_w3 ~~ proximity_family_w5
            good_neighbors_w3 ~~ good_neighbors_w5
            
            collective_efficacy_w3 ~~ collective_efficacy_w7
            good_neighbors_w3 ~~ good_neighbors_w7
            
            collective_efficacy_w5 ~~ collective_efficacy_w7
            good_neighbors_w5 ~~ good_neighbors_w7
            
            # Latent variable means
            social01_lat ~ 0*1
            social03_lat ~ 0*1
            social05_lat ~ 0*1
            social07_lat ~ 0*1
            
            # Latent variable variances and covariances
            social01_lat ~~ social01_lat
            social03_lat ~~ social03_lat
            social05_lat ~~ social05_lat
            social07_lat ~~ 0*social07_lat
            
            # Level factor loadings
            social_level =~ 1*social01_lat + 1*social03_lat + 1*social05_lat + 1*social07_lat
            
            # Slope factor loadings
            social_slope =~ 0*social01_lat + 2*social03_lat + 4*social05_lat + 6*social07_lat
            
            # Means
            social_level ~ 0*1
            social_slope ~ 1
            
            # Variances
            social_level ~~ social_level
            social_level ~~ social_slope
            social_slope ~~ social_slope
            
            # Bivariate
            social_level ~~ nebeh_level_biv
            social_slope ~~ nebeh_slope_biv
            social_level ~~ nebeh_slope_biv
            nebeh_level_biv ~~ social_slope'

fit_ne_socialcohesion_bivariate_nativity_free <- sem(ne_socialcohesion_bivariate_nativity_free, data=dat, group = "c00nativity", missing = "ml")
summary(fit_ne_socialcohesion_bivariate_nativity_free, fit.measures=T, standardized = TRUE)

ne_socialcohesion_bivariate_nativity_constrained <- '
            # Define factors
            cm01nebeh_lat_biv =~ 1*nebeh01_cmpar1 + lambda2*nebeh01_cmpar2 + lambda3*nebeh01_cmpar3 + lambda4*nebeh01_cmpar4
            cm03nebeh_lat_biv =~ 1*nebeh03_cmpar1 + lambda2*nebeh03_cmpar2 + lambda3*nebeh03_cmpar3 + lambda4*nebeh03_cmpar4
            cm05nebeh_lat_biv =~ 1*nebeh05_cmpar1 + lambda2*nebeh05_cmpar2 + lambda3*nebeh05_cmpar3 + lambda4*nebeh05_cmpar4
            cm07nebeh_lat_biv =~ 1*nebeh07_cmpar1 + lambda2*nebeh07_cmpar2 + lambda3*nebeh07_cmpar3 + lambda4*nebeh07_cmpar4
            
            # Intercepts
            nebeh01_cmpar1 ~ i1*1
            nebeh01_cmpar2 ~ 1
            nebeh01_cmpar3 ~ i3*1
            nebeh01_cmpar4 ~ i4*1
            
            nebeh03_cmpar1 ~ i1*1
            nebeh03_cmpar2 ~ 1
            nebeh03_cmpar3 ~ i3*1
            nebeh03_cmpar4 ~ i4*1
            
            nebeh05_cmpar1 ~ i1*1
            nebeh05_cmpar2 ~ 1
            nebeh05_cmpar3 ~ i3*1
            nebeh05_cmpar4 ~ i4*1
            
            nebeh07_cmpar1 ~ i1*1
            nebeh07_cmpar2 ~ 1
            nebeh07_cmpar3 ~ i3*1
            nebeh07_cmpar4 ~ i4*1
            
            # Unique variances and covariances
            nebeh01_cmpar1 ~~ nebeh01_cmpar1
            nebeh01_cmpar2 ~~ nebeh01_cmpar2
            nebeh01_cmpar3 ~~ nebeh01_cmpar3
            nebeh01_cmpar4 ~~ nebeh01_cmpar4
            
            nebeh03_cmpar1 ~~ nebeh03_cmpar1
            nebeh03_cmpar2 ~~ nebeh03_cmpar2
            nebeh03_cmpar3 ~~ nebeh03_cmpar3
            nebeh03_cmpar4 ~~ nebeh03_cmpar4
            
            nebeh05_cmpar1 ~~ nebeh05_cmpar1
            nebeh05_cmpar2 ~~ nebeh05_cmpar2
            nebeh05_cmpar3 ~~ nebeh05_cmpar3
            nebeh05_cmpar4 ~~ nebeh05_cmpar4
            
            nebeh07_cmpar1 ~~ nebeh07_cmpar1
            nebeh07_cmpar2 ~~ nebeh07_cmpar2
            nebeh07_cmpar3 ~~ nebeh07_cmpar3
            nebeh07_cmpar4 ~~ nebeh07_cmpar4
            
            nebeh01_cmpar1 ~~ nebeh03_cmpar1
            nebeh01_cmpar2 ~~ nebeh03_cmpar2
            nebeh01_cmpar3 ~~ nebeh03_cmpar3
            nebeh01_cmpar4 ~~ nebeh03_cmpar4
            
            nebeh01_cmpar1 ~~ nebeh05_cmpar1
            nebeh01_cmpar2 ~~ nebeh05_cmpar2
            nebeh01_cmpar3 ~~ nebeh05_cmpar3
            nebeh01_cmpar4 ~~ nebeh05_cmpar4
            
            nebeh01_cmpar1 ~~ nebeh07_cmpar1
            nebeh01_cmpar2 ~~ nebeh07_cmpar2
            nebeh01_cmpar3 ~~ nebeh07_cmpar3
            nebeh01_cmpar4 ~~ nebeh07_cmpar4
            
            nebeh03_cmpar1 ~~ nebeh05_cmpar1
            nebeh03_cmpar2 ~~ nebeh05_cmpar2
            nebeh03_cmpar3 ~~ nebeh05_cmpar3
            nebeh03_cmpar4 ~~ nebeh05_cmpar4
            
            nebeh03_cmpar1 ~~ nebeh07_cmpar1
            nebeh03_cmpar2 ~~ nebeh07_cmpar2
            nebeh03_cmpar3 ~~ nebeh07_cmpar3
            nebeh03_cmpar4 ~~ nebeh07_cmpar4
            
            nebeh05_cmpar1 ~~ nebeh07_cmpar1
            nebeh05_cmpar2 ~~ nebeh07_cmpar2
            nebeh05_cmpar3 ~~ nebeh07_cmpar3
            nebeh05_cmpar4 ~~ nebeh07_cmpar4
            
            # Latent variable means
            cm01nebeh_lat_biv ~ 0*1
            cm03nebeh_lat_biv ~ 0*1
            cm05nebeh_lat_biv ~ 0*1
            cm07nebeh_lat_biv ~ 0*1
            
            # Latent variable variances and covariances
            cm01nebeh_lat_biv ~~ cm01nebeh_lat_biv
            cm03nebeh_lat_biv ~~ cm03nebeh_lat_biv
            cm05nebeh_lat_biv ~~ cm05nebeh_lat_biv
            cm07nebeh_lat_biv ~~ cm07nebeh_lat_biv
            
            # Level factor loadings
            nebeh_level_biv =~ 1*cm01nebeh_lat_biv + 1*cm03nebeh_lat_biv + 1*cm05nebeh_lat_biv + 1*cm07nebeh_lat_biv
            
            # Slope factor loadings
            nebeh_slope_biv =~ 0*cm01nebeh_lat_biv + 2*cm03nebeh_lat_biv + 4*cm05nebeh_lat_biv + 6*cm07nebeh_lat_biv
            
            # Means
            nebeh_level_biv ~ 0*1
            nebeh_slope_biv ~ 1
            
            # Variances
            nebeh_level_biv ~~ nebeh_level_biv
            nebeh_level_biv ~~ nebeh_slope_biv
            nebeh_slope_biv ~~ nebeh_slope_biv

            ## Define factors
            social01_lat =~ 1*collective_efficacy_w1 + lambdaB*neighborhood_cohesion_w1 + lambdaC*reciprocated_exchange_w1 + lambdaD*proximity_family_w1 + lambdaE*good_neighbors_w1
            social03_lat =~ 1*collective_efficacy_w3 + lambdaB*neighborhood_cohesion_w3 + lambdaC*reciprocated_exchange_w3 + lambdaD*proximity_family_w3 + lambdaE*good_neighbors_w3
            social05_lat =~ 1*collective_efficacy_w5 + lambdaB*neighborhood_cohesion_w5 + lambdaC*reciprocated_exchange_w5 + lambdaD*proximity_family_w5 + lambdaE*good_neighbors_w5
            social07_lat =~ 1*collective_efficacy_w7 + lambdaE*good_neighbors_w7
            
            # Intercepts
            collective_efficacy_w1 ~ j1*1
            neighborhood_cohesion_w1 ~ j2*1
            reciprocated_exchange_w1 ~ j3*1
            proximity_family_w1 ~ j4*1
            good_neighbors_w1 ~ 1
            
            collective_efficacy_w3 ~ j1*1
            neighborhood_cohesion_w3 ~ j2*1
            reciprocated_exchange_w3 ~ j3*1
            proximity_family_w3 ~ j4*1
            good_neighbors_w3 ~ 1
            
            collective_efficacy_w5 ~ j1*1
            neighborhood_cohesion_w5 ~ j2*1
            reciprocated_exchange_w5 ~ j3*1
            proximity_family_w5 ~ j4*1
            good_neighbors_w5 ~ 1
            
            collective_efficacy_w7 ~ j1*1
            good_neighbors_w7 ~ 1
            
            # Unique variances and covariances
            collective_efficacy_w1 ~~ collective_efficacy_w1
            neighborhood_cohesion_w1 ~~ neighborhood_cohesion_w1
            reciprocated_exchange_w1 ~~ reciprocated_exchange_w1
            proximity_family_w1 ~~ proximity_family_w1
            good_neighbors_w1 ~~ good_neighbors_w1
            
            collective_efficacy_w3 ~~ collective_efficacy_w3
            neighborhood_cohesion_w3 ~~ neighborhood_cohesion_w3
            reciprocated_exchange_w3 ~~ reciprocated_exchange_w3
            proximity_family_w3 ~~ proximity_family_w3
            good_neighbors_w3 ~~ good_neighbors_w3
            
            collective_efficacy_w5 ~~ collective_efficacy_w5
            neighborhood_cohesion_w5 ~~ neighborhood_cohesion_w5
            reciprocated_exchange_w5 ~~ reciprocated_exchange_w5
            proximity_family_w5 ~~ proximity_family_w5
            good_neighbors_w5 ~~ good_neighbors_w5
            
            collective_efficacy_w7 ~~ collective_efficacy_w7
            good_neighbors_w7 ~~ good_neighbors_w7
            
            collective_efficacy_w1 ~~ collective_efficacy_w3
            neighborhood_cohesion_w1 ~~ neighborhood_cohesion_w3
            reciprocated_exchange_w1 ~~ reciprocated_exchange_w3
            proximity_family_w1 ~~ proximity_family_w3
            good_neighbors_w1 ~~ good_neighbors_w3
            
            collective_efficacy_w1 ~~ collective_efficacy_w5
            neighborhood_cohesion_w1 ~~ neighborhood_cohesion_w5
            reciprocated_exchange_w1 ~~ reciprocated_exchange_w5
            proximity_family_w1 ~~ proximity_family_w5
            good_neighbors_w1 ~~ good_neighbors_w5
            
            collective_efficacy_w1 ~~ collective_efficacy_w7
            good_neighbors_w1 ~~ good_neighbors_w7
            
            collective_efficacy_w3 ~~ collective_efficacy_w5
            neighborhood_cohesion_w3 ~~ neighborhood_cohesion_w5
            reciprocated_exchange_w3 ~~ reciprocated_exchange_w5
            proximity_family_w3 ~~ proximity_family_w5
            good_neighbors_w3 ~~ good_neighbors_w5
            
            collective_efficacy_w3 ~~ collective_efficacy_w7
            good_neighbors_w3 ~~ good_neighbors_w7
            
            collective_efficacy_w5 ~~ collective_efficacy_w7
            good_neighbors_w5 ~~ good_neighbors_w7
            
            # Latent variable means
            social01_lat ~ 0*1
            social03_lat ~ 0*1
            social05_lat ~ 0*1
            social07_lat ~ 0*1
            
            # Latent variable variances and covariances
            social01_lat ~~ social01_lat
            social03_lat ~~ social03_lat
            social05_lat ~~ social05_lat
            social07_lat ~~ 0*social07_lat
            
            # Level factor loadings
            social_level =~ 1*social01_lat + 1*social03_lat + 1*social05_lat + 1*social07_lat
            
            # Slope factor loadings
            social_slope =~ 0*social01_lat + 2*social03_lat + 4*social05_lat + 6*social07_lat
            
            # Means
            social_level ~ 0*1
            social_slope ~ 1
            
            # Variances
            social_level ~~ social_level
            social_level ~~ social_slope
            social_slope ~~ social_slope
            
            # Bivariate
            social_level ~~ c(LL, LL)*nebeh_level_biv
            social_slope ~~ c(SS, SS)*nebeh_slope_biv
            social_level ~~ c(LS, LS)*nebeh_slope_biv
            nebeh_level_biv ~~ c(SL, SL)*social_slope'

fit_ne_socialcohesion_bivariate_nativity_constrained <- sem(ne_socialcohesion_bivariate_nativity_constrained, data=dat, group = "c00nativity", missing = "ml")
summary(fit_ne_socialcohesion_bivariate_nativity_constrained, fit.measures=T, standardized = TRUE)

# Surgency and Institutional Resources

sur_institutionalresources_bivariate_nativity_free <- '
             # Define factors
             cm03sur_lat_biv =~ 1*sur03_cmpar1 + lambda2*sur03_cmpar2 + lambda3*sur03_cmpar3
             cm05sur_lat_biv =~ 1*sur05_cmpar1 + lambda2*sur05_cmpar2 + lambda3*sur05_cmpar3
             cm07sur_lat_biv =~ 1*sur07_cmpar1 + lambda2*sur07_cmpar2 + lambda3*sur07_cmpar3
             
             # Intercepts
             sur03_cmpar1 ~ i1*1
             sur03_cmpar2 ~ i2*1
             sur03_cmpar3 ~ 1

             sur05_cmpar1 ~ i1*1
             sur05_cmpar2 ~ i2*1
             sur05_cmpar3 ~ 1

             sur07_cmpar1 ~ i1*1
             sur07_cmpar2 ~ i2*1
             sur07_cmpar3 ~ 1

             # Unique variances and covariances
             sur03_cmpar1 ~~ sur03_cmpar1
             sur03_cmpar2 ~~ sur03_cmpar2
             sur03_cmpar3 ~~ sur03_cmpar3

             sur05_cmpar1 ~~ sur05_cmpar1
             sur05_cmpar2 ~~ sur05_cmpar2
             sur05_cmpar3 ~~ sur05_cmpar3

             sur07_cmpar1 ~~ sur07_cmpar1
             sur07_cmpar2 ~~ sur07_cmpar2
             sur07_cmpar3 ~~ sur07_cmpar3

             sur03_cmpar1 ~~ sur05_cmpar1
             sur03_cmpar2 ~~ sur05_cmpar2
             sur03_cmpar3 ~~ sur05_cmpar3

             sur03_cmpar1 ~~ sur07_cmpar1
             sur03_cmpar2 ~~ sur07_cmpar2
             sur03_cmpar3 ~~ sur07_cmpar3

             sur05_cmpar1 ~~ sur07_cmpar1
             sur05_cmpar2 ~~ sur07_cmpar2
             sur05_cmpar3 ~~ sur07_cmpar3

             # Latent variable means
             cm03sur_lat_biv ~ 0*1
             cm05sur_lat_biv ~ 0*1
             cm07sur_lat_biv ~ 0*1
             
             # Latent variable variances and covariances
             cm03sur_lat_biv ~~ cm03sur_lat_biv
             cm05sur_lat_biv ~~ cm05sur_lat_biv
             cm07sur_lat_biv ~~ cm07sur_lat_biv
             
             # Level factor loadings
             sur_level_biv =~ 1*cm03sur_lat_biv + 1*cm05sur_lat_biv + 1*cm07sur_lat_biv
             
             # Slope factor loadings
             sur_slope_biv =~ 0*cm03sur_lat_biv + 2*cm05sur_lat_biv + 4*cm07sur_lat_biv
             
             # Means
             sur_level_biv ~ 0*1
             sur_slope_biv ~ 1
             
             # Variances
             sur_level_biv ~~ sur_level_biv
             sur_level_biv ~~ sur_slope_biv
             sur_slope_biv ~~ sur_slope_biv

            ## Define factors
            resources03_lat =~ 1*neighborhood_quality_w3 + lambdaB*criminal_events_w3 + lambdaC*parents_actions_w3 + lambdaD*interviewer_ratings_w3
            resources05_lat =~ 1*neighborhood_quality_w5 + lambdaB*criminal_events_w5 + lambdaC*parents_actions_w5 + lambdaD*interviewer_ratings_w5
            resources07_lat =~ 1*neighborhood_quality_w7 + lambdaB*criminal_events_w7 + lambdaD*interviewer_ratings_w7
                                  
            # Intercepts
            neighborhood_quality_w3 ~ 1
            criminal_events_w3 ~ j2*1
            parents_actions_w3 ~ 1
            interviewer_ratings_w3 ~ j4*1
                                  
            neighborhood_quality_w5 ~ 1
            criminal_events_w5 ~ j2*1
            parents_actions_w5 ~ 1
            interviewer_ratings_w5 ~ j4*1
                                  
            neighborhood_quality_w7 ~ 1
            criminal_events_w7 ~ j2*1
            interviewer_ratings_w7 ~ j4*1
                                  
            # Unique variances and covariances
            neighborhood_quality_w3 ~~ neighborhood_quality_w3
            criminal_events_w3 ~~ criminal_events_w3
            parents_actions_w3 ~~ parents_actions_w3
            interviewer_ratings_w3 ~~ interviewer_ratings_w3
                                  
            neighborhood_quality_w5 ~~ neighborhood_quality_w5
            criminal_events_w5 ~~ criminal_events_w5
            parents_actions_w5 ~~ parents_actions_w5
            interviewer_ratings_w5 ~~ interviewer_ratings_w5
                                  
            neighborhood_quality_w7 ~~ neighborhood_quality_w7
            criminal_events_w7 ~~ criminal_events_w7
            interviewer_ratings_w7 ~~ interviewer_ratings_w7
                                  
            neighborhood_quality_w3 ~~ neighborhood_quality_w5
            criminal_events_w3 ~~ criminal_events_w5
            parents_actions_w3 ~~ parents_actions_w5
            interviewer_ratings_w3 ~~ interviewer_ratings_w5
            
            neighborhood_quality_w3 ~~ neighborhood_quality_w7
            criminal_events_w3 ~~ criminal_events_w7
            interviewer_ratings_w3 ~~ interviewer_ratings_w7
            
            neighborhood_quality_w5 ~~ neighborhood_quality_w7
            criminal_events_w5 ~~ criminal_events_w7
            interviewer_ratings_w5 ~~ interviewer_ratings_w7
                                  
            # Latent variable means
            resources03_lat ~ 0*1
            resources05_lat ~ 0*1
            resources07_lat ~ 0*1
                                  
            # Latent variable variances
            resources03_lat ~~ resources03_lat
            resources05_lat ~~ resources05_lat
            resources07_lat ~~ 0*resources07_lat
                                  
            # Level factor loadings
            resources_level =~ 1*resources03_lat + 1*resources05_lat + 1*resources07_lat
            
            # Slope factor loadings
            resources_slope =~ 0*resources03_lat + 2*resources05_lat + 4*resources07_lat
            
            # Means
            resources_level ~ 0*1
            resources_slope ~ 1
                                  
            # Variances
            resources_level ~~ resources_level
            resources_level ~~ resources_slope
            resources_slope ~~ resources_slope
            
            # Bivariate
            resources_level ~~ sur_level_biv
            resources_slope ~~ sur_slope_biv
            resources_level ~~ sur_slope_biv
            sur_level_biv ~~ resources_slope'

fit_sur_institutionalresources_bivariate_nativity_free <- sem(sur_institutionalresources_bivariate_nativity_free, data=dat, group = "c00nativity", missing = "ml")
summary(fit_sur_institutionalresources_bivariate_nativity_free, fit.measures=T, standardized = TRUE)

sur_institutionalresources_bivariate_nativity_constrained <- '
             # Define factors
             cm03sur_lat_biv =~ 1*sur03_cmpar1 + lambda2*sur03_cmpar2 + lambda3*sur03_cmpar3
             cm05sur_lat_biv =~ 1*sur05_cmpar1 + lambda2*sur05_cmpar2 + lambda3*sur05_cmpar3
             cm07sur_lat_biv =~ 1*sur07_cmpar1 + lambda2*sur07_cmpar2 + lambda3*sur07_cmpar3
             
             # Intercepts
             sur03_cmpar1 ~ i1*1
             sur03_cmpar2 ~ i2*1
             sur03_cmpar3 ~ 1

             sur05_cmpar1 ~ i1*1
             sur05_cmpar2 ~ i2*1
             sur05_cmpar3 ~ 1

             sur07_cmpar1 ~ i1*1
             sur07_cmpar2 ~ i2*1
             sur07_cmpar3 ~ 1

             # Unique variances and covariances
             sur03_cmpar1 ~~ sur03_cmpar1
             sur03_cmpar2 ~~ sur03_cmpar2
             sur03_cmpar3 ~~ sur03_cmpar3

             sur05_cmpar1 ~~ sur05_cmpar1
             sur05_cmpar2 ~~ sur05_cmpar2
             sur05_cmpar3 ~~ sur05_cmpar3

             sur07_cmpar1 ~~ sur07_cmpar1
             sur07_cmpar2 ~~ sur07_cmpar2
             sur07_cmpar3 ~~ sur07_cmpar3

             sur03_cmpar1 ~~ sur05_cmpar1
             sur03_cmpar2 ~~ sur05_cmpar2
             sur03_cmpar3 ~~ sur05_cmpar3

             sur03_cmpar1 ~~ sur07_cmpar1
             sur03_cmpar2 ~~ sur07_cmpar2
             sur03_cmpar3 ~~ sur07_cmpar3

             sur05_cmpar1 ~~ sur07_cmpar1
             sur05_cmpar2 ~~ sur07_cmpar2
             sur05_cmpar3 ~~ sur07_cmpar3

             # Latent variable means
             cm03sur_lat_biv ~ 0*1
             cm05sur_lat_biv ~ 0*1
             cm07sur_lat_biv ~ 0*1
             
             # Latent variable variances and covariances
             cm03sur_lat_biv ~~ cm03sur_lat_biv
             cm05sur_lat_biv ~~ cm05sur_lat_biv
             cm07sur_lat_biv ~~ cm07sur_lat_biv
             
             # Level factor loadings
             sur_level_biv =~ 1*cm03sur_lat_biv + 1*cm05sur_lat_biv + 1*cm07sur_lat_biv
             
             # Slope factor loadings
             sur_slope_biv =~ 0*cm03sur_lat_biv + 2*cm05sur_lat_biv + 4*cm07sur_lat_biv
             
             # Means
             sur_level_biv ~ 0*1
             sur_slope_biv ~ 1
             
             # Variances
             sur_level_biv ~~ sur_level_biv
             sur_level_biv ~~ sur_slope_biv
             sur_slope_biv ~~ sur_slope_biv

            ## Define factors
            resources03_lat =~ 1*neighborhood_quality_w3 + lambdaB*criminal_events_w3 + lambdaC*parents_actions_w3 + lambdaD*interviewer_ratings_w3
            resources05_lat =~ 1*neighborhood_quality_w5 + lambdaB*criminal_events_w5 + lambdaC*parents_actions_w5 + lambdaD*interviewer_ratings_w5
            resources07_lat =~ 1*neighborhood_quality_w7 + lambdaB*criminal_events_w7 + lambdaD*interviewer_ratings_w7
                                  
            # Intercepts
            neighborhood_quality_w3 ~ 1
            criminal_events_w3 ~ j2*1
            parents_actions_w3 ~ 1
            interviewer_ratings_w3 ~ j4*1
                                  
            neighborhood_quality_w5 ~ 1
            criminal_events_w5 ~ j2*1
            parents_actions_w5 ~ 1
            interviewer_ratings_w5 ~ j4*1
                                  
            neighborhood_quality_w7 ~ 1
            criminal_events_w7 ~ j2*1
            interviewer_ratings_w7 ~ j4*1
                                  
            # Unique variances and covariances
            neighborhood_quality_w3 ~~ neighborhood_quality_w3
            criminal_events_w3 ~~ criminal_events_w3
            parents_actions_w3 ~~ parents_actions_w3
            interviewer_ratings_w3 ~~ interviewer_ratings_w3
                                  
            neighborhood_quality_w5 ~~ neighborhood_quality_w5
            criminal_events_w5 ~~ criminal_events_w5
            parents_actions_w5 ~~ parents_actions_w5
            interviewer_ratings_w5 ~~ interviewer_ratings_w5
                                  
            neighborhood_quality_w7 ~~ neighborhood_quality_w7
            criminal_events_w7 ~~ criminal_events_w7
            interviewer_ratings_w7 ~~ interviewer_ratings_w7
                                  
            neighborhood_quality_w3 ~~ neighborhood_quality_w5
            criminal_events_w3 ~~ criminal_events_w5
            parents_actions_w3 ~~ parents_actions_w5
            interviewer_ratings_w3 ~~ interviewer_ratings_w5
            
            neighborhood_quality_w3 ~~ neighborhood_quality_w7
            criminal_events_w3 ~~ criminal_events_w7
            interviewer_ratings_w3 ~~ interviewer_ratings_w7
            
            neighborhood_quality_w5 ~~ neighborhood_quality_w7
            criminal_events_w5 ~~ criminal_events_w7
            interviewer_ratings_w5 ~~ interviewer_ratings_w7
                                  
            # Latent variable means
            resources03_lat ~ 0*1
            resources05_lat ~ 0*1
            resources07_lat ~ 0*1
                                  
            # Latent variable variances
            resources03_lat ~~ resources03_lat
            resources05_lat ~~ resources05_lat
            resources07_lat ~~ 0*resources07_lat
                                  
            # Level factor loadings
            resources_level =~ 1*resources03_lat + 1*resources05_lat + 1*resources07_lat
            
            # Slope factor loadings
            resources_slope =~ 0*resources03_lat + 2*resources05_lat + 4*resources07_lat
            
            # Means
            resources_level ~ 0*1
            resources_slope ~ 1
                                  
            # Variances
            resources_level ~~ resources_level
            resources_level ~~ resources_slope
            resources_slope ~~ resources_slope
            
            # Bivariate
            resources_level ~~ c(LL, LL)*sur_level_biv
            resources_slope ~~ c(SS, SS)*sur_slope_biv
            resources_level ~~ c(LS, LS)*sur_slope_biv
            sur_level_biv ~~ c(SL, SL)*resources_slope'

fit_sur_institutionalresources_bivariate_nativity_constrained <- sem(sur_institutionalresources_bivariate_nativity_constrained, data=dat, group = "c00nativity", missing = "ml")
summary(fit_sur_institutionalresources_bivariate_nativity_constrained, fit.measures=T, standardized = TRUE)

# Surgency and Social Cohesion

sur_socialcohesion_bivariate_nativity_free <- '
             # Define factors
             cm03sur_lat_biv =~ 1*sur03_cmpar1 + lambda2*sur03_cmpar2 + lambda3*sur03_cmpar3
             cm05sur_lat_biv =~ 1*sur05_cmpar1 + lambda2*sur05_cmpar2 + lambda3*sur05_cmpar3
             cm07sur_lat_biv =~ 1*sur07_cmpar1 + lambda2*sur07_cmpar2 + lambda3*sur07_cmpar3
             
             # Intercepts
             sur03_cmpar1 ~ i1*1
             sur03_cmpar2 ~ i2*1
             sur03_cmpar3 ~ 1

             sur05_cmpar1 ~ i1*1
             sur05_cmpar2 ~ i2*1
             sur05_cmpar3 ~ 1

             sur07_cmpar1 ~ i1*1
             sur07_cmpar2 ~ i2*1
             sur07_cmpar3 ~ 1

             # Unique variances and covariances
             sur03_cmpar1 ~~ sur03_cmpar1
             sur03_cmpar2 ~~ sur03_cmpar2
             sur03_cmpar3 ~~ sur03_cmpar3

             sur05_cmpar1 ~~ sur05_cmpar1
             sur05_cmpar2 ~~ sur05_cmpar2
             sur05_cmpar3 ~~ sur05_cmpar3

             sur07_cmpar1 ~~ sur07_cmpar1
             sur07_cmpar2 ~~ sur07_cmpar2
             sur07_cmpar3 ~~ sur07_cmpar3

             sur03_cmpar1 ~~ sur05_cmpar1
             sur03_cmpar2 ~~ sur05_cmpar2
             sur03_cmpar3 ~~ sur05_cmpar3

             sur03_cmpar1 ~~ sur07_cmpar1
             sur03_cmpar2 ~~ sur07_cmpar2
             sur03_cmpar3 ~~ sur07_cmpar3

             sur05_cmpar1 ~~ sur07_cmpar1
             sur05_cmpar2 ~~ sur07_cmpar2
             sur05_cmpar3 ~~ sur07_cmpar3

             # Latent variable means
             cm03sur_lat_biv ~ 0*1
             cm05sur_lat_biv ~ 0*1
             cm07sur_lat_biv ~ 0*1
             
             # Latent variable variances and covariances
             cm03sur_lat_biv ~~ cm03sur_lat_biv
             cm05sur_lat_biv ~~ cm05sur_lat_biv
             cm07sur_lat_biv ~~ cm07sur_lat_biv
             
             # Level factor loadings
             sur_level_biv =~ 1*cm03sur_lat_biv + 1*cm05sur_lat_biv + 1*cm07sur_lat_biv
             
             # Slope factor loadings
             sur_slope_biv =~ 0*cm03sur_lat_biv + 2*cm05sur_lat_biv + 4*cm07sur_lat_biv
             
             # Means
             sur_level_biv ~ 0*1
             sur_slope_biv ~ 1
             
             # Variances
             sur_level_biv ~~ sur_level_biv
             sur_level_biv ~~ sur_slope_biv
             sur_slope_biv ~~ sur_slope_biv

            ## Define factors
            social03_lat =~ 1*collective_efficacy_w3 + lambdaB*neighborhood_cohesion_w3 + lambdaC*reciprocated_exchange_w3 + lambdaD*proximity_family_w3 + lambdaE*good_neighbors_w3
            social05_lat =~ 1*collective_efficacy_w5 + lambdaB*neighborhood_cohesion_w5 + lambdaC*reciprocated_exchange_w5 + lambdaD*proximity_family_w5 + lambdaE*good_neighbors_w5
            social07_lat =~ 1*collective_efficacy_w7 + lambdaE*good_neighbors_w7
            
            # Intercepts
            collective_efficacy_w3 ~ j1*1
            neighborhood_cohesion_w3 ~ j2*1
            reciprocated_exchange_w3 ~ j3*1
            proximity_family_w3 ~ j4*1
            good_neighbors_w3 ~ 1
            
            collective_efficacy_w5 ~ j1*1
            neighborhood_cohesion_w5 ~ j2*1
            reciprocated_exchange_w5 ~ j3*1
            proximity_family_w5 ~ j4*1
            good_neighbors_w5 ~ 1
            
            collective_efficacy_w7 ~ j1*1
            good_neighbors_w7 ~ 1
            
            # Unique variances and covariances
            collective_efficacy_w3 ~~ collective_efficacy_w3
            neighborhood_cohesion_w3 ~~ neighborhood_cohesion_w3
            reciprocated_exchange_w3 ~~ reciprocated_exchange_w3
            proximity_family_w3 ~~ proximity_family_w3
            good_neighbors_w3 ~~ good_neighbors_w3
            
            collective_efficacy_w5 ~~ collective_efficacy_w5
            neighborhood_cohesion_w5 ~~ neighborhood_cohesion_w5
            reciprocated_exchange_w5 ~~ reciprocated_exchange_w5
            proximity_family_w5 ~~ proximity_family_w5
            good_neighbors_w5 ~~ good_neighbors_w5
            
            collective_efficacy_w7 ~~ collective_efficacy_w7
            good_neighbors_w7 ~~ good_neighbors_w7
            
            collective_efficacy_w3 ~~ collective_efficacy_w5
            neighborhood_cohesion_w3 ~~ neighborhood_cohesion_w5
            reciprocated_exchange_w3 ~~ reciprocated_exchange_w5
            proximity_family_w3 ~~ proximity_family_w5
            good_neighbors_w3 ~~ good_neighbors_w5
            
            collective_efficacy_w3 ~~ collective_efficacy_w7
            good_neighbors_w3 ~~ good_neighbors_w7
            
            collective_efficacy_w5 ~~ collective_efficacy_w7
            good_neighbors_w5 ~~ good_neighbors_w7
            
            # Latent variable means
            social03_lat ~ 0*1
            social05_lat ~ 0*1
            social07_lat ~ 0*1
            
            # Latent variable variances and covariances
            social03_lat ~~ social03_lat
            social05_lat ~~ social05_lat
            social07_lat ~~ 0*social07_lat
            
            # Level factor loadings
            social_level =~ 1*social03_lat + 1*social05_lat + 1*social07_lat
            
            # Slope factor loadings
            social_slope =~ 0*social03_lat + 2*social05_lat + 4*social07_lat
            
            # Means
            social_level ~ 0*1
            social_slope ~ 1
            
            # Variances
            social_level ~~ social_level
            social_level ~~ social_slope
            social_slope ~~ social_slope
            
            # Bivariate
            social_level ~~ sur_level_biv
            social_slope ~~ sur_slope_biv
            social_level ~~ sur_slope_biv
            sur_level_biv ~~ social_slope'

fit_sur_socialcohesion_bivariate_nativity_free <- sem(sur_socialcohesion_bivariate_nativity_free, data=dat, group = "c00nativity", missing = "ml")
summary(fit_sur_socialcohesion_bivariate_nativity_free, fit.measures=T, standardized = TRUE)

sur_socialcohesion_bivariate_nativity_constrained <- '
             # Define factors
             cm03sur_lat_biv =~ 1*sur03_cmpar1 + lambda2*sur03_cmpar2 + lambda3*sur03_cmpar3
             cm05sur_lat_biv =~ 1*sur05_cmpar1 + lambda2*sur05_cmpar2 + lambda3*sur05_cmpar3
             cm07sur_lat_biv =~ 1*sur07_cmpar1 + lambda2*sur07_cmpar2 + lambda3*sur07_cmpar3
             
             # Intercepts
             sur03_cmpar1 ~ i1*1
             sur03_cmpar2 ~ i2*1
             sur03_cmpar3 ~ 1

             sur05_cmpar1 ~ i1*1
             sur05_cmpar2 ~ i2*1
             sur05_cmpar3 ~ 1

             sur07_cmpar1 ~ i1*1
             sur07_cmpar2 ~ i2*1
             sur07_cmpar3 ~ 1

             # Unique variances and covariances
             sur03_cmpar1 ~~ sur03_cmpar1
             sur03_cmpar2 ~~ sur03_cmpar2
             sur03_cmpar3 ~~ sur03_cmpar3

             sur05_cmpar1 ~~ sur05_cmpar1
             sur05_cmpar2 ~~ sur05_cmpar2
             sur05_cmpar3 ~~ sur05_cmpar3

             sur07_cmpar1 ~~ sur07_cmpar1
             sur07_cmpar2 ~~ sur07_cmpar2
             sur07_cmpar3 ~~ sur07_cmpar3

             sur03_cmpar1 ~~ sur05_cmpar1
             sur03_cmpar2 ~~ sur05_cmpar2
             sur03_cmpar3 ~~ sur05_cmpar3

             sur03_cmpar1 ~~ sur07_cmpar1
             sur03_cmpar2 ~~ sur07_cmpar2
             sur03_cmpar3 ~~ sur07_cmpar3

             sur05_cmpar1 ~~ sur07_cmpar1
             sur05_cmpar2 ~~ sur07_cmpar2
             sur05_cmpar3 ~~ sur07_cmpar3

             # Latent variable means
             cm03sur_lat_biv ~ 0*1
             cm05sur_lat_biv ~ 0*1
             cm07sur_lat_biv ~ 0*1
             
             # Latent variable variances and covariances
             cm03sur_lat_biv ~~ cm03sur_lat_biv
             cm05sur_lat_biv ~~ cm05sur_lat_biv
             cm07sur_lat_biv ~~ cm07sur_lat_biv
             
             # Level factor loadings
             sur_level_biv =~ 1*cm03sur_lat_biv + 1*cm05sur_lat_biv + 1*cm07sur_lat_biv
             
             # Slope factor loadings
             sur_slope_biv =~ 0*cm03sur_lat_biv + 2*cm05sur_lat_biv + 4*cm07sur_lat_biv
             
             # Means
             sur_level_biv ~ 0*1
             sur_slope_biv ~ 1
             
             # Variances
             sur_level_biv ~~ sur_level_biv
             sur_level_biv ~~ sur_slope_biv
             sur_slope_biv ~~ sur_slope_biv

            ## Define factors
            social03_lat =~ 1*collective_efficacy_w3 + lambdaB*neighborhood_cohesion_w3 + lambdaC*reciprocated_exchange_w3 + lambdaD*proximity_family_w3 + lambdaE*good_neighbors_w3
            social05_lat =~ 1*collective_efficacy_w5 + lambdaB*neighborhood_cohesion_w5 + lambdaC*reciprocated_exchange_w5 + lambdaD*proximity_family_w5 + lambdaE*good_neighbors_w5
            social07_lat =~ 1*collective_efficacy_w7 + lambdaE*good_neighbors_w7
            
            # Intercepts
            collective_efficacy_w3 ~ j1*1
            neighborhood_cohesion_w3 ~ j2*1
            reciprocated_exchange_w3 ~ j3*1
            proximity_family_w3 ~ j4*1
            good_neighbors_w3 ~ 1
            
            collective_efficacy_w5 ~ j1*1
            neighborhood_cohesion_w5 ~ j2*1
            reciprocated_exchange_w5 ~ j3*1
            proximity_family_w5 ~ j4*1
            good_neighbors_w5 ~ 1
            
            collective_efficacy_w7 ~ j1*1
            good_neighbors_w7 ~ 1
            
            # Unique variances and covariances
            collective_efficacy_w3 ~~ collective_efficacy_w3
            neighborhood_cohesion_w3 ~~ neighborhood_cohesion_w3
            reciprocated_exchange_w3 ~~ reciprocated_exchange_w3
            proximity_family_w3 ~~ proximity_family_w3
            good_neighbors_w3 ~~ good_neighbors_w3
            
            collective_efficacy_w5 ~~ collective_efficacy_w5
            neighborhood_cohesion_w5 ~~ neighborhood_cohesion_w5
            reciprocated_exchange_w5 ~~ reciprocated_exchange_w5
            proximity_family_w5 ~~ proximity_family_w5
            good_neighbors_w5 ~~ good_neighbors_w5
            
            collective_efficacy_w7 ~~ collective_efficacy_w7
            good_neighbors_w7 ~~ good_neighbors_w7
            
            collective_efficacy_w3 ~~ collective_efficacy_w5
            neighborhood_cohesion_w3 ~~ neighborhood_cohesion_w5
            reciprocated_exchange_w3 ~~ reciprocated_exchange_w5
            proximity_family_w3 ~~ proximity_family_w5
            good_neighbors_w3 ~~ good_neighbors_w5
            
            collective_efficacy_w3 ~~ collective_efficacy_w7
            good_neighbors_w3 ~~ good_neighbors_w7
            
            collective_efficacy_w5 ~~ collective_efficacy_w7
            good_neighbors_w5 ~~ good_neighbors_w7
            
            # Latent variable means
            social03_lat ~ 0*1
            social05_lat ~ 0*1
            social07_lat ~ 0*1
            
            # Latent variable variances and covariances
            social03_lat ~~ social03_lat
            social05_lat ~~ social05_lat
            social07_lat ~~ 0*social07_lat
            
            # Level factor loadings
            social_level =~ 1*social03_lat + 1*social05_lat + 1*social07_lat
            
            # Slope factor loadings
            social_slope =~ 0*social03_lat + 2*social05_lat + 4*social07_lat
            
            # Means
            social_level ~ 0*1
            social_slope ~ 1
            
            # Variances
            social_level ~~ social_level
            social_level ~~ social_slope
            social_slope ~~ social_slope
            
            # Bivariate
            social_level ~~ c(LL, LL)*sur_level_biv
            social_slope ~~ c(SS, SS)*sur_slope_biv
            social_level ~~ c(LS, LS)*sur_slope_biv
            sur_level_biv ~~ c(SL, SL)*social_slope'

fit_sur_socialcohesion_bivariate_nativity_constrained <- sem(sur_socialcohesion_bivariate_nativity_constrained, data=dat, group = "c00nativity", missing = "ml")
summary(fit_sur_socialcohesion_bivariate_nativity_constrained, fit.measures=T, standardized = TRUE)

# Affiliation and Institutional Resources

aff_institutionalresources_bivariate_nativity_free <- '
             # Define factors
             cm01aff_lat_biv =~ 1*aff01_cmpar1 + lambda2*aff01_cmpar2 + lambda3*aff01_cmpar3
             cm03aff_lat_biv =~ 1*aff03_cmpar1 + lambda2*aff03_cmpar2 + lambda3*aff03_cmpar3
             cm05aff_lat_biv =~ 1*aff05_cmpar1 + lambda2*aff05_cmpar2 + lambda3*aff05_cmpar3
             cm07aff_lat_biv =~ 1*aff07_cmpar1 + lambda2*aff07_cmpar2 + lambda3*aff07_cmpar3
             
             # Intercepts
             aff01_cmpar1 ~ i1*1
             aff01_cmpar2 ~ i2*1
             aff01_cmpar3 ~ 1

             aff03_cmpar1 ~ i1*1
             aff03_cmpar2 ~ i2*1
             aff03_cmpar3 ~ 1

             aff05_cmpar1 ~ i1*1
             aff05_cmpar2 ~ i2*1
             aff05_cmpar3 ~ 1

             aff07_cmpar1 ~ i1*1
             aff07_cmpar2 ~ i2*1
             aff07_cmpar3 ~ 1

             # Unique variances and covariances
             aff01_cmpar1 ~~ aff01_cmpar1
             aff01_cmpar2 ~~ aff01_cmpar2
             aff01_cmpar3 ~~ aff01_cmpar3

             aff03_cmpar1 ~~ aff03_cmpar1
             aff03_cmpar2 ~~ aff03_cmpar2
             aff03_cmpar3 ~~ aff03_cmpar3

             aff05_cmpar1 ~~ aff05_cmpar1
             aff05_cmpar2 ~~ aff05_cmpar2
             aff05_cmpar3 ~~ aff05_cmpar3

             aff07_cmpar1 ~~ aff07_cmpar1
             aff07_cmpar2 ~~ aff07_cmpar2
             aff07_cmpar3 ~~ aff07_cmpar3

             aff01_cmpar1 ~~ aff03_cmpar1
             aff01_cmpar2 ~~ aff03_cmpar2
             aff01_cmpar3 ~~ aff03_cmpar3

             aff01_cmpar1 ~~ aff05_cmpar1
             aff01_cmpar2 ~~ aff05_cmpar2
             aff01_cmpar3 ~~ aff05_cmpar3

             aff01_cmpar1 ~~ aff07_cmpar1
             aff01_cmpar2 ~~ aff07_cmpar2
             aff01_cmpar3 ~~ aff07_cmpar3

             aff03_cmpar1 ~~ aff05_cmpar1
             aff03_cmpar2 ~~ aff05_cmpar2
             aff03_cmpar3 ~~ aff05_cmpar3

             aff03_cmpar1 ~~ aff07_cmpar1
             aff03_cmpar2 ~~ aff07_cmpar2
             aff03_cmpar3 ~~ aff07_cmpar3

             aff05_cmpar1 ~~ aff07_cmpar1
             aff05_cmpar2 ~~ aff07_cmpar2
             aff05_cmpar3 ~~ aff07_cmpar3

             # Latent variable means
             cm01aff_lat_biv ~ 0*1
             cm03aff_lat_biv ~ 0*1
             cm05aff_lat_biv ~ 0*1
             cm07aff_lat_biv ~ 0*1
             
             # Latent variable variances and covariances
             cm01aff_lat_biv ~~ cm01aff_lat_biv
             cm03aff_lat_biv ~~ cm03aff_lat_biv
             cm05aff_lat_biv ~~ cm05aff_lat_biv
             cm07aff_lat_biv ~~ cm07aff_lat_biv
             
             # Level factor loadings
             aff_level_biv =~ 1*cm01aff_lat_biv + 1*cm03aff_lat_biv + 1*cm05aff_lat_biv + 1*cm07aff_lat_biv
             
             # Slope factor loadings
             aff_slope_biv =~ 0*cm01aff_lat_biv + 2*cm03aff_lat_biv + 4*cm05aff_lat_biv + 6*cm07aff_lat_biv
             
             # Means
             aff_level_biv ~ 0*1
             aff_slope_biv ~ 1
             
             # Variances
             aff_level_biv ~~ aff_level_biv
             aff_level_biv ~~ aff_slope_biv
             aff_slope_biv ~~ aff_slope_biv
            
            ## Define factors
            resources01_lat =~ 1*neighborhood_quality_w1 + lambdaB*criminal_events_w1 + lambdaC*parents_actions_w1 + lambdaD*interviewer_ratings_w1
            resources03_lat =~ 1*neighborhood_quality_w3 + lambdaB*criminal_events_w3 + lambdaC*parents_actions_w3 + lambdaD*interviewer_ratings_w3
            resources05_lat =~ 1*neighborhood_quality_w5 + lambdaB*criminal_events_w5 + lambdaC*parents_actions_w5 + lambdaD*interviewer_ratings_w5
            resources07_lat =~ 1*neighborhood_quality_w7 + lambdaB*criminal_events_w7 + lambdaD*interviewer_ratings_w7
                                  
            # Intercepts
            neighborhood_quality_w1 ~ 1
            criminal_events_w1 ~ j2*1
            parents_actions_w1 ~ 1
            interviewer_ratings_w1 ~ j4*1
            
            neighborhood_quality_w3 ~ 1
            criminal_events_w3 ~ j2*1
            parents_actions_w3 ~ 1
            interviewer_ratings_w3 ~ j4*1
                                  
            neighborhood_quality_w5 ~ 1
            criminal_events_w5 ~ j2*1
            parents_actions_w5 ~ 1
            interviewer_ratings_w5 ~ j4*1
                                  
            neighborhood_quality_w7 ~ 1
            criminal_events_w7 ~ j2*1
            interviewer_ratings_w7 ~ j4*1
                                  
            # Unique variances and covariances
            neighborhood_quality_w1 ~~ neighborhood_quality_w1
            criminal_events_w1 ~~ criminal_events_w1
            parents_actions_w1 ~~ parents_actions_w1
            interviewer_ratings_w1 ~~ interviewer_ratings_w1
                                  
            neighborhood_quality_w3 ~~ neighborhood_quality_w3
            criminal_events_w3 ~~ criminal_events_w3
            parents_actions_w3 ~~ parents_actions_w3
            interviewer_ratings_w3 ~~ interviewer_ratings_w3
                                  
            neighborhood_quality_w5 ~~ neighborhood_quality_w5
            criminal_events_w5 ~~ criminal_events_w5
            parents_actions_w5 ~~ parents_actions_w5
            interviewer_ratings_w5 ~~ interviewer_ratings_w5
                                  
            neighborhood_quality_w7 ~~ neighborhood_quality_w7
            criminal_events_w7 ~~ criminal_events_w7
            interviewer_ratings_w7 ~~ interviewer_ratings_w7
                                  
            neighborhood_quality_w1 ~~ neighborhood_quality_w3
            criminal_events_w1 ~~ criminal_events_w3
            parents_actions_w1 ~~ parents_actions_w3
            interviewer_ratings_w1 ~~ interviewer_ratings_w3
                      
            neighborhood_quality_w1 ~~ neighborhood_quality_w5
            criminal_events_w1 ~~ criminal_events_w5
            parents_actions_w1 ~~ parents_actions_w5
            interviewer_ratings_w1 ~~ interviewer_ratings_w5
                                  
            neighborhood_quality_w1 ~~ neighborhood_quality_w7
            criminal_events_w1 ~~ criminal_events_w7
            interviewer_ratings_w1 ~~ interviewer_ratings_w7
            
            neighborhood_quality_w3 ~~ neighborhood_quality_w5
            criminal_events_w3 ~~ criminal_events_w5
            parents_actions_w3 ~~ parents_actions_w5
            interviewer_ratings_w3 ~~ interviewer_ratings_w5
            
            neighborhood_quality_w3 ~~ neighborhood_quality_w7
            criminal_events_w3 ~~ criminal_events_w7
            interviewer_ratings_w3 ~~ interviewer_ratings_w7
            
            neighborhood_quality_w5 ~~ neighborhood_quality_w7
            criminal_events_w5 ~~ criminal_events_w7
            interviewer_ratings_w5 ~~ interviewer_ratings_w7
                                  
            # Latent variable means
            resources01_lat ~ 0*1
            resources03_lat ~ 0*1
            resources05_lat ~ 0*1
            resources07_lat ~ 0*1
                                  
            # Latent variable variances
            resources01_lat ~~ resources01_lat
            resources03_lat ~~ resources03_lat
            resources05_lat ~~ resources05_lat
            resources07_lat ~~ 0*resources07_lat
                                  
            # Level factor loadings
            resources_level =~ 1*resources01_lat + 1*resources03_lat + 1*resources05_lat + 1*resources07_lat
            
            # Slope factor loadings
            resources_slope =~ 0*resources01_lat + 2*resources03_lat + 4*resources05_lat + 6*resources07_lat
            
            # Means
            resources_level ~ 0*1
            resources_slope ~ 1
                                  
            # Variances
            resources_level ~~ resources_level
            resources_level ~~ resources_slope
            resources_slope ~~ resources_slope
            
            # Bivariate
            resources_level ~~ aff_level_biv
            resources_slope ~~ aff_slope_biv
            resources_level ~~ aff_slope_biv
            aff_level_biv ~~ resources_slope'

fit_aff_institutionalresources_bivariate_nativity_free <- sem(aff_institutionalresources_bivariate_nativity_free, data=dat, group = "c00nativity", missing = "ml")
summary(fit_aff_institutionalresources_bivariate_nativity_free, fit.measures=T, standardized = TRUE)

aff_institutionalresources_bivariate_nativity_constrained <- '
             # Define factors
             cm01aff_lat_biv =~ 1*aff01_cmpar1 + lambda2*aff01_cmpar2 + lambda3*aff01_cmpar3
             cm03aff_lat_biv =~ 1*aff03_cmpar1 + lambda2*aff03_cmpar2 + lambda3*aff03_cmpar3
             cm05aff_lat_biv =~ 1*aff05_cmpar1 + lambda2*aff05_cmpar2 + lambda3*aff05_cmpar3
             cm07aff_lat_biv =~ 1*aff07_cmpar1 + lambda2*aff07_cmpar2 + lambda3*aff07_cmpar3
             
             # Intercepts
             aff01_cmpar1 ~ i1*1
             aff01_cmpar2 ~ i2*1
             aff01_cmpar3 ~ 1

             aff03_cmpar1 ~ i1*1
             aff03_cmpar2 ~ i2*1
             aff03_cmpar3 ~ 1

             aff05_cmpar1 ~ i1*1
             aff05_cmpar2 ~ i2*1
             aff05_cmpar3 ~ 1

             aff07_cmpar1 ~ i1*1
             aff07_cmpar2 ~ i2*1
             aff07_cmpar3 ~ 1

             # Unique variances and covariances
             aff01_cmpar1 ~~ aff01_cmpar1
             aff01_cmpar2 ~~ aff01_cmpar2
             aff01_cmpar3 ~~ aff01_cmpar3

             aff03_cmpar1 ~~ aff03_cmpar1
             aff03_cmpar2 ~~ aff03_cmpar2
             aff03_cmpar3 ~~ aff03_cmpar3

             aff05_cmpar1 ~~ aff05_cmpar1
             aff05_cmpar2 ~~ aff05_cmpar2
             aff05_cmpar3 ~~ aff05_cmpar3

             aff07_cmpar1 ~~ aff07_cmpar1
             aff07_cmpar2 ~~ aff07_cmpar2
             aff07_cmpar3 ~~ aff07_cmpar3

             aff01_cmpar1 ~~ aff03_cmpar1
             aff01_cmpar2 ~~ aff03_cmpar2
             aff01_cmpar3 ~~ aff03_cmpar3

             aff01_cmpar1 ~~ aff05_cmpar1
             aff01_cmpar2 ~~ aff05_cmpar2
             aff01_cmpar3 ~~ aff05_cmpar3

             aff01_cmpar1 ~~ aff07_cmpar1
             aff01_cmpar2 ~~ aff07_cmpar2
             aff01_cmpar3 ~~ aff07_cmpar3

             aff03_cmpar1 ~~ aff05_cmpar1
             aff03_cmpar2 ~~ aff05_cmpar2
             aff03_cmpar3 ~~ aff05_cmpar3

             aff03_cmpar1 ~~ aff07_cmpar1
             aff03_cmpar2 ~~ aff07_cmpar2
             aff03_cmpar3 ~~ aff07_cmpar3

             aff05_cmpar1 ~~ aff07_cmpar1
             aff05_cmpar2 ~~ aff07_cmpar2
             aff05_cmpar3 ~~ aff07_cmpar3

             # Latent variable means
             cm01aff_lat_biv ~ 0*1
             cm03aff_lat_biv ~ 0*1
             cm05aff_lat_biv ~ 0*1
             cm07aff_lat_biv ~ 0*1
             
             # Latent variable variances and covariances
             cm01aff_lat_biv ~~ cm01aff_lat_biv
             cm03aff_lat_biv ~~ cm03aff_lat_biv
             cm05aff_lat_biv ~~ cm05aff_lat_biv
             cm07aff_lat_biv ~~ cm07aff_lat_biv
             
             # Level factor loadings
             aff_level_biv =~ 1*cm01aff_lat_biv + 1*cm03aff_lat_biv + 1*cm05aff_lat_biv + 1*cm07aff_lat_biv
             
             # Slope factor loadings
             aff_slope_biv =~ 0*cm01aff_lat_biv + 2*cm03aff_lat_biv + 4*cm05aff_lat_biv + 6*cm07aff_lat_biv
             
             # Means
             aff_level_biv ~ 0*1
             aff_slope_biv ~ 1
             
             # Variances
             aff_level_biv ~~ aff_level_biv
             aff_level_biv ~~ aff_slope_biv
             aff_slope_biv ~~ aff_slope_biv
            
            ## Define factors
            resources01_lat =~ 1*neighborhood_quality_w1 + lambdaB*criminal_events_w1 + lambdaC*parents_actions_w1 + lambdaD*interviewer_ratings_w1
            resources03_lat =~ 1*neighborhood_quality_w3 + lambdaB*criminal_events_w3 + lambdaC*parents_actions_w3 + lambdaD*interviewer_ratings_w3
            resources05_lat =~ 1*neighborhood_quality_w5 + lambdaB*criminal_events_w5 + lambdaC*parents_actions_w5 + lambdaD*interviewer_ratings_w5
            resources07_lat =~ 1*neighborhood_quality_w7 + lambdaB*criminal_events_w7 + lambdaD*interviewer_ratings_w7
                                  
            # Intercepts
            neighborhood_quality_w1 ~ 1
            criminal_events_w1 ~ j2*1
            parents_actions_w1 ~ 1
            interviewer_ratings_w1 ~ j4*1
            
            neighborhood_quality_w3 ~ 1
            criminal_events_w3 ~ j2*1
            parents_actions_w3 ~ 1
            interviewer_ratings_w3 ~ j4*1
                                  
            neighborhood_quality_w5 ~ 1
            criminal_events_w5 ~ j2*1
            parents_actions_w5 ~ 1
            interviewer_ratings_w5 ~ j4*1
                                  
            neighborhood_quality_w7 ~ 1
            criminal_events_w7 ~ j2*1
            interviewer_ratings_w7 ~ j4*1
                                  
            # Unique variances and covariances
            neighborhood_quality_w1 ~~ neighborhood_quality_w1
            criminal_events_w1 ~~ criminal_events_w1
            parents_actions_w1 ~~ parents_actions_w1
            interviewer_ratings_w1 ~~ interviewer_ratings_w1
                                  
            neighborhood_quality_w3 ~~ neighborhood_quality_w3
            criminal_events_w3 ~~ criminal_events_w3
            parents_actions_w3 ~~ parents_actions_w3
            interviewer_ratings_w3 ~~ interviewer_ratings_w3
                                  
            neighborhood_quality_w5 ~~ neighborhood_quality_w5
            criminal_events_w5 ~~ criminal_events_w5
            parents_actions_w5 ~~ parents_actions_w5
            interviewer_ratings_w5 ~~ interviewer_ratings_w5
                                  
            neighborhood_quality_w7 ~~ neighborhood_quality_w7
            criminal_events_w7 ~~ criminal_events_w7
            interviewer_ratings_w7 ~~ interviewer_ratings_w7
                                  
            neighborhood_quality_w1 ~~ neighborhood_quality_w3
            criminal_events_w1 ~~ criminal_events_w3
            parents_actions_w1 ~~ parents_actions_w3
            interviewer_ratings_w1 ~~ interviewer_ratings_w3
                      
            neighborhood_quality_w1 ~~ neighborhood_quality_w5
            criminal_events_w1 ~~ criminal_events_w5
            parents_actions_w1 ~~ parents_actions_w5
            interviewer_ratings_w1 ~~ interviewer_ratings_w5
                                  
            neighborhood_quality_w1 ~~ neighborhood_quality_w7
            criminal_events_w1 ~~ criminal_events_w7
            interviewer_ratings_w1 ~~ interviewer_ratings_w7
            
            neighborhood_quality_w3 ~~ neighborhood_quality_w5
            criminal_events_w3 ~~ criminal_events_w5
            parents_actions_w3 ~~ parents_actions_w5
            interviewer_ratings_w3 ~~ interviewer_ratings_w5
            
            neighborhood_quality_w3 ~~ neighborhood_quality_w7
            criminal_events_w3 ~~ criminal_events_w7
            interviewer_ratings_w3 ~~ interviewer_ratings_w7
            
            neighborhood_quality_w5 ~~ neighborhood_quality_w7
            criminal_events_w5 ~~ criminal_events_w7
            interviewer_ratings_w5 ~~ interviewer_ratings_w7
                                  
            # Latent variable means
            resources01_lat ~ 0*1
            resources03_lat ~ 0*1
            resources05_lat ~ 0*1
            resources07_lat ~ 0*1
                                  
            # Latent variable variances
            resources01_lat ~~ resources01_lat
            resources03_lat ~~ resources03_lat
            resources05_lat ~~ resources05_lat
            resources07_lat ~~ 0*resources07_lat
                                  
            # Level factor loadings
            resources_level =~ 1*resources01_lat + 1*resources03_lat + 1*resources05_lat + 1*resources07_lat
            
            # Slope factor loadings
            resources_slope =~ 0*resources01_lat + 2*resources03_lat + 4*resources05_lat + 6*resources07_lat
            
            # Means
            resources_level ~ 0*1
            resources_slope ~ 1
                                  
            # Variances
            resources_level ~~ resources_level
            resources_level ~~ resources_slope
            resources_slope ~~ resources_slope
            
            # Bivariate
            resources_level ~~ c(LL, LL)*aff_level_biv
            resources_slope ~~ c(SS, SS)*aff_slope_biv
            resources_level ~~ c(LS, LS)*aff_slope_biv
            aff_level_biv ~~ c(SL, SL)*resources_slope'

fit_aff_institutionalresources_bivariate_nativity_constrained <- sem(aff_institutionalresources_bivariate_nativity_constrained, data=dat, group = "c00nativity", missing = "ml")
summary(fit_aff_institutionalresources_bivariate_nativity_constrained, fit.measures=T, standardized = TRUE)

# Affiliation and Social Cohesion

aff_socialcohesion_bivariate_nativity_free <- '
             # Define factors
             cm01aff_lat_biv =~ 1*aff01_cmpar1 + lambda2*aff01_cmpar2 + lambda3*aff01_cmpar3
             cm03aff_lat_biv =~ 1*aff03_cmpar1 + lambda2*aff03_cmpar2 + lambda3*aff03_cmpar3
             cm05aff_lat_biv =~ 1*aff05_cmpar1 + lambda2*aff05_cmpar2 + lambda3*aff05_cmpar3
             cm07aff_lat_biv =~ 1*aff07_cmpar1 + lambda2*aff07_cmpar2 + lambda3*aff07_cmpar3
             
             # Intercepts
             aff01_cmpar1 ~ i1*1
             aff01_cmpar2 ~ i2*1
             aff01_cmpar3 ~ 1

             aff03_cmpar1 ~ i1*1
             aff03_cmpar2 ~ i2*1
             aff03_cmpar3 ~ 1

             aff05_cmpar1 ~ i1*1
             aff05_cmpar2 ~ i2*1
             aff05_cmpar3 ~ 1

             aff07_cmpar1 ~ i1*1
             aff07_cmpar2 ~ i2*1
             aff07_cmpar3 ~ 1

             # Unique variances and covariances
             aff01_cmpar1 ~~ aff01_cmpar1
             aff01_cmpar2 ~~ aff01_cmpar2
             aff01_cmpar3 ~~ aff01_cmpar3

             aff03_cmpar1 ~~ aff03_cmpar1
             aff03_cmpar2 ~~ aff03_cmpar2
             aff03_cmpar3 ~~ aff03_cmpar3

             aff05_cmpar1 ~~ aff05_cmpar1
             aff05_cmpar2 ~~ aff05_cmpar2
             aff05_cmpar3 ~~ aff05_cmpar3

             aff07_cmpar1 ~~ aff07_cmpar1
             aff07_cmpar2 ~~ aff07_cmpar2
             aff07_cmpar3 ~~ aff07_cmpar3

             aff01_cmpar1 ~~ aff03_cmpar1
             aff01_cmpar2 ~~ aff03_cmpar2
             aff01_cmpar3 ~~ aff03_cmpar3

             aff01_cmpar1 ~~ aff05_cmpar1
             aff01_cmpar2 ~~ aff05_cmpar2
             aff01_cmpar3 ~~ aff05_cmpar3

             aff01_cmpar1 ~~ aff07_cmpar1
             aff01_cmpar2 ~~ aff07_cmpar2
             aff01_cmpar3 ~~ aff07_cmpar3

             aff03_cmpar1 ~~ aff05_cmpar1
             aff03_cmpar2 ~~ aff05_cmpar2
             aff03_cmpar3 ~~ aff05_cmpar3

             aff03_cmpar1 ~~ aff07_cmpar1
             aff03_cmpar2 ~~ aff07_cmpar2
             aff03_cmpar3 ~~ aff07_cmpar3

             aff05_cmpar1 ~~ aff07_cmpar1
             aff05_cmpar2 ~~ aff07_cmpar2
             aff05_cmpar3 ~~ aff07_cmpar3

             # Latent variable means
             cm01aff_lat_biv ~ 0*1
             cm03aff_lat_biv ~ 0*1
             cm05aff_lat_biv ~ 0*1
             cm07aff_lat_biv ~ 0*1
             
             # Latent variable variances and covariances
             cm01aff_lat_biv ~~ cm01aff_lat_biv
             cm03aff_lat_biv ~~ cm03aff_lat_biv
             cm05aff_lat_biv ~~ cm05aff_lat_biv
             cm07aff_lat_biv ~~ cm07aff_lat_biv
             
             # Level factor loadings
             aff_level_biv =~ 1*cm01aff_lat_biv + 1*cm03aff_lat_biv + 1*cm05aff_lat_biv + 1*cm07aff_lat_biv
             
             # Slope factor loadings
             aff_slope_biv =~ 0*cm01aff_lat_biv + 2*cm03aff_lat_biv + 4*cm05aff_lat_biv + 6*cm07aff_lat_biv
             
             # Means
             aff_level_biv ~ 0*1
             aff_slope_biv ~ 1
             
             # Variances
             aff_level_biv ~~ aff_level_biv
             aff_level_biv ~~ aff_slope_biv
             aff_slope_biv ~~ aff_slope_biv
            
            ## Define factors
            social01_lat =~ 1*collective_efficacy_w1 + lambdaB*neighborhood_cohesion_w1 + lambdaC*reciprocated_exchange_w1 + lambdaD*proximity_family_w1 + lambdaE*good_neighbors_w1
            social03_lat =~ 1*collective_efficacy_w3 + lambdaB*neighborhood_cohesion_w3 + lambdaC*reciprocated_exchange_w3 + lambdaD*proximity_family_w3 + lambdaE*good_neighbors_w3
            social05_lat =~ 1*collective_efficacy_w5 + lambdaB*neighborhood_cohesion_w5 + lambdaC*reciprocated_exchange_w5 + lambdaD*proximity_family_w5 + lambdaE*good_neighbors_w5
            social07_lat =~ 1*collective_efficacy_w7 + lambdaE*good_neighbors_w7
            
            # Intercepts
            collective_efficacy_w1 ~ j1*1
            neighborhood_cohesion_w1 ~ j2*1
            reciprocated_exchange_w1 ~ j3*1
            proximity_family_w1 ~ j4*1
            good_neighbors_w1 ~ 1
            
            collective_efficacy_w3 ~ j1*1
            neighborhood_cohesion_w3 ~ j2*1
            reciprocated_exchange_w3 ~ j3*1
            proximity_family_w3 ~ j4*1
            good_neighbors_w3 ~ 1
            
            collective_efficacy_w5 ~ j1*1
            neighborhood_cohesion_w5 ~ j2*1
            reciprocated_exchange_w5 ~ j3*1
            proximity_family_w5 ~ j4*1
            good_neighbors_w5 ~ 1
            
            collective_efficacy_w7 ~ j1*1
            good_neighbors_w7 ~ 1
            
            # Unique variances and covariances
            collective_efficacy_w1 ~~ collective_efficacy_w1
            neighborhood_cohesion_w1 ~~ neighborhood_cohesion_w1
            reciprocated_exchange_w1 ~~ reciprocated_exchange_w1
            proximity_family_w1 ~~ proximity_family_w1
            good_neighbors_w1 ~~ good_neighbors_w1
            
            collective_efficacy_w3 ~~ collective_efficacy_w3
            neighborhood_cohesion_w3 ~~ neighborhood_cohesion_w3
            reciprocated_exchange_w3 ~~ reciprocated_exchange_w3
            proximity_family_w3 ~~ proximity_family_w3
            good_neighbors_w3 ~~ good_neighbors_w3
            
            collective_efficacy_w5 ~~ collective_efficacy_w5
            neighborhood_cohesion_w5 ~~ neighborhood_cohesion_w5
            reciprocated_exchange_w5 ~~ reciprocated_exchange_w5
            proximity_family_w5 ~~ proximity_family_w5
            good_neighbors_w5 ~~ good_neighbors_w5
            
            collective_efficacy_w7 ~~ collective_efficacy_w7
            good_neighbors_w7 ~~ good_neighbors_w7
            
            collective_efficacy_w1 ~~ collective_efficacy_w3
            neighborhood_cohesion_w1 ~~ neighborhood_cohesion_w3
            reciprocated_exchange_w1 ~~ reciprocated_exchange_w3
            proximity_family_w1 ~~ proximity_family_w3
            good_neighbors_w1 ~~ good_neighbors_w3
            
            collective_efficacy_w1 ~~ collective_efficacy_w5
            neighborhood_cohesion_w1 ~~ neighborhood_cohesion_w5
            reciprocated_exchange_w1 ~~ reciprocated_exchange_w5
            proximity_family_w1 ~~ proximity_family_w5
            good_neighbors_w1 ~~ good_neighbors_w5
            
            collective_efficacy_w1 ~~ collective_efficacy_w7
            good_neighbors_w1 ~~ good_neighbors_w7
            
            collective_efficacy_w3 ~~ collective_efficacy_w5
            neighborhood_cohesion_w3 ~~ neighborhood_cohesion_w5
            reciprocated_exchange_w3 ~~ reciprocated_exchange_w5
            proximity_family_w3 ~~ proximity_family_w5
            good_neighbors_w3 ~~ good_neighbors_w5
            
            collective_efficacy_w3 ~~ collective_efficacy_w7
            good_neighbors_w3 ~~ good_neighbors_w7
            
            collective_efficacy_w5 ~~ collective_efficacy_w7
            good_neighbors_w5 ~~ good_neighbors_w7
            
            # Latent variable means
            social01_lat ~ 0*1
            social03_lat ~ 0*1
            social05_lat ~ 0*1
            social07_lat ~ 0*1
            
            # Latent variable variances and covariances
            social01_lat ~~ social01_lat
            social03_lat ~~ social03_lat
            social05_lat ~~ social05_lat
            social07_lat ~~ 0*social07_lat
            
            # Level factor loadings
            social_level =~ 1*social01_lat + 1*social03_lat + 1*social05_lat + 1*social07_lat
            
            # Slope factor loadings
            social_slope =~ 0*social01_lat + 2*social03_lat + 4*social05_lat + 6*social07_lat
            
            # Means
            social_level ~ 0*1
            social_slope ~ 1
            
            # Variances
            social_level ~~ social_level
            social_level ~~ social_slope
            social_slope ~~ social_slope
            
            # Bivariate
            social_level ~~ aff_level_biv
            social_slope ~~ aff_slope_biv
            social_level ~~ aff_slope_biv
            aff_level_biv ~~ social_slope'

fit_aff_socialcohesion_bivariate_nativity_free <- sem(aff_socialcohesion_bivariate_nativity_free, data=dat, group = "c00nativity", missing = "ml")
summary(fit_aff_socialcohesion_bivariate_nativity_free, fit.measures=T, standardized = TRUE)

aff_socialcohesion_bivariate_nativity_constrained <- '
             # Define factors
             cm01aff_lat_biv =~ 1*aff01_cmpar1 + lambda2*aff01_cmpar2 + lambda3*aff01_cmpar3
             cm03aff_lat_biv =~ 1*aff03_cmpar1 + lambda2*aff03_cmpar2 + lambda3*aff03_cmpar3
             cm05aff_lat_biv =~ 1*aff05_cmpar1 + lambda2*aff05_cmpar2 + lambda3*aff05_cmpar3
             cm07aff_lat_biv =~ 1*aff07_cmpar1 + lambda2*aff07_cmpar2 + lambda3*aff07_cmpar3
             
             # Intercepts
             aff01_cmpar1 ~ i1*1
             aff01_cmpar2 ~ i2*1
             aff01_cmpar3 ~ 1

             aff03_cmpar1 ~ i1*1
             aff03_cmpar2 ~ i2*1
             aff03_cmpar3 ~ 1

             aff05_cmpar1 ~ i1*1
             aff05_cmpar2 ~ i2*1
             aff05_cmpar3 ~ 1

             aff07_cmpar1 ~ i1*1
             aff07_cmpar2 ~ i2*1
             aff07_cmpar3 ~ 1

             # Unique variances and covariances
             aff01_cmpar1 ~~ aff01_cmpar1
             aff01_cmpar2 ~~ aff01_cmpar2
             aff01_cmpar3 ~~ aff01_cmpar3

             aff03_cmpar1 ~~ aff03_cmpar1
             aff03_cmpar2 ~~ aff03_cmpar2
             aff03_cmpar3 ~~ aff03_cmpar3

             aff05_cmpar1 ~~ aff05_cmpar1
             aff05_cmpar2 ~~ aff05_cmpar2
             aff05_cmpar3 ~~ aff05_cmpar3

             aff07_cmpar1 ~~ aff07_cmpar1
             aff07_cmpar2 ~~ aff07_cmpar2
             aff07_cmpar3 ~~ aff07_cmpar3

             aff01_cmpar1 ~~ aff03_cmpar1
             aff01_cmpar2 ~~ aff03_cmpar2
             aff01_cmpar3 ~~ aff03_cmpar3

             aff01_cmpar1 ~~ aff05_cmpar1
             aff01_cmpar2 ~~ aff05_cmpar2
             aff01_cmpar3 ~~ aff05_cmpar3

             aff01_cmpar1 ~~ aff07_cmpar1
             aff01_cmpar2 ~~ aff07_cmpar2
             aff01_cmpar3 ~~ aff07_cmpar3

             aff03_cmpar1 ~~ aff05_cmpar1
             aff03_cmpar2 ~~ aff05_cmpar2
             aff03_cmpar3 ~~ aff05_cmpar3

             aff03_cmpar1 ~~ aff07_cmpar1
             aff03_cmpar2 ~~ aff07_cmpar2
             aff03_cmpar3 ~~ aff07_cmpar3

             aff05_cmpar1 ~~ aff07_cmpar1
             aff05_cmpar2 ~~ aff07_cmpar2
             aff05_cmpar3 ~~ aff07_cmpar3

             # Latent variable means
             cm01aff_lat_biv ~ 0*1
             cm03aff_lat_biv ~ 0*1
             cm05aff_lat_biv ~ 0*1
             cm07aff_lat_biv ~ 0*1
             
             # Latent variable variances and covariances
             cm01aff_lat_biv ~~ cm01aff_lat_biv
             cm03aff_lat_biv ~~ cm03aff_lat_biv
             cm05aff_lat_biv ~~ cm05aff_lat_biv
             cm07aff_lat_biv ~~ cm07aff_lat_biv
             
             # Level factor loadings
             aff_level_biv =~ 1*cm01aff_lat_biv + 1*cm03aff_lat_biv + 1*cm05aff_lat_biv + 1*cm07aff_lat_biv
             
             # Slope factor loadings
             aff_slope_biv =~ 0*cm01aff_lat_biv + 2*cm03aff_lat_biv + 4*cm05aff_lat_biv + 6*cm07aff_lat_biv
             
             # Means
             aff_level_biv ~ 0*1
             aff_slope_biv ~ 1
             
             # Variances
             aff_level_biv ~~ aff_level_biv
             aff_level_biv ~~ aff_slope_biv
             aff_slope_biv ~~ aff_slope_biv
            
            ## Define factors
            social01_lat =~ 1*collective_efficacy_w1 + lambdaB*neighborhood_cohesion_w1 + lambdaC*reciprocated_exchange_w1 + lambdaD*proximity_family_w1 + lambdaE*good_neighbors_w1
            social03_lat =~ 1*collective_efficacy_w3 + lambdaB*neighborhood_cohesion_w3 + lambdaC*reciprocated_exchange_w3 + lambdaD*proximity_family_w3 + lambdaE*good_neighbors_w3
            social05_lat =~ 1*collective_efficacy_w5 + lambdaB*neighborhood_cohesion_w5 + lambdaC*reciprocated_exchange_w5 + lambdaD*proximity_family_w5 + lambdaE*good_neighbors_w5
            social07_lat =~ 1*collective_efficacy_w7 + lambdaE*good_neighbors_w7
            
            # Intercepts
            collective_efficacy_w1 ~ j1*1
            neighborhood_cohesion_w1 ~ j2*1
            reciprocated_exchange_w1 ~ j3*1
            proximity_family_w1 ~ j4*1
            good_neighbors_w1 ~ 1
            
            collective_efficacy_w3 ~ j1*1
            neighborhood_cohesion_w3 ~ j2*1
            reciprocated_exchange_w3 ~ j3*1
            proximity_family_w3 ~ j4*1
            good_neighbors_w3 ~ 1
            
            collective_efficacy_w5 ~ j1*1
            neighborhood_cohesion_w5 ~ j2*1
            reciprocated_exchange_w5 ~ j3*1
            proximity_family_w5 ~ j4*1
            good_neighbors_w5 ~ 1
            
            collective_efficacy_w7 ~ j1*1
            good_neighbors_w7 ~ 1
            
            # Unique variances and covariances
            collective_efficacy_w1 ~~ collective_efficacy_w1
            neighborhood_cohesion_w1 ~~ neighborhood_cohesion_w1
            reciprocated_exchange_w1 ~~ reciprocated_exchange_w1
            proximity_family_w1 ~~ proximity_family_w1
            good_neighbors_w1 ~~ good_neighbors_w1
            
            collective_efficacy_w3 ~~ collective_efficacy_w3
            neighborhood_cohesion_w3 ~~ neighborhood_cohesion_w3
            reciprocated_exchange_w3 ~~ reciprocated_exchange_w3
            proximity_family_w3 ~~ proximity_family_w3
            good_neighbors_w3 ~~ good_neighbors_w3
            
            collective_efficacy_w5 ~~ collective_efficacy_w5
            neighborhood_cohesion_w5 ~~ neighborhood_cohesion_w5
            reciprocated_exchange_w5 ~~ reciprocated_exchange_w5
            proximity_family_w5 ~~ proximity_family_w5
            good_neighbors_w5 ~~ good_neighbors_w5
            
            collective_efficacy_w7 ~~ collective_efficacy_w7
            good_neighbors_w7 ~~ good_neighbors_w7
            
            collective_efficacy_w1 ~~ collective_efficacy_w3
            neighborhood_cohesion_w1 ~~ neighborhood_cohesion_w3
            reciprocated_exchange_w1 ~~ reciprocated_exchange_w3
            proximity_family_w1 ~~ proximity_family_w3
            good_neighbors_w1 ~~ good_neighbors_w3
            
            collective_efficacy_w1 ~~ collective_efficacy_w5
            neighborhood_cohesion_w1 ~~ neighborhood_cohesion_w5
            reciprocated_exchange_w1 ~~ reciprocated_exchange_w5
            proximity_family_w1 ~~ proximity_family_w5
            good_neighbors_w1 ~~ good_neighbors_w5
            
            collective_efficacy_w1 ~~ collective_efficacy_w7
            good_neighbors_w1 ~~ good_neighbors_w7
            
            collective_efficacy_w3 ~~ collective_efficacy_w5
            neighborhood_cohesion_w3 ~~ neighborhood_cohesion_w5
            reciprocated_exchange_w3 ~~ reciprocated_exchange_w5
            proximity_family_w3 ~~ proximity_family_w5
            good_neighbors_w3 ~~ good_neighbors_w5
            
            collective_efficacy_w3 ~~ collective_efficacy_w7
            good_neighbors_w3 ~~ good_neighbors_w7
            
            collective_efficacy_w5 ~~ collective_efficacy_w7
            good_neighbors_w5 ~~ good_neighbors_w7
            
            # Latent variable means
            social01_lat ~ 0*1
            social03_lat ~ 0*1
            social05_lat ~ 0*1
            social07_lat ~ 0*1
            
            # Latent variable variances and covariances
            social01_lat ~~ social01_lat
            social03_lat ~~ social03_lat
            social05_lat ~~ social05_lat
            social07_lat ~~ 0*social07_lat
            
            # Level factor loadings
            social_level =~ 1*social01_lat + 1*social03_lat + 1*social05_lat + 1*social07_lat
            
            # Slope factor loadings
            social_slope =~ 0*social01_lat + 2*social03_lat + 4*social05_lat + 6*social07_lat
            
            # Means
            social_level ~ 0*1
            social_slope ~ 1
            
            # Variances
            social_level ~~ social_level
            social_level ~~ social_slope
            social_slope ~~ social_slope
            
            # Bivariate
            social_level ~~ c(LL, LL)*aff_level_biv
            social_slope ~~ c(SS, SS)*aff_slope_biv
            social_level ~~ c(LS, LS)*aff_slope_biv
            aff_level_biv ~~ c(SL, SL)*social_slope'

fit_aff_socialcohesion_bivariate_nativity_constrained <- sem(aff_socialcohesion_bivariate_nativity_constrained, data=dat, group = "c00nativity", missing = "ml")
summary(fit_aff_socialcohesion_bivariate_nativity_constrained, fit.measures=T, standardized = TRUE)

