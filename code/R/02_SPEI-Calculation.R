#install.packages("SPEI", "lubridate", "dplyr", "tidyverse", "ggplot2")
# install.packages("tidyverse")
library(SPEI)
# setwd("C:/Users/Ameli/Documents/Forschung/Masterarbeit/R_Tunesien")
library(lubridate); library(dplyr); library(tidyverse); library(ggplot2)

prec <- read.table("Klimadateien R/monthly-avg-prec.csv", header = T, sep =",", dec =".")
str(prec)
prec$date <- as.POSIXct(prec$date, format = "%Y-%m-%d", tz = "UTC"); prec$date <- as.Date(prec$date)
pet <- read.table("Klimadateien R/SPEI R Package/PET_GEE.csv", header = T, sep =",", dec =".")
pet$date <- as.Date(paste0(pet$datum, "-01"), format = "%Y-%m-%d")

bal <- merge(pet, prec, by = "date")
bal$balance <- bal$prec_sum-bal$PET_mm
str(bal)
write.csv(bal, "SPEI R Package/Water_balance_1980-Apr2026.csv", row.names = F)

?ts
# Convert to a ts (time series) for convenience

bal.ts <- ts(bal, start = c(1980, 1), end = c(2026, 4), frequency = 12)
plot(bal.ts)

# One and twelve-months SPEI

spei1 <- spei(bal.ts[, "balance"], ref.start = c(1980, 1), ref.end = c(2017, 3), 1)
spei2 <- spei(bal.ts[, "balance"], ref.start = c(1980, 1), ref.end = c(2017, 3), 2)
spei3 <- spei(bal.ts[, "balance"], ref.start = c(1980, 1), ref.end = c(2017, 3), 3)
spei4 <- spei(bal.ts[, "balance"], ref.start = c(1980, 1), ref.end = c(2017, 3), 4)
spei5 <- spei(bal.ts[, "balance"], ref.start = c(1980, 1), ref.end = c(2017, 3), 5)
spei6 <- spei(bal.ts[, "balance"], ref.start = c(1980, 1), ref.end = c(2017, 3), 6)
spei7 <- spei(bal.ts[, "balance"], ref.start = c(1980, 1), ref.end = c(2017, 3), 7)
spei8 <- spei(bal.ts[, "balance"], ref.start = c(1980, 1), ref.end = c(2017, 3), 8)
spei9 <- spei(bal.ts[, "balance"], ref.start = c(1980, 1), ref.end = c(2017, 3), 9)
spei10 <- spei(bal.ts[, "balance"], ref.start = c(1980, 1), ref.end = c(2017, 3), 10)
spei11 <- spei(bal.ts[, "balance"], ref.start = c(1980, 1), ref.end = c(2017, 3), 11)
spei12 <- spei(bal.ts[, "balance"], ref.start = c(1980, 1), ref.end = c(2017, 3), 12)
spei18 <- spei(bal.ts[, "balance"], ref.start = c(1980, 1), ref.end = c(2017, 3), 18)
spei24 <- spei(bal.ts[, "balance"], ref.start = c(1980, 1), ref.end = c(2017, 3), 24)
spei36 <- spei(bal.ts[, "balance"], ref.start = c(1980, 1), ref.end = c(2017, 3), 36)
spei48 <- spei(bal.ts[, "balance"], ref.start = c(1980, 1), ref.end = c(2017, 3), 48)

# class(spei9)
# plot(spei9)
# # %>% filter(Time >= as.Date("2017-01-01"))
# spei48$fitted
# spei48d <- as.data.frame(spei48$fitted)
# rm(spei48)

# Namen der Objekte
names <- c("spei1","spei2","spei3","spei4", "spei5","spei6","spei7","spei8", "spei9","spei10", "spei11", "spei12","spei18","spei24","spei36", "spei48")

# Objekte laden
spei_list <- mget(names)

# fitted extrahieren und zusammenfügen
speis <- as.data.frame(lapply(spei_list, function(x) x$fitted))
sapply(spei_list, function(x) length(x$fitted))
plot(speis$spei48)
spei_all <- cbind(bal, speis) 
# %>% filter(year_month >= as.Date("2017-03-01"))

spei_all <- spei_all[,-c(2,3,4)]
write.csv(spei_all, "spei_all.csv", row.names = F)
