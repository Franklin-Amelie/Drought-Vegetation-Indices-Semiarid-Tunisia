# Stündliche Temperatur 1950 bis 24.03.2026
# Latitude: 36.2; Longitude: 9,2 (EPSG:4326) die Auflösung beträgt 0.1°, also müsste ich streng genommen mehrere csv runterladen
# Quelle: https://cds.climate.copernicus.eu/datasets/reanalysis-era5-land-timeseries?tab=overview
# --------- csv in R laden ---------

setwd("C:/Users/Ameli/Documents/Forschung/Masterarbeit/R_Tunesien")
library(dplyr); library(lubridate)
temp <- read.table("Klimadateien R/Klimadaten ERA5/ERA5 Land hourly time-series data from 1950 to present/temp and prec 1980 to 2026/temp.csv", header = T, sep =",", dec =".")
prec <- read.table("Klimadateien R/Klimadaten ERA5/ERA5 Land hourly time-series data from 1950 to present/temp and prec 1980 to 2026/prec.csv", header = T, sep =",", dec =".")

head(temp); str(temp)     
(2025.33-1979)*365.25*24 # approx. 36 years * 365,25 days * 24 hours = approx. 40100 entries

# ---- transform date, Kelvin to Celsius, metre to millimetre ------
temp$time <- as.POSIXct(temp$valid_time, format = "%Y-%m-%d %H:%M:%S", tz = "UTC"); temp$date <- as.Date(temp$time)
balance1950_Apr26$date <- as.POSIXct(balance1950_Apr26$date, format = "%Y-%m-%d", tz = "UTC"); balance1950_Apr26$date <- as.Date(balance1950_Apr26$date)
prec$time <- as.POSIXct(prec$valid_time, format = "%Y-%m-%d %H:%M:%S", tz = "UTC"); prec$date <- as.Date(prec$time)
head(temp)
head(prec)
#temp <- temp[,-c(1, 2, 4, 5, 6)]; prec <- prec[,-c(1, 2, 4, 5, 6)]
temp <- temp[,c("date", "t2m")]
prec <- prec[,c("date", "tp")]
temp$t2m <- temp$t2m -273.15
prec$tp <- prec$tp * 1000

# ----- Aggregate by year = annual average --- 
year_temp <- temp %>%
  mutate(jahr = year(date)) %>%
  group_by(jahr) %>%
  summarise(t2m = mean(t2m, na.rm = TRUE))
year_prec <- prec %>%
  mutate(jahr = year(date)) %>%
  group_by(jahr) %>%
  summarise(mm = sum(tp, na.rm = TRUE), .groups = "drop")
write.csv(year_temp, "Klimadateien R/annual-avg-temp.csv", row.names = F)
write.csv(year_prec, "Klimadateien R/annual-avg-temp.csv", row.names = F)

# ---- Aggregate by month -----
str(temp$date)
monthly_temp <- temp %>%
  mutate(date = as.Date(date)) %>%
  mutate(date = floor_date(date, "month")) %>%
  group_by(date) %>%
  summarise(
    t_mean = mean(t2m, na.rm = TRUE),
    t_min = min(t2m, na.rm = T),
    t_max = max(t2m, na.rm = T),
    .groups = "drop") 
write.csv(monthly_temp, "Klimadateien R/monthly-avg-temp.csv", row.names = F)

monthly_prec <- prec %>%
  mutate(date = as.Date(date)) %>%
  mutate(date = floor_date(date, "month")) %>%
  group_by(date) %>%
  summarise(
    prec_sum = sum(tp, na.rm = TRUE),
    .groups = "drop")
write.csv(monthly_prec, "Klimadateien R/monthly-avg-prec.csv", row.names = F)

#  monthly and filtered (>2017)
monthly_temp_TOI <- temp %>%
  mutate(date = as.Date(date)) %>%
  filter(date >= as.Date("2017-01-01")) %>%
  mutate(date = floor_date(date, "month")) %>%
  group_by(date) %>%
  summarise(
    t_mean = mean(t2m, na.rm = TRUE),
    t_min = min(t2m, na.rm = T),
    t_max = max(t2m, na.rm = T),
    .groups = "drop") 
write.csv(monthly_temp, "Klimadateien R/monthly-avg-temp-TOI.csv", row.names = F)

monthly_prec_TOI <- prec %>%
  mutate(date = as.Date(date)) %>%
  filter(date >= as.Date("2017-01-01")) %>%
  mutate(date = floor_date(date, "month")) %>%
  group_by(date) %>%
  summarise(
    prec_sum = sum(tp, na.rm = TRUE),
    .groups = "drop")
write.csv(monthly_prec, "Klimadateien R/monthly-avg-prec-TOI.csv", row.names = F)

# ----- Aggregate by week ----
str(temp$date)
weekly_temp <- temp %>%
  mutate(year = format(date, "%G"),  # ISO-Jahr, warum G und nicht Y? ist aus R-Funktion format und bezieht sich auf Zeitpunkte (%m ist Monat)
         week = format(date, "%V")) %>%    # ISO-Woche
  group_by(year, week) %>%
  summarise(t_mean = mean(t2m, na.rm =T), 
            t_min = min(t2m, na.rm = T),
            t_max = max(t2m, na.rm = T),.groups = "drop")

weekly_prec <- prec %>%
  mutate(year = format(date, "%G"), 
         week = format(date, "%V")) %>%   # ISO-Woche
  group_by(year, week) %>%
  summarise(mm = sum(tp, na.rm =T),.groups = "drop")


# ---- Temp. and prec. course of the year in weekly steps -------
str(weekly_temp)
seasonal_temp_TOI <- weekly_temp %>% 
  mutate(week = as.integer(week)) %>%
  filter(year >= 2017) %>% 
  group_by(week) %>%
  summarise(
    t_mean = mean(t_mean, na.rm =T), 
    t_min = mean(t_min, na.rm = T),
    t_max = mean(t_max, na.rm = T),
    .groups = "drop"
  ) 
str(weekly_temp)
seasonal_prec_TOI <- weekly_prec %>% 
  mutate(week = as.integer(week)) %>%
  filter(year >= 2017) %>% 
  group_by(week) %>%
  summarise(
    mm = mean(mm, na.rm =T), 
    .groups = "drop"
  ) 
 
str(prec)
# Mean daily precipitation 1986-2025
prec <- prec %>% mutate(mon = month(date)) %>% mutate(day = day(date))
mean_daily_prec <- prec %>%  
  filter(date >= "1986-01-01") %>% 
  filter(date < "2026-01-01")  %>%
  group_by(day, mon) %>% summarise(mm = mean(tp))
mean_daily_prec$date <- make_date(2020, mean_daily_prec$mon, mean_daily_prec$day)
write.csv(mean_daily_prec, "Klimadateien R/mean daily prec TOI.csv", row.names = F)

str(seasonal_prec_TOI)
sum(seasonal_prec_TOI$mm) # average annual prec in AOI & TOI: 390 mm


