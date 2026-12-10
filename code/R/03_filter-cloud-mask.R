# Quality analysis; can we work with the data?
# Raw data from GEE, then filter out cloudy days
# 14.04.2017 - 30.03.2026 = 3273 days
getwd()
library(lubridate); library(tidyverse); library(dplyr); library(tidyr)

plots <- read.table("Data/VI-plots.csv", header =T, sep = ",", dec =".")
# plots: Drei Arten der Wolkenmasierung: 1) csplus 2) s2cp 3) scl
# Drei Rohwert-Spalten (cloud_mean_*, jeweils 0–1):  Anteil wolkiger Pixel im Plot laut jeweiliger Methode. Damit kannst du in R mit dplyr eigene Schwellenwerte testen, ohne neu exportieren zu müssen:
# Majority-Vote-Flag (cloud_flag_majority): Schlägt an, wenn ≥2 von 3 Methoden den Plot als wolkig einordnen. Das ist konservativer als OR (weniger Datenverlust) und strenger als AND. Guter Startpunkt für die Analyse.


# ------------------ compare diff. types of cloud classification ---------------

nrow(plots[plots$cloud_flag_csplus==1, ])/nrow(plots) # laut cloudscore plus 31,5% bewölkt
nrow(plots[plots$cloud_flag_s2cp==1, ])/nrow(plots) # laut s2cp plus 33,7% bewölkt
nrow(plots[plots$cloud_flag_scl==1, ])/nrow(plots) # laut scl plus 34,3% bewölkt
nrow(plots[plots$cloud_flag_majority==1, ])/nrow(plots) # majority flag bei 33,7 %
# noch ergänzen: Diskrepanz; wie oft schlägt s2cp an und csplus nicht?
# eigenen Algorithmus? nach Rot-Werten gehen? 


# ----- CLOUDLESS: new dataframe without clouds -----

cloudless <- plots %>% filter(cloud_flag_majority == 0)
# --- Radikales cloudless ---- wenn einer der drei Wolkenmaskierungen anschlägt, raus
cloudless <- plots %>% filter(cloud_flag_majority == 0, cloud_flag_csplus == 0, cloud_flag_scl == 0, cloud_flag_s2cp == 0)
1-nrow(cloudless)/nrow(plots) #37% filtered out

# ---------- Formales, Datum, Struktur ------------------

cloudless$date <- as.POSIXct(cloudless$date,  format = "%Y-%m-%d", tz = "UTC"); cloudless$date <- as.Date(cloudless$date)
cloudless$plot_id <- as.factor(cloudless$plot_id); cloudless$LULC1 <- as.factor(cloudless$LULC1); cloudless$LULC2 <- as.factor(cloudless$LULC2);
str(cloudless); summary(cloudless)
cloudless <- cloudless[,-c(15:21)]
write.csv(cloudless, "R Dataframes/cloudless.csv", row.names =T)
?write.csv

# How many observations per LULC2 per month? (avoid single observation bias)

obs_count <- cloudless %>%
  mutate( year_month = floor_date(date, "month")) %>%
  group_by(LULC2, year_month) %>%
  summarise(
    n_obs = n(),
    .groups = "drop")



# --------- Wolken betrachten in Rohdaten ----------------
# Bewölkung nach Monat? Saisonales Muster?


cloud_seasonal <- plots %>%
  mutate(month = month(date, label = TRUE)) %>%
  group_by(month) %>%
  summarise(
    rate_s2cp     = mean(cloud_flag_s2cp == 1,            na.rm = TRUE),
    rate_csplus   = mean(cloud_flag_csplus == 1,          na.rm = TRUE),
    rate_scl      = mean(cloud_flag_scl == 1,             na.rm = TRUE),
    rate_majority = mean(cloud_flag_majority == 1,  na.rm = TRUE),
    n             = n()
  )


cloud_seasonal %>%
  pivot_longer(cols = starts_with("rate_"), 
               names_to = "method", values_to = "flag_rate") %>%
  ggplot(aes(x = month, y = flag_rate, color = method, group = method)) +
  geom_line(linewidth = 0.8) +
  geom_point(size = 2) +
  scale_y_continuous(labels = scales::percent) +
  scale_color_manual(
    values = c("rate_s2cp"     = "#e76f51",
               "rate_csplus"   = "#2a9d8f",
               "rate_scl"      = "#8ecae6",
               "rate_majority" = "#264653"),
    name = "Methode"
  ) +
  labs(
    title = "Saisonales Bewölkungsmuster (alle Plots, 2015–2024)",
    x = "Monat", y = "Anteil geflaggter Szenen"
  ) +
  theme_bw()


# 2. Fehlende Werte nach Jahr (gibt es besonders schlechte Jahre?)
wolken_nach_jahr <- plots %>%
  mutate(year = year(date)) %>%
  group_by(year) %>%
  summarise(pct_cloudy = round(100 * mean(cloud_flag_majority == 1), 1))



