# hier nur csv und dataframes erstellen und exportieren
# nur aggregieren

setwd("C:/Users/Ameli/OneDrive - TUM/Unidokumente/Master/Module/R/Tunesien")
getwd()

library(lubridate); library(dplyr); library(tidyverse); library(ggplot2)

cloudless <- read.table("R Dataframes/cloudless.csv", header =T, sep = ",", dec =".")
spei_all <- read.table("spei_all.csv", header = T, sep = ",", dec =".")
str(cloudless)
str(spei_all)

# ------- 0. Formales, Struktur, Datum umwandeln -----------------------------------
cloudless$date <- as.POSIXct(cloudless$date,  format = "%Y-%m-%d", tz = "UTC"); cloudless$date <- as.Date(cloudless$date)
cloudless$plot_id <- as.factor(cloudless$plot_id); cloudless$LULC1 <- as.factor(cloudless$LULC1); cloudless$LULC2 <- as.factor(cloudless$LULC2);
spei_all$date <- as.POSIXct(spei_all$date,  format = "%Y-%m-%d", tz = "UTC"); spei_all$date <- as.Date(spei_all$date)


# ----- 0. Einstellungen GGplot ---------------
scale.col.lulc1 <- c("Forest" = col.for, "Arable" = col.ar, "Agroforestry" = col.af)
# in der Form zu ggplot: scale_color_manual(values = scale.col.lulc1, name = "LULC class") +
scale.col.lulc2 <- c("Natural Forest" = col.nat, "Arable" = col.ar, "Olive1" = col.ol1, "Olive2" = col.ol2, "E. sideroxylon" = col.euc, "Pinus halepensis" = col.pin)
# in der Form zu ggplot: scale_color_manual(values = scale.col.lulc2, name = "LULC group") +
col.ar <- "#E69F00"; col.for <- "#2C9C1C"; col.af <- "#BE52C9" 
col.nat <- "#3BA9B5"; col.pin <- "#477D23"; col.euc <- "#9DC932"; col.ol1 <- "#884BC4"; col.ol2 <- "#B54328" 
# Eigenes theme speichern
theme <- theme(plot.title = element_text(size = 20), legend.position = "bottom", 
               axis.text.x = element_text(angle = 45, hjust = 1, size = 15), axis.text.y = element_text(size = 15),
               axis.title = element_text(size = 16), legend.title = element_text(size = 14), legend.text = element_text(size = 13))
# oder theme(text=element_text(size=16,  family="serif"))

# ---- 1. Monatskomposite: alle Observations aggregieren ----
comp <- cloudless %>%
  mutate(date = floor_date(date, "month")) %>%
  group_by(date,  plot_id, LULC1, LULC2) %>%
  summarise(savi = mean(median_SAVI, na.rm = TRUE), ndmi = mean(median_NDMI, na.rm = T))
# comp <- comp %>% rename (date = month)
comp$plot_id <- as.numeric(as.character(comp$plot_id))

comp$date <- as.POSIXct(comp$date,  format = "%Y-%m-%d", tz = "UTC"); comp$date <- as.Date(comp$date)
#comp$month <- as.Date(comp$month, format = "%d.%m.%Y")

# Add soil, slope and elevation
soil_elev <- read.table("elevation_soil_AOI.csv", header =T, sep = ";", dec =".")
soil_elev <- soil_elev %>% rename(plot_id = plot.id)
comp <- merge(comp, soil_elev, by = "plot_id", all = T)


# ---- 1.1. mit SPEI zusammenführen ----
spei_all$spei6[spei_all$date == "2022-12-01"] <- -1.903 #correct inf-value manually
spei <- spei_all %>% filter(date >= "2017-05-01")
comp <- merge(comp, spei, by = "date", all = T)
comp <- comp %>% mutate(year = year(date),mon = month(date))
write.csv(comp, "R Dataframes/monthly-comp.csv", row.names = F)

# ---- Saisonale & Monatliche Betrachtungen
# ---- SPEI ---
spei <- spei %>% mutate(year = year(date),mon = month(date))
write.csv(spei, "Klimadateien R/spei_alle.csv", row.names = F)
spei$date <- as.Date(spei$date)
spei1bis18.monthly <- spei %>% 
  mutate(month = month(date)) %>%
  group_by(month) %>%
  summarise(spei1 = mean(spei1), spei2 = mean(spei2), spei3 = mean(spei3), spei4 = mean(spei4),
            spei5 = mean(spei5), spei6 = mean(spei6), spei7 = mean(spei7), spei8 = mean(spei8), 
            spei9 = mean(spei9), spei10 = mean(spei10), spei11 = mean(spei11), 
            spei12 = mean(spei12), spei18 = mean(spei18), 
            .groups = "drop")
str(spei)
write.csv(spei1bis18.monthly, "R Dataframes/Mittlerer Jahresgang SPEI1 bis SPEI18.csv")

spei <- spei %>%
  mutate(month = format(date, "%m"))  # "01", "02", ..., "12"
spei_long <- spei %>%
  pivot_longer(cols = starts_with("spei"),
               names_to = "scale",
               values_to = "value")
spei_clim <- spei_long %>%
  group_by(month, scale) %>%
  summarise(mean_spei = mean(value, na.rm = TRUE), .groups = "drop")

ggplot(spei_clim, (aes(x = month, y = mean_spei, color = scale, group = scale))) +
  geom_line() +
  theme_minimal()


# ---- 2. Jahreszeiten und Desaisonalisierung ----

# Jahresmittel 
avg.values <- comp %>% group_by(LULC1) %>% 
  summarise(savi = mean(savi), ndmi = mean(ndmi), savi_anom = mean(savi_anom), ndmi_anom = mean(ndmi_anom))



# ---- 2.1 Aggregieren nach Jahreszeit ----
# Sommer (Juni, Juli, Aug), Herbst (Sep, Okt, Nov), Winter (Dez, Jan, Feb), Frühling (Mrz, April, Mai)
cloudless <- cloudless %>%
  mutate(
    mon = month(date),
    season = case_when(mon %in% c(12, 1, 2)  ~ "Winter", mon %in% c(3, 4, 5) ~ "Spring", 
                       mon %in% c(6, 7, 8)   ~ "Summer", mon %in% c(9, 10, 11) ~ "Autumn"))
cloudless <- cloudless %>%
  mutate(season = factor(season, levels = c("Spring", "Summer", "Autumn", "Winter")))

# --- 2.2 Desaisonalisieren ----
comp <- comp %>%
  group_by(plot_id, mon) %>%
  mutate(
    # Langjähriger Monatsmittelwert
    savi_clim = mean(savi, na.rm = TRUE),
    ndmi_clim = mean(ndmi, na.rm = TRUE),
    
    # Anomalie = Abweichung vom klimatologischen Mittelwert
    savi_anom = savi - savi_clim,
    ndmi_anom = ndmi - ndmi_clim) %>%
  ungroup()


# ---- 3. NDMI und SAVI ----------------
# ---- 3.1. pro LULC über die neun Jahre (monatlich aggregiert) -----
# Vegetationsindizes per LULC pro Monat
grouped_LuLC1_VI <- comp %>% 
  mutate(month = floor_date(date, "month")) %>%
  group_by(month, LULC1) %>%
  summarise(savi = mean(savi, na.rm = TRUE), ndmi = mean(ndmi, na.rm = T),
           savi_anom = mean(savi_anom, na.rm = TRUE), ndmi_anom = mean(ndmi_anom, na.rm = T),.groups = "drop")

grouped_LuLC2_VI <- comp %>% 
  mutate(month = floor_date(date, "month")) %>%
  group_by(month, LULC2) %>%
  summarise(savi = mean(savi, na.rm = TRUE), ndmi = mean(ndmi, na.rm = T),
            savi_anom = mean(savi_anom, na.rm = TRUE), ndmi_anom = mean(ndmi_anom, na.rm = T),.groups = "drop")
write.csv(grouped_LuLC1_VI, "R Dataframes/grouped_LuLC1_VI.csv", row.names = F); write.csv(grouped_LuLC2_VI, "R Dataframes/grouped_LuLC2_VI.csv", row.names = F)

# ----- 4. Jahresmittel ---
# Jahresmittel sind verzerrt, weil: 2017 → startet im April → Frühling + Sommer fehlen teilweise
# 2026 → endet im April → enthält nur „gute“ Vegetationsmonate
# Hydrologisches / Vegetationsjahr verwenden (April–März)
# April eines Jahres bis März des nächsten Jahres als „ein Jahr“ definieren
# ---- 4.1 Jahresmittel (Hydrojahr) SAVI und NDMI pro LULC ----
grouped_LuLC1_VI <- grouped_LuLC1_VI %>%
  mutate(year = year(month),
         mon = month(month),
         hydro_year = ifelse(mon >= 4, year, year - 1))
avg.annual.vi.hydro1 <- grouped_LuLC1_VI %>%
  group_by(hydro_year, LULC1) %>%
  summarise(
    savi = mean(savi, na.rm = TRUE),
    ndmi = mean(ndmi, na.rm = TRUE),
    .groups = "drop")
grouped_LuLC2_VI <- grouped_LuLC2_VI %>%
  mutate(year = year(month),
         mon = month(month),
         hydro_year = ifelse(mon >= 4, year, year - 1))
avg.annual.vi.hydro2 <- grouped_LuLC2_VI %>%
  group_by(hydro_year, LULC2) %>%
  summarise(
    savi = mean(savi, na.rm = TRUE),
    ndmi = mean(ndmi, na.rm = TRUE),
    .groups = "drop")
avg.annual.vi.hydro1 <- avg.annual.vi.hydro1[-c(28,29,30),] # April 2026 wäre eine "neues" Jahr
avg.annual.vi.hydro2 <- avg.annual.vi.hydro2[-c(55:60),]
write.csv(avg.annual.vi.hydro1, "R Dataframes/Jahresmittel VI hydrologisches Jahr LULC1.csv", row.names = F)
write.csv(avg.annual.vi.hydro2, "R Dataframes/Jahresmittel VI hydrologisches Jahr LULC2.csv", row.names = F)

# -----5. Jahresgang -----
# ------ 5.1 Jahresgang NDMI und SAVI pro LULC -------
one.year_avg.savi.ndmi.lulc1 <- grouped_LuLC1_VI %>%
  mutate(month2 = month(month, label = T)) %>%
  group_by(month2, LULC1) %>%
  summarise(savi = mean(savi, na.rm = TRUE), ndmi = mean(ndmi, na.rm = T))
one.year_avg.savi.ndmi.lulc2 <- grouped_LuLC2_VI %>%
  mutate(month2 = month(month, label = T)) %>%
  group_by(month2, LULC2) %>%
  summarise(savi = mean(savi, na.rm = TRUE), ndmi = mean(ndmi, na.rm = T))


# ---- 6. Plotebene -----
# NDMI und SAVI pro plot-id (48 Zeilen) 
plot_VI <- cloudless %>%
  group_by(plot_id, LULC1, LULC2) %>%
  summarise(
    ndmi = mean(median_NDMI, na.rm = T),
    savi = mean(median_SAVI, na.rm = T))
write.csv(plot_VI, "R Dataframes/plot_VI.csv", row.names = F)


 



