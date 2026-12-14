# raw data from GEE --> filter out clouds
# 01.04.2017 - 30.11.2026 = 3531 days
getwd()
library(lubridate); library(tidyverse); library(dplyr); library(tidyr)

plots <- read.table("data/raw/GEE/VI-plots.csv", header =T, sep = ",", dec =".")
# Three kinds of cloud masking: 1) csplus 2) s2cp 3) scl
# Majority-Vote-Flag (cloud_flag_majority) set to 1 if ≥2 of 3 methods categorise plot as cloudy.  

# ------------------ Comparison of cloudmasking methods ---------------

nrow(plots[plots$cloud_flag_csplus==1, ])/nrow(plots) # according to cloudscore plus: 31% cloudy
nrow(plots[plots$cloud_flag_s2cp==1, ])/nrow(plots)  # according to scp: 31,2% cloudy
nrow(plots[plots$cloud_flag_scl==1, ])/nrow(plots) # according to scl: 34% cloudyt
nrow(plots[plots$cloud_flag_majority==1, ])/nrow(plots) # majority flag bei 32,5 %

# ----- CLOUDLESS: new df without clouds -----

cloudless <- plots %>% filter(cloud_flag_majority == 0)
# --- Radikales cloudless ---- wenn einer der drei Wolkenmaskierungen anschlägt, raus
cloudless <- plots %>% filter(cloud_flag_majority == 0, cloud_flag_csplus == 0, cloud_flag_scl == 0, cloud_flag_s2cp == 0)
1-nrow(cloudless)/nrow(plots) #37% filtered out

# ---------- Formales, Datum, Struktur ------------------

cloudless$date <- as.POSIXct(cloudless$date,  format = "%Y-%m-%d", tz = "UTC"); cloudless$date <- as.Date(cloudless$date)
cloudless$plot_id <- as.factor(cloudless$plot_id); cloudless$LULC1 <- as.factor(cloudless$LULC1); cloudless$LULC2 <- as.factor(cloudless$LULC2);
str(cloudless); summary(cloudless)
cloudless <- cloudless[,-c(15:21)]
write.csv(cloudless, "data/temp/cloudless.csv", row.names =T)

# How many observations per LULC2 per month? (avoid single observation bias)

obs_count <- cloudless %>%
  mutate( year_month = floor_date(date, "month")) %>%
  group_by(LULC2, year_month) %>%
  summarise(
    n_obs = n(),
    .groups = "drop")



# --------- Examine cloud patterns and trends: saisonal pattern? ----------------


cloud_seasonal <- plots %>%
  mutate(month = month(date, label = TRUE)) %>%
  group_by(month) %>%
  summarise(
    rate_s2cp     = mean(cloud_flag_s2cp == 1,            na.rm = TRUE),
    rate_csplus   = mean(cloud_flag_csplus == 1,          na.rm = TRUE),
    rate_scl      = mean(cloud_flag_scl == 1,             na.rm = TRUE),
    rate_majority = mean(cloud_flag_majority == 1,  na.rm = TRUE),
    n             = n())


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
    name = "Method"
  ) +
  labs(
    title = "Seasonal Cloud Cover (AOI): 2017-2026",
    x = "Month", y = "Share of cloud-flagged scenes"
  ) +
  theme_bw()


# ----------------------------------------------------------------------------


