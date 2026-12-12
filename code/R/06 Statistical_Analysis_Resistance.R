# GEE Code: https://code.earthengine.google.com/ff0a87557c481df06cb8d52940fdab8c?hl=de
# hier der eigentliche Statistikteil
# 14.04.2017 - 30.03.2026 = 3273 Tage

setwd("C:/Users/Ameli/OneDrive - TUM/Unidokumente/Master/Module/R/Tunesien")
library(lubridate); library(dplyr); library(tidyverse); library(ggplot2)

# ----- 0. Settings GGplot ---------------
col.ar <- "#E69F00"; col.for <- "#2C9C1C"; col.af <- "#BE52C9" 
col.nat <- "#3BA9B5"; col.pin <- "#477D23"; col.euc <- "#9DC932"; col.ol1 <- "#884BC4"; col.ol2 <- "#B54328" 
scale.col.lulc1 <- c("forest" = col.for, "arable" = col.ar, "agroforestry" = col.af)
# in der Form zu ggplot: scale_color_manual(values = scale.col.lulc1, name = "LULC class") +
scale.col.lulc2 <- c("Natural Forest" = col.nat, "Arable" = col.ar, "Olive1" = col.ol1, "Olive2" = col.ol2, "E. sideroxylon" = col.euc, "Pinus halepensis" = col.pin)
# in der Form zu ggplot: scale_color_manual(values = scale.col.lulc2, name = "LULC group") +

# 0. Eigenes Theme speichern
theme <- theme(plot.title = element_text(size = 20), legend.position = "bottom", 
               axis.text.x = element_text(angle = 45, hjust = 1, size = 15), axis.text.y = element_text(size = 15),
               axis.title = element_text(size = 16), legend.title = element_text(size = 14), legend.text = element_text(size = 13))
# oder theme(text=element_text(size=16,  family="serif"))

# -------- 1.1 Dataframes laden 
comp <- read.table("R Dataframes/comp-vi-lst-spei.csv", header = T, sep = ",", dec ="."); str(comp)
lst <- read.table("R Dataframes/lst.csv", header = T, sep = ",", dec =".")
spei <- read.table("R Dataframes/spei-all.csv", header = T, sep = ",", dec =".")

# -------1.2 Formales, Struktur, Datum umwandeln -----------------------------------
comp$month <- as.POSIXct(comp$month,  format = "%Y-%m-%d", tz = "UTC"); comp$month <- as.Date(comp$month)
comp <- comp %>% rename(id = plot_id)
comp$id <- as.factor(comp$id); comp$LULC1 <- as.factor(comp$LULC1); comp$LULC2 <- as.factor(comp$LULC2);
str(comp); 
spei_alle$date <- as.Date(spei_alle$date, format = "%Y-%m-%d")
spei$month <- as.POSIXct(spei$month,  format = "%Y-%m-%d", tz = "UTC"); 
spei$month <- as.Date(spei$month)
str(spei_alle)


# 
# # Vergleich von Mean und Median
# par(mfrow=c(2,1), mar = c(2,3,1,1))
# hist(comp$mean_SAVI, breaks = 800, xlim = c(0.1, 1.5))
# hist(comp$median_SAVI, breaks = 800, xlim = c(0.1, 1.5))
# 
# hist(comp2$median_NDMI, breaks = 500, xlim = c(-0.4,0.6))
# hist(comp$median_NDMI, breaks = 500, xlim = c(-0.4,0.6))
# hist(plots$mean_NDMI, breaks = 800)
# hist(plots3$mean_NDMI, breaks = 800)
hist(spei_alle$spei48, breaks = 100)



# ---------2. STATISTIK -------------------
# ----2.1 Autokorrelation prüfen -----
install.packages("nlme")
library(nlme)

# Erst naives lineares Modell
model_naive <- lm(savi ~ ndmi, data = comp)
# Residuen auf Autokorrelation prüfen
acf.n.s <- acf(residuals(model_naive))  # sollte nach Lag 0 nahe 0 sein

# Wenn bei Lag 1 noch ein großer Wert steht: Autokorrelation vorhanden
# Problem: Autokorrelation und Pseudoreplikation


# ----2.2 Normalverteilung prüfen ---------
install.packages("ggpubr")
library(ggpubr)
ggqqplot(comp$savi)
shapiro <- comp %>%
  group_by(plot_id) %>%
  summarise(
    p_ndmi = shapiro.test(ndmi)$p.value,
    p_savi = shapiro.test(savi)$p.value)
shapiro.test(comp$savi)
ggqqplot(comp$ndmi)
write.csv(shapiro, "R Dataframes/Shapiro NDMI und SAVI.csv", row.names = F)
shapiro$ndmi_proc <- shapiro$p_ndmi*100
shapiro$savi_proc <- shapiro$p_savi*100

# ------ 2.3 Scatterplots ---------

ggplot(comp, aes(x = lst, y = spei_12, color = LULC1)) +
  geom_point() +
  scale_color_manual(values= scale.col.lulc1, name = "LULC Class") +
  labs(title = "SPEI_12 and SAVI per LULC Class", 
    x = "SPEI_12", y = "SAVI") +
  theme_light() + theme(plot.title = element_text(size = 20), legend.position = "right", 
                        axis.text.x = element_text(size = 15), axis.text.y = element_text(size = 15),
                        axis.title = element_text(size = 16), legend.title = element_text(size = 14), legend.text = element_text(size = 12))

str(comp)
# Boxplot
ggplot(comp, aes(x = LULC1, y = spei_12, fill = LULC1)) +
  geom_boxplot(notch = F) +
  scale_fill_manual(values= scale.col.lulc1, name = "LULC Class") +
  labs(
    title = "",
    x = "LULC1",
    y = "SAVI (Median)") +
   theme_light()

# ---- Untersuchung Gruppenvergleich Dürre ----
str(comp)
?filter
# Dürre vs. Normal klassifizieren
drought_comparison <- comp %>% filter(
  (date >= "2018-07-01" & date <= "2020-06-30") | 
    (date >= "2022-07-01" & date <= "2023-06-30") |
    (date >= "2024-05-01" & date <= "2025-04-30"))

drought_comparison <- drought_comparison %>% mutate(
    drought_class = case_when(
      date <= "2021-01-01" ~ "good conditions",
      date >= "2021-01-01" ~ "drought conditions"))

drco2 <- drought_comparison %>% 
  group_by(date, LULC1) %>%
  summarise(anom_ndmi = mean(ndmi_anom), anom_savi = mean(savi_anom), .groups = "drop")


# NDMI-Anomalie in Dürre vs. Normal pro Klasse
# gute Zeit: 07/2018 - 06/2020 (24 Monate) vs Dürrezeit 07/2022-06/2023 & 05/2024-04/2025 (zweimal ein Jahr)
drought_response <- comp %>%
  filter(drought_class %in% c("moderate_drought", "normal")) %>%
  group_by(LULC1, plot_id, drought_class) %>%
  summarise(
    mean_ndmi_anom = mean(ndmi_anom, na.rm = TRUE),
    .groups = "drop")

drco2 <- drought_comparison %>% 

# Unterschied Dürre minus Normal pro Plot
drought_effect <- drought_response %>%
  pivot_wider(names_from = drought_class,
              values_from = mean_ndmi_anom) %>%
  mutate(drought_effect = moderate_drought - normal)

# Kruskal-Wallis: Unterscheiden sich Klassen im drought_effect?
kruskal.test(drought_effect ~ class, data = drought_effect)



# --------- 4. Resistance -----------------

# länger Zeitraum Aug/18–Jul/20 & Jan/23–Dez/2024
# ── 1. Perioden definieren ─────────────────────────────────────────────────────
good_start    <- as.Date("2018-06-01")
good_end      <- as.Date("2021-05-31")
drought_start <- as.Date("2022-11-01")
drought_end   <- as.Date("2025-10-31")

# ── 2. Filtern und labeln ──────────────────────────────────────────────────────
good_period <- comp %>%
  filter(date >= good_start & date <= good_end) %>%
  mutate(month = month(date))

drought_period <- comp %>%
  filter(date >= drought_start & date <= drought_end) %>%
  mutate(month = month(date))

# ── 3. Monatsmittel pro Plot und Kalendermonat ─────────────────────────────────
# Da jede Periode 24 Monate umfasst, kommt jeder Kalendermonat zweimal vor.
# Wir mitteln innerhalb der Periode bevor wir joinen.
good_monthly <- good_period %>%
  group_by(plot_id, LULC1, LULC2, month) %>%
  summarise(
    savi_good  = mean(savi, na.rm = TRUE),
    ndmi_good  = mean(ndmi, na.rm = TRUE),
    n_good     = sum(!is.na(savi)),
    .groups    = "drop"
  )

drought_monthly <- drought_period %>%
  group_by(plot_id, month) %>%
  summarise(
    savi_drought = mean(savi, na.rm = TRUE),
    ndmi_drought = mean(ndmi, na.rm = TRUE),
    n_drought    = sum(!is.na(savi)),
    .groups      = "drop"
  )

# ── 4. Gut- und Dürreperiode zusammenführen ────────────────────────────────────
comparison <- good_monthly %>%
  left_join(drought_monthly, by = c("plot_id", "month"))

# ── 5. Resistance berechnen ────────────────────────────────────────────────────
# Formel: VI_gut / |VI_dürre - VI_gut|
# Hohe Werte = resistent (Dürreperiode ähnlich wie Gutperiode)
# Niedrige Werte = vulnerabel (starker Rückgang während Dürre)
comparison <- comparison %>%
  mutate(
    resistance_savi = savi_good  / abs(savi_drought  - savi_good),
    resistance_ndmi = ndmi_good  / abs(ndmi_drought  - ndmi_good)
  )
quantile(comparison$resistance_savi, 0.25, na.rm = TRUE)
# ── 6. Ausreißer entfernen (IQR-basiert, robuster als harte Grenzen) ───────────
cap_outliers <- function(x, mult = 4) {
  q25   <- quantile(x, 0.25, na.rm = TRUE)
  q75   <- quantile(x, 0.75, na.rm = TRUE)
  iqr   <- q75 - q25
  lower <- q25 - mult * iqr
  upper <- q75 + mult * iqr
  ifelse(x < lower | x > upper, NA_real_, x)
}

comparison <- comparison %>%
  mutate(
    resistance_savi = cap_outliers(resistance_savi),
    resistance_ndmi = cap_outliers(resistance_ndmi)
  )

# Überblick: wie viele NA pro Monat?
comparison %>%
  summarise(
    n_total     = n(),
    na_savi     = sum(is.na(resistance_savi)),
    na_ndmi     = sum(is.na(resistance_ndmi)),
    pct_na_savi = round(100 * na_savi / n_total, 1)
  )

# ── 7. Speichern (monatliche Plotwerte) ────────────────────────────────────────
write.csv(comparison,
          "R Dataframes/Resistance monthly plotwise.csv",
          row.names = FALSE)

# ── 8. Pro Plot aggregieren ────────────────────────────────────────────────────
resistance <- comparison %>%
  group_by(plot_id, LULC1, LULC2) %>%
  summarise(
    res_savi_med  = median(resistance_savi, na.rm = TRUE),
    res_savi_mean = mean(resistance_savi,   na.rm = TRUE),
    res_savi_sd   = sd(resistance_savi,     na.rm = TRUE),
    res_ndmi_med  = median(resistance_ndmi, na.rm = TRUE),
    res_ndmi_mean = mean(resistance_ndmi,   na.rm = TRUE),
    res_ndmi_sd   = sd(resistance_ndmi,     na.rm = TRUE),
    n_months      = sum(!is.na(resistance_savi)),
    .groups       = "drop"
  )

write.csv(resistance,
          "R Dataframes/Resistance plotwise.csv",
          row.names = FALSE)

# ── 9. Boxplot ─────────────────────────────────────────────────────────────────
resistance %>%
  pivot_longer(cols = c(res_savi_med, res_ndmi_med),
               names_to  = "index",
               values_to = "resistance") %>%
  mutate(
    index = recode(index,
                   "res_savi_med" = "SAVI",
                   "res_ndmi_med" = "NDMI"),
    LULC2 = factor(LULC2, levels = c("Arable", "Olive1", "Olive2",
                                     "Natural Forest", "Pinus halepensis",
                                     "E. sideroxylon"))
  ) %>%
  ggplot(aes(x = LULC2, y = resistance, fill = LULC2)) +
  geom_boxplot(outlier.shape = 21, outlier.size = 1.5, alpha = 0.95) +
  geom_jitter(width = 0.15, size = 1.5, alpha = 0.5) +
  facet_wrap(~ index) +
  geom_hline(yintercept = 1, linetype = "dashed", color = "gray40") +
  scale_fill_manual(values = scale.col.lulc2) +
  scale_y_continuous(breaks = seq(-5, 35, by = 5), limits = c(-5, 30)) +
  labs(x     = NULL,
       y     = "Resistance index",
       fill  = NULL,
       title = "Drought Resistance by LULC Group") +
  theme_minimal(base_size = 14) +
  theme(
    legend.position = "none",
    axis.text.x     = element_text(angle = 20, hjust = 0.5),
    axis.text       = element_text(size = 12),
    axis.title      = element_text(size = 14),
    strip.text      = element_text(size = 14),
    plot.title      = element_text(size = 17)
  )

