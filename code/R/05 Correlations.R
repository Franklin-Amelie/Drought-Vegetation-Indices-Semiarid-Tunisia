# Einzelne Korrelationen

setwd("C:/Users/Ameli/OneDrive - TUM/Unidokumente/Master/Module/R/Tunesien")
library(lubridate); library(dplyr); library(tidyverse); library(ggplot2)
comp <- read.table("R Dataframes/monthly-comp.csv", header = T, sep = ",", dec ="."); str(comp)

# -------1. Formales, Struktur, Datum umwandeln -----------------------------------
comp$date <- as.POSIXct(comp$date,  format = "%Y-%m-%d", tz = "UTC"); comp$date <- as.Date(comp$date)
comp$plot_id <- as.factor(comp$plot_id); comp$LULC1 <- as.factor(comp$LULC1); comp$LULC2 <- as.factor(comp$LULC2);
str(comp)
names <- c("rs_s01","rs_s02","rs_s03","rs_s04", "rs_s05","rs_s06","rs_s07","rs_s08", "rs_s09","rs_s10", "rs_s11", "rs_s12","rs_s18","rs_s24","rs_s36", "rs_s48")


# einzelne SPEI Korrelationen 
# 3 LULC1 * 12 Monate * 2 Indizes = 72 Boxplots

# --------- 2.  DMI und SAVI plotwise ---------------
korr.savi.ndmi <- comp %>%
  group_by(plot_id, LULC2) %>%
  summarise(
    rp_savi.ndmi = cor(savi, ndmi, 
                       method = "pearson", use = "pairwise.complete.obs"),
    rs_savi.ndmi = cor(savi, ndmi, 
                       method = "spearman", use = "pairwise.complete.obs"),
    rp_savi_a.ndmi_a = cor(savi_anom, ndmi_anom, 
                         method = "pearson", use = "pairwise.complete.obs"),
    rs_savi_a.ndmi_a = cor(savi_anom, ndmi_anom, 
                         method = "spearman", use = "pairwise.complete.obs"),
    # rp_savi.lst = cor(savi, lst, 
    #                   method = "pearson", use = "pairwise.complete.obs"),
    # rs_savi.lst = cor(savi, lst, 
    #                   method = "spearman", use = "pairwise.complete.obs"),
    # rp_lst.ndmi = cor(lst, ndmi, 
    #                   method = "pearson", use = "pairwise.complete.obs"),
    # rs_lst.ndmi = cor(lst, ndmi, 
    #                   method = "spearman", use = "pairwise.complete.obs"),
    # n = sum(!is.na(ndmi) & !is.na(lst)),
    .groups = "drop"
  )
write.csv(korr.savi.ndmi, "R Dataframes/Korrelationen/korr_ndmi_savi.csv", row.names = F)
# ------ 3. SAVI/NDMI und SPEI-Zeitskalen -------
# ----- 3.1 SAVI-SPEI-Zeitskalen plotwise -----
str(comp)
korrelationen.savi.spei <- comp %>%
  group_by(plot_id, LULC1) %>%
  summarise(
    rs_s01 = cor(savi, spei1, 
                 method = "spearman", use = "pairwise.complete.obs"),
    rs_s02 = cor(savi, spei2, 
                 method = "spearman", use = "pairwise.complete.obs"),
    rs_s03 = cor(savi, spei3, 
                 method = "spearman", use = "pairwise.complete.obs"),
    rs_s04 = cor(savi, spei4, 
                 method = "spearman", use = "pairwise.complete.obs"),
    rs_s05 = cor(savi, spei5, 
                 method = "spearman", use = "pairwise.complete.obs"),
    rs_s06 = cor(savi, spei6, 
                 method = "spearman", use = "pairwise.complete.obs"),
    rs_s07 = cor(savi, spei7, 
                 method = "spearman", use = "pairwise.complete.obs"),
    rs_s08 = cor(savi, spei8, 
                 method = "spearman", use = "pairwise.complete.obs"),
    rs_s09 = cor(savi, spei9, 
                 method = "spearman", use = "pairwise.complete.obs"),
    rs_s10 = cor(savi, spei10, 
                 method = "spearman", use = "pairwise.complete.obs"),
    rs_s11 = cor(savi, spei11, 
                 method = "spearman", use = "pairwise.complete.obs"),
    rs_s12 = cor(savi, spei12, 
                 method = "spearman", use = "pairwise.complete.obs"),
    rs_s18 = cor(savi, spei18, 
                 method = "spearman", use = "pairwise.complete.obs"),
    rs_s24 = cor(savi, spei24, 
                 method = "spearman", use = "pairwise.complete.obs"),
    rs_s36 = cor(savi, spei36, 
                 method = "spearman", use = "pairwise.complete.obs"),
    rs_s48 = cor(savi, spei48, 
                 method = "spearman", use = "pairwise.complete.obs"),
    n = sum(!is.na(savi) & !is.na(spei1)),
    .groups = "drop"
  )
write.csv(korrelationen.savi.spei, "R Dataframes/Korrelationen/korr_savi-speis.csv", row.names = T)
str(korrelationen.savi.spei)

# SAVI anom/desaison
korrelationen.savi_anom.spei <- comp %>%
  group_by(plot_id, LULC1) %>%
  summarise(
    rs_s01 = cor(savi_anom, spei1, 
                 method = "spearman", use = "pairwise.complete.obs"),
    rs_s02 = cor(savi_anom, spei2, 
                 method = "spearman", use = "pairwise.complete.obs"),
    rs_s03 = cor(savi_anom, spei3, 
                 method = "spearman", use = "pairwise.complete.obs"),
    rs_s04 = cor(savi_anom, spei4, 
                 method = "spearman", use = "pairwise.complete.obs"),
    rs_s05 = cor(savi_anom, spei5, 
                 method = "spearman", use = "pairwise.complete.obs"),
    rs_s06 = cor(savi_anom, spei6, 
                 method = "spearman", use = "pairwise.complete.obs"),
    rs_s07 = cor(savi_anom, spei7, 
                 method = "spearman", use = "pairwise.complete.obs"),
    rs_s08 = cor(savi_anom, spei8, 
                 method = "spearman", use = "pairwise.complete.obs"),
    rs_s09 = cor(savi_anom, spei9, 
                 method = "spearman", use = "pairwise.complete.obs"),
    rs_s10 = cor(savi_anom, spei10, 
                 method = "spearman", use = "pairwise.complete.obs"),
    rs_s11 = cor(savi_anom, spei11, 
                 method = "spearman", use = "pairwise.complete.obs"),
    rs_s12 = cor(savi_anom, spei12, 
                 method = "spearman", use = "pairwise.complete.obs"),
    rs_s18 = cor(savi_anom, spei18, 
                 method = "spearman", use = "pairwise.complete.obs"),
    rs_s24 = cor(savi_anom, spei24, 
                 method = "spearman", use = "pairwise.complete.obs"),
    rs_s36 = cor(savi_anom, spei36, 
                 method = "spearman", use = "pairwise.complete.obs"),
    rs_s48 = cor(savi_anom, spei48, 
                 method = "spearman", use = "pairwise.complete.obs"),
    n = sum(!is.na(savi_anom) & !is.na(spei1)),
    .groups = "drop"
  )
write.csv(korrelationen.savi_anom.spei, "R Dataframes/Korrelationen/korr_savi_anom-speis.csv", row.names = T)

# Vergleich Pearson
korrelationen.savi_anom_pearson.spei <- comp %>%
  group_by(plot_id, LULC1) %>%
  summarise(
    rs_s01 = cor(savi_anom, spei1, 
                 method = "pearson", use = "pairwise.complete.obs"),
    rs_s02 = cor(savi_anom, spei2, 
                 method = "pearson", use = "pairwise.complete.obs"),
    rs_s03 = cor(savi_anom, spei3, 
                 method = "pearson", use = "pairwise.complete.obs"),
    rs_s04 = cor(savi_anom, spei4, 
                 method = "pearson", use = "pairwise.complete.obs"),
    rs_s05 = cor(savi_anom, spei5, 
                 method = "pearson", use = "pairwise.complete.obs"),
    rs_s06 = cor(savi_anom, spei6, 
                 method = "pearson", use = "pairwise.complete.obs"),
    rs_s07 = cor(savi_anom, spei7, 
                 method = "pearson", use = "pairwise.complete.obs"),
    rs_s08 = cor(savi_anom, spei8, 
                 method = "pearson", use = "pairwise.complete.obs"),
    rs_s09 = cor(savi_anom, spei9, 
                 method = "pearson", use = "pairwise.complete.obs"),
    rs_s10 = cor(savi_anom, spei10, 
                 method = "pearson", use = "pairwise.complete.obs"),
    rs_s11 = cor(savi_anom, spei11, 
                 method = "pearson", use = "pairwise.complete.obs"),
    rs_s12 = cor(savi_anom, spei12, 
                 method = "pearson", use = "pairwise.complete.obs"),
    rs_s18 = cor(savi_anom, spei18, 
                 method = "pearson", use = "pairwise.complete.obs"),
    rs_s24 = cor(savi_anom, spei24, 
                 method = "pearson", use = "pairwise.complete.obs"),
    rs_s36 = cor(savi_anom, spei36, 
                 method = "pearson", use = "pairwise.complete.obs"),
    rs_s48 = cor(savi_anom, spei48, 
                 method = "pearson", use = "pairwise.complete.obs"),
    n = sum(!is.na(savi_anom) & !is.na(spei1)),
    .groups = "drop"
  )
write.csv(korrelationen.savi_anom_pearson.spei, "R Dataframes/Korrelationen/korr_savi_anom-speis_PEARSON.csv", row.names = T)




# --- 3.2 NDMI-SPEI ----
# plotwise 
korrelationen.ndmi.spei <- comp %>%
  group_by(plot_id, LULC1) %>%
  summarise(
    rs_s01 = cor(ndmi, spei1, 
                 method = "spearman", use = "pairwise.complete.obs"),
    rs_s02 = cor(ndmi, spei2, 
                 method = "spearman", use = "pairwise.complete.obs"),
    rs_s03 = cor(ndmi, spei3, 
                 method = "spearman", use = "pairwise.complete.obs"),
    rs_s04 = cor(ndmi, spei4, 
                 method = "spearman", use = "pairwise.complete.obs"),
    rs_s05 = cor(ndmi, spei5, 
                 method = "spearman", use = "pairwise.complete.obs"),
    rs_s06 = cor(ndmi, spei6, 
                 method = "spearman", use = "pairwise.complete.obs"),
    rs_s07 = cor(ndmi, spei7, 
                 method = "spearman", use = "pairwise.complete.obs"),
    rs_s08 = cor(ndmi, spei8, 
                 method = "spearman", use = "pairwise.complete.obs"),
    rs_s09 = cor(ndmi, spei9, 
                 method = "spearman", use = "pairwise.complete.obs"),
    rs_s10 = cor(ndmi, spei10, 
                 method = "spearman", use = "pairwise.complete.obs"),
    rs_s11 = cor(ndmi, spei11, 
                 method = "spearman", use = "pairwise.complete.obs"),
    rs_s12 = cor(ndmi, spei12, 
                 method = "spearman", use = "pairwise.complete.obs"),
    rs_s18 = cor(ndmi, spei18, 
                 method = "spearman", use = "pairwise.complete.obs"),
    rs_s24 = cor(ndmi, spei24, 
                 method = "spearman", use = "pairwise.complete.obs"),
    rs_s36 = cor(ndmi, spei36, 
                 method = "spearman", use = "pairwise.complete.obs"),
    rs_s48 = cor(ndmi, spei48, 
                 method = "spearman", use = "pairwise.complete.obs"),
    n = sum(!is.na(ndmi) & !is.na(spei1)),
    .groups = "drop"
  )
write.csv(korrelationen.ndmi.spei, "R Dataframes/Korrelationen/korr_ndmi-speis.csv", row.names = T)

# NDMI desaison
korrelationen.ndmi_anom.spei <- comp %>%
  group_by(plot_id, LULC1) %>%
  summarise(
    rs_s01 = cor(ndmi_anom, spei1, 
                 method = "spearman", use = "pairwise.complete.obs"),
    rs_s02 = cor(ndmi_anom, spei2, 
                 method = "spearman", use = "pairwise.complete.obs"),
    rs_s03 = cor(ndmi_anom, spei3, 
                 method = "spearman", use = "pairwise.complete.obs"),
    rs_s04 = cor(ndmi_anom, spei4, 
                 method = "spearman", use = "pairwise.complete.obs"),
    rs_s05 = cor(ndmi_anom, spei5, 
                 method = "spearman", use = "pairwise.complete.obs"),
    rs_s06 = cor(ndmi_anom, spei6, 
                 method = "spearman", use = "pairwise.complete.obs"),
    rs_s07 = cor(ndmi_anom, spei7, 
                 method = "spearman", use = "pairwise.complete.obs"),
    rs_s08 = cor(ndmi_anom, spei8, 
                 method = "spearman", use = "pairwise.complete.obs"),
    rs_s09 = cor(ndmi_anom, spei9, 
                 method = "spearman", use = "pairwise.complete.obs"),
    rs_s10 = cor(ndmi_anom, spei10, 
                 method = "spearman", use = "pairwise.complete.obs"),
    rs_s11 = cor(ndmi_anom, spei11, 
                 method = "spearman", use = "pairwise.complete.obs"),
    rs_s12 = cor(ndmi_anom, spei12, 
                 method = "spearman", use = "pairwise.complete.obs"),
    rs_s18 = cor(ndmi_anom, spei18, 
                 method = "spearman", use = "pairwise.complete.obs"),
    rs_s24 = cor(ndmi_anom, spei24, 
                 method = "spearman", use = "pairwise.complete.obs"),
    rs_s36 = cor(ndmi_anom, spei36, 
                 method = "spearman", use = "pairwise.complete.obs"),
    rs_s48 = cor(ndmi_anom, spei48, 
                 method = "spearman", use = "pairwise.complete.obs"),
    n = sum(!is.na(ndmi_anom) & !is.na(spei1)),
    .groups = "drop"
  )
write.csv(korrelationen.ndmi_anom.spei, "R Dataframes/Korrelationen/korr_ndmi_anom-speis.csv", row.names = T)



# ------ 4. Cross Correlation --------
str(comp)
# ------ 4.1 CCF normal  ------
spei_cols <- c("spei1", "spei2", "spei3", "spei4", "spei5", "spei6",
               "spei7", "spei8", "spei9", "spei10", "spei11", "spei12",
               "spei18", "spei24", "spei36", "spei48")
# ------ 4.1.1 SAVI  ------
# ------ 4.1.1.1  plotwise --------
ccf_results <- comp %>%
  arrange(plot_id, date) %>%
  pivot_longer(cols = all_of(spei_cols), names_to  = "spei_scale",values_to = "spei") %>%
  group_by(plot_id, LULC2, spei_scale) %>%
  reframe({
    savi_vals <- savi
    spei_vals <- spei
        cc <- ccf(rank(spei_vals), rank(savi_vals),
              lag.max    = 12,
              plot       = FALSE,
              na.action  = na.pass)
        tibble(
      lag = as.numeric(cc$lag),
      r   = as.numeric(cc$acf)
    ) %>%
      filter(lag >= 0)  # SPEI führt, SAVI folgt
  })

ccf_results_plotwise <- ccf_results %>% 
  pivot_wider(names_from = spei_scale, values_from =  r)
write.csv(ccf_results_plotwise, "R Dataframes/Korrelationen/CCF SAVI SPEI plotwise.csv", row.names = F)


# ------ 4.1.1.2  LULC1 --------
ccf_class <- ccf_results %>%
  group_by(LULC1, spei_scale, lag) %>%
  summarise(r_mean = mean(r, na.rm = TRUE), .groups = "drop") %>%
  mutate(spei_scale = factor(spei_scale, levels = spei_cols))

# ccf_class <- ccf_class[,-c(5)]
ccf_class <- ccf_class %>%
  pivot_wider(
    names_from = spei_scale,
    values_from = r_mean)

write.csv(ccf_class, "R Dataframes/Korrelationen/CCF SAVI SPEI LULC1.csv", row.names = F)

# ------ 4.1.1.3  LULC2 --------
ccf_group <- ccf_results %>%
  group_by(LULC2, spei_scale, lag) %>%
  summarise(r_mean = mean(r, na.rm = TRUE), .groups = "drop") %>%
  mutate(spei_scale = factor(spei_scale, levels = spei_cols))

ccf_group <- ccf_group %>%
  pivot_wider(
    names_from = spei_scale,
    values_from = r_mean)

write.csv(ccf_group, "R Dataframes/Korrelationen/CCF SAVI SPEI LULC2.csv", row.names = F)

# ------ 4.1.2 NDMI  ------
# ------ 4.1.2.1  plotwise --------
ccf_results <- comp %>%
  arrange(plot_id, date) %>%
  pivot_longer(cols = all_of(spei_cols), names_to  = "spei_scale",values_to = "spei") %>%
  group_by(plot_id, LULC2, spei_scale) %>%
  reframe({
    ndmi_vals <- ndmi
    spei_vals <- spei
    cc <- ccf(rank(spei_vals), rank(ndmi_vals),
              lag.max    = 12,
              plot       = FALSE,
              na.action  = na.pass)
    tibble(
      lag = as.numeric(cc$lag),
      r   = as.numeric(cc$acf)
    ) %>%
      filter(lag >= 0)  # SPEI führt, NDMI folgt
  })

ccf_results_plotwise <- ccf_results %>% 
  pivot_wider(names_from = spei_scale, values_from =  r)
write.csv(ccf_results_plotwise, "R Dataframes/Korrelationen/CCF NDMI SPEI plotwise.csv", row.names = F)


# ------ 4.1.2.2  LULC1 --------
ccf_class <- ccf_results %>%
  group_by(LULC1, spei_scale, lag) %>%
  summarise(r_mean = mean(r, na.rm = TRUE), .groups = "drop") %>%
  mutate(spei_scale = factor(spei_scale, levels = spei_cols))

ccf_class <- ccf_class %>%
  pivot_wider(
    names_from = spei_scale,
    values_from = r_mean)

write.csv(ccf_class, "R Dataframes/Korrelationen/CCF NDMI SPEI LULC1.csv", row.names = F)

# ------ 4.1.2.3  LULC2 --------
ccf_group <- ccf_results %>%
  group_by(LULC2, spei_scale, lag) %>%
  summarise(r_mean = mean(r, na.rm = TRUE), .groups = "drop") %>%
  mutate(spei_scale = factor(spei_scale, levels = spei_cols))

ccf_group <- ccf_group %>%
  pivot_wider(
    names_from = spei_scale,
    values_from = r_mean)

write.csv(ccf_group, "R Dataframes/Korrelationen/CCF NDMI SPEI LULC2.csv", row.names = F)




# ------ 5 CCF desaison ------
# Game Changer: nicht den SPEI desaisonalisieren, sondern SAVI/NDMI !!!!
# Long format
comp_long <- comp %>%
  pivot_longer(cols = all_of(spei_cols),
               names_to = "spei_scale",
               values_to = "spei")

# ----- 5.1 SAVI -----
# ----- 5.1.1 plotwise ----

# 🔁 CCF pro Plot & SPEI-Skala
ccf_results_anom <- comp_long %>%
  arrange(plot_id, spei_scale, date) %>%
  group_by(plot_id, LULC1, LULC2, spei_scale) %>%
  reframe({
    
    # Zeitreihen extrahieren
    ndmi_vals <- ndmi_anom
    spei_vals <- spei
    savi_vals <- savi_anom
    
    # CCF berechnen
    cc <- ccf(rank(spei_vals), rank(savi_vals),
              lag.max = 12,
              plot = FALSE,
              na.action = na.pass)
    
    tibble(
      lag = as.numeric(cc$lag),
      r   = as.numeric(cc$acf)
    ) %>%
      filter(lag >= 0)   # nur 0–12 Monate
  })

ccf_results_anom %>% count(plot_id, spei_scale)

# Wide format
ccf_results_anom.wide <- ccf_results_anom %>%
  pivot_wider(
    names_from = spei_scale,
    values_from = r)
write.csv(ccf_results_anom.wide, "R Dataframes/Korrelationen/CCF Desaison SAVI plotwise.csv", row.names = F)

# ---- 5.1.2 SAVI pro LULC1 --------
ccf_class <- ccf_results_anom %>%
  group_by(LULC1, spei_scale, lag) %>%
  summarise(
    r_mean = mean(r, na.rm = TRUE),
    .groups = "drop")
# Wide format
ccf_class <- ccf_class %>%
  pivot_wider(
    names_from = spei_scale,
    values_from = r_mean)
write.csv(ccf_class, "R Dataframes/Korrelationen/CCF Desaison SAVI LULC1.csv", row.names = F)

# ---- 5.1.3 SAVI pro LULC2 ------
ccf_group <- ccf_results_anom %>%
  group_by(LULC2, spei_scale, lag) %>%
  summarise(
    r_mean = mean(r, na.rm = TRUE),
    .groups = "drop")
# Wide format
ccf_group <- ccf_group %>%
  pivot_wider(
    names_from = spei_scale,
    values_from = r_mean)
write.csv(ccf_group, "R Dataframes/Korrelationen/CCF Desaison SAVI LULC2.csv", row.names = F)


# ----- 5.2 NDMI -----
# ----- 5.2.1 plotwise ----

# 🔁 CCF pro Plot & SPEI-Skala
ccf_results_anom <- comp_long_anom %>%
  arrange(plot_id, spei_scale, date) %>%
  group_by(plot_id, LULC1, LULC2, spei_scale) %>%
  reframe({
    
    # Zeitreihen extrahieren
    ndmi_vals <- ndmi_anom
    spei_vals <- spei
    savi_vals <- savi_anom
    
    # CCF berechnen
    cc <- ccf(rank(spei_vals), rank(ndmi_vals),
              lag.max = 12,
              plot = FALSE,
              na.action = na.pass)
    
    tibble(
      lag = as.numeric(cc$lag),
      r   = as.numeric(cc$acf)
    ) %>%
      filter(lag >= 0)   # nur 0–12 Monate
  })

ccf_results_anom %>% count(plot_id, spei_scale)

# Wide format
ccf_results_anom.wide <- ccf_results_anom %>%
  pivot_wider(
    names_from = spei_scale,
    values_from = r)
write.csv(ccf_results_anom.wide, "R Dataframes/Korrelationen/CCF Desaison NDMI plotwise.csv", row.names = F)

# ---- 5.2.2 NDMI pro LULC1 --------
ccf_class <- ccf_results_anom %>%
  group_by(LULC1, spei_scale, lag) %>%
  summarise(
    r_mean = mean(r, na.rm = TRUE),
    .groups = "drop")
# Wide format
ccf_class <- ccf_class %>%
  pivot_wider(
    names_from = spei_scale,
    values_from = r_mean)
write.csv(ccf_class, "R Dataframes/Korrelationen/CCF Desaison NDMI LULC1.csv", row.names = F)

# ---- 5.2.3 NDMI pro LULC2 ------
ccf_group <- ccf_results_anom %>%
  group_by(LULC2, spei_scale, lag) %>%
  summarise(
    r_mean = mean(r, na.rm = TRUE),
    .groups = "drop")
# Wide format
ccf_group <- ccf_group %>%
  pivot_wider(
    names_from = spei_scale,
    values_from = r_mean)
write.csv(ccf_group, "R Dataframes/Korrelationen/CCF Desaison NDMI LULC2.csv", row.names = F)





# Heatmap Cross Correlation Time Lag (Korrelogramm)
ggplot(ccf_class, aes(x = lag, y = spei_num, fill = r_mean)) +
  geom_tile() +
  scale_fill_gradient2(low  = "#d73027", mid  = "white", high = "#1a9850", midpoint = 0, name = "Spearman r") +
  facet_wrap(~ LULC1, ncol = 3) +
  scale_x_continuous(breaks = 0:12) +
  scale_y_continuous(breaks = c(1,3,6,9,12,18,24,36,48)) +
  labs(title = "Cross-Correlation: SAVI ~ SPEI", x = "Lag (months)", y = "SPEI timescale (months)") +
  theme_minimal() + theme(panel.grid = element_blank())

# Filtern nach LULC

ccf_class <- ccf_class[,-c(5)]
ccf_class <- ccf_class %>%
  #filter(LULC1 == "Forest") %>%
  pivot_wider(
    names_from = spei_scale,
    values_from = r_mean)

write.csv(ccf_class, "R Dataframes/Korrelationen/CCF NDMI SPEI desa.csv", row.names = F)
write.csv(ccf_class, "R Dataframes/Korrelationen/CCF SAVI SPEI desa.csv", row.names = F)
# # Korrelation mit Anomalien statt Rohwerten
korr_anom <- comp %>%
  group_by(plot_id) %>%
  summarise(
    r_savi_spei1  = cor(savi_anom, spei1_anom, 
                        method = "spearman",
                        use = "pairwise.complete.obs"),
    r_ndmi_spei1  = cor(ndmi_anom, spei1_anom,
                        method = "spearman", 
                        use = "pairwise.complete.obs"),
    r_savi_spei2  = cor(savi_anom, spei2_anom, 
                        method = "spearman",
                        use = "pairwise.complete.obs"),
    r_ndmi_spei2  = cor(ndmi_anom, spei2_anom,
                        method = "spearman", 
                        use = "pairwise.complete.obs"),
    r_savi_spei3  = cor(savi_anom, spei3_anom, 
                        method = "spearman",
                        use = "pairwise.complete.obs"),
    r_ndmi_spei3  = cor(ndmi_anom, spei3_anom,
                        method = "spearman", 
                        use = "pairwise.complete.obs"),
    r_savi_spei4  = cor(savi_anom, spei4_anom,
                        method = "spearman",
                        use = "pairwise.complete.obs"),
    r_ndmi_spei4  = cor(ndmi_anom, spei4_anom,
                        method = "spearman",
                        use = "pairwise.complete.obs"),
    r_savi_spei5  = cor(savi_anom, spei5_anom,
                        method = "spearman",
                        use = "pairwise.complete.obs"),
    r_ndmi_spei5  = cor(ndmi_anom, spei5_anom,
                        method = "spearman",
                        use = "pairwise.complete.obs"),
    r_savi_spei6  = cor(savi_anom, spei6_anom,
                        method = "spearman",
                        use = "pairwise.complete.obs"),
    r_ndmi_spei6  = cor(ndmi_anom, spei6_anom,
                        method = "spearman",
                        use = "pairwise.complete.obs"),
    r_savi_spei7  = cor(savi_anom, spei7_anom,
                        method = "spearman",
                        use = "pairwise.complete.obs"),
    r_ndmi_spei7  = cor(ndmi_anom, spei7_anom,
                        method = "spearman",
                        use = "pairwise.complete.obs"),
    r_savi_spei8  = cor(savi_anom, spei8_anom,
                        method = "spearman",
                        use = "pairwise.complete.obs"),
    r_ndmi_spei8  = cor(ndmi_anom, spei8_anom,
                        method = "spearman",
                        use = "pairwise.complete.obs"),
    r_savi_spei9  = cor(savi_anom, spei9_anom,
                        method = "spearman",
                        use = "pairwise.complete.obs"),
    r_ndmi_spei9  = cor(ndmi_anom, spei9_anom,
                        method = "spearman",
                        use = "pairwise.complete.obs"),
    r_savi_spei10  = cor(savi_anom, spei10_anom,
                         method = "spearman",
                         use = "pairwise.complete.obs"),
    r_ndmi_spei10  = cor(ndmi_anom, spei10_anom,
                         method = "spearman",
                         use = "pairwise.complete.obs"),
    r_savi_spei11  = cor(savi_anom, spei11_anom,
                         method = "spearman",
                         use = "pairwise.complete.obs"),
    r_ndmi_spei11  = cor(ndmi_anom, spei11_anom,
                         method = "spearman",
                         use = "pairwise.complete.obs"),
    r_savi_spei12  = cor(savi_anom, spei12_anom,
                         method = "spearman",
                         use = "pairwise.complete.obs"),
    r_ndmi_spei12  = cor(ndmi_anom, spei12_anom,
                         method = "spearman",
                         use = "pairwise.complete.obs"),
    r_savi_spei18  = cor(savi_anom, spei18_anom,
                         method = "spearman",
                         use = "pairwise.complete.obs"),
    r_ndmi_spei18  = cor(ndmi_anom, spei18_anom,
                         method = "spearman",
                         use = "pairwise.complete.obs"),
    r_savi_spei24  = cor(savi_anom, spei24_anom,
                         method = "spearman",
                         use = "pairwise.complete.obs"),
    r_ndmi_spei24  = cor(ndmi_anom, spei24_anom,
                         method = "spearman",
                         use = "pairwise.complete.obs"),
    r_savi_spei36  = cor(savi_anom, spei36_anom,
                         method = "spearman",
                         use = "pairwise.complete.obs"),
    r_ndmi_spei36  = cor(ndmi_anom, spei36_anom,
                         method = "spearman",
                         use = "pairwise.complete.obs"),
    r_savi_spei48  = cor(savi_anom, spei48_anom,
                         method = "spearman",
                         use = "pairwise.complete.obs"),
    r_ndmi_spei48  = cor(ndmi_anom, spei48_anom,
                         method = "spearman",
                         use = "pairwise.complete.obs"),
    .groups = "drop"
  )

write.csv(korr_anom, "R Dataframes/Korrelationen/Korr anom.csv", row.names = F)








comp <- comp[-c(5186:5232),]
# ----- 5. Korrelation Indizes und SPEI nach Monat ----
# ---- 5.1 SAVI nach Monat ---
korr.savi.spei.mon <- comp %>%
  group_by(plot_id, LULC2, mon) %>%
  summarise(
    rs_s01 = cor(savi, spei1, 
                 method = "spearman", use = "pairwise.complete.obs"),
    rs_s02 = cor(savi, spei2, 
                 method = "spearman", use = "pairwise.complete.obs"),
    rs_s03 = cor(savi, spei3, 
                 method = "spearman", use = "pairwise.complete.obs"),
    rs_s04 = cor(savi, spei4, 
                 method = "spearman", use = "pairwise.complete.obs"),
    rs_s05 = cor(savi, spei5, 
                 method = "spearman", use = "pairwise.complete.obs"),
    rs_s06 = cor(savi, spei6, 
                 method = "spearman", use = "pairwise.complete.obs"),
    rs_s07 = cor(savi, spei7, 
                 method = "spearman", use = "pairwise.complete.obs"),
    rs_s08 = cor(savi, spei8, 
                 method = "spearman", use = "pairwise.complete.obs"),
    rs_s09 = cor(savi, spei9, 
                 method = "spearman", use = "pairwise.complete.obs"),
    rs_s10 = cor(savi, spei10, 
                 method = "spearman", use = "pairwise.complete.obs"),
    rs_s11 = cor(savi, spei11, 
                 method = "spearman", use = "pairwise.complete.obs"),
    rs_s12 = cor(savi, spei12, 
                 method = "spearman", use = "pairwise.complete.obs"),
    rs_s18 = cor(savi, spei18, 
                 method = "spearman", use = "pairwise.complete.obs"),
    rs_s24 = cor(savi, spei24, 
                 method = "spearman", use = "pairwise.complete.obs"),
    rs_s36 = cor(savi, spei36, 
                 method = "spearman", use = "pairwise.complete.obs"),
    rs_s48 = cor(savi, spei48, 
                 method = "spearman", use = "pairwise.complete.obs"),
    n = sum(!is.na(savi) & !is.na(spei1)),
    .groups = "drop") 
korr.savi.spei.mon2 <- korr.savi.spei.mon %>%
  group_by(LULC2, mon) %>%
  summarise(
    across(starts_with("rs_"), mean, na.rm = TRUE),
    .groups = "drop")
write.csv(korr.savi.spei.mon2, "R Dataframes/Korrelationen/korr_savi-speis-mon-LULC22.csv", row.names = T)
41*12






# Wald, januar, SAVI
korr.for.sep <- korr.savi.spei.mon %>% filter(LULC1 == "Forest", mon == 12); 
korr.for.sep <- korr.for.sep[,-c(16:20)]
korr.for.sep <- korr.for.sep %>%
  pivot_longer(cols = starts_with("rs_"),
               names_to = "scale",
               values_to = "correlation")

ggplot(korr.for.sep, aes(x = factor(scale), y = correlation)) +
  geom_boxplot(fill = col.for, alpha = 0.7) +
  scale_x_discrete(labels = labels)+
  ylim(-1,1) +
  labs(title = "Correlation SAVI–SPEI in December",
       x = "SPEI Timescale",
       y = "Spearman-Correlation") +
  theme_minimal()

