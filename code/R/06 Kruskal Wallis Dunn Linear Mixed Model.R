setwd("C:/Users/Ameli/OneDrive - TUM/Unidokumente/Master/Module/R/Tunesien")
library(lubridate); library(dplyr); library(tidyverse); library(ggplot2)


# ----- 1. Kruskal-Wallis Test -----
install.packages("dunn.test")
library(dunn.test)
citation("modifiedmk")


# Für Timescale × Lag Kombination die r-Werte berechnen
# Hier: Lag 0, verschiedene Timescales

test_combinations <- list(
  list(spei = "spei3",  lag = 0),
  list(spei = "spei9", lag = 0),
  list(spei = "spei12", lag = 0),
  list(spei = "spei24", lag = 0),
  list(spei = "spei48", lag = 0))

# ---- 1.1 SAVI  ------

results <- map_dfr(test_combinations, function(combo) {
  
  # r-Wert pro Plot für diese Kombination
  plot_r <- comp %>%
    group_by(plot_id, LULC1) %>%
    summarise(
      r = cor(lag(ndmi_anom, n = combo$lag),  # Lag anwenden
        .data[[combo$spei]],
        method = "spearman", use = "pairwise.complete.obs"), .groups = "drop")
  
  # Kruskal-Wallis
  kw <- kruskal.test(r ~ LULC1, data = plot_r)
  tibble(spei_scale = combo$spei, lag = combo$lag, chi_sq = kw$statistic, 
         df= kw$parameter, p_value    = kw$p.value)})
print(results)


# ---- 1.2 NDMI  ------

results <- map_dfr(test_combinations, function(combo) {
  
  # r-Wert pro Plot für diese Kombination
  plot_r <- comp %>%
    group_by(plot_id, LULC1) %>%
    summarise(
      r = cor(lag(ndmi_anom, n = combo$lag),  # Lag anwenden
              .data[[combo$spei]],
              method = "spearman", use = "pairwise.complete.obs"), .groups = "drop")
  
  # Kruskal-Wallis
  kw <- kruskal.test(r ~ LULC1, data = plot_r)
  tibble(spei_scale = combo$spei, lag = combo$lag, chi_sq = kw$statistic, 
         df= kw$parameter, p_value    = kw$p.value)})
print(results)


# ---- 1.3 Kruskal wallis Forest groups -------

test_combinations <- list(
  list(spei = "spei3",  lag = 0),
  list(spei = "spei9", lag = 0),
  list(spei = "spei12", lag = 0),
  list(spei = "spei18", lag = 0),
  list(spei = "spei24", lag = 0),
  list(spei = "spei36", lag = 0),
  list(spei = "spei48", lag = 0))

# ---- 1.3.1 SAVI  ------

comp_for <- comp %>% filter(LULC1 == "Forest")
results <- map_dfr(test_combinations, function(combo) {
  
  # r-Wert pro Plot für diese Kombination
  plot_r <- comp_for %>%
    group_by(plot_id, LULC2) %>%
    summarise(
      r = cor(lag(savi_anom, n = combo$lag),  # Lag anwenden
              .data[[combo$spei]],
              method = "spearman", use = "pairwise.complete.obs"), .groups = "drop")
  
  # Kruskal-Wallis
  kw <- kruskal.test(r ~ LULC2, data = plot_r)
  tibble(spei_scale = combo$spei, lag = combo$lag, chi_sq = kw$statistic, 
         df= kw$parameter, p_value    = kw$p.value)})
print(results)

# SAVI only significant for SPEI24 and SPEI48, NDMI only significant for SPEI48
# ---- 1.2 NDMI  ------

results <- map_dfr(test_combinations, function(combo) {
  
  # r-Wert pro Plot für diese Kombination
  plot_r <- comp_for %>%
    group_by(plot_id, LULC2) %>%
    summarise(
      r = cor(lag(ndmi_anom, n = combo$lag),  # Lag anwenden
              .data[[combo$spei]],
              method = "spearman", use = "pairwise.complete.obs"), .groups = "drop")
  
  # Kruskal-Wallis
  kw <- kruskal.test(r ~ LULC2, data = plot_r)
  tibble(spei_scale = combo$spei, lag = combo$lag, chi_sq = kw$statistic, 
         df= kw$parameter, p_value    = kw$p.value)})
print(results)





# ---- 2. Dunn-Test ----
# noch überlegen, für welche Timescale, alle wären zu viel. 
# Für die stärkste Kombination: SPEI-12, Lag 0
plot_r_spei12 <- comp_for %>%
  group_by(plot_id, LULC2) %>%
  summarise(
    r = cor(savi_anom, spei12,
            method = "spearman",
            use = "pairwise.complete.obs"),
    .groups = "drop")

dunn.test(plot_r_spei12$r, 
          plot_r_spei12$LULC2,
          method = "bonferroni")

# Für SPEI11, da ist Arable und Agroforestry am stärksten
plot_r_spei11 <- comp %>%
  group_by(plot_id, LULC1) %>%
  summarise(
    r = cor(ndmi_anom, spei11,
            method = "spearman",
            use = "pairwise.complete.obs"),
    .groups = "drop")

dunn.test(plot_r_spei11$r, 
          plot_r_spei11$LULC1,
          method = "bonferroni")




# ----- 3. LLM -----
install.packages("nlme")
citation("nlme")
library(nlme)

# Daten vorbereiten
# SPEI11, NDMI, LULC1
df_model <- comp %>%
  filter(!is.na(savi_anom), !is.na(spei11)) %>%
  mutate(
    LULC2     = as.factor(LULC2),
    soil = as.factor(soil),
    elevation = scale(elevation), 
    slope = scale(slope))  # z-standardisieren

# Modell 1: ohne Kovariaten (Basismodell)
lme_base <- lme(
  ndmi_anom ~ spei11 * LULC2,
  random    = ~ 1 | plot_id,
  correlation = corAR1(form = ~ 1 | plot_id),
  data      = df_model,
  method    = "ML")

# Modell 2: mit Kovariaten
lme_full <- lme(
  savi_anom ~ spei11 * LULC2 + soil + elevation + slope,
  random    = ~ 1 | plot_id,
  correlation = corAR1(form = ~ 1 | plot_id),
  data      = df_model,
  method    = "REML")


# Vergleich: helfen die Kovariaten?
anova(lme_base, lme_full)

# Ergebnisse
summary(lme_full)

install.packages("broom.mixed")
library(broom.mixed)

# Koeffizienten extrahieren
coef_df <- tidy(lme_full, effects = "fixed", conf.int = TRUE)

# Nur die wichtigen Terms
coef_df %>%
  filter(term != "(Intercept)") %>%
  mutate(term = recode(term,
                       "spei11"              = "SPEI-11 (Agroforestry)",
                       "LULC1Arable"         = "Arable (intercept diff.)",
                       "LULC1Forest"         = "Forest (intercept diff.)",
                       "spei11:LULC1Arable"  = "SPEI-11 × Arable",
                       "spei11:LULC1Forest"  = "SPEI-11 × Forest",
                       "elevation"           = "Elevation",
                       "slope"               = "Slope"
  )) %>%
  ggplot(aes(x = estimate, y = reorder(term, estimate),
             color = p.value < 0.05)) +
  geom_point(size = 3) +
  geom_errorbarh(aes(xmin = conf.low, xmax = conf.high),
                 height = 0.2) +
  geom_vline(xintercept = 0, linetype = "dashed", color = "gray40") +
  scale_color_manual(values = c("TRUE" = "#2E4A1E", "FALSE" = "gray60"),
                     labels = c("TRUE" = "p < 0.05", "FALSE" = "p ≥ 0.05"),
                     name   = NULL) +
  labs(x = "Coefficient estimate", y = NULL,
       title = "Fixed effects: NDMI anomaly ~ SPEI-11 × LULC") +
  theme_minimal(base_size = 12)









# Vorhergesagte Werte zum Datensatz hinzufügen
df_model$fitted <- predict(lme_full, level = 0)

ggplot(df_model, aes(x = spei11, y = ndmi_anom, color = LULC2)) +
  geom_point(alpha = 0.12, size = 0.8) +
  geom_smooth(method = "lm", se = TRUE, linewidth = 1.2) +
  scale_color_manual(values = scale.col.lulc2) +
  facet_wrap(~ LULC2) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "gray50") +
  geom_vline(xintercept = 0, linetype = "dashed", color = "gray50") +
  labs(x = "SPEI-11", y = "NDMI anomaly",
       title = "NDMI anomaly vs. SPEI-11 by land cover class") +
  theme_minimal(base_size = 11) +
  theme(legend.position = "none")
