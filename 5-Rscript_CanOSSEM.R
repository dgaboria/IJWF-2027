###############################################################################
# CanOSSEM PM2.5 fine particle concentrations
# Boreal forests of northwestern Quebec, 2011-2025
# Site values = MEAN of daily values; regional value = MEDIAN across sites
# Author : Dorian M. Gaboriau
# December 2026
###############################################################################

if (!is.null(dev.list())) dev.off()
rm(list = ls())

# ---- Libraries --------------------------------------------------------------
library(dplyr)
library(lubridate)
library(ggplot2)

# ---- Paths (modify here only) -----------------------------------------------
load("D:/PROJETS_POSTDOC/Trappes_charbon/Fichiers_scripts/UQAT_CanOSSEM_subset.RData")

# Extract data May to September
all_years_sub <- all_years %>%
  filter(year(DATE) >= 2011, year(DATE) <= 2025,
         month(DATE) %in% 5:9) %>%
  select(DATE, CanOSSEM_RASTER_CELL, RASTER_PREDICTED_DAILY_MEAN_PM25)

save(all_years_sub, UQAT_CanOSSEM,
     file = "D:/PROJETS_POSTDOC/Trappes_charbon/Fichiers_scripts/UQAT_CanOSSEM_subset_2011-2025_mai-sept.RData")

# Monthly mean by cell (site)
pm25_mensuel <- all_years_sub %>%
  mutate(ANNEE = year(DATE),
         MOIS  = month(DATE)) %>%
  group_by(CanOSSEM_RASTER_CELL, ANNEE, MOIS) %>%
  summarise(
    MEAN_PM25 = mean(RASTER_PREDICTED_DAILY_MEAN_PM25, na.rm = TRUE),
    N_JOURS   = sum(!is.na(RASTER_PREDICTED_DAILY_MEAN_PM25)),
    .groups = "drop"
  )

head(pm25_mensuel)

# Associate lakes names
noms_lacs <- c(
  "695073" = "Loup/Nano",
  "713199" = "Dave",
  "714265" = "Walt",
  "735551" = "Garot",
  "751527" = "Schön",
  "780264" = "Pessière"
)

pm25_plot <- pm25_mensuel %>%
  mutate(DATE_MOIS = as.Date(sprintf("%d-%02d-01", ANNEE, MOIS)),
         LAC = factor(noms_lacs[as.character(CanOSSEM_RASTER_CELL)],
                      levels = unname(noms_lacs)))

anyNA(pm25_plot$LAC)   # doit être FALSE

# GRAPH Monthly mean by lake
ggplot(pm25_plot, aes(x = DATE_MOIS, y = MEAN_PM25)) +
  geom_line(linewidth = 0.4, color = "grey40") +
  geom_point(aes(color = factor(MOIS)), size = 1.8) +
  facet_wrap(~ LAC, ncol = 2, scales = "free_y") +
  scale_color_viridis_d(name = "Mois",
                        labels = c("May", "Jun.", "Jul.", "Aug.", "Sep.")) +
  labs(x = NULL,
       y = expression(PM[2.5]~"moyen mensuel ("*mu*"g/m"^3*")"))

# Seasonal (May-Sept) mean by lake, computed from DAILY values
mois_lab <- c("May", "Jun.", "Jul.", "Aug.", "Sep.")
pm25_annee <- all_years_sub %>%
  mutate(ANNEE = year(DATE),
         LAC = factor(noms_lacs[as.character(CanOSSEM_RASTER_CELL)],
                      levels = unname(noms_lacs))) %>%
  group_by(LAC, ANNEE) %>%
  summarise(MEAN_PM25 = mean(RASTER_PREDICTED_DAILY_MEAN_PM25, na.rm = TRUE),
            N_JOURS  = sum(!is.na(RASTER_PREDICTED_DAILY_MEAN_PM25)),
            .groups = "drop")
pm25_annee

# GRAPH Annual mean by lake
ggplot(pm25_annee, aes(x = factor(ANNEE), y = MEAN_PM25)) +
  geom_col(fill = "black", width = 0.7) +
  facet_wrap(~ LAC, ncol = 2) +
  labs(x = NULL,
       y = expression(PM[2.5]~"mean May-Sept. ("*mu*"g/m"^3*")")) +
  theme_bw() +
  theme(axis.text.x = element_text(angle = 90, vjust = 0.5))

# GRAPH Monthly and Annual mean by lake
pm25_plot <- pm25_plot %>%
  mutate(MOIS_LAB = factor(MOIS, levels = 5:9, labels = mois_lab))

ggplot(pm25_plot, aes(x = factor(ANNEE), y = MEAN_PM25, fill = MOIS_LAB)) +
  geom_col(position = position_dodge(width = 0.85), width = 0.8) +
  facet_wrap(~ LAC, ncol = 1, scales = "free_y") +
  scale_fill_viridis_d(name = NULL) +
  labs(x = NULL,
       y = expression(PM[2.5]~"( "*mu*"g·m"^{-3}*")")) +
  theme_bw() +
  theme(axis.text.x = element_text(angle = 90, vjust = 0.5, colour = "black"),
        axis.text.y = element_text(colour = "black"),
        axis.title = element_text(colour = "black"),
        legend.position = "bottom",
        strip.text = element_text(face = "bold", size = 9,margin = margin(t = 2, b = 2)))

# GRAPH Annual median across sites (error bars = 25th-75th percentiles of sites)
pm25_tous <- pm25_annee %>%
  group_by(ANNEE) %>%
  summarise(MED = median(MEAN_PM25, na.rm = TRUE),
            Q25 = quantile(MEAN_PM25, 0.25, na.rm = TRUE),
            Q75 = quantile(MEAN_PM25, 0.75, na.rm = TRUE),
            .groups = "drop")

pm25_tous
#write.csv2(pm25_tous,
#           "D:/PROJETS_POSTDOC/Trappes_charbon/Fichiers_scripts/PM25_median_annual.csv",
#           row.names = FALSE)

ggplot(pm25_tous, aes(x = factor(ANNEE), y = MED)) +
  geom_col(fill = "black", width = 0.7) +
  geom_errorbar(aes(ymin = Q25, ymax = Q75),
                width = 0.2, linewidth = 0.4) +
  labs(x = NULL,
       y = expression(PM[2.5]~"median May-Sept. ("*mu*"g/m"^3*")"))+
  theme_bw() +
  theme(axis.text.x = element_text(angle = 90, vjust = 0.5))

ggplot() +
  geom_line(data = pm25_annee,
            aes(ANNEE, MEAN_PM25, color = LAC), linewidth = 0.4, alpha = 0.7) +
  geom_line(data = pm25_tous,
            aes(ANNEE, MED), color = "black", linewidth = 1.3) +
  geom_point(data = pm25_tous,
             aes(ANNEE, MED), color = "black", size = 2.5) +
  scale_color_viridis_d(name = NULL) +
  scale_x_continuous(breaks = 2011:2025) +
  labs(x = NULL,
       y = expression(PM[2.5]~"median May-Sept. ("*mu*"g/m"^3*")")) +
  theme_bw() +
  theme(axis.text.x = element_text(angle = 90, vjust = 0.5))

# Monthly median across sites
pm25_mois_tous <- pm25_plot %>%
  group_by(ANNEE, MOIS, DATE_MOIS) %>%
  summarise(MED = median(MEAN_PM25, na.rm = TRUE), .groups = "drop") %>%
  mutate(MOIS_LAB = factor(MOIS, levels = 5:9, labels = mois_lab))

ggplot(pm25_mois_tous, aes(x = factor(ANNEE), y = MED, fill = MOIS_LAB)) +
  geom_col(position = position_dodge(width = 0.85), width = 0.8) +
  geom_line(
    data = pm25_tous,
    aes(x = factor(ANNEE), y = MED, group = 1),
    inherit.aes = FALSE,
    colour = "red",
    linewidth = 1
  ) +
  scale_fill_viridis_d(name = NULL) +
  scale_y_continuous(
    name = expression(PM[2.5]~"( "*mu*"g·m"^{-3}*")"),
    limits = c(0, 30.5),
    expand = c(0, 0),
    breaks = seq(0, 30, 10)
  ) +
  labs(x = NULL) +
  theme_bw() +
  theme(
    axis.text.x = element_text(angle = 90, vjust = 0.5, colour = "black", size = 12),
    axis.text.y = element_text(colour = "black", size = 12),
    axis.title.y = element_text(colour = "black", size = 14),
    legend.text = element_text(colour = "black", size = 12),
    legend.key.size = unit(0.6, "cm"),
    legend.position = "bottom"
  )

# Monthly values per year
for (m in mois_lab) {
  cat("\n", m, "\n")
  print(pm25_mois_tous %>% filter(MOIS_LAB == m) %>%
          select(ANNEE, MED) %>% arrange(ANNEE), n = Inf)
}

# Interannual stats per month, with and without 2023
stats_mois <- function(d) {
  d %>%
    group_by(MOIS_LAB) %>%
    summarise(moyenne    = mean(MED, na.rm = TRUE),
              mediane    = median(MED, na.rm = TRUE),
              ecart_type = sd(MED, na.rm = TRUE),
              min        = min(MED, na.rm = TRUE),
              max        = max(MED, na.rm = TRUE),
              n_annees   = sum(!is.na(MED)),
              .groups = "drop") %>%
    mutate(across(where(is.numeric), ~ round(.x, 2)))
}
stats_mois(pm25_mois_tous)

library(dplyr)
library(ggplot2)

# ---- AOD annuel moyen ----
aod <- data.frame(
  ANNEE    = c(2012, 2013, 2015, 2016, 2019, 2022, 2023),
  AOD_MEAN = c(0.112, 0.079, 0.127, 0.098, 0.099, 0.067, 0.322)
)

# ---- PM2.5 : médiane annuelle mai-sept. entre sites (pm25_tous) ----
dat <- pm25_tous %>%
  select(ANNEE, PM25_MED = MED) %>%
  inner_join(aod, by = "ANNEE") %>%
  arrange(ANNEE)
dat
nrow(dat)   # attendu : 7

# ---- Spearman (test exact, valable si pas d'ex aequo) ----
ct <- cor.test(dat$PM25_MED, dat$AOD_MEAN, method = "spearman")
ct
cat(sprintf("Spearman rho = %.2f, p = %.4f, n = %d\n",
            ct$estimate, ct$p.value, nrow(dat)))

# ---- Sensibilité : sans 2023 (n = 6) ----
dat_s23 <- filter(dat, ANNEE != 2023)
ct_s23  <- cor.test(dat_s23$PM25_MED, dat_s23$AOD_MEAN, method = "spearman")
cat(sprintf("Sans 2023 : rho = %.2f, p = %.4f, n = %d\n",
            ct_s23$estimate, ct_s23$p.value, nrow(dat_s23)))

# ---- Pearson pour comparaison ----
cor.test(dat$PM25_MED, dat$AOD_MEAN, method = "pearson")

# ---- Graphique ----
# install.packages("ggrepel")   # une seule fois
library(ggrepel)

ggplot(dat, aes(AOD_MEAN, PM25_MED, label = ANNEE)) +
  geom_point(aes(colour = ANNEE == 2023), size = 4, show.legend = FALSE) +
  geom_text_repel(size = 5,
                  point.size = 4,            # taille des points à éviter (= taille de geom_point)
                  nudge_x = 0.003,           # léger décalage vers la droite (avant : 0.006)
                  hjust = 0,
                  direction = "both",        # peut se déplacer en x et en y pour éviter les chevauchements
                  box.padding = 0.15,        # distance minimale entre étiquettes (avant : 0.4)
                  point.padding = 0.15,      # distance minimale avec les points (avant : 0.5)
                  force = 2,                 # repousse plus fort les étiquettes qui se chevauchent
                  max.iter = 20000,
                  min.segment.length = Inf,  # pas de trait de liaison
                  seed = 123) +
  scale_colour_manual(values = c("black", "red")) +
  scale_x_continuous(expand = expansion(mult = c(0.05, 0.2))) +
  labs(x = "Mean AOD May-Sept",
       y = expression(PM[2.5]~"median May-Sept. ("*mu*"g/m"^3*")")) +
  theme_bw() +
  theme(axis.text  = element_text(colour = "black", size = 12),
        axis.title = element_text(colour = "black", size = 14))
