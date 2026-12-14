###############################################################################
# CanOSSEM PM2.5 fine particle concentrations
# Boreal forests of northwestern Quebec, 2011-2024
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

# Monthly mean by cell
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

# GRAPH Annual mean by lake
mois_lab <- c("May", "Jun.", "Jul.", "Aug.", "Sep.")
pm25_annee <- pm25_plot %>%
  group_by(LAC, ANNEE) %>%
  summarise(MOY = mean(MEAN_PM25, na.rm = TRUE), .groups = "drop")

ggplot(pm25_annee, aes(x = factor(ANNEE), y = MOY)) +
  geom_col(fill = "black", width = 0.7) +
  facet_wrap(~ LAC, ncol = 2) +
  labs(x = NULL,
       y = expression(PM[2.5]~"mean may-sept. ("*mu*"g/m"^3*")")) +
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

pm25_annee <- all_years_sub %>%
  mutate(ANNEE = year(DATE),
         LAC = factor(noms_lacs[as.character(CanOSSEM_RASTER_CELL)],
                      levels = unname(noms_lacs))) %>%
  group_by(LAC, ANNEE) %>%
  summarise(MOY_PM25 = mean(RASTER_PREDICTED_DAILY_MEAN_PM25, na.rm = TRUE),
            N_JOURS  = sum(!is.na(RASTER_PREDICTED_DAILY_MEAN_PM25)),
            .groups = "drop")
pm25_annee

# GRAPH Annual mean all lakes
pm25_tous <- pm25_annee %>%
  group_by(ANNEE) %>%
  summarise(MOY = mean(MOY_PM25, na.rm = TRUE),
            SD  = sd(MOY_PM25, na.rm = TRUE),
            .groups = "drop")

pm25_tous

ggplot(pm25_tous, aes(x = factor(ANNEE), y = MOY)) +
  geom_col(fill = "black", width = 0.7) +
  geom_errorbar(aes(ymin = pmax(MOY - SD, 0), ymax = MOY + SD),
                width = 0.2, linewidth = 0.4) +
  labs(x = NULL,
       y = expression(PM[2.5]~"mean may-sept. ("*mu*"g/m"^3*")"))+
  theme_bw() +
  theme(axis.text.x = element_text(angle = 90, vjust = 0.5))

ggplot() +
  geom_line(data = pm25_annee,
            aes(ANNEE, MOY_PM25, color = LAC), linewidth = 0.4, alpha = 0.7) +
  geom_line(data = pm25_tous,
            aes(ANNEE, MOY), color = "black", linewidth = 1.3) +
  geom_point(data = pm25_tous,
             aes(ANNEE, MOY), color = "black", size = 2.5) +
  scale_color_viridis_d(name = NULL) +
  scale_x_continuous(breaks = 2011:2024) +
  labs(x = NULL,
       y = expression(PM[2.5]~"mean May–Sept. ("*mu*"g/m"^3*")")) +
  theme_bw() +
  theme(axis.text.x = element_text(angle = 90, vjust = 0.5))

pm25_mois_tous <- pm25_plot %>%
  group_by(ANNEE, MOIS, DATE_MOIS) %>%
  summarise(MOY = mean(MEAN_PM25, na.rm = TRUE),
            SD  = sd(MEAN_PM25, na.rm = TRUE),
            .groups = "drop") %>%
  mutate(MOIS_LAB = factor(MOIS, levels = 5:9,
                           labels = c("May", "Jun.", "Jul.", "Aug.", "Sep.")))

pm25_annuel <- pm25_mois_tous %>%
  group_by(ANNEE) %>%
  summarise(MOY_ANN = mean(MOY, na.rm = TRUE), .groups = "drop")

coeff <- 30 / 30

ggplot(pm25_mois_tous, aes(x = factor(ANNEE), y = MOY, fill = MOIS_LAB)) +
  geom_col(position = position_dodge(width = 0.85), width = 0.8) +
  geom_line(
    data = pm25_annuel,
    aes(x = factor(ANNEE), y = MOY_ANN * coeff, group = 1),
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

pm25_mois_tous %>%
  filter(MOIS_LAB == "May") %>%   
  select(ANNEE, MOY) %>%
  arrange(ANNEE)
pm25_mois_tous %>%
  filter(MOIS_LAB == "Jun.") %>%   
  select(ANNEE, MOY) %>%
  arrange(ANNEE)
pm25_mois_tous %>%
  filter(MOIS_LAB == "Jul.") %>%   
  select(ANNEE, MOY) %>%
  arrange(ANNEE)
pm25_mois_tous %>%
  filter(MOIS_LAB == "Aug.") %>%   
  select(ANNEE, MOY) %>%
  arrange(ANNEE)
pm25_mois_tous %>%
  filter(MOIS_LAB == "Sep.") %>%   
  select(ANNEE, MOY) %>%
  arrange(ANNEE)

pm25_mois_tous %>%
  group_by(MOIS_LAB) %>%
  summarise(moyenne = mean(MOY, na.rm = TRUE),
            mediane = median(MOY, na.rm = TRUE),
            ecart_type = sd(MOY, na.rm = TRUE),
            min = min(MOY, na.rm = TRUE),
            max = max(MOY, na.rm = TRUE),
            n_annees = n(),
            .groups = "drop") %>%
  mutate(across(where(is.numeric), ~ round(.x, 2)))


library(dplyr)

pm25_mois_2011_2024 <- pm25_mois_tous %>%
  filter(ANNEE <= 2024)

# Interannual stats per month (all years)
pm25_mois_2011_2024 %>%
  group_by(MOIS_LAB) %>%
  summarise(moyenne    = mean(MOY),
            mediane    = median(MOY),
            ecart_type = sd(MOY),
            min        = min(MOY),
            max        = max(MOY),
            n_annees   = n(),
            .groups = "drop") %>%
  mutate(across(where(is.numeric), ~ round(.x, 2)))

# Same, without 2023
pm25_mois_2011_2024 %>%
  filter(ANNEE != 2023) %>%
  group_by(MOIS_LAB) %>%
  summarise(moyenne    = mean(MOY),
            ecart_type = sd(MOY),
            min        = min(MOY),
            max        = max(MOY),
            n_annees   = n(),
            .groups = "drop") %>%
  mutate(across(where(is.numeric), ~ round(.x, 2)))
