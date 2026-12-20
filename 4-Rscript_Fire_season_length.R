###############################################################################
# Fire season length
# Boreal forests of northwestern Quebec, 2011-2025
# Author : Dorian M. Gaboriau
# December 2026
###############################################################################

if (!is.null(dev.list())) dev.off()
rm(list = ls())

# ---- Libraries --------------------------------------------------------------

library(dplyr)
library(tidyr)
library(ggplot2)

# ---- Paths (modify here only) -----------------------------------------------
d <- read.csv2("D:/PROJETS_POSTDOC/Trappes_charbon/Fichiers_scripts/Saison_years_cause_number_days_fire_season.csv")

d_long <- d %>%
  pivot_longer(c(Natural, Human, Undetermined),
               names_to = "source", values_to = "pct") %>%
  mutate(
    jours_source = Days * pct / 100,
    source = factor(source, levels = c("Undetermined", "Human", "Natural")),
    Year   = factor(Year, levels = 2025:2011)
  )

ggplot(d_long, aes(x = jours_source, y = Year, fill = source)) +
  geom_col(width = 0.7, colour = "grey30", linewidth = 0.2) +
  scale_fill_manual(
    values = c(Human = "yellow", Natural = "forestgreen", Undetermined = "black"),
    breaks = c("Human", "Natural", "Undetermined")
  ) +
  labs(x = "Fire season length (days)", y = NULL, fill = "Source") +
  theme_minimal(base_size = 12) +
  theme(panel.grid.major.y = element_blank())

