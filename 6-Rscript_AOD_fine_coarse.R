###############################################################################
# Aerosol optical depth at 500 nm, fine and coarse mode (AERONET, Chapais)
# Boreal forests of northwestern Quebec, 2011-2025
# Author : Dorian M. Gaboriau
# December 2026
###############################################################################

if (!is.null(dev.list())) dev.off()
rm(list = ls())

# ---- Libraries --------------------------------------------------------------
library(ggplot2)
library(dplyr)
library(tidyr)
library(ggh4x)
library(ggtext)

# ---- Data: monthly fine- and coarse-mode AOD at 500 nm -----------------------
aod <- read.csv(stringsAsFactors = FALSE, text = "
Year,Month,Fine,Coarse
2011,MAY,0.062,0.020
2011,JUN,0.107,0.012
2011,AUG,0.057,0.085
2011,SEP,0.089,0.030
2012,MAY,0.111,0.042
2012,JUN,0.097,0.026
2012,JUL,0.130,0.020
2012,AUG,0.105,0.044
2012,SEP,0.115,0.041
2013,MAY,0.076,0.061
2013,JUN,0.097,0.050
2013,JUL,0.126,0.044
2013,AUG,0.063,0.005
2013,SEP,0.033,0.010
2014,JUN,0.052,0.017
2014,JUL,0.225,0.016
2014,AUG,0.147,0.019
2014,SEP,0.057,0.013
2015,MAY,0.073,0.024
2015,JUN,0.084,0.019
2015,JUL,0.239,0.014
2015,AUG,0.174,0.011
2015,SEP,0.066,0.018
2016,MAY,0.204,0.015
2016,JUN,0.075,0.024
2016,JUL,0.066,0.024
2016,AUG,0.074,0.031
2016,SEP,0.069,0.021
2017,MAY,0.038,0.029
2018,MAY,0.060,0.012
2018,SEP,0.018,0.010
2019,MAY,0.049,0.020
2019,JUN,0.057,0.019
2019,JUL,0.161,0.022
2019,AUG,0.138,0.018
2019,SEP,0.090,0.018
2021,JUN,0.089,0.018
2021,JUL,0.218,0.009
2021,AUG,0.306,0.011
2021,SEP,0.067,0.014
2022,MAY,0.038,0.017
2022,JUN,0.042,0.019
2022,JUL,0.115,0.019
2022,AUG,0.058,0.020
2022,SEP,0.082,0.018
2023,MAY,0.101,0.026
2023,JUN,0.824,0.041
2023,JUL,0.279,0.027
2023,AUG,0.155,0.016
2023,SEP,0.249,0.015
2024,MAY,0.062,0.020
2024,JUL,0.196,0.011
2024,AUG,0.401,0.009
2024,SEP,0.136,0.012
2025,AUG,0.233,0.016
")

# ---- Constants ---------------------------------------------------------------
years  <- 2011:2025
season <- c("MAY", "JUN", "JUL", "AUG", "SEP")

panels <- c(
  MAY = "MAY",
  JUN = "JUNE",
  JUL = "JULY",
  AUG = "AUGUST",
  SEP = "SEPTEMBER",
  Composite = "Composite (mean)"
)

aod <- filter(aod, Month %in% season)

# ---- Add missing year-month combinations -------------------------------------
aod <- aod %>%
  complete(
    Year = years,
    Month = season,
    fill = list(
      Fine   = NA_real_,
      Coarse = NA_real_
    )
  )

# ---- May-September composite per year ----------------------------------------
comp <- aod %>%
  group_by(Year) %>%
  summarise(
    n_months = sum(!is.na(Fine) | !is.na(Coarse)),
    Fine     = mean(Fine, na.rm = TRUE),
    Coarse   = mean(Coarse, na.rm = TRUE),
    Total    = mean(Fine + Coarse, na.rm = TRUE),
    .groups  = "drop"
  )

# Years with fewer than 5 observed months
incomplete <- comp$n_months < length(season)

# ---- Long format for plotting ------------------------------------------------
long <- bind_rows(
  mutate(aod, Panel = Month),
  mutate(select(comp, Year, Fine, Coarse), Panel = "Composite")
) %>%
  pivot_longer(
    c(Fine, Coarse),
    names_to = "Mode",
    values_to = "AOD"
  ) %>%
  mutate(
    Panel = factor(Panel, levels = names(panels)),
    Year  = factor(Year, levels = years),
    Mode  = factor(
      Mode,
      levels = c("Coarse", "Fine"),
      labels = c("Coarse mode", "Fine mode")
    )
  )

# ---- X scales per panel ------------------------------------------------------
x_scales <- lapply(names(panels), function(p) {
  
  if (p == "Composite") {
    
    labs <- ifelse(
      incomplete,
      paste0("<span style='color:red'>", years, "</span>"),
      years
    )
    
  } else {
    
    yrs_present <- aod %>%
      filter(
        Month == p,
        !is.na(Fine) | !is.na(Coarse)
      ) %>%
      pull(Year) %>%
      unique()
    
    labs <- ifelse(
      years %in% yrs_present,
      years,
      ""
    )
  }
  
  eval(
    bquote(
      Panel == .(p) ~ scale_x_discrete(
        labels = .(labs),
        drop = FALSE
      )
    )
  )
})

# ---- Plotting function -------------------------------------------------------
plot_aod <- function(modes, fills, ymax, ylab, legend = FALSE) {
  
  ggplot(
    filter(long, Mode %in% modes),
    aes(Year, AOD, fill = Mode)
  ) +
    geom_col(width = 0.6, na.rm = TRUE) +
    scale_fill_manual(values = fills) +
    facet_wrap(
      ~ Panel,
      ncol = 3,
      scales = "free",
      axes = "all_x",
      labeller = as_labeller(panels)
    ) +
    facetted_pos_scales(
      x = x_scales,
      y = list(
        Panel != "Composite" ~ scale_y_continuous(limits = c(0, ymax)),
        Panel == "Composite" ~ scale_y_continuous()
      )
    ) +
    theme_classic(base_size = 15) +
    theme(
      axis.text.x = element_markdown(angle = 45, hjust = 1),
      legend.position = if (legend) "bottom" else "none"
    ) +
    labs(
      x = NULL,
      y = ylab,
      fill = NULL
    )
}

fills <- c(
  "Fine mode"   = "black",
  "Coarse mode" = "grey65"
)

# ---- Figures -----------------------------------------------------------------
fig_fine <- plot_aod(
  "Fine mode",
  fills,
  1.0,
  "Fine-mode AOD 500 nm"
)
print(fig_fine)

fig_coarse <- plot_aod(
  "Coarse mode",
  c("Coarse mode" = "black"),
  0.1,
  "Coarse-mode AOD 500 nm"
)
print(fig_coarse)

fig_total <- plot_aod(
  names(fills),
  fills,
  1.0,
  "AOD 500 nm (unitless)",
  legend = TRUE
)
print(fig_total)

# ggsave("figure_AOD_fine_coarse.pdf",
#        fig_total,
#        width = 11,
#        height = 8,
#        device = cairo_pdf)

# ---- Summary tables ----------------------------------------------------------
total_aod <- select(
  comp,
  Year,
  n_months,
  Fine_mean = Fine,
  Coarse_mean = Coarse,
  Total_AOD_mean = Total
)

print(total_aod, n = Inf)

total_aod_complete <- filter(
  total_aod,
  n_months == length(season)
)

print(total_aod_complete, n = Inf)