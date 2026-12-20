###############################################################################
# Boxplots of fire activity, charcoal deposition, PM2.5 concentrations,
# and aerosol optical depth variables in northwestern Quebec boreal forests
# (2011–2024)
# Author : Dorian M. Gaboriau
# December 2026
###############################################################################

if (!is.null(dev.list())) dev.off()
rm(list = ls())

# ---- Libraries --------------------------------------------------------------
library(tidyverse)
library(ggplot2)

# ---- Import data ------------------------------------------------------------

df<-read.csv("D:/PROJETS_POSTDOC/Trappes_charbon/Fichiers_scripts/Data_boxplots.csv",h=T,sep=";", dec = ',')
df = df[1:14,1:8]

# Convert character columns to numeric
df <- df %>% mutate(across(where(is.character), ~as.numeric(str_replace(., ",", "."))))

# ---- 1. Normality assessment ------------------------------------------------
# Shapiro–Wilk tests of normality

normality <- df[,2:8] %>% 
  summarise(across(where(is.numeric), ~shapiro.test(.)$p.value)) %>% 
  pivot_longer(everything(), names_to = "variable", values_to = "p_value")

print(normality) # p < 0.05 indicates departure from normality

# ---- 2. Log transformation and min–max normalization -----------------------
vars_to_scale <- normality$variable[normality$p_value < 0.05]
log_minmax <- function(x) {
  
  if (all(is.na(x)))
    return(rep(NA_real_, length(x)))
  
  lx <- log1p(x)
  
  rng <- range(lx, na.rm = TRUE)
  
  if (diff(rng) == 0)
    return(rep(0.5, length(x)))
  
  (lx - rng[1]) / diff(rng)
}

# Dataset containing transformed variables
df_scaled <- df %>% 
  mutate(across(
    c(Fire_season_length, Area_100km, Area_30km, Traps_area_median,Traps_nbr_median,Median_PM2.5,
      Total_AOD_Mean_May_Sept),
    ~log_minmax(.),
    .names = "{.col}_scaled"
  ))

# =============================
# 1. Extract column names
# =============================
vars_corr <- c(
    'Fire_season_length_scaled',
    "Area_100km_scaled",
    'Area_30km_scaled',
    "Traps_area_median_scaled",
    "Traps_nbr_median_scaled",
    'Median_PM2.5_scaled'
     )
  
df_scaled <- df_scaled %>% 
  select(Year, all_of(vars_corr))

# ============
# Boxplots
# ============

vars_keep <- c(
  "Area_100km_scaled",
  "Area_30km_scaled",
  'Fire_season_length_scaled',
  "Traps_area_median_scaled",
  "Traps_nbr_median_scaled",
  'Median_PM2.5_scaled'
)

vars_keep <- vars_keep[vars_keep %in% names(df_scaled)]

# Corresponding labels
label_map <- c(
  Fire_season_length_scaled = "Fire season length",
  Area_100km_scaled = "Area burned (100 km)",
  Area_30km_scaled = "Area burned (30 km)",
  Traps_area_median_scaled = "Charcoal area",
  Traps_nbr_median_scaled = "Charcoal number",
  Median_PM2.5_scaled = "PM2.5 (May–Sep)"
)

labels_keep <- label_map[vars_keep]

# =========================================================
# Years classification (automatic, based on Area_100km)
# =========================================================

# 3 plus grosses années (plus grande -> plus petite) et 3 plus petites
top_years <- df %>% slice_max(Area_100km, n = 3, with_ties = FALSE) %>%
  pull(Year) %>% as.character()
low_years <- df %>% slice_min(Area_100km, n = 3, with_ties = FALSE) %>%
  pull(Year) %>% as.character()

print(top_years)
print(low_years)

year_levels <- c(top_years, low_years)
stopifnot(!anyDuplicated(year_levels))

fillz  <- setNames(c("red", "orange", "yellow", "#08306B", "#2171B5", "#9ECAE1"), year_levels)
shapez <- setNames(c(rep(21, 3), rep(22, 3)), year_levels)   # 21 = rond, 22 = carré
sizez  <- setNames(c(rep(5, 3), rep(4, 3)), year_levels)

df_long <- df_scaled %>% 
  pivot_longer(
    cols = all_of(vars_keep),
    names_to = "Variable",
    values_to = "Value"
  ) %>%
  mutate(
    Year = as.numeric(Year),
    Variable = factor(Variable, levels = vars_keep, labels = labels_keep),
    YearClass = factor(ifelse(as.character(Year) %in% year_levels,
                              as.character(Year), NA),
                       levels = year_levels),
    YearOther = ifelse(is.na(YearClass), "Other", NA)
  )

# ---- Final boxplot figure ---------------------------------------------------
fig_box <- ggplot(df_long, aes(x = Variable, y = Value)) +
  
  geom_boxplot(
    outlier.shape = NA,
    fill = "white",
    color = "black",
    width = 0.55
  ) +
    geom_vline(xintercept = c(3.5, 5.5),
             linetype = "dashed", color = "grey30", linewidth = 0.6) +
  geom_point(
    data = df_long %>% filter(!is.na(YearOther)),
    color = "grey60",
    size = 1.3,
    alpha = 0.5,
    position = position_dodge2(width = 0.6, padding = 0.3)
  ) +
  
  geom_point(
    data = df_long %>% filter(!is.na(YearClass)),
    aes(fill = YearClass, shape = YearClass, size = YearClass),
    color = "black", stroke = 0.7,
    alpha = 0.95,
    position = position_dodge2(width = 0.6, padding = 0.6)
  ) +
  
  scale_fill_manual(values = fillz,   name = NULL) +
  scale_shape_manual(values = shapez, name = NULL) +
  scale_size_manual(values = sizez,   name = NULL) +
  
  labs(
    x = NULL,
    y = "Min–Max Log(x+1)"
  ) +
  
  theme_classic(base_size = 15) +
  theme(
    legend.position = "bottom",
    legend.title = element_blank(),
    legend.text  = element_text(color = "black"),                 
    panel.grid = element_blank(),
    axis.title.y = element_text(color = "black"),                 
    axis.text.x = element_text(
      angle = 90,
      hjust = 1,
      vjust = 0.5,
      face = "bold",
      size = 15,
      color = "black"                                             
    ),
    axis.text.y = element_text(
      face = "bold",
      size = 15,
      color = "black"                                             
    )
  ) +
  guides(
    fill  = guide_legend(nrow = 2, byrow = TRUE),
    shape = guide_legend(nrow = 2, byrow = TRUE),
    size  = guide_legend(nrow = 2, byrow = TRUE)
  )

fig_box

# ---- Summary statistics -----------------------------------------------------
# Median, first quartile (Q1), third quartile (Q3), and interquartile range (IQR)
stats_summary <- df_scaled %>%
  select(all_of(vars_keep)) %>%
  summarise(
    across(
      everything(),
      list(
        median = ~median(., na.rm = TRUE),
        Q1     = ~quantile(., 0.25, na.rm = TRUE),
        Q3     = ~quantile(., 0.75, na.rm = TRUE),
        IQR    = ~IQR(., na.rm = TRUE)
      )
    )
  ) %>%
  pivot_longer(
    everything(),
    names_to = c("Variable", "Stat"),
    names_pattern = "(.*)_(median|Q1|Q3|IQR)"
  ) %>%
  pivot_wider(
    names_from = Stat,
    values_from = value
  )
print(stats_summary)