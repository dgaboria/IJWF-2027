###############################################################################
# Pearson correlations with BCa bootstrap 95% CI (paired resampling of years)
# Fire activity, trap charcoal and PM2.5, 2011-2025
# Author : Dorian M. Gaboriau
# December 2026
###############################################################################

if (!is.null(dev.list())) dev.off()
rm(list = ls())

library(boot)
library(corrplot)

# ---- Paths and settings ------------------------------------------------------
dir_data   <- "D:/PROJETS_POSTDOC/Trappes_charbon/Fichiers_scripts/"
# Input: ONE ROW PER YEAR
file_in    <- paste0(dir_data, "Data_boxplots.csv")
year_col   <- "Year"
year_range <- 2011:2025
B          <- 1000
conf       <- 0.95
set.seed(123)

labels <- c(Fire_season_length      = "Fire season length",
            Area_100km              = "Area burned 100 km",
            Area_30km               = "Area burned 30 km",
            Traps_area_median              = "Trap charcoal area",
            Traps_nbr_median              = "Trap charcoal number",
            Median_PM2.5              = "PM2.5")
            
vars <- names(labels)

# ---- Data --------------------------------------------------------------------
raw <- read.csv(file_in, header = TRUE, sep = ";", dec = ",", check.names = FALSE)
missing_cols <- setdiff(c(year_col, vars), names(raw))
if (length(missing_cols) > 0)
  stop("Columns not found: ", paste(missing_cols, collapse = ", "),
       "\nAvailable: ", paste(names(raw), collapse = ", "))
raw <- raw[which(raw[[year_col]] %in% year_range), c(year_col, vars)]  # drops empty columns
raw <- raw[order(raw[[year_col]]), ]
stopifnot(identical(as.integer(raw[[year_col]]), as.integer(year_range)))
stopifnot(all(vapply(raw[vars], is.numeric, logical(1))))
dat <- raw[, vars]

# Missing years for each variable
print(lapply(dat, function(v) year_range[is.na(v)]))

# ---- BCa bootstrap -----------------------------------------------------------
boot_bca <- function(x, y) {
  d <- na.omit(data.frame(x, y))
  if (nrow(d) < 3 || sd(d$x) == 0 || sd(d$y) == 0)
    return(list(n = nrow(d), r = NA_real_, lo = NA_real_, hi = NA_real_,
                n_valid = 0))
  b <- boot(d, function(d, i) suppressWarnings(cor(d$x[i], d$y[i])), R = B)
  ci <- tryCatch(
    boot.ci(b, conf = conf, type = "bca",
            L = empinf(b, type = "jack"))$bca[4:5],   # jackknife acceleration
    error = function(e) { warning(conditionMessage(e)); c(NA, NA) })
  list(n = nrow(d), r = b$t0, lo = ci[1], hi = ci[2],
       n_valid = sum(is.finite(b$t)))
}

k    <- length(vars)
rho  <- diag(k); dimnames(rho) <- list(labels[vars], labels[vars])
sig  <- matrix(FALSE, k, k)
tab  <- NULL

ci_low <- matrix(NA_real_, k, k)
ci_high <- matrix(NA_real_, k, k)

for (i in 1:(k - 1)) {
  for (j in (i + 1):k) {
    res <- boot_bca(dat[[vars[i]]], dat[[vars[j]]])
    rho[i, j] <- rho[j, i] <- res$r
    ci_low[i, j] <- ci_low[j, i] <- res$lo
    ci_high[i, j] <- ci_high[j, i] <- res$hi
        sig[i, j] <- isTRUE(res$lo > 0 || res$hi < 0)     # CI excludes zero
    tab <- rbind(tab, data.frame(
      Variable_1 = unname(labels[vars[i]]), Variable_2 = unname(labels[vars[j]]),
      n = res$n, r = round(res$r, 3),
      BCa95_low = round(res$lo, 3), BCa95_high = round(res$hi, 3),
      CI_excludes_0 = sig[i, j], valid_replicates = res$n_valid))
  }
}
cat("\nPearson correlations, BCa 95% CI\n"); print(tab, row.names = FALSE)

# ---- Corrplot ----------------------------------------------------------------
col_corr <- colorRampPalette(c("#3A5FCD", "white", "#D6604D"))(200)

# ---- Corrplot with Pearson r and BCa 95% CI -------------------------------

draw_corrplot <- function() {
  
  res <- corrplot(
    rho,
    method = "color",
    type = "upper",
    diag = FALSE,
    col = col_corr,
    col.lim = c(-1, 1),
    tl.col = "black",
    tl.srt = 45,
    tl.cex = 0.9,
    tl.offset = 0.3,
    cl.cex = 0.9,
    cl.pos = "r",
    mar = c(0, 0, 0, 0),
    na.label = " "
  )
  
  pos <- res$corrPos
  
  for (i in 1:(k - 1)) {
    for (j in (i + 1):k) {
      
      # Find cell using variable names
      cell <- pos[
        pos$xName == colnames(rho)[j] &
          pos$yName == rownames(rho)[i],
        ,
        drop = FALSE
      ]
      if (nrow(cell) == 0) next
      
      x <- cell$x[1]
      y <- cell$y[1]
      
      # Pearson coefficient
      lab_r <- if (is.na(rho[i, j])) {
        "NA"
      } else {
        sprintf("%.2f", rho[i, j])
      }
      
      # BCa 95% confidence interval
      lab_ci <- if (is.na(ci_low[i, j]) ||
                    is.na(ci_high[i, j])) {
        "CI unavailable"
      } else {
        sprintf("[%.2f, %.2f]",
                ci_low[i, j],
                ci_high[i, j])
      }
      
      # Pearson r
      text(
        x, y + 0.10,
        labels = lab_r,
        cex = 0.90,
        font = 2,
        col = "black"
      )
      
      # BCa 95% CI
      text(
        x, y - 0.18,
        labels = lab_ci,
        cex = 0.55,
        col = "black"
      )
      
      # Significance star
      if (sig[i, j]) {
        text(
          x, y + 0.34,
          labels = "*",
          cex = 1.2,
          font = 2,
          col = "black"
        )
      }
    }
  }
}

draw_corrplot()


# Versions to report in the Methods
cat(R.version.string, "\nboot", as.character(packageVersion("boot")),
    "\ncorrplot", as.character(packageVersion("corrplot")), "\n")
