library(ENMeval)
library(maxnet)
library(dplyr)
library(tidyr)
library(ggplot2)

####################################################################################
#   DIAGNOSTICS for the response curves of script 07 that look odd: two peaks, a
#   spike at the cold end, or a curve cut off where the background data stop.
#   Nothing is refitted and no result of 07 / 08 is changed.
#
#   Three questions, per species and variable (BIO5, BIO6):
#   1. Is the shape in the data or made by the model?
#      "direct" curve = kernel density of the occurrence temperatures divided by
#      the kernel density of the background temperatures (no SDM involved).
#      If the direct curve has the same peaks / cut-off as the model curve, the
#      shape is in the occurrence and background data, not a model artefact.
#   2. Does it go away with more smoothing?
#      Model curve as in 07 (bw = 0.5 °C) and with bw = 1 and 1.5 °C. Section 2
#      counts the multi-peak and edge-optimum flags over ALL species per bw.
#   3. Where are the occurrences behind each peak?
#      Map of the occurrences, coloured by the side of the dip between the two
#      peaks (two-peak curves) or by "within cold_zone of the cold end" (others).
#      Two separate regions (e.g. two countries) -> recording effort or a
#      disjunct range; mixed over the range -> not a geographic artefact.
#
#   Output: one PDF (a page per species x variable) and one csv (section 2).
#   Run after script 07 (needs its niche table and curves for the flags).
####################################################################################

# ---- Paths (adjust) ----
mdl_dir     <- "G:/SDMs/SDMs_current/Results/models/BG_thickening_1000km/"
mdl_pattern <- "_ENMeval_swd\\.RData$"
out_dir     <- "G:/SDMs/SDMs_current/ThermalNiche_RawResponseCurve/"
main_tag    <- "_RawBG_Product" # outputs of 07 (use "_RawBG" for the older run)
out_pdf     <- file.path(out_dir, "Diagnostics_FlaggedCurves.pdf")
out_csv     <- file.path(out_dir, "Diagnostics_Flags_by_Bandwidth.csv")

vars <- c(
  BIO5 = "Micro_BIO5_EU_CHELSAbased_2000.2020",
  BIO6 = "Micro_BIO6_EU_CHELSAbased_2000.2020"
)
n_grid    <- 200           # as in 07
min_eff_n <- 30            # as in 07
edge_tol  <- 1             # as in 07
bws       <- c(0.5, 1, 1.5) # kernel SD (°C); 0.5 = script 07
bw_direct <- 1             # kernel SD (°C) of the direct occurrence / background curve
cold_zone <- 2             # °C from the cold end, for the map of curves without a dip

# Species to plot: empty = all flagged curves of script 07 (two or more peaks, or
# optimum at the edge of the supported range). Names as in the model files.
check_species <- c()

####################################################################################
############################   Functions (as in 07)   ##############################
####################################################################################
load_model <- function(f) {
  e <- new.env()
  load(f, envir = e)
  res <- eval.results(e$e.swd)
  best <- which(res$delta.AICc == min(res$delta.AICc, na.rm = TRUE))
  list(mdls = e$e.swd@models[best], occs = e$e.swd@occs, bg = e$e.swd@bg)
}

# Raw maxnet output at the background points, mean over tied models
raw_bg <- function(mdls, env_bg) {
  raw <- lapply(mdls, function(m) {
    lp <- as.numeric(predict(m, env_bg, type = "link", clamp = FALSE))
    r <- exp(lp - max(lp))
    r / sum(r)
  })
  Reduce(`+`, raw) / length(raw)
}

# Kernel mean of y along temperature (y = raw output: model curve of 07;
# y = 1: kernel density, up to a constant). NA where eff_n < min_eff_n.
kern <- function(t, y, x, bw) {
  K <- outer(x, t, function(g, ti) dnorm(ti, mean = g, sd = bw))
  list(sum_k = rowSums(K), sum_ky = as.numeric(K %*% y),
       eff_n = rowSums(K)^2 / rowSums(K^2))
}
curve_model <- function(t_bg, raw, x, bw) {
  k <- kern(t_bg, raw, x, bw)
  r <- ifelse(k$eff_n >= min_eff_n, k$sum_ky / k$sum_k, NA)
  r / max(r, na.rm = TRUE)
}
# Direct curve: density of occurrences / density of background, same support rule
curve_direct <- function(t_occ, t_bg, x, bw) {
  kb <- kern(t_bg, rep(1, length(t_bg)), x, bw)
  ko <- kern(t_occ, rep(1, length(t_occ)), x, bw)
  r <- ifelse(kb$eff_n >= min_eff_n, (ko$sum_k / length(t_occ)) / (kb$sum_k / length(t_bg)), NA)
  r / max(r, na.rm = TRUE)
}

runs <- function(z) sum(diff(c(FALSE, z)) == 1) # number of TRUE stretches
# Flags of a curve, as in 07: n_high = stretches with rate >= 0.5 (> 1 = two or
# more peaks); edge_opt = maximum within edge_tol of an end of the supported range
curve_flags <- function(x, r) {
  ok <- !is.na(r)
  opt <- x[which.max(r)]
  data.frame(n_high = runs(ok & r >= 0.5),
             edge_opt = min(abs(opt - range(x[ok]))) <= edge_tol,
             optimum = opt, x_lo = min(x[ok]), x_hi = max(x[ok]))
}
# Temperature of the lowest point between the two outermost stretches >= 0.5
# (NA if the curve has one peak)
dip_of <- function(x, r) {
  hi <- which(!is.na(r) & r >= 0.5)
  if (runs(!is.na(r) & r >= 0.5) < 2) return(NA_real_)
  inner <- min(hi):max(hi)
  low <- inner[!is.na(r[inner]) & r[inner] < 0.5]
  x[low[which.min(r[low])]]
}

one_species <- function(f) {
  sp <- sub(mdl_pattern, "", basename(f))
  m <- load_model(f)
  pred_names <- names(m$mdls[[1]]$samplemeans)
  raw <- raw_bg(m$mdls, m$bg[, pred_names])
  bind_rows(lapply(names(vars), function(v) {
    var <- vars[[v]]
    x <- seq(m$mdls[[1]]$varmin[[var]], m$mdls[[1]]$varmax[[var]], length.out = n_grid)
    out <- bind_rows(lapply(bws, function(b) {
      data.frame(curve = sprintf("model, bw %.1f", b), x = x,
                 rate = curve_model(m$bg[[var]], raw, x, b))
    }))
    out <- rbind(out, data.frame(curve = sprintf("direct occ/bg, bw %.1f", bw_direct), x = x,
                                 rate = curve_direct(m$occs[[var]], m$bg[[var]], x, bw_direct)))
    data.frame(species = sp, variable = v, out)
  }))
}

####################################################################################
#####################   1. Curves of all species, all bandwidths   #################
####################################################################################
mdl_files <- list.files(mdl_dir, pattern = mdl_pattern, full.names = TRUE)
if (!length(mdl_files)) stop("No model files found: ", mdl_dir)
mdl_file_of <- setNames(mdl_files, sub(mdl_pattern, "", basename(mdl_files))) # species -> file
diag_curves <- bind_rows(lapply(mdl_files, function(f) {
  cat("Curves:", basename(f), "\n")
  one_species(f)
}))

####################################################################################
######################   2. Flags per bandwidth (all species)   ####################
####################################################################################
# Per variable and curve type: number of species with two or more peaks
# (n_multipeak) and with the optimum at an end of the supported range (n_edge_opt).
# If the multi-peak count drops strongly from bw 0.5 to 1 or 1.5, the second
# peaks are narrow (noise at the 0.5 °C scale). The direct curve shows how many
# of them are in the occurrence data themselves.
flags <- diag_curves %>%
  group_by(species, variable, curve) %>%
  group_modify(~ curve_flags(.x$x, .x$rate)) %>%
  ungroup()
flag_summary <- flags %>%
  group_by(variable, curve) %>%
  summarise(n_species = n(), n_multipeak = sum(n_high > 1), n_edge_opt = sum(edge_opt),
            .groups = "drop")
print(flag_summary, n = Inf)
write.csv(flag_summary, out_csv, row.names = FALSE)

# Do the model curve (bw 0.5) and the direct curve agree per species?
# r_curves = Pearson correlation of the two curves over the grid values where
# both are defined; d_optimum = model optimum - direct optimum (°C)
agree <- diag_curves %>%
  filter(curve %in% c("model, bw 0.5", sprintf("direct occ/bg, bw %.1f", bw_direct))) %>%
  mutate(curve = ifelse(grepl("^model", curve), "model", "direct")) %>%
  pivot_wider(names_from = curve, values_from = rate) %>%
  group_by(species, variable) %>%
  summarise(r_curves = cor(model, direct, use = "complete.obs"),
            d_optimum = x[which.max(model)] - x[which.max(direct)], .groups = "drop")
agree %>%
  group_by(variable) %>%
  summarise(r_median = median(r_curves), r_q05 = quantile(r_curves, 0.05),
            share_opt_within_1C = mean(abs(d_optimum) <= 1))
agree %>% arrange(r_curves) %>% head(15) # species where model and data disagree most

####################################################################################
###################   3. Plots: curves and occurrence map per species   ############
####################################################################################
main_flags <- filter(flags, curve == "model, bw 0.5")
to_plot <- if (length(check_species) > 0) {
  filter(main_flags, species %in% check_species)
} else {
  filter(main_flags, n_high > 1 | edge_opt)
}
cat("Curves to plot:", nrow(to_plot), "\n")

pdf(out_pdf, width = 11, height = 5)
for (i in seq_len(nrow(to_plot))) {
  sp <- to_plot$species[i]
  v <- to_plot$variable[i]
  d <- filter(diag_curves, species == sp, variable == v)
  main <- filter(d, curve == "model, bw 0.5")
  dip <- dip_of(main$x, main$rate)
  # Split temperature for the map: the dip (two peaks), otherwise cold_zone
  # inside the cold end of the supported range
  split_t <- if (is.na(dip)) to_plot$x_lo[i] + cold_zone else dip
  split_lab <- if (is.na(dip)) sprintf("within %g °C of the cold end", cold_zone) else "cold side of the dip"

  p1 <- ggplot(d, aes(x, rate, colour = curve)) +
    geom_line(na.rm = TRUE, linewidth = 0.7) +
    geom_vline(xintercept = split_t, linetype = 2, colour = "grey40") +
    labs(x = paste("Microclimate", v, "(°C)"), y = "Relative occurrence rate (max = 1)",
         colour = NULL, title = paste(sp, "-", v),
         subtitle = sprintf("%s%s; dashed = split used in the map (%.1f °C)",
                            ifelse(to_plot$n_high[i] > 1, "two or more peaks", "one peak"),
                            ifelse(to_plot$edge_opt[i], ", optimum at the edge", ""), split_t)) +
    theme_bw() +
    theme(legend.position = "bottom")

  m <- load_model(mdl_file_of[[sp]])
  occ <- data.frame(m$occs[, c("Longitude", "Latitude")], t = m$occs[[vars[[v]]]])
  occ$side <- ifelse(occ$t <= split_t, split_lab, "rest")
  p2 <- ggplot() +
    geom_point(data = m$bg, aes(Longitude, Latitude), colour = "grey85", size = 0.2) +
    geom_point(data = occ, aes(Longitude, Latitude, colour = side), size = 0.5, alpha = 0.6) +
    coord_equal() +
    labs(colour = NULL, x = NULL, y = NULL,
         title = sprintf("Occurrences (n = %d; %d %s)", nrow(occ),
                         sum(occ$side != "rest"), split_lab),
         subtitle = "grey = background points") +
    theme_bw() +
    theme(legend.position = "bottom")
  print(cowplot::plot_grid(p1, p2, nrow = 1))
}
dev.off()
