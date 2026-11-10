library(ENMeval)
library(maxnet)
library(dplyr)
library(tidyr)
library(ggplot2)

####################################################################################
#   Species thermal niches (BIO5, BIO6) from the SDM response curves, and
#   community-inferred temperature (CIT).
#
#   MAIN ANALYSIS. Replaces the binary-range sampling of
#   07c_SpeciesThermalNiche_BinaryRange_CIT.R: the niche comes from the fitted
#   model itself, without thresholding. The partial-dependence version is kept as
#   a sensitivity check in 07a_SpeciesThermalNiche_PartialDependence_Sensitivity.R.
#     - Model: the ENMeval maxnet model(s) with the lowest delta AICc per species
#       (10_TrainCurrentSDMs.R: SWD, raw predictor values, 10,000 background
#       points from the 1000 km buffer-overlap surface). Ties are averaged.
#     - Response curve: realised relative occurrence rate along BIO5 /
#       BIO6. Raw maxnet output (estimates f1(z)/f(z)) is predicted at the
#       background points and averaged along temperature with a Gaussian kernel.
#       The background is the reference distribution f(z) of the model, so no
#       extra weights. Other predictors vary with temperature as they do in the
#       background (not a partial-dependence curve). Rescaled to max = 1; grid
#       values with too few background points nearby (eff_n < min_eff_n) are NA.
#     - Niche statistics: the realised curve is normalised to a density over the
#       grid -> Q05, median, mean, Q95, width; optimum = temperature of max rate.
#   The niche table has the same columns as in script 07c.
#     - CIT (section 2): from the full curves, not one value per species. Each
#       plot-survey gets a posterior over temperature from the product of the
#       curves of its species (pdf method: Kühl et al. 2002; Chevalier et al.
#       2014), tempered for non-independent species; CIT = posterior mean. The
#       median-based CIT of script 07c is kept as a sensitivity check (*_med).
####################################################################################

# ---- Paths (adjust) ----
mdl_dir     <- "N:/SDMs/SDMs_current/Results/models/BG_thickening_1000km/"
mdl_pattern <- "_ENMeval_swd\\.RData$"
out_dir     <- "N:/SDMs/SDMs_current/ThermalNiche_RawResponseCurve/"
# Added to every output name; the same names without the tag are the
# partial-dependence results of script 07a
method_tag  <- "_RawBG"
vars <- c(
  BIO5 = "Micro_BIO5_EU_CHELSAbased_2000.2020",
  BIO6 = "Micro_BIO6_EU_CHELSAbased_2000.2020"
)
n_grid    <- 200 # temperature values along each response curve
bw        <- 0.5 # kernel SD (°C) for the realised curve
min_eff_n <- 30  # minimum effective number of background points per grid value
edge_tol  <- 1   # optimum within this distance (°C) of a curve end -> edge_opt

####################################################################################
#####################   1. Response curves and thermal niche  ######################
####################################################################################
# Raw output of the selected model(s) at the background points: how much more
# (or less) often the species occurs at each point than at an average background
# point, given all its predictors. Each model is scaled to sum to 1 (as MaxEnt
# raw output), so tied models can be averaged; subtracting max(lp) avoids
# overflow in exp().
raw_bg <- function(mdls, env_bg) {
  raw <- lapply(mdls, function(m) {
    lp <- as.numeric(predict(m, env_bg, type = "link", clamp = FALSE))
    r <- exp(lp - max(lp))
    r / sum(r)
  })
  Reduce(`+`, raw) / length(raw)
}

# Realised curve: kernel (Nadaraya-Watson) mean of raw output at each grid value.
#   - Why a mean over background points: points with temperature near T carry
#     their real values of the other predictors, so their mean raw output equals
#     (share of occurrences at T) / (share of background at T), i.e. the relative
#     occurrence rate along temperature alone, without fixing other predictors.
#   - Nadaraya-Watson: weighted mean, weights from a Gaussian kernel (SD = bw)
#     on the distance to T, so closer points count more; a smooth version of
#     averaging within temperature bins, without bin edges.
#   - eff_n = Kish's effective number of background points behind that value,
#     (sum w)^2 / sum w^2: weighted points count only partly (e.g. weights 1,
#     0.61, 0.14 -> eff_n 2.2). Values with eff_n < min_eff_n (curve ends, few
#     background points) are set to NA instead of trusting a noisy mean.
resp_realised <- function(t_bg, raw, x) {
  K <- outer(x, t_bg, function(g, ti) dnorm(ti, mean = g, sd = bw))
  sum_k <- rowSums(K)
  r <- as.numeric(K %*% raw) / sum_k
  eff_n <- sum_k^2 / rowSums(K^2)
  ok <- sum_k > 0 & eff_n >= min_eff_n
  r[is.na(ok) | !ok] <- NA
  data.frame(rate = r / max(r, na.rm = TRUE), eff_n = eff_n)
}

# Niche statistics from a curve treated as a density over the grid
# (NA grid values, i.e. outside the background support, are dropped)
curve_stats <- function(x, suit) {
  keep <- !is.na(suit)
  x <- x[keep]
  suit <- suit[keep]
  w <- suit / sum(suit)
  cdf <- cumsum(w)
  q <- function(p) x[which(cdf >= p)[1]]
  data.frame(
    Q05 = q(0.05),
    median = q(0.5),
    mean = sum(x * w),
    optimum = x[which.max(suit)],
    Q95 = q(0.95),
    width = q(0.95) - q(0.05),
    # TRUE: optimum within edge_tol of the edge of the supported range ->
    # monotonic curve, optimum (and to a lesser extent the other statistics)
    # truncated. A tolerance, as small wiggles at the cut-off can put the
    # maximum a few grid values inside the edge.
    edge_opt = min(abs(x[which.max(suit)] - range(x))) <= edge_tol
  )
}

niche_one_species <- function(mdl_file, vars, n_grid) {
  species_name <- sub(mdl_pattern, "", basename(mdl_file))
  e <- new.env()
  load(mdl_file, envir = e) # e.swd
  e.swd <- e$e.swd

  # Selected model(s): minimum delta AICc, ties averaged (which() drops NA AICc)
  res <- eval.results(e.swd)
  if (all(is.na(res$delta.AICc))) stop("delta.AICc is NA for every setting: ", species_name)
  best <- which(res$delta.AICc == min(res$delta.AICc, na.rm = TRUE))
  mdls <- e.swd@models[best]
  mdl <- mdls[[1]]

  # Background with its predictor values (SWD); model predictors only
  pred_names <- names(mdl$samplemeans)
  stopifnot(all(pred_names %in% names(e.swd@bg)))
  env_bg <- e.swd@bg[, pred_names]
  raw <- raw_bg(mdls, env_bg)

  # Which temperature features are retained (union over tied models)
  feats <- unique(unlist(lapply(mdls, function(m) names(m$betas))))

  curves <- list()
  stats <- list()
  for (v in names(vars)) {
    var <- vars[[v]]
    x <- seq(mdl$varmin[[var]], mdl$varmax[[var]], length.out = n_grid)
    rc <- resp_realised(env_bg[[var]], raw, x)

    curves[[v]] <- data.frame(
      species = species_name, variable = v, x = x,
      rate = rc$rate, eff_n = rc$eff_n
    )
    stats[[v]] <- data.frame(
      species = species_name,
      variable = v,
      curve_stats(x, rc$rate),
      n_feat_var = sum(grepl(var, feats, fixed = TRUE)), # 0 -> only via correlated predictors
      n_occs = nrow(e.swd@occs),
      n_bg = nrow(env_bg),
      # Silverman's rule-of-thumb bandwidth of the background temperatures,
      # to check that the fixed bw lies within the range suggested by the data
      bw_silverman = bw.nrd0(env_bg[[var]][!is.na(env_bg[[var]])]),
      tune_args = paste(as.character(res$tune.args[best]), collapse = " | ")
    )
  }
  list(stats = do.call(rbind, stats), curves = do.call(rbind, curves))
}

mdl_files <- list.files(mdl_dir, pattern = mdl_pattern, full.names = TRUE)

# ---- Test run on a few species first ----
# TRUE: run only the species in test_species (or the first n_test files if
# test_species is empty) and write to a separate *_TEST.csv.
# FALSE: run all species.
test_run     <- FALSE
test_species <- c("Viola reichenbachiana", "Paris quadrifolia", "Actaea spicata",
                  "Brachypodium sylvaticum", "Calamagrostis chalybaea")
n_test       <- 3

if (test_run) {
  if (length(test_species) > 0) {
    mdl_files <- mdl_files[grepl(paste(test_species, collapse = "|"), basename(mdl_files))]
  } else {
    mdl_files <- head(mdl_files, n_test)
  }
}
print(basename(mdl_files))

# A species that fails (e.g. corrupt model file) is skipped and listed below
res_all <- lapply(mdl_files, function(f) {
  cat("Response curves:", basename(f), "\n")
  tryCatch({
    print(system.time(r <- niche_one_species(f, vars, n_grid)))
    r
  }, error = function(e) {
    cat("  ERROR:", conditionMessage(e), "\n")
    NULL
  })
})
failed <- basename(mdl_files)[vapply(res_all, is.null, logical(1))]
if (length(failed) > 0) message("Failed species: ", paste(failed, collapse = ", "))
res_all <- Filter(Negate(is.null), res_all)
niches_rc <- do.call(rbind, lapply(res_all, `[[`, "stats"))
curves_rc <- do.call(rbind, lapply(res_all, `[[`, "curves"))
rownames(niches_rc) <- NULL
rownames(curves_rc) <- NULL

dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
suffix <- if (test_run) "_TEST" else ""
write.csv(niches_rc, file.path(out_dir, paste0("Species_ThermalNiche_ResponseCurve_BIO5_BIO6", method_tag, suffix, ".csv")),
  row.names = FALSE
)
saveRDS(curves_rc, file.path(out_dir, paste0("Species_ResponseCurves_BIO5_BIO6", method_tag, suffix, ".rds")))

# Unit check: bw assumes °C (BIO5 roughly 10 to 35, BIO6 roughly -20 to 5)
curves_rc %>%
  filter(!is.na(rate)) %>%
  group_by(variable) %>%
  summarise(min = min(x), max = max(x))

# Checks: monotonic curves (optimum at the range edge) and temperature not in the model
niches_rc %>% filter(edge_opt | n_feat_var == 0)

# Bandwidth check: range of Silverman's bandwidth over species vs the fixed bw
niches_rc %>%
  group_by(variable) %>%
  summarise(
    bw_used = bw,
    min = min(bw_silverman), q05 = quantile(bw_silverman, 0.05),
    median = median(bw_silverman), q95 = quantile(bw_silverman, 0.95),
    max = max(bw_silverman),
    share_below_bw = mean(bw_silverman < bw)
  )

# Test check: response curves with Q05, median and Q95
if (test_run) {
  for (sp in unique(curves_rc$species)) {
    d <- filter(curves_rc, species == sp, !is.na(rate))
    s <- filter(niches_rc, species == sp)
    p <- ggplot(d, aes(x, rate)) +
      geom_line(linewidth = 1) +
      geom_vline(data = s, aes(xintercept = Q05), linetype = 2, colour = "grey40") +
      geom_vline(data = s, aes(xintercept = median), linetype = 2, colour = "grey40") +
      geom_vline(data = s, aes(xintercept = Q95), linetype = 2, colour = "grey40") +
      facet_wrap(~variable, scales = "free_x") +
      labs(x = "Microclimate temperature (°C)", y = "Relative occurrence rate (max = 1)", title = sp) +
      theme_bw()
    print(p)
  }
}

####################################################################################
#####################   1.1 Check the saved response curves  #######################
####################################################################################
# Reads the saved outputs of section 1, so it can run without re-running it
niches_chk <- read.csv(file.path(out_dir, paste0("Species_ThermalNiche_ResponseCurve_BIO5_BIO6", method_tag, ".csv")))
curves_chk <- readRDS(file.path(out_dir, paste0("Species_ResponseCurves_BIO5_BIO6", method_tag, ".rds")))

# ---- Completeness: every model file has a species with both variables ----
sp_models <- sub(mdl_pattern, "", list.files(mdl_dir, pattern = mdl_pattern))
cat("Model files:", length(sp_models), "| species in curves:", n_distinct(curves_chk$species),
    "| species in niche table:", n_distinct(niches_chk$species), "\n")
setdiff(sp_models, unique(curves_chk$species))     # failed or missing species
curves_chk %>%
  count(species, variable) %>%
  filter(n != n_grid)                              # should be empty
niches_chk %>%
  count(species) %>%
  filter(n != length(vars))                        # should be empty

# ---- Curve checks per species x variable ----
#   - share_supported: share of the grid with a value (rest: eff_n < min_eff_n)
#   - x_lo / x_hi: supported temperature range
#   - n_gaps: NA stretches inside the supported range (expected 0: NA only at the ends)
#   - n_high: separate stretches with rate >= 0.5; > 1 = two or more peaks
#   - max_rate: should be 1 (rescaled); bad_values: non-finite or negative rates
runs <- function(z) sum(diff(c(FALSE, z)) == 1) # number of TRUE stretches
curve_chk <- curves_chk %>%
  arrange(species, variable, x) %>%
  group_by(species, variable) %>%
  summarise(
    share_supported = mean(!is.na(rate)),
    x_lo = suppressWarnings(min(x[!is.na(rate)])),
    x_hi = suppressWarnings(max(x[!is.na(rate)])),
    n_gaps = {
      s <- which(!is.na(rate))
      if (length(s) == 0) NA_integer_ else runs(is.na(rate[min(s):max(s)]))
    },
    n_high = runs(!is.na(rate) & rate >= 0.5),
    max_rate = suppressWarnings(max(rate, na.rm = TRUE)),
    bad_values = sum(!is.na(rate) & (!is.finite(rate) | rate < 0)),
    min_eff_n = min(eff_n, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  left_join(niches_chk, by = c("species", "variable"))

# Overview per variable
curve_chk %>%
  group_by(variable) %>%
  summarise(
    n = n(),
    supported_q05 = quantile(share_supported, 0.05),
    supported_median = median(share_supported),
    n_gaps = sum(n_gaps > 0, na.rm = TRUE),
    n_multipeak = sum(n_high > 1),
    n_max_not_1 = sum(abs(max_rate - 1) > 1e-8),
    n_bad_values = sum(bad_values > 0),
    n_edge_opt = sum(edge_opt),
    n_temp_not_in_model = sum(n_feat_var == 0),
    median_q05 = quantile(median, 0.05), median_q50 = median(median),
    median_q95 = quantile(median, 0.95),
    width_q05 = quantile(width, 0.05), width_q50 = median(width),
    width_q95 = quantile(width, 0.95)
  ) %>%
  print(width = Inf)

# Niche statistics in the expected order: Q05 <= median <= Q95, optimum and
# median inside the supported range (rows returned = problems). tol: the niche
# table went through write.csv, so values at the curve end (edge_opt optima)
# can differ from the .rds grid in the last digits.
tol <- 1e-6
curve_chk %>%
  filter(!(Q05 <= median & median <= Q95) | width <= 0 |
           median < x_lo - tol | median > x_hi + tol |
           optimum < x_lo - tol | optimum > x_hi + tol)

# Flagged curves, to look at with plot_curves() below:
#   few supported values, gaps, two or more peaks, monotonic (edge_opt), or
#   temperature not in the model (curve only through correlated predictors)
flagged <- curve_chk %>%
  filter(share_supported < 0.5 | n_gaps > 0 | n_high > 1 | edge_opt | n_feat_var == 0) %>%
  dplyr::select(species, variable, share_supported, n_gaps, n_high, edge_opt, n_feat_var,
                median, width, n_occs)
flagged %>% count(variable)
flagged

# ---- Distributions over species ----
# Medians and widths per variable
curve_chk %>%
  dplyr::select(variable, median, width) %>%
  pivot_longer(c(median, width), names_to = "stat") %>%
  ggplot(aes(value)) +
  geom_histogram(bins = 40, fill = "grey60", colour = "white") +
  facet_wrap(~ variable + stat, scales = "free") +
  labs(x = "°C", y = "Number of species") +
  theme_bw()

# BIO5 vs BIO6 median: species from warm summers should mostly also have mild
# winters (positive relation); outliers are worth a look
niches_chk %>%
  dplyr::select(species, variable, median) %>%
  pivot_wider(names_from = variable, values_from = median) %>%
  ggplot(aes(BIO6, BIO5)) +
  geom_point(alpha = 0.5) +
  labs(x = "BIO6 median (°C)", y = "BIO5 median (°C)") +
  theme_bw()

# All curves on top of each other, to spot outliers
ggplot(filter(curves_chk, !is.na(rate)), aes(x, rate, group = species)) +
  geom_line(alpha = 0.1) +
  facet_wrap(~variable, scales = "free_x") +
  labs(x = "Microclimate temperature (°C)", y = "Relative occurrence rate (max = 1)") +
  theme_bw()

# ---- Plot selected species ----
# Curve with Q05 / Q95 (dashed), median (solid) and optimum (dotted). Grey rug =
# grid values without a value (eff_n < min_eff_n). Label: median, width, number
# of occurrences, and flags.
plot_curves <- function(sp) {
  d <- filter(curves_chk, species %in% sp)
  s <- filter(curve_chk, species %in% sp) %>%
    mutate(label = sprintf("median %.1f, width %.1f\nn_occs %d%s%s%s", median, width, n_occs,
                           ifelse(edge_opt, ", edge_opt", ""),
                           ifelse(n_high > 1, ", multi-peak", ""),
                           ifelse(n_feat_var == 0, ", temp. not in model", "")))
  ggplot(d, aes(x, rate)) +
    geom_rug(data = filter(d, is.na(rate)), aes(x = x), inherit.aes = FALSE,
             sides = "b", colour = "grey70") +
    geom_line(linewidth = 0.8, na.rm = TRUE) + # NA breaks the line, so gaps stay visible
    geom_vline(data = s, aes(xintercept = Q05), linetype = 2, colour = "grey50") +
    geom_vline(data = s, aes(xintercept = Q95), linetype = 2, colour = "grey50") +
    geom_vline(data = s, aes(xintercept = median), colour = "firebrick", linewidth = 0.8) +
    geom_vline(data = s, aes(xintercept = optimum), linetype = 3, colour = "steelblue") +
    geom_label(data = s, aes(x = -Inf, y = Inf, label = label), hjust = 0, vjust = 1,
               size = 2.8, label.size = 0, alpha = 0.8, inherit.aes = FALSE) +
    facet_wrap(~ species + variable, scales = "free_x", ncol = 2) +
    scale_y_continuous(limits = c(0, 1.05)) +
    labs(x = "Microclimate temperature (°C)", y = "Relative occurrence rate (max = 1)") +
    theme_bw()
}

# Species chosen by hand (names as in the model files)
check_species <- c("Viola reichenbachiana", "Paris quadrifolia", "Actaea spicata",
                   "Brachypodium sylvaticum")
plot_curves(check_species)

# Random species, and random flagged species (re-run for another draw)
plot_curves(sample(unique(curves_chk$species), 4))
plot_curves(sample(unique(flagged$species), min(4, n_distinct(flagged$species))))

####################################################################################
########################   2. Community-inferred temperature  ######################
####################################################################################
niches_rc <- read.csv(file.path(out_dir, paste0("Species_ThermalNiche_ResponseCurve_BIO5_BIO6", method_tag, ".csv")))
curves_rc <- readRDS(file.path(out_dir, paste0("Species_ResponseCurves_BIO5_BIO6", method_tag, ".rds")))

# CIT from the full response curves (pdf method; Kühl et al. 2002, Quat. Res.
# 58: 381-392; Chevalier et al. 2014, Clim. Past 10: 2081-2098).
#   - Each realised curve r_i(T) estimates f_occ(T) / f_bg(T), i.e. how much
#     more likely T is where species i occurs. With the species of a plot as
#     independent evidence and a flat prior over T:
#       p(T | species present) ∝ prod_i r_i(T)
#     CIT = posterior mean; also SD, 90% interval (lo, hi) and mode.
#   - Unlike averaging one value per species (or averaging the curves, whose
#     mean is again the mean of the species means), the product uses the whole
#     curve shape: narrow curves constrain T more than broad ones (this replaces
#     the 1/width weighting), and monotonic curves (edge_opt) count as they are,
#     without a fake optimum.
#   - Tempering: species of a plot are not independent (shared soil, light,
#     history, predictors), so the plain product is too peaked. The log-sum is
#     multiplied by k / n (n = species in the plot): k = effective number of
#     independent species; k = 1 is the geometric mean of the curves, k = Inf
#     (capped at n) the plain product. The mode does not depend on k, the mean
#     only a little; mainly the interval width changes.
#   - k is chosen from the coverage check below: share of plot-surveys whose
#     microclimate temperature (BIO5 / BIO6 maps at the plot) lies inside the
#     90% interval, which should be close to 90%.
# Common grid: curves are on species-specific grids (varmin-varmax of each
# model), so they are interpolated to one shared temperature grid before they
# are multiplied.
#   - Outside a species' supported range (grid end or eff_n < min_eff_n) its
#     curve is held at its last supported value (approx rule = 2): no new
#     information beyond the background data.
#   - Floor at rate_floor (rates have max = 1), so one noisy tail near zero
#     cannot rule out a temperature on its own.
# Same filter as script 07c, so the two CITs cover the same plots
min_species <- 3

grid_step  <- 0.1  # °C
rate_floor <- 0.01
cred       <- 0.9  # credible interval
k_values   <- c(1, 2, 3, 5, 10, Inf)
# k used for the main CIT per variable; NA = the k whose coverage is closest to
# cred (set a number here to override)
k_main     <- c(BIO5 = NA, BIO6 = NA)

# Sensitivity checks with one value per species, as in script 07c: the median
# (*_med; less pulled by curve tails cut off at min_eff_n than the mean, and
# stable unlike the optimum), weighted by inverse niche width (*_w), the curve
# mean (*_mean) and the optimum (*_opt).
niche_value <- "median"

norm_name <- function(x) tolower(trimws(gsub("[_ ]+", " ", x)))

# forestREplot name -> SDM name, as in 07c (from 06.1_SpeciesNameMatch_SDM_forestREplot.R)
sp_match <- read.csv("I:/DATA/output/CIT/SpeciesMatch_SDM_forestREplot.csv")
sp_match <- sp_match[sp_match$used_in_cit & sp_match$match_type != "exact", ]
syn_fr2sdm <- setNames(sp_match$sdm_species, sp_match$fr_species)
fr_to_sdm <- function(x) ifelse(x %in% names(syn_fr2sdm), unname(syn_fr2sdm[x]), x)

# Optimum sensitivity check: species whose optimum lies at the edge of the curve
# (edge_opt, curve still rising where the background data end) have no real
# optimum, only the cut-off temperature. They would pull the optimum CIT toward
# that cut-off, so their optimum is set to NA and they are left out of *_opt
# only (per variable: a species flagged for BIO5 still counts in CIT_BIO6_opt).
# They stay in the main (median) CIT and the mean check, as their median and
# mean are still meaningful.
niche_wide <- niches_rc %>%
  mutate(species_key = norm_name(species),
         optimum = ifelse(edge_opt, NA, optimum)) %>%
  dplyr::select(species_key, variable, value = all_of(niche_value), width,
                sens_mean = mean, sens_opt = optimum) %>%
  pivot_wider(names_from = variable, values_from = c(value, width, sens_mean, sens_opt))

# Vegetation data, layers and 9999 values handled as in 07c: herb (H, SH) and
# shrub (S) layer; 9999 = not surveyed / not monitored -> no presence, kept in
# not_monitored for CIT changes between surveys (no pseudo-turnover)
# Duplicated datasets (same plots in two versions), keep one of each:
#   - EU_010a = EU_010b plus the 1971 and 1993 surveys, in which only selected
#     species were recorded; the providers advise EU_010b for community analyses
#   - EU_009b repeats the 1976-2013 surveys of EU_009a with other cover values
#     (same species lists); EU_009a has the longer series (from 1935)
drop_datasets <- c("EU_009b", "EU_010a")
dataset_of <- function(sample) sub("^(EU_[0-9]+[a-z]?)_.*", "\\1", sample)
load("I:/DATA/input/forestREplot/version3.1/veg.data_forestREplot_V3.1.RData") # veg_data
veg <- veg_data %>%
  filter(grepl("^EU_", sample), !dataset_of(sample) %in% drop_datasets,
         layer %in% c("H", "SH", "S")) %>%
  mutate(
    species_name = fr_to_sdm(species_name),
    species_key = norm_name(species_name)
  )
# Plot-surveys not surveyed at all: every row 9999 (all layers)
not_surveyed <- veg_data %>%
  filter(grepl("^EU_", sample), !dataset_of(sample) %in% drop_datasets) %>%
  group_by(sample) %>%
  summarise(all_9999 = all(abundance == 9999), .groups = "drop") %>%
  filter(all_9999) %>%
  pull(sample)
# Species not monitored in a surveyed plot-survey (checked 2026-10-19: always the
# whole survey, i.e. all plots of that survey, as documented by the providers;
# a species that was monitored but not found has no row at all, so true
# colonisations are not affected)
not_monitored <- veg %>%
  filter(abundance == 9999, !sample %in% not_surveyed,
         species_key %in% niche_wide$species_key) %>%
  distinct(sample, species_name, species_key) %>%
  # safety: never a species with a real record in the same plot-survey
  anti_join(veg %>% filter(abundance != 9999) %>% distinct(sample, species_key),
            by = c("sample", "species_key")) %>%
  mutate(plotID = sub("_[^_]+$", "", sample), surveyTyp = sub("^.*_", "", sample))
plot_species <- veg %>%
  filter(abundance != 9999) %>%
  group_by(sample, species_name, species_key) %>%
  summarise(herb = any(layer %in% c("H", "SH")), .groups = "drop") %>%
  inner_join(niche_wide, by = "species_key")

# ---- Posterior CIT from the response curves ----
# Common grid per variable over the supported range of all species
t_grid <- lapply(c(BIO5 = "BIO5", BIO6 = "BIO6"), function(v) {
  r <- range(curves_rc$x[curves_rc$variable == v & !is.na(curves_rc$rate)])
  seq(floor(r[1]), ceiling(r[2]), by = grid_step)
})

# log r_i(T) on the common grid: species x grid matrix per variable.
# A species with fewer than 2 supported grid values gets a flat curve (no information).
log_curves <- lapply(names(t_grid), function(v) {
  d <- curves_rc[curves_rc$variable == v, ]
  m <- t(sapply(split(d, d$species), function(s) {
    if (sum(!is.na(s$rate)) < 2) return(rep(0, length(t_grid[[v]])))
    r <- approx(s$x, s$rate, xout = t_grid[[v]], rule = 2)$y
    log(pmax(r, rate_floor))
  }))
  rownames(m) <- norm_name(rownames(m))
  m
})
names(log_curves) <- names(t_grid)

# Summary of the posterior exp(wt * S) on grid x (S = sum of log curves)
post_summary <- function(S, x, wt) {
  p <- exp(wt * (S - max(S)))
  p <- p / sum(p)
  cdf <- cumsum(p)
  m <- sum(p * x)
  c(mean = m, sd = sqrt(sum(p * (x - m)^2)),
    lo = x[which(cdf >= (1 - cred) / 2)[1]],
    hi = x[which(cdf >= 1 - (1 - cred) / 2)[1]],
    mode = x[which.max(S)])
}

# Long table: one row per plot-survey x variable x k
post_cit <- function(d) {
  idx <- split(match(d$species_key, rownames(log_curves[[1]])), d$sample)
  idx <- lapply(idx, function(i) i[!is.na(i)])
  idx <- idx[lengths(idx) > 0]
  keys <- expand.grid(k = k_values, variable = names(log_curves), stringsAsFactors = FALSE)
  res <- lapply(idx, function(i) {
    S <- lapply(log_curves, function(m) colSums(m[i, , drop = FALSE]))
    n <- length(i)
    t(mapply(function(v, k) post_summary(S[[v]], t_grid[[v]], min(k, n) / n),
             keys$variable, keys$k))
  })
  data.frame(
    sample = rep(names(idx), each = nrow(keys)),
    variable = rep(keys$variable, length(idx)),
    k = rep(keys$k, length(idx)),
    n_species = rep(lengths(idx), each = nrow(keys)),
    do.call(rbind, res),
    row.names = NULL
  )
}

post_rc <- post_cit(plot_species)

# ---- Coverage check: choose k ----
# Plot temperature (T_plot), used only here, to choose k and to check accuracy:
#   - Definition: the microclimate BIO5 (max temperature of the warmest month)
#     and BIO6 (min temperature of the coldest month) of the 2000-2020 period
#     at the plot location. Not measured in the plots: it is read from the
#     same microclimate maps that were the SDM predictors, so T_plot and the
#     species curves are on the same temperature scale.
#   - Calculation: the plot coordinates (forestREplot plot data, EU_082
#     corrected) are projected to the map CRS and the value of the map cell
#     that contains the plot is taken (terra::extract, no interpolation).
#     One value per plot, the same for all its surveys (the maps are one
#     2000-2020 average).
#   - Surveys from 2000 on only (calib_from): older surveys had a cooler
#     climate than the maps and would bias the check.
#   - Map error (and plot coordinate error) adds to the difference between
#     CIT and T_plot, so the chosen k is on the conservative (wider interval)
#     side. CIT - T_plot is not a climatic debt here: the CIT is on average
#     1-2 °C warmer than T_plot (see coverage_rc$bias), a method offset that
#     cancels in delta CIT.
clim_files <- c(
  BIO5 = "N:/SDMs/SDMs_current/Predictors/Micro_BIO5_EU_CHELSAbased_2000-2020.tif",
  BIO6 = "N:/SDMs/SDMs_current/Predictors/Micro_BIO6_EU_CHELSAbased_2000-2020.tif"
)
calib_from <- 2000

# Survey years, as in script 07c: "1956-57", "1955 and 57", "1998/99" and
# "2019-2020" -> mid-point; "1963?" -> 1963; "1976 (T, S 1975)" -> 1976
parse_year <- function(x) {
  x <- sub("\\(.*\\)", "", as.character(x))
  vapply(regmatches(x, gregexpr("[0-9]{2,4}", x)), function(y) {
    if (!length(y)) return(NA_real_)
    y <- as.numeric(y)
    y[y < 100] <- floor(y[1] / 100) * 100 + y[y < 100] # "1956-57" -> 1956, 1957
    mean(y)
  }, numeric(1))
}
# Plot data, EU_082 coordinates corrected as in 01_CleanData.R (latitude and
# longitude swapped in v3.1)
load("I:/DATA/input/forestREplot/version3.1/plot.data_forestREplot_V3.1.RData") # plot_data
plot_EU <- plot_data[grepl("^EU_", plot_data$plotID), ]
i82 <- grepl("^EU_082_", plot_EU$plotID)
plot_EU[i82, c("latitude", "longitude")] <- plot_EU[i82, c("longitude", "latitude")]
stopifnot(all(plot_EU$latitude > 34 & plot_EU$latitude < 72 &
              plot_EU$longitude > -25 & plot_EU$longitude < 45))
survey_year <- plot_EU %>%
  dplyr::select(plotID, B = year_baseline_survey, R1 = year_resurvey_R1,
                R2 = year_resurvey_R2, R3 = year_resurvey_R3, R4 = year_resurvey_R4,
                R5 = year_resurvey_R5) %>%
  mutate(across(-plotID, as.character)) %>%
  pivot_longer(-plotID, names_to = "surveyTyp", values_to = "year_raw",
               values_drop_na = TRUE) %>%
  mutate(year = parse_year(year_raw), sample = paste(plotID, surveyTyp, sep = "_"))

clim <- terra::rast(clim_files)
names(clim) <- names(clim_files)
plot_pts <- terra::vect(plot_EU[, c("plotID", "longitude", "latitude")],
                        geom = c("longitude", "latitude"), crs = "EPSG:4326")
plot_temp <- data.frame(
  plotID = plot_EU$plotID,
  terra::extract(clim, terra::project(plot_pts, terra::crs(clim)), ID = FALSE)
)

calib <- post_rc %>%
  filter(n_species >= min_species) %>%
  inner_join(survey_year %>% filter(year >= calib_from) %>% dplyr::select(sample, plotID),
             by = "sample") %>%
  inner_join(plot_temp %>% pivot_longer(-plotID, names_to = "variable", values_to = "T_plot"),
             by = c("plotID", "variable")) %>%
  filter(!is.na(T_plot))

coverage_rc <- calib %>%
  group_by(variable, k) %>%
  summarise(
    n = n(),
    coverage = mean(lo <= T_plot & T_plot <= hi),
    mean_width = mean(hi - lo),
    bias = mean(mean - T_plot),
    rmse = sqrt(mean((mean - T_plot)^2)),
    .groups = "drop"
  )
print(coverage_rc, n = Inf)

for (v in names(k_main)) {
  if (is.na(k_main[[v]])) {
    cv <- coverage_rc[coverage_rc$variable == v, ]
    k_main[[v]] <- cv$k[which.min(abs(cv$coverage - cred))]
  }
}
message("k used for the main CIT: ", paste(names(k_main), k_main, sep = " = ", collapse = ", "))
if (any(coverage_rc$coverage[coverage_rc$k == 1] < cred - 0.1))
  warning("Coverage below ", cred - 0.1, " even at k = 1: intervals too narrow for some variable")

# Wide table: main CIT at k_main (CIT_BIO5, _sd, _lo, _hi, _mode) and the plain
# product as sensitivity (CIT_BIO5_prod, _prod_lo, _prod_hi)
post_wide <- function(post) {
  main <- post %>%
    filter(k == k_main[variable]) %>%
    dplyr::select(sample, n_species, variable, p = mean, p_sd = sd, p_lo = lo,
                  p_hi = hi, p_mode = mode)
  prod <- post %>%
    filter(is.infinite(k)) %>%
    dplyr::select(sample, variable, p_prod = mean, p_prod_lo = lo, p_prod_hi = hi)
  inner_join(main, prod, by = c("sample", "variable")) %>%
    pivot_wider(names_from = variable, values_from = starts_with("p"),
                names_glue = "CIT_{variable}_{.value}") %>%
    rename_with(~ sub("_p(_|$)", "\\1", .x), starts_with("CIT_"))
}

# ---- Median-based CIT (sensitivity, as in script 07c) ----
# Presence-absence CIT, unweighted and weighted by inverse niche width, and
# unweighted from the curve mean (*_mean) and optimum (*_opt).
# *_opt averages over the species with a real optimum (edge_opt species are NA,
# see above); n_species_opt_* = number of species used, NA if none.
mean_or_na <- function(x) if (all(is.na(x))) NA_real_ else mean(x, na.rm = TRUE)
cit_from <- function(d) {
  d %>%
    group_by(sample) %>%
    summarise(
      n_species = n(),
      CIT_BIO5_med = mean(value_BIO5),
      CIT_BIO6_med = mean(value_BIO6),
      CIT_BIO5_w = weighted.mean(value_BIO5, 1 / width_BIO5),
      CIT_BIO6_w = weighted.mean(value_BIO6, 1 / width_BIO6),
      CIT_BIO5_mean = mean(sens_mean_BIO5),
      CIT_BIO6_mean = mean(sens_mean_BIO6),
      CIT_BIO5_opt = mean_or_na(sens_opt_BIO5),
      CIT_BIO6_opt = mean_or_na(sens_opt_BIO6),
      n_species_opt_BIO5 = sum(!is.na(sens_opt_BIO5)),
      n_species_opt_BIO6 = sum(!is.na(sens_opt_BIO6)),
      .groups = "drop"
    )
}

# Posterior CIT (main) and median-based CIT (sensitivity) per plot-survey
cit_one <- function(d, post) {
  post_wide(post) %>%
    inner_join(cit_from(d) %>% dplyr::select(-n_species), by = "sample")
}

# Herb + shrub layer; herb layer only as sensitivity check (*_herb), as in 07c
plot_species_herb <- filter(plot_species, herb)
cit_rc <- cit_one(plot_species, post_rc) %>%
  left_join(cit_one(plot_species_herb, post_cit(plot_species_herb)) %>%
              rename_with(~ paste0(.x, "_herb"), -sample), by = "sample") %>%
  filter(n_species >= min_species) %>%
  mutate(
    across(starts_with("CIT") & ends_with("_herb"),
           ~ ifelse(!is.na(n_species_herb) & n_species_herb >= min_species, .x, NA)),
    # Optimum check: same minimum, counted over the species with a real optimum
    CIT_BIO5_opt = ifelse(n_species_opt_BIO5 >= min_species, CIT_BIO5_opt, NA),
    CIT_BIO6_opt = ifelse(n_species_opt_BIO6 >= min_species, CIT_BIO6_opt, NA),
    CIT_BIO5_opt_herb = ifelse(n_species_opt_BIO5_herb >= min_species, CIT_BIO5_opt_herb, NA),
    CIT_BIO6_opt_herb = ifelse(n_species_opt_BIO6_herb >= min_species, CIT_BIO6_opt_herb, NA),
    # sample = "EU_xxx_plot_survey": split back into plotID and survey type
    plotID = sub("_[^_]+$", "", sample),
    surveyTyp = sub("^.*_", "", sample)
  )

cit_rc %>%
  summarise(
    r_BIO5 = cor(CIT_BIO5, CIT_BIO5_herb, use = "complete.obs"),
    r_BIO6 = cor(CIT_BIO6, CIT_BIO6_herb, use = "complete.obs"),
    mean_diff_BIO5 = mean(CIT_BIO5 - CIT_BIO5_herb, na.rm = TRUE),
    mean_diff_BIO6 = mean(CIT_BIO6 - CIT_BIO6_herb, na.rm = TRUE)
  )

# Sensitivity: posterior CIT (main) vs plain product, posterior mode and the
# one-value-per-species CITs (median, width-weighted median, mean, optimum).
# Mean difference = sensitivity - main. The optimum CIT is NA in plot-surveys
# where all species are edge_opt, so those are skipped.
lapply(c(product = "_prod", mode = "_mode", median = "_med", median_w = "_w",
         mean = "_mean", optimum = "_opt"), function(s) {
  cit_rc %>%
    summarise(
      r_BIO5 = cor(CIT_BIO5, .data[[paste0("CIT_BIO5", s)]], use = "complete.obs"),
      r_BIO6 = cor(CIT_BIO6, .data[[paste0("CIT_BIO6", s)]], use = "complete.obs"),
      mean_diff_BIO5 = mean(.data[[paste0("CIT_BIO5", s)]] - CIT_BIO5, na.rm = TRUE),
      mean_diff_BIO6 = mean(.data[[paste0("CIT_BIO6", s)]] - CIT_BIO6, na.rm = TRUE)
    )
})
# Share of species left out of the optimum check, per variable
niches_rc %>% group_by(variable) %>% summarise(n = n(), n_edge_opt = sum(edge_opt))

# ---- Edge check: truncated curves and posteriors at the grid edge ----
# Monotonic curves (edge_opt) are still high where their data end; rule 1 holds
# that value beyond, so they do not penalise temperatures past the end. In a
# plot where most species are truncated on the same side, nothing bounds the
# posterior there and it piles up at the end of the common grid: the CIT is then
# set by where the data stop, not by the species.
#   - edge_side: side of the supported range where the optimum lies (edge_opt only)
#   - n_cold_edge_* / n_warm_edge_*: species of the plot-survey truncated on that side
#   - at_edge_*: 90% interval reaches the cold ("cold") or warm ("warm") end of the grid
edge_side <- curves_rc %>%
  filter(!is.na(rate)) %>%
  group_by(species, variable) %>%
  summarise(x_lo = min(x), x_hi = max(x), .groups = "drop") %>%
  inner_join(niches_rc %>% dplyr::select(species, variable, optimum, edge_opt),
             by = c("species", "variable")) %>%
  mutate(
    species_key = norm_name(species),
    edge_side = case_when(!edge_opt ~ "none",
                          optimum - x_lo <= x_hi - optimum ~ "cold",
                          TRUE ~ "warm")
  )
edge_side %>% count(variable, edge_side)

edge_plot <- plot_species %>%
  dplyr::select(sample, species_key) %>%
  inner_join(edge_side %>% dplyr::select(species_key, variable, edge_side),
             by = "species_key", relationship = "many-to-many") %>%
  group_by(sample, variable) %>%
  summarise(n_cold_edge = sum(edge_side == "cold"), n_warm_edge = sum(edge_side == "warm"),
            .groups = "drop") %>%
  pivot_wider(names_from = variable, values_from = c(n_cold_edge, n_warm_edge))

grid_end <- function(lo, hi, v) {
  case_when(lo <= min(t_grid[[v]]) + grid_step / 2 ~ "cold",
            hi >= max(t_grid[[v]]) - grid_step / 2 ~ "warm",
            TRUE ~ "none")
}
cit_rc <- cit_rc %>%
  dplyr::select(-any_of(names(edge_plot)[-1])) %>% # safe to re-run
  left_join(edge_plot, by = "sample") %>%
  mutate(
    at_edge_BIO5 = grid_end(CIT_BIO5_lo, CIT_BIO5_hi, "BIO5"),
    at_edge_BIO6 = grid_end(CIT_BIO6_lo, CIT_BIO6_hi, "BIO6")
  )

# Share of plot-surveys whose interval reaches a grid end
cit_rc %>%
  pivot_longer(c(at_edge_BIO5, at_edge_BIO6), names_to = "variable", values_to = "at_edge") %>%
  count(variable, at_edge) %>%
  group_by(variable) %>%
  mutate(share = n / sum(n))

# Is it the truncated species? Share of plot-surveys at the cold end by the
# share of cold-truncated species in the plot
lapply(c(BIO5 = "BIO5", BIO6 = "BIO6"), function(v) {
  cit_rc %>%
    mutate(share_cold = .data[[paste0("n_cold_edge_", v)]] / n_species,
           share_cold_bin = cut(share_cold, c(-Inf, 0, 0.25, 0.5, 0.75, 1),
                                labels = c("0", "0-25%", "25-50%", "50-75%", "75-100%"))) %>%
    group_by(share_cold_bin) %>%
    summarise(n = n(), share_at_cold_end = mean(.data[[paste0("at_edge_", v)]] == "cold"),
              mean_CIT = mean(.data[[paste0("CIT_", v)]]), .groups = "drop")
})

# Accuracy against plot temperature (surveys from calib_from on): posterior vs
# median-based CIT
calib %>%
  filter(k == k_main[variable]) %>%
  inner_join(cit_rc %>% dplyr::select(sample, CIT_BIO5_med, CIT_BIO6_med), by = "sample") %>%
  mutate(med = ifelse(variable == "BIO5", CIT_BIO5_med, CIT_BIO6_med)) %>%
  group_by(variable) %>%
  summarise(
    n = n(),
    r_post = cor(mean, T_plot), rmse_post = sqrt(mean((mean - T_plot)^2)),
    r_med = cor(med, T_plot), rmse_med = sqrt(mean((med - T_plot)^2))
  )

# log_curves and t_grid: needed for the gain/loss decomposition (script 08)
save(cit_rc, post_rc, coverage_rc, k_main, niches_rc, plot_species, not_monitored, not_surveyed,
     log_curves, t_grid,
     file = paste0("I:/DATA/output/CIT/CIT_SDMresponse_BIO5_BIO6", method_tag, ".RData"))
