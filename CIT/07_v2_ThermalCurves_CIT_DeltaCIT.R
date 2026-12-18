library(ENMeval)
library(maxnet)
library(dplyr)
library(tidyr)
library(ggplot2)
library(future)
library(future.apply)

####################################################################################
#   STEP 1. Species thermal response curves (BIO5, BIO6) from the SDMs,
#   community-inferred temperature (CIT) and its change between surveys (delta CIT).
#
#   Version 2 (2026-12-07) of script 07 (07_SpeciesThermalNiche_ResponseCurve_CIT.R).
#   Decisions of 2026-12-07, implemented here:
#     - Curves: realised relative occurrence rate f1(T)/f0(T) as in 07 (raw maxnet
#       output at the thickened background, Gaussian kernel along temperature).
#       Existing LQP models, no refit.
#     - NEW: occurrence support at the curve ends. A narrow peak at the end of a
#       curve ("spike", script 08) is a high rate supported by few presences. A
#       grid value at an end of the curve is dropped from the supported range when
#       its rate is high (>= spike_rate of the curve maximum) AND fewer than
#       min_occ_n occurrences lie within the kernel (kernel-weighted count).
#       Repeated from both ends inward until the end values are either low or
#       supported by presences. Low values need no presence support: few
#       presences where background is available is information, not a gap.
#       Replaces the hand-tuned spike rule of script 08.
#     - CIT: mean of the product of the full curves of the species present
#       (pdf method), each curve floored at 0.01 and held constant beyond its
#       supported range. Presence/absence. BIO5 and BIO6 separately.
#     - Plots: >= 3 species with a curve in both surveys (main); >= 5 as comparison
#       (set "min5"). Plots whose community curve has more than 10% of its mass
#       where the curves are extended beyond their data (unsupported_fraction) in
#       the baseline OR the resurvey are flagged and left out of the analysis set
#       (in_analysis = FALSE), per variable.
#     - Covariate U: relevance-weighted truncated turnover. For each lost or gained
#       species with a truncated curve (optimum at an end of its supported range),
#       the share of the plot's community curve (mean of baseline and resurvey)
#       that lies beyond the truncated end; U = mean over all lost and gained
#       species (0 for species that are not truncated, 0 for plots without
#       turnover). U_cold / U_warm: the same for cold- / warm-truncated species only
#       (diagnostic, e.g. against the refugia index).
#   Dropped from 07 (decided 2026-12-07: one primary analysis): the tempered
#   products (k = 1, k = 5) and the one-value-per-species CITs. The partial-
#   dependence script 07a is no longer used.
#
#   Parallel: species curves (section 1) and plot-level calculations (section 2)
#   run on n_workers R sessions (future, multisession; works on Windows).
####################################################################################

# ---- Paths (adjust) ----
mdl_dir     <- "G:/SDMs/SDMs_current/Results/models/BG_thickening_1000km/"
mdl_pattern <- "_ENMeval_swd\\.RData$"
out_dir     <- "G:/SDMs/SDMs_current/ThermalNiche_RawResponseCurve/"
cit_dir     <- "I:/DATA/output/CIT/"
veg_file    <- "I:/DATA/input/forestREplot/version3.1/veg.data_forestREplot_V3.1.RData"   # veg_data
plot_file   <- "I:/DATA/input/forestREplot/version3.1/plot.data_forestREplot_V3.1.RData"  # plot_data
match_file  <- "I:/DATA/output/CIT/SpeciesMatch_SDM_forestREplot.csv"
clim_files  <- c(
  BIO5 = "G:/SDMs/SDMs_current/Predictors/Micro_BIO5_EU_CHELSAbased_2000-2020.tif",
  BIO6 = "G:/SDMs/SDMs_current/Predictors/Micro_BIO6_EU_CHELSAbased_2000-2020.tif"
)
# Added to every output name, so the outputs of version 1 are not overwritten
method_tag  <- "_RawBG_Product_v2"

vars <- c(
  BIO5 = "Micro_BIO5_EU_CHELSAbased_2000.2020",
  BIO6 = "Micro_BIO6_EU_CHELSAbased_2000.2020"
)

# ---- Settings: curves ----
n_grid     <- 200  # temperature values along each species curve
bw         <- 0.5  # kernel SD (°C)
min_eff_n  <- 30   # minimum effective number of background points per grid value
edge_tol   <- 1    # optimum within this distance (°C) of a curve end -> edge_opt
min_occ_n  <- 5    # NEW: minimum kernel-weighted number of occurrences ...
spike_rate <- 0.5  # ... at a curve end whose rate is >= this share of the curve maximum

# ---- Settings: CIT ----
grid_step   <- 0.1   # °C, common grid per variable
rate_floor  <- 0.01  # floor of each curve (max = 1)
edge_zone   <- 1     # °C from a common-grid end, for the edge-mass diagnostics
cred        <- 0.9   # central interval of the community curve (descriptive only)
min_species_sets <- c(min3 = 3, min5 = 5)  # main = min3, comparison = min5
unsupported_max  <- 0.10  # plots above this unsupported_fraction (b or e) are excluded
min_years   <- 10    # minimum interval between baseline and resurvey (years)
calib_from  <- 2000  # surveys from this year on, for the comparison with T_plot

# ---- Parallel ----
n_workers <- max(1, parallel::detectCores() - 1)
plan(multisession, workers = n_workers)

# ---- Test run on a few species first ----
test_run     <- FALSE
test_species <- c("Viola reichenbachiana", "Paris quadrifolia", "Actaea spicata",
                  "Brachypodium sylvaticum", "Milium effusum", "Poa remota")
suffix <- if (test_run) "_TEST" else ""

norm_name <- function(x) tolower(trimws(gsub("[_ ]+", " ", x)))
log_sum_exp <- function(z) {
  m <- max(z)
  if (!is.finite(m)) stop("Non-finite log values")
  m + log(sum(exp(z - m)))
}

####################################################################################
#####################   1. Species response curves and niche statistics  ##########
####################################################################################
# Log raw output at the background, normalised over the background per tied model
# and averaged over tied models (log-sum-exp avoids underflow)
raw_bg <- function(mdls, env_bg) {
  lr <- vapply(mdls, function(m) {
    lp <- as.numeric(predict(m, env_bg, type = "link", clamp = FALSE))
    if (any(!is.finite(lp))) stop("Non-finite model predictions")
    lp - log_sum_exp(lp)
  }, numeric(nrow(env_bg)))
  lr <- matrix(lr, nrow = nrow(env_bg))
  apply(lr, 1, log_sum_exp) - log(length(mdls))
}

# Realised curve along one variable: kernel mean of the raw output over the
# background (= model-implied f1(T) / f0(T)), on the log scale.
#   eff_n     : effective number of background points per grid value
#   n_occ_k   : kernel-weighted number of occurrences (weight 1 at distance 0)
#   supported : enough background (eff_n >= min_eff_n) AND not trimmed by the
#               occurrence rule at the curve ends (see header)
resp_realised <- function(t_bg, log_raw, t_occ, x) {
  if (any(!is.finite(t_bg))) stop("Non-finite background temperatures")
  ans <- t(vapply(x, function(g) {
    lk <- dnorm(t_bg, mean = g, sd = bw, log = TRUE)
    lk <- lk - max(lk)
    w <- exp(lk)
    c(log_rate = log_sum_exp(lk + log_raw) - log(sum(w)),
      eff_n = sum(w)^2 / sum(w^2),
      n_occ_k = sum(exp(-0.5 * ((t_occ - g) / bw)^2)))
  }, numeric(3)))
  log_rate <- ans[, "log_rate"]
  supported <- ans[, "eff_n"] >= min_eff_n
  if (sum(supported) < 2) stop("Fewer than two grid values with enough background")
  # Background support must be one stretch (as required in section 2)
  j <- which(supported)
  if (any(!supported[min(j):max(j)])) stop("Gap in background support")

  # Occurrence rule at the ends, one grid value at a time, rescaling after each
  # step because removing an end can change the curve maximum
  n_trim_lo <- 0L
  n_trim_hi <- 0L
  repeat {
    j <- which(supported)
    rel <- exp(log_rate - max(log_rate[supported]))
    lo <- min(j)
    hi <- max(j)
    cut_lo <- rel[lo] >= spike_rate && ans[lo, "n_occ_k"] < min_occ_n
    cut_hi <- rel[hi] >= spike_rate && ans[hi, "n_occ_k"] < min_occ_n
    if (!cut_lo && !cut_hi) break
    if (cut_lo) { supported[lo] <- FALSE; n_trim_lo <- n_trim_lo + 1L }
    if (cut_hi) { supported[hi] <- FALSE; n_trim_hi <- n_trim_hi + 1L }
    if (sum(supported) < 2) stop("Occurrence rule leaves fewer than two grid values")
  }
  lr <- log_rate - max(log_rate[supported])
  lr[!supported] <- NA_real_
  list(curve = data.frame(rate = exp(lr), log_rate = lr, supported = supported,
                          eff_n = ans[, "eff_n"], n_occ_k = ans[, "n_occ_k"]),
       n_trim_lo = n_trim_lo, n_trim_hi = n_trim_hi)
}

# Niche statistics from the supported part of a curve, treated as a density
curve_stats <- function(x, rate) {
  keep <- !is.na(rate)
  x <- x[keep]
  rate <- rate[keep]
  w <- rate / sum(rate)
  cdf <- cumsum(w)
  q <- function(p) x[which(cdf >= p)[1]]
  opt <- x[which.max(rate)]
  data.frame(
    x_lo = min(x), x_hi = max(x),
    Q05 = q(0.05), median = q(0.5), mean = sum(x * w), optimum = opt,
    Q95 = q(0.95), width = q(0.95) - q(0.05),
    # optimum within edge_tol of an end of the supported range -> truncated
    edge_opt = min(abs(opt - range(x))) <= edge_tol,
    edge_side = if (min(abs(opt - range(x))) > edge_tol) "none"
                else if (opt - min(x) <= max(x) - opt) "cold" else "warm"
  )
}

niche_one_species <- function(mdl_file) {
  species_name <- sub(mdl_pattern, "", basename(mdl_file))
  e <- new.env()
  load(mdl_file, envir = e)
  e.swd <- e$e.swd

  # Selected model(s): minimum delta AICc, ties averaged
  res <- eval.results(e.swd)
  if (all(is.na(res$delta.AICc))) stop("delta.AICc is NA for every setting")
  best <- which(res$delta.AICc == min(res$delta.AICc, na.rm = TRUE))
  mdls <- e.swd@models[best]
  pred_names <- names(mdls[[1]]$samplemeans)
  stopifnot(all(pred_names %in% names(e.swd@bg)), all(vars %in% names(e.swd@occs)))
  env_bg <- e.swd@bg[, pred_names]
  raw <- raw_bg(mdls, env_bg)
  feats <- unique(unlist(lapply(mdls, function(m) names(m$betas))))

  curves <- list()
  stats <- list()
  for (v in names(vars)) {
    var <- vars[[v]]
    x <- seq(mdls[[1]]$varmin[[var]], mdls[[1]]$varmax[[var]], length.out = n_grid)
    t_occ <- e.swd@occs[[var]]
    t_occ <- t_occ[is.finite(t_occ)]
    rc <- resp_realised(env_bg[[var]], raw, t_occ, x)
    curves[[v]] <- data.frame(species = species_name, variable = v, x = x, rc$curve)
    stats[[v]] <- data.frame(
      species = species_name, variable = v,
      curve_stats(x, rc$curve$rate),
      trim_lo_C = rc$n_trim_lo * diff(x[1:2]),   # °C removed by the occurrence rule
      trim_hi_C = rc$n_trim_hi * diff(x[1:2]),
      n_feat_var = sum(grepl(var, feats, fixed = TRUE)), # 0 -> only via correlated predictors
      n_occs = nrow(e.swd@occs), n_bg = nrow(env_bg),
      tune_args = paste(as.character(res$tune.args[best]), collapse = " | ")
    )
  }
  list(stats = do.call(rbind, stats), curves = do.call(rbind, curves))
}

mdl_files <- list.files(mdl_dir, pattern = mdl_pattern, full.names = TRUE)
if (!length(mdl_files)) stop("No model files found: ", mdl_dir)
if (test_run) mdl_files <- mdl_files[grepl(paste(test_species, collapse = "|"), basename(mdl_files))]

# One species per task; a species that fails is skipped and listed
t0 <- Sys.time()
res_all <- future_lapply(mdl_files, function(f) {
  tryCatch(niche_one_species(f), error = function(e) conditionMessage(e))
}, future.seed = TRUE, future.packages = c("ENMeval", "maxnet"))
print(Sys.time() - t0)
failed <- vapply(res_all, is.character, logical(1))
if (any(failed)) {
  message("Failed species:")
  print(data.frame(file = basename(mdl_files[failed]), error = unlist(res_all[failed])))
}
res_all <- res_all[!failed]
if (!length(res_all)) stop("No species produced usable curves")
niches_rc <- do.call(rbind, lapply(res_all, `[[`, "stats"))
curves_rc <- do.call(rbind, lapply(res_all, `[[`, "curves"))
rownames(niches_rc) <- rownames(curves_rc) <- NULL

dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
write.csv(niches_rc, file.path(out_dir, paste0("Species_ThermalNiche_BIO5_BIO6", method_tag, suffix, ".csv")),
          row.names = FALSE)
saveRDS(curves_rc, file.path(out_dir, paste0("Species_ResponseCurves_BIO5_BIO6", method_tag, suffix, ".rds")))

# ---- 1.1 Checks ----
# Truncated curves, curves without the temperature variable in the model, and
# how much the occurrence rule removed
niches_rc %>%
  group_by(variable) %>%
  summarise(n_species = n(),
            n_edge_cold = sum(edge_side == "cold"), n_edge_warm = sum(edge_side == "warm"),
            n_temp_not_in_model = sum(n_feat_var == 0),
            n_trimmed = sum(trim_lo_C > 0 | trim_hi_C > 0),
            trim_lo_q95 = quantile(trim_lo_C, 0.95), trim_hi_q95 = quantile(trim_hi_C, 0.95),
            trim_max = max(pmax(trim_lo_C, trim_hi_C)), .groups = "drop")

# Does the occurrence rule remove the spikes found by eye (script 08, BIO5)?
# Expected: trim_lo_C > 0, and most no longer edge_opt at the cold end.
spike_ref <- c("Stellaria nemorum", "Circaea x intermedia", "Poa remota", "Saxifraga hirsuta",
               "Campanula latifolia", "Milium effusum", "Valeriana pyrenaica",
               "Cardamine glanduligera", "Ribes spicatum", "Viola mirabilis", "Epipogium aphyllum")
niches_rc %>%
  filter(variable == "BIO5", norm_name(species) %in% norm_name(spike_ref)) %>%
  dplyr::select(species, trim_lo_C, edge_side, optimum, median, n_occs)

# Species trimmed by more than 2 °C: inspect, the rule may cut a real decline
niches_rc %>% filter(pmax(trim_lo_C, trim_hi_C) > 2) %>%
  dplyr::select(species, variable, trim_lo_C, trim_hi_C, n_occs, edge_side)

# Curve plot: supported part (black), trimmed or unsupported part (grey), median
# (red) and optimum (blue, dotted). Kernel-weighted occurrences on the right axis
# scale are not drawn; see n_occ_k in curves_rc.
plot_curves <- function(sp) {
  d <- filter(curves_rc, species %in% sp)
  s <- filter(niches_rc, species %in% sp)
  ggplot(d, aes(x)) +
    geom_rug(data = filter(d, !supported), aes(x = x), sides = "b", colour = "grey70") +
    geom_line(aes(y = rate), linewidth = 0.8, na.rm = TRUE) +
    geom_vline(data = s, aes(xintercept = median), colour = "firebrick") +
    geom_vline(data = s, aes(xintercept = optimum), linetype = 3, colour = "steelblue") +
    facet_wrap(~ species + variable, scales = "free_x", ncol = 2) +
    labs(x = "Microclimate temperature (°C)", y = "Relative occurrence rate (max = 1)") +
    theme_bw()
}
plot_curves(c("Milium effusum", "Poa remota", "Oxalis acetosella", "Paris quadrifolia"))

if (test_run) stop("Test curves saved; set test_run = FALSE before section 2")

####################################################################################
#####################   2. Community-inferred temperature   ########################
####################################################################################
# ---- 2.1 Species curves on a common grid per variable ----
t_grid <- lapply(c(BIO5 = "BIO5", BIO6 = "BIO6"), function(v) {
  r <- range(curves_rc$x[curves_rc$variable == v & curves_rc$supported])
  seq(floor(r[1]), ceiling(r[2]), by = grid_step)
})

# Interpolate a curve to the grid (linear in the rate, computed on the log scale);
# beyond the supported range the curve is held at its end value.
prepare_curve <- function(s, grid) {
  s <- s[order(s$x), ]
  ok <- s$supported & is.finite(s$log_rate)
  sx <- s$x[ok]
  lr <- s$log_rate[ok]
  out <- vapply(grid, function(g) {
    if (g <= sx[1]) return(lr[1])
    if (g >= tail(sx, 1)) return(tail(lr, 1))
    j <- findInterval(g, sx)
    f <- (g - sx[j]) / (sx[j + 1] - sx[j])
    if (f == 0) return(lr[j])
    log_sum_exp(c(log1p(-f) + lr[j], log(f) + lr[j + 1]))
  }, numeric(1))
  list(log_rate = out, supported = grid >= min(sx) & grid <= max(sx))
}
prepared <- lapply(names(t_grid), function(v) {
  d <- curves_rc[curves_rc$variable == v, ]
  sp <- split(d, d$species)
  keys <- norm_name(names(sp))
  if (anyDuplicated(keys)) stop("Duplicated normalised species names: ", v)
  out <- lapply(sp, prepare_curve, grid = t_grid[[v]])
  L <- do.call(rbind, lapply(out, `[[`, "log_rate"))
  U <- do.call(rbind, lapply(out, `[[`, "supported"))
  rownames(L) <- rownames(U) <- keys
  list(log_rate = L, supported = U)
})
names(prepared) <- names(t_grid)
log_curves_nofloor <- lapply(prepared, `[[`, "log_rate")
log_curves <- lapply(log_curves_nofloor, function(L) pmax(L, log(rate_floor)))
support_curves <- lapply(prepared, `[[`, "supported")
k_main <- c(BIO5 = Inf, BIO6 = Inf) # product of the curves (kept for script compatibility)
# Share of curve values raised by the floor
sapply(names(log_curves), function(v) mean(log_curves_nofloor[[v]] < log(rate_floor)))

# Truncation side and supported range per species and variable (named by key)
trunc_info <- lapply(c(BIO5 = "BIO5", BIO6 = "BIO6"), function(v) {
  d <- niches_rc[niches_rc$variable == v, ]
  list(side = setNames(d$edge_side, norm_name(d$species)),
       x_lo = setNames(d$x_lo, norm_name(d$species)),
       x_hi = setNames(d$x_hi, norm_name(d$species)))
})

# Species with a curve for both variables
curve_keys <- intersect(rownames(log_curves$BIO5), rownames(log_curves$BIO6))

# ---- 2.2 Vegetation data (as in script 07) ----
sp_match <- read.csv(match_file)
sp_match <- sp_match[sp_match$used_in_cit & sp_match$match_type != "exact", ]
syn_fr2sdm <- setNames(sp_match$sdm_species, sp_match$fr_species)
fr_to_sdm <- function(x) ifelse(x %in% names(syn_fr2sdm), unname(syn_fr2sdm[x]), x)

# Duplicated datasets: keep EU_010b (not EU_010a) and EU_009a (not EU_009b)
drop_datasets <- c("EU_009b", "EU_010a")
dataset_of <- function(x) sub("^(EU_[0-9]+[a-z]?)_.*", "\\1", x)
load(veg_file) # veg_data
veg <- veg_data %>%
  filter(grepl("^EU_", sample), !dataset_of(sample) %in% drop_datasets,
         layer %in% c("H", "SH", "S")) %>%
  mutate(species_name = fr_to_sdm(species_name), species_key = norm_name(species_name))
# 9999 = not surveyed (whole plot-survey) or not monitored (species in a survey)
not_surveyed <- veg_data %>%
  filter(grepl("^EU_", sample), !dataset_of(sample) %in% drop_datasets) %>%
  group_by(sample) %>%
  summarise(all_9999 = all(abundance == 9999), .groups = "drop") %>%
  filter(all_9999) %>%
  pull(sample)
not_monitored <- veg %>%
  filter(abundance == 9999, !sample %in% not_surveyed, species_key %in% curve_keys) %>%
  distinct(sample, species_name, species_key) %>%
  anti_join(veg %>% filter(abundance != 9999) %>% distinct(sample, species_key),
            by = c("sample", "species_key")) %>%
  mutate(plotID = sub("_[^_]+$", "", sample), surveyTyp = sub("^.*_", "", sample))
plot_species <- veg %>%
  filter(abundance != 9999, species_key %in% curve_keys) %>%
  group_by(sample, species_name, species_key) %>%
  summarise(herb = any(layer %in% c("H", "SH")), .groups = "drop") %>%
  distinct(sample, species_key, .keep_all = TRUE)

# Survey years and plot coordinates (EU_082: latitude and longitude swapped in v3.1)
parse_year <- function(x) {
  x <- sub("\\(.*\\)", "", as.character(x))
  vapply(regmatches(x, gregexpr("[0-9]{2,4}", x)), function(y) {
    if (!length(y)) return(NA_real_)
    y <- as.numeric(y)
    y[y < 100] <- floor(y[1] / 100) * 100 + y[y < 100]
    mean(y)
  }, numeric(1))
}
load(plot_file) # plot_data
plot_EU <- plot_data[grepl("^EU_", plot_data$plotID), ]
i82 <- grepl("^EU_082_", plot_EU$plotID)
plot_EU[i82, c("latitude", "longitude")] <- plot_EU[i82, c("longitude", "latitude")]
stopifnot(all(plot_EU$latitude > 34 & plot_EU$latitude < 72 &
              plot_EU$longitude > -25 & plot_EU$longitude < 45))
survey_year <- plot_EU %>%
  dplyr::select(plotID, B = year_baseline_survey, R1 = year_resurvey_R1, R2 = year_resurvey_R2,
                R3 = year_resurvey_R3, R4 = year_resurvey_R4, R5 = year_resurvey_R5) %>%
  mutate(across(-plotID, as.character)) %>%
  pivot_longer(-plotID, names_to = "surveyTyp", values_to = "year_raw", values_drop_na = TRUE) %>%
  mutate(year = parse_year(year_raw), sample = paste(plotID, surveyTyp, sep = "_"))

# ---- 2.3 Community curve and its summaries ----
# Product of the curves of the species with rows i, normalised over the grid
community_distribution <- function(L, i) {
  S <- colSums(L[i, , drop = FALSE])
  p <- exp(S - max(S))
  p / sum(p)
}
# Summaries of a community curve p on grid x; U = support matrix of the species
community_summary <- function(p, x, U, i) {
  m <- sum(p * x)
  cdf <- cumsum(p)
  c(CIT = m,
    sd = sqrt(sum(p * (x - m)^2)),
    lo = x[which(cdf >= (1 - cred) / 2)[1]],
    hi = x[which(cdf >= 1 - (1 - cred) / 2)[1]],
    mode = x[which.max(p)],
    # mass where curves are extended beyond their data, averaged over species
    unsupported_fraction = sum(p * (1 - colMeans(U[i, , drop = FALSE]))),
    cold_edge_mass = sum(p[x <= min(x) + edge_zone]),
    warm_edge_mass = sum(p[x >= max(x) - edge_zone]))
}

# ---- 2.4 CIT per plot-survey (all surveys; descriptive, comparison with T_plot) ----
cit_samples <- function(d, min_sp) {
  idx <- split(d$species_key, d$sample)
  idx <- idx[lengths(idx) >= min_sp]
  out <- future_lapply(names(idx), function(s) {
    keys <- unique(idx[[s]])
    do.call(rbind, lapply(names(log_curves), function(v) {
      i <- match(keys, rownames(log_curves[[v]]))
      p <- community_distribution(log_curves[[v]], i)
      data.frame(sample = s, variable = v, n_species = length(i),
                 t(community_summary(p, t_grid[[v]], support_curves[[v]], i)))
    }))
  })
  bind_rows(out)
}
cit_rc <- cit_samples(plot_species, min(min_species_sets)) %>%
  mutate(plotID = sub("_[^_]+$", "", sample), surveyTyp = sub("^.*_", "", sample))
cit_herb <- cit_samples(filter(plot_species, herb), min(min_species_sets))
# Herb + shrub layer (main) vs herb layer only
inner_join(cit_rc, cit_herb, by = c("sample", "variable"), suffix = c("", "_herb")) %>%
  group_by(variable) %>%
  summarise(r = cor(CIT, CIT_herb), mean_diff = mean(CIT - CIT_herb), .groups = "drop")

# Comparison with the microclimate map at the plot (T_plot), surveys >= calib_from.
# Descriptive only: the same maps informed the curves (see script 07).
clim <- terra::rast(clim_files)
names(clim) <- names(clim_files)
plot_pts <- terra::vect(plot_EU[, c("plotID", "longitude", "latitude")],
                        geom = c("longitude", "latitude"), crs = "EPSG:4326")
plot_temp <- data.frame(plotID = plot_EU$plotID,
                        terra::extract(clim, terra::project(plot_pts, terra::crs(clim)), ID = FALSE)) %>%
  pivot_longer(-plotID, names_to = "variable", values_to = "T_plot")
calib <- cit_rc %>%
  inner_join(survey_year %>% filter(year >= calib_from) %>% dplyr::select(sample), by = "sample") %>%
  inner_join(plot_temp, by = c("plotID", "variable")) %>%
  filter(!is.na(T_plot))
coverage_rc <- calib %>%
  group_by(variable) %>%
  summarise(n = n(), coverage = mean(lo <= T_plot & T_plot <= hi),
            bias = mean(CIT - T_plot), rmse = sqrt(mean((CIT - T_plot)^2)),
            r = cor(CIT, T_plot), .groups = "drop")
print(coverage_rc)

# ---- 2.5 Survey pairs ----
# One pair per plot (De Frenne et al. 2013): the longest pair of surveys at least
# min_years apart with at least min_sp species with a curve in both surveys
# (ties: earliest baseline). Only species monitored in both surveys count.
pres_all <- distinct(plot_species, sample, species_key)
nm_all <- distinct(not_monitored, sample, species_key)
surveys <- pres_all %>%
  distinct(sample) %>%
  inner_join(survey_year, by = "sample") %>%
  dplyr::select(plotID, sample, year)
pairs <- inner_join(surveys, surveys, by = "plotID", suffix = c("_b", "_e"),
                    relationship = "many-to-many") %>%
  filter(year_e > year_b, year_e - year_b >= min_years)
pair_species_all <- bind_rows(
  pairs %>%
    inner_join(pres_all, by = c("sample_b" = "sample"), relationship = "many-to-many") %>%
    anti_join(nm_all, by = c("sample_e" = "sample", "species_key")) %>%
    mutate(survey = "b"),
  pairs %>%
    inner_join(pres_all, by = c("sample_e" = "sample"), relationship = "many-to-many") %>%
    anti_join(nm_all, by = c("sample_b" = "sample", "species_key")) %>%
    mutate(survey = "e")
)
choose_pairs <- function(min_sp) {
  pair_species_all %>%
    count(plotID, sample_b, sample_e, year_b, year_e, survey) %>%
    pivot_wider(names_from = survey, values_from = n, values_fill = 0) %>%
    filter(b >= min_sp, e >= min_sp) %>%
    group_by(plotID) %>%
    arrange(desc(year_e - year_b), year_b, .by_group = TRUE) %>%
    slice(1) %>%
    ungroup() %>%
    transmute(plotID, sample_b, sample_e, year_b, year_e, n_years = year_e - year_b,
              n_species_b = b, n_species_e = e)
}
survey_pairs_sets <- lapply(min_species_sets, choose_pairs)
sapply(survey_pairs_sets, nrow)

# Species of the chosen pair per plot: o_b / o_e = present in baseline / resurvey
pair_species <- bind_rows(lapply(names(survey_pairs_sets), function(set) {
  pair_species_all %>%
    semi_join(survey_pairs_sets[[set]], by = c("plotID", "sample_b", "sample_e")) %>%
    distinct(plotID, species_key, survey) %>%
    mutate(val = 1) %>%
    pivot_wider(names_from = survey, values_from = val, values_fill = 0, names_prefix = "o_") %>%
    mutate(set = set)
}))

# ---- 2.6 CIT of both surveys, delta CIT, unsupported fraction and covariate U ----
pair_metrics <- function(keys_b, keys_e, v) {
  L <- log_curves[[v]]
  U <- support_curves[[v]]
  x <- t_grid[[v]]
  ib <- match(keys_b, rownames(L))
  ie <- match(keys_e, rownames(L))
  if (anyNA(c(ib, ie))) stop("Species without curve")
  pb <- community_distribution(L, ib)
  pe <- community_distribution(L, ie)
  sb <- community_summary(pb, x, U, ib)
  se <- community_summary(pe, x, U, ie)

  # Covariate U: lost and gained species; for a truncated species, the share of
  # the mean community curve beyond its truncated end
  turn <- c(setdiff(keys_b, keys_e), setdiff(keys_e, keys_b))
  pbar <- (pb + pe) / 2
  if (length(turn)) {
    side <- trunc_info[[v]]$side[turn]
    u_cold <- ifelse(side == "cold",
                     vapply(trunc_info[[v]]$x_lo[turn], function(l) sum(pbar[x < l]), numeric(1)), 0)
    u_warm <- ifelse(side == "warm",
                     vapply(trunc_info[[v]]$x_hi[turn], function(h) sum(pbar[x > h]), numeric(1)), 0)
    U_all <- mean(u_cold + u_warm)
    U_cold <- mean(u_cold)
    U_warm <- mean(u_warm)
    share_trunc <- mean(side != "none")
  } else {
    U_all <- U_cold <- U_warm <- share_trunc <- 0
  }
  c(setNames(sb, paste0(names(sb), "_b")), setNames(se, paste0(names(se), "_e")),
    n_turnover = length(turn), U = U_all, U_cold = U_cold, U_warm = U_warm,
    share_trunc_turnover = share_trunc)
}

ps_split <- split(pair_species, list(pair_species$set, pair_species$plotID), drop = TRUE)
cit_change_list <- future_lapply(ps_split, function(d) {
  kb <- d$species_key[d$o_b == 1]
  ke <- d$species_key[d$o_e == 1]
  do.call(rbind, lapply(names(log_curves), function(v)
    data.frame(set = d$set[1], plotID = d$plotID[1], variable = v, t(pair_metrics(kb, ke, v)))))
})
cit_change_all <- bind_rows(cit_change_list) %>%
  inner_join(bind_rows(lapply(names(survey_pairs_sets), function(s)
    mutate(survey_pairs_sets[[s]], set = s))), by = c("set", "plotID")) %>%
  mutate(dataset = dataset_of(plotID),
         dCIT_dec = (CIT_e - CIT_b) / (n_years / 10),
         excl_unsupported = unsupported_fraction_b > unsupported_max |
                            unsupported_fraction_e > unsupported_max,
         in_analysis = !excl_unsupported) %>%
  relocate(set, plotID, dataset, variable, year_b, year_e, n_years, n_species_b, n_species_e,
           CIT_b, CIT_e, dCIT_dec, in_analysis)

# Plots excluded by the unsupported-fraction rule, per set and variable
cit_change_all %>%
  group_by(set, variable) %>%
  summarise(n_plots = n(), n_excluded = sum(excl_unsupported),
            share_excluded = mean(excl_unsupported), .groups = "drop")
# Are the excluded plots a particular group? (datasets with most exclusions)
cit_change_all %>%
  filter(set == "min3") %>%
  group_by(variable, dataset) %>%
  summarise(n = n(), n_excl = sum(excl_unsupported), .groups = "drop") %>%
  filter(n_excl > 0) %>%
  arrange(variable, desc(n_excl))

# Delta CIT in the analysis set (°C per decade), per set and variable
cit_change_all %>%
  filter(in_analysis) %>%
  group_by(set, variable) %>%
  summarise(n_plots = n(), mean_dCIT = mean(dCIT_dec), sd_dCIT = sd(dCIT_dec),
            mean_U = mean(U), share_U_pos = mean(U > 0), .groups = "drop")

# Main objects with the names of version 1 (main set = min3)
survey_pairs <- survey_pairs_sets$min3
cit_change_rc <- filter(cit_change_all, set == "min3")

####################################################################################
################################   3. Save   #######################################
####################################################################################
# cit_change_all: one row per set (min3 = main, min5 = comparison) x plot x variable.
#   CIT_b, CIT_e (°C), dCIT_dec (°C per decade), unsupported_fraction_b/_e,
#   in_analysis (FALSE = excluded by the unsupported-fraction rule), U, U_cold,
#   U_warm (covariate), share_trunc_turnover (count-based, descriptive).
# pair_species: species per chosen pair (o_b, o_e), per set; read by step 2.
step1_settings <- list(bw = bw, min_eff_n = min_eff_n, edge_tol = edge_tol, min_occ_n = min_occ_n,
                       spike_rate = spike_rate, grid_step = grid_step, rate_floor = rate_floor,
                       min_species_sets = min_species_sets, unsupported_max = unsupported_max,
                       min_years = min_years, failed_species = basename(mdl_files[failed]))
dir.create(cit_dir, recursive = TRUE, showWarnings = FALSE)
save(niches_rc, curves_rc, log_curves, log_curves_nofloor, support_curves, t_grid, k_main,
     trunc_info, curve_keys, plot_species, not_monitored, not_surveyed, survey_year,
     cit_rc, coverage_rc, survey_pairs_sets, survey_pairs, pair_species,
     cit_change_all, cit_change_rc, step1_settings,
     file = file.path(cit_dir, paste0("Step1_CIT_DeltaCIT_BIO5_BIO6", method_tag, ".RData")))
write.csv(cit_change_all, file.path(cit_dir, paste0("Step1_DeltaCIT_perPlot", method_tag, ".csv")),
          row.names = FALSE)

plan(sequential)
