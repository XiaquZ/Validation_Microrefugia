library(ENMeval)
library(maxnet)
library(terra)
library(dplyr)
library(tidyr)
library(ggplot2)

####################################################################################
#   SENSITIVITY CHECK: species thermal response curves (BIO5, BIO6) without the
#   background points in cells where ForestTemp extrapolates.
#
#   Same realised curve as the main analysis (07_SpeciesThermalNiche_ResponseCurve_CIT.R,
#   section 1), except that background points in forest cells with a ForestTemp
#   extrapolation value > extrap_cut are dropped BEFORE the kernel average.
#     - Why: the microclimate BIO5 / BIO6 maps are ForestTemp offsets (Haesen et
#       al. 2021, Glob. Change Biol. 27: 6307-6319) added to CHELSA. Their
#       extrapolation map (Fig. 5a) gives, per 25 m cell, the percentage of
#       quantitative covariates of the offset model outside the range of the
#       logger data. Where it is > 0 the offset, and so BIO5 / BIO6, is less
#       reliable (mainly northern Scandinavia, the high Alps, southern Spain).
#       In snowy areas winter offsets are partly a snow-insulation effect on the
#       loggers (their section 3.2), which can bias BIO6 there.
#     - Question: are the cold-cut curves and the cold-end spikes of script 07
#       (definitions in script 08, section 1) caused by background points in
#       extrapolated cells?
#     - Cutoff: extrap_cut = 0, i.e. only cells where no covariate is outside
#       the training range are kept. Cells with no extrapolation value (NA, e.g.
#       outside the ForestTemp forest mask) are dropped as well and counted.
#
#   NOT a refit. The SDMs (10_TrainCurrentSDMs.R) were fitted with all
#   occurrences and all background points; only the averaging set changes.
#   The raw output at a kept point is still the model's estimate of
#   f_occ(z) / f_bg(z) for the full background, so the masked curve is the
#   occurrence rate over the reliable part of the background, from a model that
#   also learned from the extrapolated cells. Read the result as a diagnostic of
#   how much the curve shapes depend on those cells, not as a new main curve.
#   The share of occurrences in extrapolated cells is reported per species
#   (n_occs_extrap), as a hint of how far a refit could change the model.
#
#   Background coordinates: ENMevaluate() stores the coordinates given to it
#   (columns Longitude, Latitude) in e.swd@bg. In 10_TrainCurrentSDMs.R they are
#   in the CRS of the predictor rasters (the 1000 km buffer is in metres, so a
#   projected CRS, not degrees, despite the column names). Here they get the CRS
#   of the BIO5 predictor map and are projected to the extrapolation map if needed.
#
#   Sections:
#     1. Masked response curves and niche statistics (same columns as 07, plus
#        n_bg_kept, n_bg_extrap, n_bg_na, n_occs_extrap)
#     2. Comparison with the main curves of 07: supported range, cold-cut and
#        spike species (rules of script 08), niche medians and widths
#     3. forestREplot plots (the 3,041 plots with a CIT change) in extrapolated
#        cells, per dataset
#     4. Delta CIT per plot from the masked curves (CIT as in 07, section 2)
#        and comparison with the main delta CIT
####################################################################################

# ---- Paths (adjust) ----
mdl_dir     <- "G:/SDMs/SDMs_current/Results/models/BG_thickening_1000km/"
mdl_pattern <- "_ENMeval_swd\\.RData$"
out_dir     <- "G:/SDMs/SDMs_current/ThermalNiche_RawResponseCurve/" # same folder as 07
main_tag    <- "_RawBG"                # outputs of 07 (main curves)
method_tag  <- "_RawBG_ExtrapMask0"    # outputs of this script
# ForestTemp extrapolation map (figshare 10.6084/m9.figshare.14618235, v5):
# percentage of quantitative covariates outside the training range, 25 m, EPSG:3035
extrap_file <- "G:/Input/ForestTemp_new/extrapolation.tif"
# Predictor map used only for its CRS (the CRS of the background coordinates)
bio5_file   <- "G:/SDMs/SDMs_current/Predictors/Micro_BIO5_EU_CHELSAbased_2000-2020.tif"
extrap_cut  <- 0 # keep cells with extrapolation <= extrap_cut

vars <- c(
  BIO5 = "Micro_BIO5_EU_CHELSAbased_2000.2020",
  BIO6 = "Micro_BIO6_EU_CHELSAbased_2000.2020"
)
n_grid    <- 200 # as in 07
bw        <- 0.5 # as in 07
min_eff_n <- 30  # as in 07
edge_tol  <- 1   # as in 07

stopifnot(file.exists(extrap_file), file.exists(bio5_file))
extrap <- rast(extrap_file)
if (nlyr(extrap) > 1) stop("The extrapolation file has ", nlyr(extrap), " layers; choose one.")
crs_bg <- crs(rast(bio5_file))

####################################################################################
#####################   1. Masked response curves and niche  #######################
####################################################################################
# Functions as in 07 (copied, so 07 does not need to be sourced)
raw_bg <- function(mdls, env_bg) {
  raw <- lapply(mdls, function(m) {
    lp <- as.numeric(predict(m, env_bg, type = "link", clamp = FALSE))
    r <- exp(lp - max(lp))
    r / sum(r)
  })
  Reduce(`+`, raw) / length(raw)
}

resp_realised <- function(t_bg, raw, x) {
  K <- outer(x, t_bg, function(g, ti) dnorm(ti, mean = g, sd = bw))
  sum_k <- rowSums(K)
  r <- as.numeric(K %*% raw) / sum_k
  eff_n <- sum_k^2 / rowSums(K^2)
  ok <- sum_k > 0 & eff_n >= min_eff_n
  r[is.na(ok) | !ok] <- NA
  data.frame(rate = r / max(r, na.rm = TRUE), eff_n = eff_n)
}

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
    edge_opt = min(abs(x[which.max(suit)] - range(x))) <= edge_tol
  )
}

# Extrapolation value at coordinates in the background CRS
extrap_at <- function(xy) {
  stopifnot(all(c("Longitude", "Latitude") %in% names(xy)))
  pts <- vect(as.data.frame(xy[, c("Longitude", "Latitude")]),
              geom = c("Longitude", "Latitude"), crs = crs_bg)
  if (!same.crs(pts, extrap)) pts <- project(pts, crs(extrap))
  terra::extract(extrap, pts, ID = FALSE)[[1]]
}

niche_one_species_masked <- function(mdl_file, vars, n_grid) {
  species_name <- sub(mdl_pattern, "", basename(mdl_file))
  e <- new.env()
  load(mdl_file, envir = e) # e.swd
  e.swd <- e$e.swd

  if (!all(c("Longitude", "Latitude") %in% names(e.swd@bg)))
    stop("No Longitude / Latitude columns in e.swd@bg; columns are: ",
         paste(head(names(e.swd@bg), 8), collapse = ", "))

  # Selected model(s) as in 07: minimum delta AICc, ties averaged
  res <- eval.results(e.swd)
  if (all(is.na(res$delta.AICc))) stop("delta.AICc is NA for every setting: ", species_name)
  best <- which(res$delta.AICc == min(res$delta.AICc, na.rm = TRUE))
  mdls <- e.swd@models[best]
  mdl <- mdls[[1]]

  pred_names <- names(mdl$samplemeans)
  stopifnot(all(pred_names %in% names(e.swd@bg)))
  env_bg <- e.swd@bg[, pred_names]
  # Raw output over ALL background points (the model's own scaling), then subset;
  # the curve is rescaled to max = 1, so the subset needs no new scaling
  raw <- raw_bg(mdls, env_bg)

  # Extrapolation at the background and occurrence points
  ex_bg <- extrap_at(e.swd@bg)
  ex_oc <- extrap_at(e.swd@occs)
  keep <- !is.na(ex_bg) & ex_bg <= extrap_cut

  feats <- unique(unlist(lapply(mdls, function(m) names(m$betas))))

  curves <- list()
  stats <- list()
  for (v in names(vars)) {
    var <- vars[[v]]
    # Same grid as 07 (training range of the model), so curves can be compared
    # value by value; the masked curve is NA where too few kept points remain
    x <- seq(mdl$varmin[[var]], mdl$varmax[[var]], length.out = n_grid)
    rc <- resp_realised(env_bg[[var]][keep], raw[keep], x)

    curves[[v]] <- data.frame(
      species = species_name, variable = v, x = x,
      rate = rc$rate, eff_n = rc$eff_n
    )
    stats[[v]] <- data.frame(
      species = species_name,
      variable = v,
      curve_stats(x, rc$rate),
      n_feat_var = sum(grepl(var, feats, fixed = TRUE)),
      n_occs = nrow(e.swd@occs),
      n_occs_extrap = sum(!is.na(ex_oc) & ex_oc > extrap_cut),
      n_occs_na = sum(is.na(ex_oc)),
      n_bg = nrow(env_bg),
      n_bg_kept = sum(keep),
      n_bg_extrap = sum(!is.na(ex_bg) & ex_bg > extrap_cut),
      n_bg_na = sum(is.na(ex_bg)),
      # Temperature range of the dropped background points
      t_dropped_min = if (any(!keep)) min(env_bg[[var]][!keep]) else NA_real_,
      t_dropped_max = if (any(!keep)) max(env_bg[[var]][!keep]) else NA_real_,
      tune_args = paste(as.character(res$tune.args[best]), collapse = " | ")
    )
  }
  list(stats = do.call(rbind, stats), curves = do.call(rbind, curves))
}

mdl_files <- list.files(mdl_dir, pattern = mdl_pattern, full.names = TRUE)

# ---- Test run on a few species first ----
# TRUE: only test_species (cold-cut and spike species of 07 / 08 plus two
# ordinary ones), written to *_TEST files. FALSE: all species.
# First test run: check that the background coordinates fall on the
# extrapolation map (n_bg_na should be small) before running all species.
test_run     <- FALSE # test run done 2026-11-13 (6 species, n_bg_na = 0)
test_species <- c("Stellaria nemorum", "Milium effusum", "Oxalis acetosella",
                  "Paris quadrifolia", "Viola reichenbachiana", "Brachypodium sylvaticum")

if (test_run) {
  mdl_files <- mdl_files[grepl(paste(test_species, collapse = "|"), basename(mdl_files))]
}
print(basename(mdl_files))

res_all <- lapply(mdl_files, function(f) {
  cat("Masked response curves:", basename(f), "\n")
  tryCatch({
    print(system.time(r <- niche_one_species_masked(f, vars, n_grid)))
    r
  }, error = function(e) {
    cat("  ERROR:", conditionMessage(e), "\n")
    NULL
  })
})
failed <- basename(mdl_files)[vapply(res_all, is.null, logical(1))]
if (length(failed) > 0) message("Failed species: ", paste(failed, collapse = ", "))
res_all <- Filter(Negate(is.null), res_all)
niches_mask <- do.call(rbind, lapply(res_all, `[[`, "stats"))
curves_mask <- do.call(rbind, lapply(res_all, `[[`, "curves"))
rownames(niches_mask) <- NULL
rownames(curves_mask) <- NULL

suffix <- if (test_run) "_TEST" else ""
write.csv(niches_mask, file.path(out_dir, paste0("Species_ThermalNiche_ResponseCurve_BIO5_BIO6", method_tag, suffix, ".csv")),
  row.names = FALSE
)
saveRDS(curves_mask, file.path(out_dir, paste0("Species_ResponseCurves_BIO5_BIO6", method_tag, suffix, ".rds")))

# Background and occurrences in extrapolated cells, per species (one row per
# species; the counts do not depend on the variable)
bg_share <- niches_mask %>%
  filter(variable == "BIO5") %>%
  transmute(species, n_bg, n_bg_kept, n_bg_extrap, n_bg_na,
            share_bg_dropped = 1 - n_bg_kept / n_bg,
            n_occs, n_occs_extrap, n_occs_na,
            share_occs_extrap = n_occs_extrap / n_occs) %>%
  arrange(desc(share_bg_dropped))
print(as_tibble(bg_share), n = Inf)
summary(bg_share$share_bg_dropped)
summary(bg_share$share_occs_extrap)

# Temperatures of the dropped background points: mainly the cold end?
niches_mask %>%
  group_by(variable) %>%
  summarise(dropped_min_median = median(t_dropped_min, na.rm = TRUE),
            dropped_max_median = median(t_dropped_max, na.rm = TRUE))

####################################################################################
############   2. Comparison with the main curves of script 07  ####################
####################################################################################
# Reads the saved outputs, so it can run without re-running section 1
niches_mask <- read.csv(file.path(out_dir, paste0("Species_ThermalNiche_ResponseCurve_BIO5_BIO6", method_tag, suffix, ".csv")))
curves_mask <- readRDS(file.path(out_dir, paste0("Species_ResponseCurves_BIO5_BIO6", method_tag, suffix, ".rds")))
niches_main <- read.csv(file.path(out_dir, paste0("Species_ThermalNiche_ResponseCurve_BIO5_BIO6", main_tag, ".csv")))
curves_main <- readRDS(file.path(out_dir, paste0("Species_ResponseCurves_BIO5_BIO6", main_tag, ".rds")))
niches_main <- filter(niches_main, species %in% niches_mask$species)
curves_main <- filter(curves_main, species %in% curves_mask$species)

# Cold-cut and spike rules of script 08 (section 1), applied to the 200-value
# curves of 07 / 07e (script 08 applies them to the curves interpolated on the
# 0.1 °C grid, so a borderline species can differ; both versions here use the
# same function, so the comparison is like for like).
#   cold-cut: edge_opt AND optimum < median (maximum at the cold end)
#   spike:    cold-cut AND (r <= spike_drop at spike_zone inside the cold end,
#             OR a second peak >= spike_peak behind a dip <= spike_dip)
spike_zone <- 2; spike_drop <- 0.75; spike_peak <- 0.5; spike_dip <- 0.5
spike_rule <- function(x, rate) {
  ok <- !is.na(rate)
  xd <- x[ok]; r <- rate[ok] / max(rate[ok])
  r_zone <- r[which.min(abs(xd - (xd[1] + spike_zone)))]
  inner  <- xd >= xd[1] + spike_zone
  if (!any(inner)) return(r_zone <= spike_drop)
  x_peak <- xd[inner][which.max(r[inner])]
  h_peak <- max(r[inner])
  dip    <- min(r[xd <= x_peak])
  second <- x_peak - (xd[1] + spike_zone) > 1
  r_zone <- r_zone <= spike_drop
  r_zone | (second & h_peak >= spike_peak & dip <= spike_dip)
}
# Cold-end hook (not a rule of script 08; added after the test run, where the
# masked BIO6 curves of Milium, Oxalis and Paris rose again at their new cold
# end without being cold-cut, because their maximum lies elsewhere): the curve
# at its cold end is at least hook_rise above its minimum within hook_zone
# (°C) inside the cold end, AND further inside the curve rises above its
# cold-end value again (so a monotonic decline from the cold end, i.e. a
# gradual cold-cut curve, and a cold-end spike that is the curve maximum are
# NOT hooks; those are counted as cold-cut / spike above). Matters for the CIT
# because the curve is held at its cold-end value for all colder temperatures
# (script 07, section 2). eff_n_cold = effective number of background points
# at the cold end.
hook_zone <- 3; hook_rise <- 0.1
hook_rule <- function(x, rate) {
  ok <- !is.na(rate)
  xd <- x[ok]; r <- rate[ok] / max(rate[ok])
  zone <- which(xd > xd[1] & xd <= xd[1] + hook_zone)
  if (length(zone) == 0) return(FALSE)
  i_min <- zone[which.min(r[zone])]
  r[1] - r[i_min] >= hook_rise && max(r[i_min:length(r)]) > r[1]
}
classify <- function(niches, curves) {
  sp <- curves %>%
    group_by(species, variable) %>%
    summarise(cold_end = min(x[!is.na(rate)]), warm_end = max(x[!is.na(rate)]),
              spike_shape = spike_rule(x, rate),
              cold_hook = hook_rule(x, rate),
              rate_cold = (rate[!is.na(rate)] / max(rate, na.rm = TRUE))[1],
              eff_n_cold = eff_n[!is.na(rate)][1], .groups = "drop")
  niches %>%
    dplyr::select(species, variable, median, width, optimum, edge_opt) %>%
    left_join(sp, by = c("species", "variable")) %>%
    mutate(cold_cut = edge_opt & optimum < median,
           spike = cold_cut & spike_shape) %>%
    dplyr::select(-spike_shape)
}
cmp <- full_join(classify(niches_main, curves_main), classify(niches_mask, curves_mask),
                 by = c("species", "variable"), suffix = c("_main", "_mask"))

# How far the supported range moved (°C; positive cold_end shift = the curve
# now starts at a warmer temperature, i.e. the cold end was cut further)
cmp %>%
  mutate(d_cold_end = cold_end_mask - cold_end_main,
         d_warm_end = warm_end_mask - warm_end_main) %>%
  group_by(variable) %>%
  summarise(n = n(),
            cold_end_shift_median = median(d_cold_end), cold_end_shift_max = max(d_cold_end),
            warm_end_shift_median = median(d_warm_end), warm_end_shift_min = min(d_warm_end))

# Cold-cut and spike species: counts and transitions (main -> masked)
cmp %>% group_by(variable) %>%
  summarise(cold_cut_main = sum(cold_cut_main), cold_cut_mask = sum(cold_cut_mask),
            spike_main = sum(spike_main), spike_mask = sum(spike_mask))
cmp %>% count(variable, cold_cut_main, cold_cut_mask)
cmp %>% count(variable, spike_main, spike_mask)
# Cold-end hooks (curve dips, then rises again towards its cold end; maximum
# further inside)
cmp %>% count(variable, cold_hook_main, cold_hook_mask)
# Species whose class changed
cmp %>%
  filter(cold_cut_main != cold_cut_mask | spike_main != spike_mask |
           cold_hook_main != cold_hook_mask) %>%
  dplyr::select(variable, species, cold_cut_main, cold_cut_mask, spike_main, spike_mask,
                cold_hook_main, cold_hook_mask, cold_end_main, cold_end_mask) %>%
  arrange(variable, species) %>%
  as_tibble() %>% print(n = Inf)
# Hooked masked curves: value held below the cold end (rate_cold, max = 1)
# and how many background points carry it (eff_n_cold; min_eff_n = 30)
cmp %>%
  filter(cold_hook_mask) %>%
  dplyr::select(variable, species, cold_end_mask, rate_cold_main, rate_cold_mask,
                eff_n_cold_mask) %>%
  arrange(variable, desc(rate_cold_mask)) %>%
  as_tibble() %>% print(n = Inf)

# Niche median and width: masked minus main (°C)
cmp %>%
  group_by(variable) %>%
  summarise(d_median_mean = mean(median_mask - median_main),
            d_median_sd = sd(median_mask - median_main),
            r_median = cor(median_mask, median_main),
            d_width_mean = mean(width_mask - width_main),
            r_width = cor(width_mask, width_main))

# Curves, main vs masked, of the species that are cold-cut or have a cold-end
# hook in either version (6 species = both variables per page).
# pdf_file = NULL: screen only; set a path to write all pages to one PDF.
pdf_file <- NULL
cc_species <- unique(cmp$species[cmp$cold_cut_main | cmp$cold_cut_mask |
                                   cmp$cold_hook_main | cmp$cold_hook_mask])
cat("Species plotted:", length(cc_species), "\n")
if (!is.null(pdf_file)) pdf(pdf_file, width = 12, height = 8)
if (length(cc_species) > 0) {
  d <- bind_rows(
    mutate(filter(curves_main, species %in% cc_species), version = "07 main"),
    mutate(filter(curves_mask, species %in% cc_species), version = "07e masked")
  ) %>% filter(!is.na(rate))
  for (pg in split(cc_species, ceiling(seq_along(cc_species) / 6))) {
    p <- ggplot(filter(d, species %in% pg), aes(x, rate, colour = version)) +
      geom_line(linewidth = 0.8) +
      facet_wrap(species ~ variable, scales = "free_x", ncol = 4) +
      scale_colour_manual(values = c("07 main" = "grey50", "07e masked" = "#2C7BB6")) +
      labs(x = "Microclimate temperature (°C)", y = "Relative occurrence rate (max = 1)",
           colour = NULL) +
      theme_bw() + theme(legend.position = "top")
    print(p)
  }
}
if (!is.null(pdf_file)) dev.off()

# Curves that are STILL cold-cut after masking, one panel per species x
# variable (only the cold-cut variable), main vs masked. Spikes first. The
# panel title gives the class after masking (spike / gradual) and before
# (main: spike / gradual / not cold-cut, i.e. newly cold-cut by the mask).
# pdf_file_cc = NULL: screen only; set a path to write all pages to one PDF.
pdf_file_cc <- NULL
still_cc <- cmp %>%
  filter(cold_cut_mask) %>%
  mutate(class_mask = ifelse(spike_mask, "spike", "gradual"),
         class_main = case_when(spike_main ~ "spike",
                                cold_cut_main ~ "gradual",
                                TRUE ~ "not cold-cut"),
         panel = sprintf("%s | %s\nmasked: %s | main: %s", species, variable,
                         class_mask, class_main)) %>%
  arrange(desc(spike_mask), variable, species)
still_cc %>% count(variable, class_mask, class_main) %>% print()
if (!is.null(pdf_file_cc)) pdf(pdf_file_cc, width = 12, height = 8)
if (nrow(still_cc) > 0) {
  d_cc <- bind_rows(
    mutate(curves_main, version = "07 main"),
    mutate(curves_mask, version = "07e masked")
  ) %>%
    filter(!is.na(rate)) %>%
    inner_join(dplyr::select(still_cc, species, variable, panel),
               by = c("species", "variable")) %>%
    mutate(panel = factor(panel, levels = still_cc$panel))
  for (pg in split(still_cc$panel, ceiling(seq_len(nrow(still_cc)) / 12))) {
    p <- ggplot(filter(d_cc, panel %in% pg), aes(x, rate, colour = version)) +
      geom_line(linewidth = 0.8) +
      facet_wrap(~panel, scales = "free_x", ncol = 4) +
      scale_colour_manual(values = c("07 main" = "grey50", "07e masked" = "#2C7BB6")) +
      labs(x = "Microclimate temperature (°C)", y = "Relative occurrence rate (max = 1)",
           colour = NULL, title = "Still cold-cut after masking") +
      theme_bw() + theme(legend.position = "top", strip.text = element_text(size = 8))
    print(p)
  }
}
if (!is.null(pdf_file_cc)) dev.off()

####################################################################################
#############   3. forestREplot plots in extrapolated cells   ######################
####################################################################################
# The 3,041 plots with a CIT change (chosen survey pair per plot, script 07
# section 2; until 2026-11-17 read from the output of script 07c part 4, which
# has the same plots). Only the plotIDs are used here.
cit_change_07 <- local({
  load("I:/DATA/output/CIT/CIT_SDMresponse_BIO5_BIO6_RawBG_Product.RData")
  cit_change_rc
})
dataset_of <- function(x) sub("^(EU_[0-9]+[a-z]?)_.*", "\\1", x)

# Plot coordinates as in 07 (EU_082 latitude and longitude swapped in v3.1)
load("I:/DATA/input/forestREplot/version3.1/plot.data_forestREplot_V3.1.RData") # plot_data
plot_EU <- plot_data[grepl("^EU_", plot_data$plotID), ]
i82 <- grepl("^EU_082_", plot_EU$plotID)
plot_EU[i82, c("latitude", "longitude")] <- plot_EU[i82, c("longitude", "latitude")]
plot_EU <- plot_EU[plot_EU$plotID %in% unique(cit_change_07$plotID), ]

plot_pts <- vect(plot_EU[, c("plotID", "longitude", "latitude")],
                 geom = c("longitude", "latitude"), crs = "EPSG:4326")
plot_ex <- data.frame(
  plotID = plot_EU$plotID,
  extrap = terra::extract(extrap, project(plot_pts, crs(extrap)), ID = FALSE)[[1]]
) %>%
  mutate(dataset = dataset_of(plotID),
         class = case_when(is.na(extrap) ~ "NA (no ForestTemp value)",
                           extrap <= extrap_cut ~ "not extrapolated",
                           TRUE ~ "extrapolated"))

cat("Plots with a CIT change:", n_distinct(cit_change_07$plotID),
    "| with coordinates:", nrow(plot_ex), "\n")
plot_ex %>% count(class) %>% mutate(share = n / sum(n))
summary(plot_ex$extrap[plot_ex$class == "extrapolated"]) # how far (% of covariates)

# Per dataset: plots in extrapolated cells (datasets with any, most first)
plot_ex_ds <- plot_ex %>%
  group_by(dataset) %>%
  summarise(n_plots = n(),
            n_extrap = sum(class == "extrapolated"),
            n_na = sum(class == "NA (no ForestTemp value)"),
            share_extrap = n_extrap / n_plots,
            extrap_median = median(extrap[class == "extrapolated"]),
            .groups = "drop") %>%
  arrange(desc(n_extrap))
print(filter(plot_ex_ds, n_extrap > 0 | n_na > 0), n = Inf)

####################################################################################
################   4. Delta CIT from the masked curves   ###########################
####################################################################################
# CIT change per plot, computed as in the main analysis (script 07, section 2)
# but with the masked curves of section 1. Everything else is taken from the
# saved main run, so that only the species curves differ:
#   - same species lists per plot-survey and same survey pair per plot
#     (plot_species, not_monitored, survey_pairs of script 07);
#   - same common temperature grid (t_grid, 0.1 °C steps) and same floor
#     (rate_floor = 0.01);
#   - CIT = mean of the product of the floored curves of the species present
#     (k = Inf); dCIT_*_dec = (CIT_e - CIT_b) / (n_years / 10), °C per decade.
# A masked curve has a shorter supported range than the main curve (mostly at
# the cold end); as in 07 it is held at its end value beyond that range. For a
# curve with a cold-end hook (section 2) the held value is the hook value.
# Reads saved files only, so it can run without sections 1 to 3.
cit_main_tag  <- "_RawBG_Product" # main run of script 07 (section 2)
# NULL: nothing is written. Set a path to save cit_change_mask and the
# comparison tables, e.g.
# "I:/DATA/output/CIT/CIT_change_BIO5_BIO6_RawBG_ExtrapMask0.RData"
cit_mask_file <- NULL

curves_mask <- readRDS(file.path(out_dir, paste0("Species_ResponseCurves_BIO5_BIO6", method_tag, ".rds")))

m07 <- new.env()
load(paste0("I:/DATA/output/CIT/CIT_SDMresponse_BIO5_BIO6", cit_main_tag, ".RData"), envir = m07)
stopifnot(all(is.infinite(m07$k_main))) # main CIT = plain product
t_grid     <- m07$t_grid
rate_floor <- m07$rate_floor
norm_name  <- function(x) tolower(trimws(gsub("[_ ]+", " ", x))) # as in 07

# Species of each chosen survey pair, as in 07: present in a survey and
# monitored in the other survey of the pair (b = earlier, e = later survey)
pres_all <- distinct(m07$plot_species, sample, species_key)
nm_all   <- distinct(m07$not_monitored, sample, species_key)
pair_species <- bind_rows(
  m07$survey_pairs %>%
    inner_join(pres_all, by = c("sample_b" = "sample")) %>%
    anti_join(nm_all, by = c("sample_e" = "sample", "species_key")) %>%
    mutate(survey = "b"),
  m07$survey_pairs %>%
    inner_join(pres_all, by = c("sample_e" = "sample")) %>%
    anti_join(nm_all, by = c("sample_b" = "sample", "species_key")) %>%
    mutate(survey = "e")
) %>% dplyr::select(plotID, survey, species_key)

# Gaps inside the supported range of a masked curve: after dropping the
# background points in extrapolated cells, a stretch of temperatures in the
# middle of a curve can have fewer than min_eff_n effective background points
# (rate = NA) while both sides still have a value. The main curves of 07 have
# no such gaps (there a gap is an error). Here the gap is bridged by a straight
# line between the two supported values next to it, so that the species stays
# in the CIT; mask_gaps lists the curves concerned.
#   n_gaps: number of gaps in the curve; gap_from / gap_to: the supported
#   temperatures (°C) on either side of the widest gap; gap_width = gap_to -
#   gap_from (°C).
mask_gaps <- curves_mask %>%
  filter(!is.na(rate)) %>%
  arrange(species, variable, x) %>%
  group_by(species, variable) %>%
  mutate(step = x - lag(x)) %>%
  filter(!is.na(step)) %>%
  summarise(n_gaps = sum(step > 1.5 * min(step)),
            gap_from = x[which.max(step)] - max(step), gap_to = x[which.max(step)],
            gap_width = max(step), .groups = "drop") %>%
  filter(n_gaps > 0) %>%
  arrange(variable, desc(gap_width))
cat("Masked curves with a gap:", nrow(mask_gaps), "\n")
print(mask_gaps, n = Inf)

# Masked curves on the common grid of 07: rates interpolated linearly (also
# across the gaps listed in mask_gaps), held at the end value beyond the
# supported range, floored, then log (as in 07).
log_curves_mask <- lapply(setNames(names(t_grid), names(t_grid)), function(v) {
  d <- curves_mask[curves_mask$variable == v & !is.na(curves_mask$rate), ]
  sp <- split(d, d$species)
  L <- t(vapply(sp, function(s) {
    s <- s[order(s$x), ]
    if (nrow(s) < 2) stop("Invalid curve: ", s$species[1], " / ", v)
    log(pmax(approx(s$x, s$rate, xout = t_grid[[v]], rule = 2)$y, rate_floor))
  }, numeric(length(t_grid[[v]]))))
  rownames(L) <- norm_name(names(sp))
  if (anyDuplicated(rownames(L))) stop("Duplicated normalised species names: ", v)
  L
})

# Species of the survey pairs without a masked curve (should be none; a
# species that failed in section 1 would show up here)
miss <- setdiff(pair_species$species_key, rownames(log_curves_mask$BIO5))
if (length(miss) > 0) stop("No masked curve for: ", paste(miss, collapse = ", "))

# CIT (°C) of both surveys of each pair and its change per decade, from a list
# of log curves (species x grid temperature, one matrix per variable)
cit_change_from <- function(L) {
  cit <- bind_rows(lapply(names(t_grid), function(v) {
    pair_species %>%
      group_by(plotID, survey) %>%
      summarise(CIT = {
        i <- match(unique(species_key), rownames(L[[v]]))
        if (anyNA(i)) stop("Missing curve in ", plotID[1], " / ", v)
        S <- colSums(L[[v]][i, , drop = FALSE]) # log of the product
        p <- exp(S - max(S))
        sum(p * t_grid[[v]]) / sum(p)           # mean of the community curve
      }, .groups = "drop") %>%
      mutate(variable = v)
  })) %>%
    pivot_wider(names_from = c(variable, survey), values_from = CIT,
                names_glue = "CIT_{variable}_{survey}")
  m07$survey_pairs %>%
    inner_join(cit, by = "plotID") %>%
    mutate(dCIT_BIO5_dec = (CIT_BIO5_e - CIT_BIO5_b) / (n_years / 10),
           dCIT_BIO6_dec = (CIT_BIO6_e - CIT_BIO6_b) / (n_years / 10))
}
cit_change_mask <- cit_change_from(log_curves_mask)
stopifnot(nrow(cit_change_mask) == nrow(m07$survey_pairs))

# Check of this section: the same function with the main curves of 07 must
# give the saved main delta CIT (cit_change_rc)
chk <- cit_change_from(m07$log_curves) %>%
  inner_join(m07$cit_change_rc, by = "plotID", suffix = c("", "_07"))
stopifnot(nrow(chk) == nrow(m07$cit_change_rc),
          isTRUE(all.equal(chk$dCIT_BIO5_dec, chk$dCIT_BIO5_dec_07)),
          isTRUE(all.equal(chk$dCIT_BIO6_dec, chk$dCIT_BIO6_dec_07)))

# ---- Masked vs main, per plot ----
# One row per plot x variable. CIT_b = baseline CIT (°C), dCIT = CIT change
# (°C per decade); d_* = masked minus main.
cmp_cit <- bind_rows(lapply(names(t_grid), function(v) {
  data.frame(
    plotID = cit_change_mask$plotID, variable = v, n_years = cit_change_mask$n_years,
    CIT_b_mask = cit_change_mask[[paste0("CIT_", v, "_b")]],
    dCIT_mask  = cit_change_mask[[paste0("dCIT_", v, "_dec")]]
  ) %>%
    inner_join(data.frame(
      plotID = m07$cit_change_rc$plotID,
      CIT_b_main = m07$cit_change_rc[[paste0("CIT_", v, "_b")]],
      dCIT_main  = m07$cit_change_rc[[paste0("dCIT_", v, "_dec")]]
    ), by = "plotID")
})) %>%
  mutate(d_CIT_b = CIT_b_mask - CIT_b_main, d_dCIT = dCIT_mask - dCIT_main)

# Summary over plots, per variable:
#   mean_ / sd_dCIT_*: mean and SD across plots of the CIT change (°C per decade)
#   mean_d_dCIT, sd_d_dCIT, max_abs_d_dCIT: masked minus main CIT change of the
#     same plot (°C per decade): mean, SD and largest absolute value
#   r_dCIT: Pearson correlation across plots of masked and main CIT change
#   same_sign: share of plots where both versions agree on warming / cooling
#   mean_d_CIT_b, r_CIT_b: the same for the baseline CIT (°C)
cit_mask_summary <- cmp_cit %>%
  group_by(variable) %>%
  summarise(
    n_plots = n(),
    mean_dCIT_main = mean(dCIT_main), mean_dCIT_mask = mean(dCIT_mask),
    sd_dCIT_main = sd(dCIT_main), sd_dCIT_mask = sd(dCIT_mask),
    mean_d_dCIT = mean(d_dCIT), sd_d_dCIT = sd(d_dCIT),
    max_abs_d_dCIT = max(abs(d_dCIT)),
    r_dCIT = cor(dCIT_mask, dCIT_main),
    same_sign = mean(sign(dCIT_mask) == sign(dCIT_main)),
    mean_d_CIT_b = mean(d_CIT_b), r_CIT_b = cor(CIT_b_mask, CIT_b_main)
  )
print(cit_mask_summary, width = Inf)

# Plots where masking changes the CIT change most
cmp_cit %>%
  arrange(desc(abs(d_dCIT))) %>%
  dplyr::select(variable, plotID, n_years, dCIT_main, dCIT_mask, d_dCIT, d_CIT_b) %>%
  head(20)

# CIT change per plot, masked vs main (line = 1:1)
ggplot(cmp_cit, aes(dCIT_main, dCIT_mask)) +
  geom_abline(colour = "grey50") +
  geom_point(alpha = 0.3, size = 0.8) +
  facet_wrap(~variable, scales = "free") +
  labs(x = "CIT change, main curves (°C per decade)",
       y = "CIT change, masked curves (°C per decade)") +
  theme_bw()

if (!is.null(cit_mask_file)) {
  save(cit_change_mask, cmp_cit, cit_mask_summary, log_curves_mask, mask_gaps, extrap_cut,
       file = cit_mask_file)
}
