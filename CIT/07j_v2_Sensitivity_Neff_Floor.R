library(dplyr)
library(tidyr)

####################################################################################
#   SENSITIVITY of the CIT and the delta CIT of script 07_v2 to two settings:
#     - the n_eff threshold (min_eff_n = 30): a grid temperature of a species
#       curve is supported only where the effective number of background points
#       is at least this number. In 07_v2 the supported range decides
#         (1) where the curve is held at its end value (CIT),
#         (2) whether the curve is truncated and on which side (edge_side),
#         (3) the unsupported fraction of a plot, so which plots are excluded
#             (in_analysis), and
#         (4) the covariate U;
#     - the floor (rate_floor = 0.01): curve values (max = 1) below it are raised
#       to it, after the interpolation to the common temperature grid.
#   Four versions:
#       A  threshold 30, floor 0.01   (MAIN of script 07_v2)
#       B  threshold 30, no floor
#       C  no threshold, floor 0.01
#       D  no threshold, no floor
#   "No threshold" = min_eff_n = 0: every grid temperature of the species has
#   enough background. The occurrence rule at the curve ends (min_occ_n,
#   spike_rate) is NOT changed: it is applied in all versions.
#
#   Everything else is as in script 07_v2 and uses its functions and settings
#   (read from the script, see "Functions and settings of script 07_v2"). The
#   plot surveys (plot_species) and the chosen survey pairs with their species
#   (survey_pairs_sets, pair_species) are read from the main output of 07_v2, so
#   they are identical in all versions.
#
#   Part 1 needs the SDM model files (G: drive): 07_v2 does not store the curve
#   outside the supported range, so the curves are calculated again with
#   min_eff_n = 0 (same run time as section 1 of 07_v2; no model is refitted).
#   The result is saved (curves_file) and reused on later runs. Without that
#   file and without the G: drive only versions A and B run.
#
#   Scripts 07_v2 and 08_v2 are not run. No existing file is changed: outputs
#     <out_prefix>.RData                      all results
#     <out_prefix>_summary_dCIT.csv           table per set, variable and version
#     <out_prefix>_summary_CIT.csv            table per variable and version
#     <out_prefix>_Curves_NoThreshold.rds     species curves with min_eff_n = 0
####################################################################################

script07    <- "I:/GitHub/Validation_Microrefugia/CIT/07_v2_ThermalCurves_CIT_DeltaCIT.R"
main_file   <- "I:/DATA/output/CIT/Step1_CIT_DeltaCIT_BIO5_BIO6_RawBG_Product_v2.RData"
out_prefix  <- "I:/DATA/output/CIT/Step1_Sensitivity_Neff_Floor_RawBG_Product_v2"
curves_file <- paste0(out_prefix, "_Curves_NoThreshold.rds")
opt_shift   <- 1 # list species whose curve maximum moves by more than this (°C)

####################################################################################
###################   Functions and settings of script 07_v2   #####################
####################################################################################
# Only the function definitions and the settings named below are taken from
# script 07_v2; none of its other lines is run, so nothing of 07_v2 is
# recomputed or saved. "..." replaces settings (e.g. min_eff_n = 0).
keep_settings <- c("mdl_dir", "mdl_pattern", "vars", "n_grid", "bw", "min_eff_n", "edge_tol",
                   "min_occ_n", "spike_rate", "grid_step", "rate_floor", "edge_zone", "cred",
                   "min_species_sets", "unsupported_max", "n_workers")
need_funs <- c("norm_name", "log_sum_exp", "niche_one_species", "prepare_curve",
               "community_distribution", "community_summary", "pair_metrics")
load07 <- function(...) {
  e <- new.env(parent = globalenv())
  for (ex in parse(script07, keep.source = FALSE, encoding = "UTF-8")) {
    if (!is.call(ex) || !identical(ex[[1]], as.name("<-")) || !is.name(ex[[2]])) next
    is_fun <- is.call(ex[[3]]) && identical(ex[[3]][[1]], as.name("function"))
    if (is_fun || as.character(ex[[2]]) %in% keep_settings) eval(ex, e)
  }
  stopifnot(all(c(keep_settings, need_funs) %in% ls(e)))
  list2env(list(...), envir = e)
}
s07 <- load07()

versions <- data.frame(
  version = c("A", "B", "C", "D"),
  min_n = c(s07$min_eff_n, s07$min_eff_n, 0, 0), # 0 = no threshold
  floor = c(s07$rate_floor, 0, s07$rate_floor, 0) # 0 = no floor
)

# ---- Main output of script 07_v2 (read only) ----
m <- new.env()
load(main_file, envir = m)
stopifnot(m$step1_settings$min_eff_n == s07$min_eff_n,
          m$step1_settings$rate_floor == s07$rate_floor,
          m$step1_settings$min_occ_n == s07$min_occ_n,
          m$step1_settings$unsupported_max == s07$unsupported_max)
main_keys <- rownames(m$log_curves$BIO5)

####################################################################################
############   1. Species curves without the threshold (needs G:)   ################
####################################################################################
# niche_one_species() of 07_v2 with min_eff_n = 0: same format as niches_rc and
# curves_rc of 07_v2.
if (file.exists(curves_file)) {
  nt <- readRDS(curves_file)
} else if (dir.exists(s07$mdl_dir)) {
  library(ENMeval)
  library(maxnet)
  library(future)
  library(future.apply)
  s0 <- load07(min_eff_n = 0)
  mdl_files <- list.files(s0$mdl_dir, pattern = s0$mdl_pattern, full.names = TRUE)
  if (!length(mdl_files)) stop("No model files found: ", s0$mdl_dir)
  plan(multisession, workers = s0$n_workers)
  t0 <- Sys.time()
  res0 <- future_lapply(mdl_files, function(f) {
    tryCatch(s0$niche_one_species(f), error = function(e) conditionMessage(e))
  }, future.seed = TRUE, future.packages = c("ENMeval", "maxnet"))
  print(Sys.time() - t0)
  plan(sequential)
  failed0 <- vapply(res0, is.character, logical(1))
  nt <- list(niches = do.call(rbind, lapply(res0[!failed0], `[[`, "stats")),
             curves = do.call(rbind, lapply(res0[!failed0], `[[`, "curves")),
             failed = data.frame(file = basename(mdl_files[failed0]),
                                 error = unlist(res0[failed0])),
             min_eff_n = 0)
  rownames(nt$niches) <- rownames(nt$curves) <- NULL
  saveRDS(nt, curves_file)
} else {
  nt <- NULL
  versions <- versions[versions$min_n == s07$min_eff_n, ]
  message("No curve file and no model folder (", s07$mdl_dir, "): only versions ",
          paste(versions$version, collapse = " and "), " are run, from the saved main curves.")
}
# The same species in all versions: those with a curve in the main output
if (!is.null(nt)) {
  if (nrow(nt$failed)) print(nt$failed)
  miss <- setdiff(main_keys, s07$norm_name(unique(nt$curves$species)))
  if (length(miss)) stop("Species of the main output without a curve at min_eff_n = 0: ",
                         paste(miss, collapse = ", "))
  nt$curves <- nt$curves[s07$norm_name(nt$curves$species) %in% main_keys, ]
  nt$niches <- nt$niches[s07$norm_name(nt$niches$species) %in% main_keys, ]
}

####################################################################################
################   2. Curves on the common grid, per threshold   ###################
####################################################################################
# As section 2.1 of 07_v2 (those lines are not a function there): common grid
# over the supported range of all species (wider without a threshold), curves
# interpolated with prepare_curve() and held at the end value outside the
# supported range, truncation side and supported range per species.
#   L = log curves without floor, U = supported (TRUE / FALSE), species x grid
build_inputs <- function(curves, niches) {
  vv <- setNames(nm = names(s07$vars))
  grid <- lapply(vv, function(v) {
    r <- range(curves$x[curves$variable == v & curves$supported])
    seq(floor(r[1]), ceiling(r[2]), by = s07$grid_step)
  })
  prep <- lapply(vv, function(v) {
    d <- curves[curves$variable == v, ]
    sp <- split(d, d$species)
    out <- lapply(sp, s07$prepare_curve, grid = grid[[v]])
    L <- do.call(rbind, lapply(out, `[[`, "log_rate"))
    U <- do.call(rbind, lapply(out, `[[`, "supported"))
    rownames(L) <- rownames(U) <- s07$norm_name(names(sp))
    list(L = L, U = U)
  })
  trunc <- lapply(vv, function(v) {
    d <- niches[niches$variable == v, ]
    k <- s07$norm_name(d$species)
    list(side = setNames(d$edge_side, k), x_lo = setNames(d$x_lo, k), x_hi = setNames(d$x_hi, k))
  })
  list(grid = grid, L = lapply(prep, `[[`, "L"), U = lapply(prep, `[[`, "U"), trunc = trunc)
}

# Threshold of the main analysis: the saved objects of 07_v2. build_inputs()
# must reproduce them from the saved main curves.
inputs <- list()
inputs[[as.character(s07$min_eff_n)]] <- list(grid = m$t_grid, L = m$log_curves_nofloor,
                                              U = m$support_curves, trunc = m$trunc_info)
chk <- build_inputs(m$curves_rc, m$niches_rc)
if (!isTRUE(all.equal(chk$grid, m$t_grid)) ||
    !isTRUE(all.equal(chk$L, m$log_curves_nofloor, tolerance = 1e-8)) ||
    !isTRUE(all.equal(chk$U, m$support_curves)) ||
    !isTRUE(all.equal(chk$trunc, m$trunc_info)))
  stop("build_inputs() does not reproduce the curves of the main output of script 07_v2")
rm(chk)
if (!is.null(nt)) {
  inputs[["0"]] <- build_inputs(nt$curves, nt$niches)
  if (any(!is.finite(unlist(inputs[["0"]]$L)))) stop("Non-finite interpolated curve, no threshold")
}

####################################################################################
###########################   3. CIT and delta CIT   ##############################
####################################################################################
# Plot surveys: all species present with a curve, surveys with >= 3 species
# (as cit_rc of 07_v2).
survey_keys <- lapply(split(m$plot_species$species_key, m$plot_species$sample), unique)
survey_keys <- survey_keys[lengths(survey_keys) >= min(s07$min_species_sets)]
# Survey pairs: species of baseline (b) and resurvey (e) of the chosen pair, per
# set (min3 = main, min5 = comparison) and plot (as cit_change_all of 07_v2).
pair_list <- lapply(split(m$pair_species, list(m$pair_species$set, m$pair_species$plotID),
                          drop = TRUE),
                    function(d) list(set = d$set[1], plotID = d$plotID[1],
                                     b = d$species_key[d$o_b == 1], e = d$species_key[d$o_e == 1]))
pair_id <- data.frame(set = vapply(pair_list, `[[`, "", "set"),
                      plotID = vapply(pair_list, `[[`, "", "plotID"))
pairs_all <- bind_rows(lapply(names(m$survey_pairs_sets), function(s)
  mutate(m$survey_pairs_sets[[s]], set = s)))

cit_version <- function(min_n, floor) {
  inp <- inputs[[as.character(min_n)]]
  L <- lapply(inp$L, function(M) if (floor > 0) pmax(M, log(floor)) else M)
  # pair_metrics() of 07_v2 reads these four objects from its environment
  s07$log_curves <- L
  s07$support_curves <- inp$U
  s07$t_grid <- inp$grid
  s07$trunc_info <- inp$trunc
  surveys <- bind_rows(lapply(names(L), function(v) {
    s <- do.call(rbind, lapply(survey_keys, function(k) {
      i <- match(k, rownames(L[[v]]))
      s07$community_summary(s07$community_distribution(L[[v]], i), inp$grid[[v]], inp$U[[v]], i)
    }))
    data.frame(sample = names(survey_keys), variable = v, CIT = s[, "CIT"],
               unsupported_fraction = s[, "unsupported_fraction"], row.names = NULL)
  }))
  delta <- bind_rows(lapply(names(L), function(v) {
    s <- do.call(rbind, lapply(pair_list, function(z) s07$pair_metrics(z$b, z$e, v)))
    data.frame(pair_id, variable = v,
               s[, c("CIT_b", "CIT_e", "unsupported_fraction_b", "unsupported_fraction_e", "U")],
               row.names = NULL)
  })) %>%
    inner_join(dplyr::select(pairs_all, set, plotID, n_years), by = c("set", "plotID")) %>%
    mutate(dCIT_dec = (CIT_e - CIT_b) / (n_years / 10), # °C per decade
           in_analysis = !(unsupported_fraction_b > s07$unsupported_max |
                             unsupported_fraction_e > s07$unsupported_max))
  if (any(!is.finite(surveys$CIT)) || any(!is.finite(delta$dCIT_dec)))
    stop("Non-finite CIT, threshold ", min_n, ", floor ", floor)
  list(surveys = surveys, delta = delta)
}
res <- lapply(setNames(seq_len(nrow(versions)), versions$version), function(j) {
  cat("Version", versions$version[j], "\n")
  cit_version(versions$min_n[j], versions$floor[j])
})
cit_surveys <- bind_rows(lapply(res, `[[`, "surveys"), .id = "version")
cit_delta <- bind_rows(lapply(res, `[[`, "delta"), .id = "version")

# Version A must reproduce the CIT, the delta CIT, the analysis set and U of
# the main output
chk_s <- cit_surveys %>%
  filter(version == "A") %>%
  inner_join(dplyr::select(m$cit_rc, sample, variable, main = CIT), by = c("sample", "variable"))
chk_d <- cit_delta %>%
  filter(version == "A") %>%
  inner_join(dplyr::select(m$cit_change_all, set, plotID, variable, main = dCIT_dec,
                           main_in = in_analysis, main_U = U),
             by = c("set", "plotID", "variable"))
stopifnot(nrow(chk_s) == nrow(m$cit_rc), nrow(chk_d) == nrow(m$cit_change_all),
          max(abs(chk_s$CIT - chk_s$main)) < 1e-8, max(abs(chk_d$dCIT_dec - chk_d$main)) < 1e-8,
          all(chk_d$in_analysis == chk_d$main_in), max(abs(chk_d$U - chk_d$main_U)) < 1e-8)
cat("Version A reproduces the CIT and the delta CIT of the main output\n")

####################################################################################
################################   4. Tables   ####################################
####################################################################################
# ---- 4.1 Delta CIT: one row per set, variable and version ----
# Unit of all delta CIT columns: °C per decade. Differences are version - A,
# per plot. "Common plots" = plots in the analysis set of the version AND of A.
#   n_plots            plots with a survey pair (same in all versions)
#   n_excluded         plots left out by the unsupported-fraction rule (> 10% in
#                      baseline or resurvey) in this version
#   mean_dCIT          mean delta CIT over the plots in the analysis set of this
#                      version (what this version would report)
#   n_common           number of common plots
#   mean_diff_dCIT     mean over common plots of (delta CIT - delta CIT of A)
#   q95_absdiff_dCIT, max_absdiff_dCIT   95th percentile and maximum over common
#                      plots of |delta CIT - delta CIT of A|
#   r_dCIT             Pearson correlation with A over common plots
#   pct_opposite_sign  common plots where delta CIT has the opposite sign to A (%)
#   max_absdiff_dCIT_all   maximum of |difference| over all n_plots plots
#   mean_U             mean covariate U over the analysis set of this version
summary_dCIT <- cit_delta %>%
  inner_join(cit_delta %>% filter(version == "A") %>%
               dplyr::select(set, plotID, variable, ref = dCIT_dec, ref_in = in_analysis),
             by = c("set", "plotID", "variable")) %>%
  mutate(both = in_analysis & ref_in, d = dCIT_dec - ref) %>%
  group_by(set, variable, version) %>%
  summarise(n_plots = n(), n_excluded = sum(!in_analysis),
            mean_dCIT = mean(dCIT_dec[in_analysis]),
            n_common = sum(both), mean_diff_dCIT = mean(d[both]),
            q95_absdiff_dCIT = unname(quantile(abs(d[both]), 0.95)),
            max_absdiff_dCIT = max(abs(d[both])),
            r_dCIT = cor(dCIT_dec[both], ref[both]),
            pct_opposite_sign = 100 * mean((dCIT_dec * ref)[both] < 0),
            max_absdiff_dCIT_all = max(abs(d)),
            mean_U = mean(U[in_analysis]), .groups = "drop") %>%
  inner_join(versions, by = "version") %>%
  dplyr::select(set, variable, version, min_n, floor, everything())
print(as.data.frame(summary_dCIT), digits = 4)

# ---- 4.2 CIT of the plot surveys: one row per variable and version ----
# All plot surveys with >= 3 species with a curve (no exclusion rule, as cit_rc
# of 07_v2). Unit: °C. Differences are version - A, per plot survey.
#   n_surveys          plot surveys with a CIT (same in all versions)
#   mean_diff_CIT      mean of (CIT - CIT of A)
#   mean_absdiff_CIT, q95_absdiff_CIT, max_absdiff_CIT   mean, 95th percentile
#                      and maximum of |CIT - CIT of A|
#   r_CIT              Pearson correlation with A over plot surveys
#   mean_unsupported   mean unsupported fraction of the community curve (0-1)
summary_CIT <- cit_surveys %>%
  inner_join(cit_surveys %>% filter(version == "A") %>%
               dplyr::select(sample, variable, ref = CIT), by = c("sample", "variable")) %>%
  group_by(variable, version) %>%
  summarise(n_surveys = n(), mean_diff_CIT = mean(CIT - ref),
            mean_absdiff_CIT = mean(abs(CIT - ref)),
            q95_absdiff_CIT = unname(quantile(abs(CIT - ref), 0.95)),
            max_absdiff_CIT = max(abs(CIT - ref)), r_CIT = cor(CIT, ref),
            mean_unsupported = mean(unsupported_fraction), .groups = "drop") %>%
  inner_join(versions, by = "version") %>%
  dplyr::select(variable, version, min_n, floor, everything())
print(as.data.frame(summary_CIT), digits = 4)

# ---- 4.3 Species curves: no threshold against threshold 30 ----
# One row per species and variable. _A = main (threshold 30); without suffix =
# no threshold. Supported range x_lo to x_hi, optimum and median in °C.
#   added_cold_C, added_warm_C   °C by which the supported range is longer at
#                                the cold / warm end without the threshold
species_tab <- kept_tab <- moved_tab <- NULL
if (!is.null(nt)) {
  species_tab <- m$niches_rc %>%
    dplyr::select(species, variable, x_lo_A = x_lo, x_hi_A = x_hi, optimum_A = optimum,
                  median_A = median, edge_side_A = edge_side) %>%
    inner_join(dplyr::select(nt$niches, species, variable, x_lo, x_hi, optimum, median, edge_side),
               by = c("species", "variable")) %>%
    mutate(added_cold_C = x_lo_A - x_lo, added_warm_C = x_hi - x_hi_A,
           optimum_shift = optimum - optimum_A, median_shift = median - median_A)
  # Per variable: number of species, species with a different supported range,
  # median and maximum °C added per end, species with a different truncation
  # side, species whose optimum moves by more than opt_shift °C
  kept_tab <- species_tab %>%
    group_by(variable) %>%
    summarise(n_species = n(),
              n_range_changed = sum(abs(added_cold_C) > 1e-8 | abs(added_warm_C) > 1e-8),
              median_added_cold_C = median(added_cold_C), max_added_cold_C = max(added_cold_C),
              median_added_warm_C = median(added_warm_C), max_added_warm_C = max(added_warm_C),
              n_edge_side_changed = sum(edge_side != edge_side_A),
              n_optimum_moved = sum(abs(optimum_shift) > opt_shift), .groups = "drop")
  print(as.data.frame(kept_tab), digits = 3)
  # Species with a different truncation side or a moved optimum
  moved_tab <- species_tab %>%
    filter(edge_side != edge_side_A | abs(optimum_shift) > opt_shift) %>%
    arrange(variable, desc(abs(optimum_shift))) %>%
    dplyr::select(variable, species, edge_side_A, edge_side, optimum_A, optimum, optimum_shift,
                  added_cold_C, added_warm_C)
  print(as.data.frame(moved_tab), digits = 3)
}

####################################################################################
################################   5. Save   #######################################
####################################################################################
# cit_surveys: version x plot survey x variable (CIT, unsupported_fraction).
# cit_delta: version x set x plot x variable (CIT_b, CIT_e, dCIT_dec, U,
#   unsupported_fraction_b/_e, in_analysis).
sens_settings <- list(versions = versions, main_file = main_file, script07 = script07,
                      opt_shift = opt_shift, bw = s07$bw, min_occ_n = s07$min_occ_n,
                      spike_rate = s07$spike_rate, unsupported_max = s07$unsupported_max,
                      note = "Same plot surveys and survey pairs in all versions; differences = version - A")
t_grids <- lapply(inputs, `[[`, "grid")
save(summary_dCIT, summary_CIT, kept_tab, moved_tab, species_tab, cit_surveys, cit_delta,
     t_grids, sens_settings, file = paste0(out_prefix, ".RData"))
write.csv(summary_dCIT, paste0(out_prefix, "_summary_dCIT.csv"), row.names = FALSE)
write.csv(summary_CIT, paste0(out_prefix, "_summary_CIT.csv"), row.names = FALSE)
