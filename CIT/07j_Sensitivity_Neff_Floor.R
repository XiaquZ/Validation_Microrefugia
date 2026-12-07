library(dplyr)
library(tidyr)

####################################################################################
#   SENSITIVITY of the CIT and the delta CIT to two settings of script 07:
#     - the n_eff threshold (min_eff_n = 30): a species curve is kept only at
#       the temperatures of its grid where the effective number of background
#       points is at least this number; outside, the curve is held at the value
#       of its nearest end;
#     - the floor (rate_floor = 0.01): curve values (max = 1) below it are raised
#       to it, after the interpolation to the common temperature grid.
#   Five versions:
#       A  threshold 30, floor 0.01   (MAIN of script 07)
#       B  threshold 30, no floor
#       C  threshold 10, floor 0.01
#       D  no threshold, floor 0.01
#       E  no threshold, no floor
#   "No threshold" = the curve is kept at every temperature of the species grid
#   where the kernel average is a finite number.
#
#   Everything else is as in script 07 and uses its functions (read from the
#   script, see "Functions and settings of script 07"): kernel average, rescaling
#   to max = 1 over the kept temperatures, common grid (0.1 °C steps over the
#   kept range of all species, so the grid is wider without a threshold),
#   interpolation, end value held outside the kept range, product of the curves.
#   The plot surveys (plot_species), the unmonitored species (not_monitored) and
#   the chosen survey pairs (survey_pairs) are read from the main output of
#   script 07, so they are identical in all versions.
#
#   Part 1 needs the SDM model files (G: drive): the kernel average below the
#   threshold is not stored by script 07, so the raw Maxent output at the
#   background points is predicted again (no model is refitted). The result is
#   saved (kernel_file) and reused on later runs. Without that file and without
#   the G: drive only versions A and B run, from the saved main curves, and
#   nothing is written.
#
#   Script 08 is not run. No existing file is changed: the outputs are
#     <out_prefix>.RData              all results
#     <out_prefix>_summary.csv        table per variable and version
#     <out_prefix>_KernelCurves.rds   kernel average and eff_n, all grid values
####################################################################################

script07    <- "I:/GitHub/Validation_Microrefugia/CIT/07_SpeciesThermalNiche_ResponseCurve_CIT.R"
main_file   <- "I:/DATA/output/CIT/CIT_SDMresponse_BIO5_BIO6_RawBG_Product.RData"
out_prefix  <- "I:/DATA/output/CIT/CIT_Sensitivity_Neff_Floor_RawBG_Product"
kernel_file <- paste0(out_prefix, "_KernelCurves.rds")
opt_shift   <- 1 # list species whose curve maximum moves by more than this (°C)
# With a threshold below 30 the kept temperatures of a species can be in
# separate stretches: in a thin tail eff_n goes below and above the threshold
# again. Script 07 never interpolates over such a gap (it stops).
#   "contiguous": keep the one unbroken stretch that contains the temperature
#                 with the most background points (highest eff_n); kept values
#                 beyond a gap are dropped and counted in gap_tab.
#   "stop":       stop and list the species, as script 07 would.
# Version A (threshold 30) has no gaps, so it is not affected.
gap_rule    <- "contiguous"

####################################################################################
####################   Functions and settings of script 07   ######################
####################################################################################
# Only the function definitions and the settings named below are taken from
# script 07; none of its other lines is run, so nothing of script 07 is
# recomputed or saved.
s07 <- new.env(parent = globalenv())
keep_settings <- c("mdl_dir", "mdl_pattern", "vars", "n_grid", "bw", "min_eff_n",
                   "min_species", "grid_step", "cred", "boundary_method", "rate_floor")
for (ex in parse(script07, keep.source = FALSE, encoding = "UTF-8")) {
  if (!is.call(ex) || !identical(ex[[1]], as.name("<-")) || !is.name(ex[[2]])) next
  is_fun <- is.call(ex[[3]]) && identical(ex[[3]][[1]], as.name("function"))
  if (is_fun || as.character(ex[[2]]) %in% keep_settings) eval(ex, s07)
}
stopifnot(all(keep_settings %in% ls(s07)),
          all(c("load_species_model", "kernel_curve", "support_curve", "common_grid",
                "prepare_all", "floor_curves", "post_cit") %in% ls(s07)))
s07$k_values <- Inf # product of the curves only (main CIT)

versions <- data.frame(
  version = c("A", "B", "C", "D", "E"),
  min_n = c(s07$min_eff_n, s07$min_eff_n, 10, 0, 0), # 0 = no threshold
  floor = c(s07$rate_floor, 0, s07$rate_floor, s07$rate_floor, 0) # 0 = no floor
)

# ---- Main output of script 07 (read only) ----
m <- new.env()
load(main_file, envir = m)
stopifnot(m$cit_settings$min_eff_n == s07$min_eff_n, m$rate_floor == s07$rate_floor,
          m$cit_settings$min_species == s07$min_species, !anyDuplicated(m$survey_pairs$plotID))

####################################################################################
############   1. Kernel average at every grid temperature (needs G:)   ############
####################################################################################
# One row per species x variable x grid temperature (200 per species):
# log_rate = log kernel average (not rescaled), eff_n = effective number of
# background points. No threshold is applied here.
if (file.exists(kernel_file)) {
  kern <- readRDS(kernel_file)
} else if (dir.exists(s07$mdl_dir)) {
  library(ENMeval)
  library(maxnet)
  mdl_files <- list.files(s07$mdl_dir, pattern = s07$mdl_pattern, full.names = TRUE)
  if (!length(mdl_files)) stop("No model files found: ", s07$mdl_dir)
  kern <- bind_rows(lapply(mdl_files, function(f) {
    cat("Kernel curves:", basename(f), "\n")
    sm <- s07$load_species_model(f)
    bind_rows(lapply(names(s07$vars), function(v) {
      var <- s07$vars[[v]]
      x <- seq(sm$mdl$varmin[[var]], sm$mdl$varmax[[var]], length.out = s07$n_grid) # as in 07
      data.frame(species = sm$species_name, variable = v, x = x,
                 s07$kernel_curve(sm$env_bg[[var]], sm$raw, x))
    }))
  }))
  saveRDS(kern, kernel_file)
} else {
  kern <- NULL
  versions <- versions[versions$min_n == s07$min_eff_n, ]
  message("No kernel file and no model folder (", s07$mdl_dir, "): only versions ",
          paste(versions$version, collapse = " and "),
          " are run, from the saved main curves, and nothing is written.")
}
if (!is.null(kern))
  stopifnot(setequal(s07$norm_name(unique(kern$species)), rownames(m$log_curves$BIO5)))

####################################################################################
#######################   2. Curves for each threshold   ##########################
####################################################################################
# Species curves with threshold min_n, in the format of curves_rc of script 07.
# A species x variable that cannot be used is returned in "fails" (fewer than
# two kept values, a gap inside the kept range, or NA / NaN / infinite values
# where a value is expected).
curves_at <- function(min_n) {
  res <- lapply(split(kern, list(kern$species, kern$variable), drop = TRUE), function(d) {
    d <- d[order(d$x), ]
    a <- as.matrix(d[, c("log_rate", "eff_n", "prediction_eff_n", "max_contribution")])
    id <- d[1, c("species", "variable")]
    gap <- NULL
    if (gap_rule == "contiguous") {
      ok <- is.finite(a[, "log_rate"]) & a[, "eff_n"] >= min_n
      run <- cumsum(c(TRUE, diff(ok) != 0)) # number of the stretch of each grid value
      main_run <- run == run[which.max(ifelse(ok, a[, "eff_n"], -Inf))]
      if (any(ok & !main_run)) {
        gap <- data.frame(id, n_dropped_beyond_gap = sum(ok & !main_run))
        a[ok & !main_run, "log_rate"] <- NA # not kept; eff_n stays as it is
      }
    }
    rc <- tryCatch(s07$support_curve(a, min_n), error = function(e) conditionMessage(e))
    if (is.character(rc)) return(list(fail = data.frame(id, problem = rc)))
    kept <- which(rc$supported)
    problem <- c(
      if (any(!is.finite(rc$log_rate[kept]) | !is.finite(rc$rate[kept]))) "NA, NaN or infinite value",
      if (any(!rc$supported[min(kept):max(kept)])) "gap inside the kept range",
      if (min_n == 0 && length(kept) < nrow(d)) "kernel average not finite at some grid values"
    )
    list(curve = data.frame(d[, c("species", "variable", "x")], rc), gap = gap,
         fail = if (length(problem)) data.frame(id, problem = paste(problem, collapse = "; ")))
  })
  list(curves = bind_rows(lapply(res, `[[`, "curve")), fails = bind_rows(lapply(res, `[[`, "fail")),
       gaps = bind_rows(lapply(res, `[[`, "gap")))
}

# Per threshold: species curves, common grid and interpolated log curves (no floor)
thresholds <- lapply(setNames(nm = unique(versions$min_n)), function(min_n) {
  if (is.null(kern)) # versions A and B only: the saved main curves
    return(list(curves = NULL, fails = NULL, grid = m$t_grid, L = m$log_curves_nofloor))
  cv <- curves_at(min_n)
  if (nrow(cv$fails)) return(list(curves = cv$curves, fails = cv$fails))
  grid <- s07$common_grid(cv$curves)
  L <- lapply(s07$prepare_all(cv$curves, grid), `[[`, "log_rate")
  if (any(!is.finite(unlist(L)))) stop("Non-finite interpolated curve, threshold ", min_n)
  list(curves = cv$curves, fails = NULL, gaps = cv$gaps, grid = grid, L = L)
})
# Species x variable with kept values beyond a gap (dropped, gap_rule "contiguous")
gap_tab <- bind_rows(lapply(names(thresholds), function(n) {
  g <- thresholds[[n]]$gaps
  if (!is.null(g) && nrow(g)) data.frame(min_n = as.numeric(n), g)
}))
if (nrow(gap_tab)) {
  cat("Kept values beyond a gap, dropped (number of grid temperatures):\n")
  print(gap_tab)
}
fails <- bind_rows(lapply(names(thresholds), function(n) {
  f <- thresholds[[n]]$fails
  if (!is.null(f) && nrow(f)) data.frame(min_n = as.numeric(n), f)
}))
if (nrow(fails)) {
  print(fails)
  stop("Species curves that cannot be used (see above); no CIT was calculated")
}
cat("NA / NaN / infinite check: no species fails in any version\n")

# Version A must reproduce the curves and the grid of the main output
if (!is.null(kern)) {
  a <- thresholds[[as.character(s07$min_eff_n)]]
  if (!isTRUE(all.equal(a$grid, m$t_grid)) ||
      !isTRUE(all.equal(a$L, m$log_curves_nofloor, tolerance = 1e-8)))
    stop("Version A does not reproduce the curves of the main output of script 07")
}

####################################################################################
###########################   3. CIT and delta CIT   ##############################
####################################################################################
# Plot surveys: all species present with a curve; kept with >= min_species
# (as cit_rc of script 07).
survey_d <- distinct(m$plot_species, sample, species_key)
# Survey pairs: the species present in a survey and monitored in the other
# survey of the pair (as cit_change_rc of script 07).
presence <- split(survey_d$species_key, survey_d$sample)
unmonitored <- split(m$not_monitored$species_key, m$not_monitored$sample)
pair_d <- bind_rows(lapply(seq_len(nrow(m$survey_pairs)), function(j) {
  z <- m$survey_pairs[j, ]
  b <- setdiff(unique(presence[[z$sample_b]]), unmonitored[[z$sample_e]])
  e <- setdiff(unique(presence[[z$sample_e]]), unmonitored[[z$sample_b]])
  stopifnot(length(b) == z$n_species_b, length(e) == z$n_species_e)
  data.frame(sample = rep(paste(z$plotID, c("b", "e"), sep = "|"), c(length(b), length(e))),
             species_key = c(b, e))
}))

cit_version <- function(min_n, floor) {
  th <- thresholds[[as.character(min_n)]]
  L <- lapply(th$L, s07$floor_curves, floor = floor)
  surveys <- s07$post_cit(survey_d, L, th$grid) %>%
    filter(n_species >= s07$min_species) %>%
    dplyr::select(sample, variable, CIT = mean)
  delta <- s07$post_cit(pair_d, L, th$grid) %>%
    mutate(plotID = sub("[|][be]$", "", sample), survey = sub("^.*[|]", "", sample)) %>%
    dplyr::select(plotID, survey, variable, CIT = mean) %>%
    pivot_wider(names_from = survey, values_from = CIT, names_prefix = "CIT_") %>%
    inner_join(dplyr::select(m$survey_pairs, plotID, n_years), by = "plotID") %>%
    mutate(dCIT_dec = (CIT_e - CIT_b) / (n_years / 10)) # °C per decade
  list(surveys = surveys, delta = delta)
}
res <- lapply(setNames(seq_len(nrow(versions)), versions$version), function(j) {
  cat("Version", versions$version[j], "\n")
  cit_version(versions$min_n[j], versions$floor[j])
})
cit_surveys <- bind_rows(lapply(res, `[[`, "surveys"), .id = "version")
cit_delta <- bind_rows(lapply(res, `[[`, "delta"), .id = "version")

# Version A must reproduce the CIT and the delta CIT of the main output
chk_s <- cit_surveys %>%
  filter(version == "A") %>%
  inner_join(m$cit_rc %>% dplyr::select(sample, BIO5 = CIT_BIO5, BIO6 = CIT_BIO6) %>%
               pivot_longer(-sample, names_to = "variable", values_to = "main"),
             by = c("sample", "variable"))
chk_d <- cit_delta %>%
  filter(version == "A") %>%
  inner_join(m$cit_change_rc %>% dplyr::select(plotID, BIO5 = dCIT_BIO5_dec, BIO6 = dCIT_BIO6_dec) %>%
               pivot_longer(-plotID, names_to = "variable", values_to = "main"),
             by = c("plotID", "variable"))
stopifnot(nrow(chk_s) == 2 * nrow(m$cit_rc), nrow(chk_d) == 2 * nrow(m$cit_change_rc),
          max(abs(chk_s$CIT - chk_s$main)) < 1e-8, max(abs(chk_d$dCIT_dec - chk_d$main)) < 1e-8)
cat("Version A reproduces the CIT and the delta CIT of the main output\n")

####################################################################################
################################   4. Tables   ####################################
####################################################################################
# One row per variable and version. Differences are version - A, per plot
# (delta CIT, °C per decade) or per plot survey (CIT, °C).
#   n_surveys_CIT     plot surveys with a CIT
#   n_plots_dCIT      plots with a delta CIT
#   mean_dCIT         mean delta CIT over plots
#   mean_diff_dCIT    mean of (delta CIT - delta CIT of A)
#   q95_absdiff_dCIT, max_absdiff_dCIT   95th percentile and maximum of |difference|
#   r_dCIT            Pearson correlation of delta CIT with A, over plots
#   pct_opposite_sign plots where delta CIT has the opposite sign to A (%)
#   r_CIT, mean_absdiff_CIT   the same correlation and mean |difference| for the
#                     CIT of the plot surveys
vs_A <- function(d, id, value) {
  d %>%
    dplyr::select(version, variable, all_of(id), value = all_of(value)) %>%
    inner_join(d %>% filter(version == "A") %>%
                 dplyr::select(variable, all_of(id), ref = all_of(value)),
               by = c("variable", id))
}
summary_tab <- vs_A(cit_delta, "plotID", "dCIT_dec") %>%
  group_by(variable, version) %>%
  summarise(n_plots_dCIT = n(), mean_dCIT = mean(value), mean_diff_dCIT = mean(value - ref),
            q95_absdiff_dCIT = unname(quantile(abs(value - ref), 0.95)),
            max_absdiff_dCIT = max(abs(value - ref)), r_dCIT = cor(value, ref),
            pct_opposite_sign = 100 * mean(value * ref < 0), .groups = "drop") %>%
  inner_join(vs_A(cit_surveys, "sample", "CIT") %>%
               group_by(variable, version) %>%
               summarise(n_surveys_CIT = n(), r_CIT = cor(value, ref),
                         mean_absdiff_CIT = mean(abs(value - ref)), .groups = "drop"),
             by = c("variable", "version")) %>%
  inner_join(versions, by = "version") %>%
  dplyr::select(variable, version, min_n, floor, n_surveys_CIT, n_plots_dCIT, everything())
print(as.data.frame(summary_tab), digits = 4)

# Share of the species grid (200 temperatures) that is kept, and the curve
# maximum (temperature with the highest rate), per species and threshold
if (!is.null(kern)) {
  species_tab <- bind_rows(lapply(names(thresholds), function(n) {
    thresholds[[n]]$curves %>%
      group_by(species, variable) %>%
      summarise(share_kept = mean(supported), x_lo = min(x[supported]), x_hi = max(x[supported]),
                optimum = x[which.max(log_rate)], .groups = "drop") %>%
      mutate(min_n = as.numeric(n))
  }))
  species_tab <- species_tab %>%
    inner_join(species_tab %>% filter(min_n == s07$min_eff_n) %>%
                 dplyr::select(species, variable, optimum_A = optimum),
               by = c("species", "variable")) %>%
    mutate(optimum_shift = optimum - optimum_A)
  # Median and minimum over species of the share kept (D and E: min_n = 0)
  kept_tab <- species_tab %>%
    group_by(variable, min_n) %>%
    summarise(n_species = n(), median_share_kept = median(share_kept),
              min_share_kept = min(share_kept), .groups = "drop")
  print(as.data.frame(kept_tab), digits = 3)
  # Species whose curve maximum moves by more than opt_shift °C from version A
  moved_tab <- species_tab %>%
    filter(abs(optimum_shift) > opt_shift) %>%
    arrange(variable, min_n, desc(abs(optimum_shift))) %>%
    dplyr::select(variable, min_n, species, optimum_A, optimum, optimum_shift, share_kept)
  print(as.data.frame(moved_tab), digits = 3)

  sens_settings <- list(versions = versions, main_file = main_file, script07 = script07,
                        opt_shift = opt_shift, bw = s07$bw, min_species = s07$min_species,
                        note = "Same plot surveys and survey pairs in all versions; differences = version - A")
  t_grids <- lapply(thresholds, `[[`, "grid")
  sens_settings$gap_rule <- gap_rule
  save(summary_tab, kept_tab, moved_tab, gap_tab, species_tab, cit_surveys, cit_delta, t_grids,
       sens_settings, file = paste0(out_prefix, ".RData"))
  write.csv(summary_tab, paste0(out_prefix, "_summary.csv"), row.names = FALSE)
}
