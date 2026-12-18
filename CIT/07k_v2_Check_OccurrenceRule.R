library(dplyr)
library(tidyr)
library(ggplot2)

####################################################################################
#   CHECK of the occurrence rule at the curve ends of script 07_v2.
#
#   The rule (07_v2, resp_realised): after the threshold of 30 on the effective
#   number of background points, an end temperature of a curve is removed when
#   its value is at least half of the curve maximum (spike_rate = 0.5) AND fewer
#   than five occurrences lie within the kernel (min_occ_n = 5); repeated from
#   both ends inward. It replaces the spike rule of script 08.
#
#   Question: does the rule solve the spike species (script 08: 11 BIO5 and
#   4 BIO6 species with a narrow peak at the cold end), and does it leave other
#   curves with an odd end?
#
#   Two versions of every species curve are compared:
#       off  rule switched off (min_occ_n = 0): threshold of 30 only
#       on   MAIN of script 07_v2 (read from its output)
#   Checks, for BIO5 and BIO6 and for the cold and the warm end:
#     1. Spike rule of script 08 applied to both versions: which species are
#        spikes without the rule, and is the spike gone with the rule?
#     2. End rise: a curve end that is not the curve maximum but lies higher
#        than the lowest value between the end and the maximum (a second peak
#        at the end). The occurrence rule stops as soon as the end value is
#        below half of the maximum, so part of a spike can stay; beyond the
#        end the curve is held at that value in the CIT.
#     3. Species trimmed by the rule that were not spikes (a real decline cut?).
#     4. Delta CIT per plot with the rule on and off, for all plots and for the
#        plots with at least one spike species.
#     5. Curve plots (PDF) of the spike species and of all other flagged species.
#
#   Everything is calculated with the functions and settings of script 07_v2
#   (read from the script, not changed, none of its other lines is run). The
#   curves without the rule need the SDM model files (G: drive, same run time as
#   section 1 of 07_v2, no model is refitted); they are saved (curves_file) and
#   reused on later runs. Run 07_v2 first.
#
#   Scripts 07_v2 and 08_v2 are not run and not changed. No existing file is
#   changed: the outputs are
#     <out_prefix>.RData                all results
#     <out_prefix>.xlsx                 tables, first sheet = definitions
#     <out_prefix>_Curves.pdf           curve plots
#     <out_prefix>_Curves_RuleOff.rds   species curves without the rule
####################################################################################

script07    <- "I:/GitHub/Validation_Microrefugia/CIT/07_v2_ThermalCurves_CIT_DeltaCIT.R"
main_file   <- "I:/DATA/output/CIT/Step1_CIT_DeltaCIT_BIO5_BIO6_RawBG_Product_v2.RData"
out_prefix  <- "I:/DATA/output/CIT/Step1_Check_OccurrenceRule_RawBG_Product_v2"
curves_file <- paste0(out_prefix, "_Curves_RuleOff.rds")

# Spike rule of script 08 (unchanged values)
spike_zone <- 2    # °C inside the curve end
spike_drop <- 0.75 # (a) curve at spike_zone <= this -> spike
spike_peak <- 0.5  # (b) second peak further inside >= this ...
spike_dip  <- 0.5  #     ... with a dip between it and the end <= this
# End rise (check 2): end value minus the lowest value between the end and the
# curve maximum, on the curve scaled to max = 1; flagged from this size on
rise_tol   <- 0.1
trim_list  <- 2    # °C; species trimmed by more than this are plotted as well

####################################################################################
###################   Functions and settings of script 07_v2   #####################
####################################################################################
# "..." replaces settings (min_occ_n = 0 switches the occurrence rule off: the
# kernel-weighted number of occurrences is never below 0).
keep_settings <- c("mdl_dir", "mdl_pattern", "vars", "n_grid", "bw", "min_eff_n", "edge_tol",
                   "min_occ_n", "spike_rate", "grid_step", "rate_floor", "edge_zone", "cred",
                   "min_species_sets", "unsupported_max", "n_workers", "spike_ref")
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

# ---- Main output of script 07_v2 (read only) ----
m <- new.env()
load(main_file, envir = m)
stopifnot(m$step1_settings$min_eff_n == s07$min_eff_n, m$step1_settings$min_occ_n == s07$min_occ_n,
          m$step1_settings$spike_rate == s07$spike_rate,
          m$step1_settings$rate_floor == s07$rate_floor)
main_keys <- rownames(m$log_curves$BIO5)

####################################################################################
#############   1. Species curves without the rule (needs G:)   ####################
####################################################################################
# niche_one_species() of 07_v2 with min_occ_n = 0: same format as niches_rc and
# curves_rc of 07_v2.
if (file.exists(curves_file)) {
  off <- readRDS(curves_file)
} else {
  if (!dir.exists(s07$mdl_dir)) stop("Model folder not found: ", s07$mdl_dir)
  library(ENMeval)
  library(maxnet)
  library(future)
  library(future.apply)
  s0 <- load07(min_occ_n = 0)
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
  off <- list(niches = do.call(rbind, lapply(res0[!failed0], `[[`, "stats")),
              curves = do.call(rbind, lapply(res0[!failed0], `[[`, "curves")),
              failed = data.frame(file = basename(mdl_files[failed0]),
                                  error = unlist(res0[failed0])),
              min_occ_n = 0)
  rownames(off$niches) <- rownames(off$curves) <- NULL
  saveRDS(off, curves_file)
}
stopifnot(all(off$niches$trim_lo_C == 0), all(off$niches$trim_hi_C == 0))
miss <- setdiff(main_keys, s07$norm_name(unique(off$curves$species)))
if (length(miss)) stop("Species of the main output without a curve when the rule is off: ",
                       paste(miss, collapse = ", "))
# Species with a curve without the rule but none with it (the rule left fewer
# than two grid values): not in the main analysis, listed here
lost_species <- setdiff(unique(off$curves$species[!s07$norm_name(off$curves$species) %in% main_keys]),
                        character(0))
if (length(lost_species)) {
  cat("Species without a curve in the main output but with one when the rule is off:\n")
  print(lost_species)
}
off$curves <- off$curves[s07$norm_name(off$curves$species) %in% main_keys, ]
off$niches <- off$niches[s07$norm_name(off$niches$species) %in% main_keys, ]

# The two versions must describe the same curves: where the rule removed
# nothing, the supported range and the optimum are identical
chk <- inner_join(m$niches_rc, off$niches, by = c("species", "variable"), suffix = c("_on", "_off"))
same <- chk$trim_lo_C_on == 0 & chk$trim_hi_C_on == 0
stopifnot(nrow(chk) == nrow(m$niches_rc),
          isTRUE(all.equal(chk$x_lo_on[same], chk$x_lo_off[same])),
          isTRUE(all.equal(chk$x_hi_on[same], chk$x_hi_off[same])),
          isTRUE(all.equal(chk$optimum_on[same], chk$optimum_off[same])),
          all(chk$x_lo_on >= chk$x_lo_off - 1e-8), all(chk$x_hi_on <= chk$x_hi_off + 1e-8))
rm(chk, same)

####################################################################################
########################   2. Shape of the curve ends   ############################
####################################################################################
# Shape of one end of a curve. x, rate: the supported part of the curve.
# truncated: the curve maximum lies within edge_tol (1 °C) of this end
# (edge_side of 07_v2). The warm end is mirrored, so the same rule is used.
#   end_rate  curve value at the end (curve scaled to max = 1)
#   r_zone    curve value spike_zone (2 °C) inside the end
#   h_peak    highest value further inside than spike_zone; dip = lowest value
#             between the end and that peak
#   spike     spike rule of script 08, for truncated ends only: r_zone <= 0.75,
#             or a second peak >= 0.5 behind a dip <= 0.5
#   rise      end_rate minus the lowest value between the end and the curve
#             maximum (0 when the curve only rises from the end to its maximum)
#   end_rise  not truncated at this end AND rise >= rise_tol
end_shape <- function(x, rate, end, truncated) {
  r <- rate / max(rate)
  if (end == "warm") {
    x <- -rev(x)
    r <- rev(r)
  }
  xd <- x - x[1] # distance from the end (°C)
  r_zone <- r[which.min(abs(xd - spike_zone))]
  inner <- xd >= spike_zone
  h_peak <- dip <- NA_real_
  second_peak <- FALSE
  if (any(inner)) {
    x_peak <- xd[inner][which.max(r[inner])]
    h_peak <- max(r[inner])
    dip <- min(r[xd <= x_peak])
    second_peak <- x_peak - spike_zone > 1 && h_peak >= spike_peak && dip <= spike_dip
  }
  rise <- r[1] - min(r[seq_len(which.max(r))])
  data.frame(end_rate = r[1], r_zone = r_zone, h_peak = h_peak, dip = dip, rise = rise,
             spike = truncated && (r_zone <= spike_drop || second_peak),
             end_rise = !truncated && rise >= rise_tol)
}

# One row per species, variable and end (cold, warm)
#   end_x      temperature of the end of the supported range (°C)
#   n_occ_end  kernel-weighted number of occurrences at that temperature
shapes_of <- function(curves, niches) {
  side <- setNames(niches$edge_side, paste(niches$species, niches$variable))
  bind_rows(lapply(split(curves, list(curves$species, curves$variable), drop = TRUE), function(d) {
    d <- d[order(d$x), ]
    j <- which(d$supported)
    bind_rows(lapply(c("cold", "warm"), function(end) {
      je <- if (end == "cold") min(j) else max(j)
      truncated <- side[[paste(d$species[1], d$variable[1])]] == end
      data.frame(species = d$species[1], variable = d$variable[1], end = end,
                 truncated = truncated, end_x = d$x[je], n_occ_end = d$n_occ_k[je],
                 end_shape(d$x[j], d$rate[j], end, truncated))
    }))
  }))
}
niche_cols <- function(n) dplyr::select(n, species, variable, optimum, median)
shape_off <- shapes_of(off$curves, off$niches) %>%
  inner_join(niche_cols(off$niches), by = c("species", "variable"))
shape_on <- shapes_of(m$curves_rc, m$niches_rc) %>%
  inner_join(niche_cols(m$niches_rc), by = c("species", "variable"))
trim <- m$niches_rc %>%
  dplyr::select(species, variable, cold = trim_lo_C, warm = trim_hi_C) %>%
  pivot_longer(c(cold, warm), names_to = "end", values_to = "trim_C")
shapes <- inner_join(shape_off, shape_on, by = c("species", "variable", "end"),
                     suffix = c("_off", "_on")) %>%
  inner_join(trim, by = c("species", "variable", "end")) %>%
  mutate(in_script08_list = variable == "BIO5" & end == "cold" &
           s07$norm_name(species) %in% s07$norm_name(s07$spike_ref),
         # Outcome with the rule on, for this end of the curve
         outcome = case_when(spike_on ~ "spike remains",
                             end_rise_on ~ "end rise remains",
                             truncated_on ~ "truncated, no spike",
                             TRUE ~ "not truncated, no end rise"))
stopifnot(nrow(shapes) == 2 * nrow(m$niches_rc))

####################################################################################
################################   3. Tables   ####################################
####################################################################################
# ---- 3.1 Summary: one row per variable and curve end; numbers of species ----
rule_summary <- shapes %>%
  group_by(variable, end) %>%
  summarise(n_species = n(), n_trimmed = sum(trim_C > 0),
            median_trim_C = median(trim_C[trim_C > 0]), max_trim_C = max(trim_C),
            n_truncated_off = sum(truncated_off), n_truncated_on = sum(truncated_on),
            n_spike_off = sum(spike_off), n_spike_on = sum(spike_on),
            n_spike_off_solved = sum(spike_off & outcome == "not truncated, no end rise"),
            n_end_rise_off = sum(end_rise_off), n_end_rise_on = sum(end_rise_on),
            n_trimmed_not_spike = sum(trim_C > 0 & !spike_off), .groups = "drop")
print(as.data.frame(rule_summary), digits = 3)
# Script 08 found 11 BIO5 and 4 BIO6 spike species at the cold end
shapes %>% filter(end == "cold") %>% group_by(variable) %>%
  summarise(n_spike_off = sum(spike_off), n_of_script08_list = sum(spike_off & in_script08_list))

# ---- 3.2 Spike species: spike without the rule, or in the list of script 08 ----
detail_cols <- c("variable", "species", "end", "in_script08_list", "spike_off", "trim_C", "outcome",
                 "truncated_off", "truncated_on", "end_x_off", "end_x_on", "end_rate_on",
                 "n_occ_end_on", "rise_on", "optimum_off", "optimum_on", "median_off", "median_on")
spike_species <- shapes %>%
  filter(spike_off | in_script08_list) %>%
  arrange(variable, end, outcome, species) %>%
  dplyr::select(all_of(detail_cols))
print(as.data.frame(spike_species), digits = 3)
spike_species %>% count(variable, end, outcome)

# ---- 3.3 Other curve ends still flagged with the rule on ----
other_flagged <- shapes %>%
  filter(spike_on | end_rise_on, !(spike_off | in_script08_list)) %>%
  arrange(variable, end, desc(rise_on)) %>%
  dplyr::select(all_of(detail_cols), end_rise_off, rise_off)
print(as.data.frame(other_flagged), digits = 3)

# ---- 3.4 Trimmed by the rule but not a spike without it ----
# A real decline towards the end may have been cut: compare optimum and median.
trimmed_not_spike <- shapes %>%
  filter(trim_C > 0, !spike_off, !in_script08_list) %>%
  mutate(optimum_shift = optimum_on - optimum_off, median_shift = median_on - median_off) %>%
  arrange(variable, end, desc(trim_C)) %>%
  dplyr::select(all_of(detail_cols), end_rate_off, optimum_shift, median_shift)
print(as.data.frame(trimmed_not_spike), digits = 3)

####################################################################################
#####################   4. Delta CIT with the rule on and off   ####################
####################################################################################
# As section 2.1 of 07_v2 (those lines are not a function there): common grid,
# interpolated curves (L, log scale, no floor), supported (U), truncation side.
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
inputs <- list(on = list(grid = m$t_grid, L = m$log_curves_nofloor, U = m$support_curves,
                         trunc = m$trunc_info),
               off = build_inputs(off$curves, off$niches))

# Survey pairs and their species: those of the main output, in both versions
pair_list <- lapply(split(m$pair_species, list(m$pair_species$set, m$pair_species$plotID),
                          drop = TRUE),
                    function(d) list(set = d$set[1], plotID = d$plotID[1],
                                     b = d$species_key[d$o_b == 1], e = d$species_key[d$o_e == 1]))
pair_id <- data.frame(set = vapply(pair_list, `[[`, "", "set"),
                      plotID = vapply(pair_list, `[[`, "", "plotID"))
pairs_all <- bind_rows(lapply(names(m$survey_pairs_sets), function(s)
  mutate(m$survey_pairs_sets[[s]], set = s)))

dcit_of <- function(inp) {
  # pair_metrics() of 07_v2 reads these four objects from its environment
  s07$log_curves <- lapply(inp$L, function(M) pmax(M, log(s07$rate_floor)))
  s07$support_curves <- inp$U
  s07$t_grid <- inp$grid
  s07$trunc_info <- inp$trunc
  bind_rows(lapply(names(inp$L), function(v) {
    s <- do.call(rbind, lapply(pair_list, function(z) s07$pair_metrics(z$b, z$e, v)))
    data.frame(pair_id, variable = v,
               s[, c("CIT_b", "CIT_e", "unsupported_fraction_b", "unsupported_fraction_e")],
               row.names = NULL)
  })) %>%
    inner_join(dplyr::select(pairs_all, set, plotID, n_years), by = c("set", "plotID")) %>%
    mutate(dCIT_dec = (CIT_e - CIT_b) / (n_years / 10), # °C per decade
           in_analysis = !(unsupported_fraction_b > s07$unsupported_max |
                             unsupported_fraction_e > s07$unsupported_max))
}
dcit <- lapply(inputs, dcit_of)

# Version "on" must reproduce the delta CIT and the analysis set of the main output
chk <- inner_join(dcit$on, dplyr::select(m$cit_change_all, set, plotID, variable, main = dCIT_dec,
                                         main_in = in_analysis),
                  by = c("set", "plotID", "variable"))
stopifnot(nrow(chk) == nrow(m$cit_change_all), max(abs(chk$dCIT_dec - chk$main)) < 1e-8,
          all(chk$in_analysis == chk$main_in))
rm(chk)
cat("Version 'on' reproduces the delta CIT of the main output\n")

# Plots with at least one spike species (table 3.2, same variable) in the
# baseline or the resurvey
spike_keys <- lapply(split(s07$norm_name(spike_species$species), spike_species$variable), unique)
has_spike <- bind_rows(lapply(names(s07$vars), function(v)
  data.frame(pair_id, variable = v,
             has_spike = vapply(pair_list, function(z) any(c(z$b, z$e) %in% spike_keys[[v]]),
                                logical(1)), row.names = NULL)))
dcit_plots <- inner_join(dcit$on, dcit$off, by = c("set", "plotID", "variable", "n_years"),
                         suffix = c("_on", "_off")) %>%
  inner_join(has_spike, by = c("set", "plotID", "variable")) %>%
  mutate(both = in_analysis_on & in_analysis_off, d = dCIT_dec_on - dCIT_dec_off)

# One row per set, variable and group of plots. Delta CIT in °C per decade;
# differences are on - off, per plot. "Common plots" = plots in the analysis
# set (unsupported fraction <= 10% in both surveys) with the rule on AND off.
dcit_tab <- function(d, label) {
  d %>%
    group_by(set, variable) %>%
    summarise(plots = label, n_plots = n(), n_excluded_on = sum(!in_analysis_on),
              n_excluded_off = sum(!in_analysis_off), n_common = sum(both),
              mean_dCIT_on = mean(dCIT_dec_on[both]), mean_dCIT_off = mean(dCIT_dec_off[both]),
              mean_diff_dCIT = mean(d[both]),
              q95_absdiff_dCIT = unname(quantile(abs(d[both]), 0.95, na.rm = TRUE)),
              max_absdiff_dCIT = max(abs(d[both]), -Inf),
              r_dCIT = if (sum(both) > 2) cor(dCIT_dec_on[both], dCIT_dec_off[both]) else NA_real_,
              pct_opposite_sign = 100 * mean((dCIT_dec_on * dCIT_dec_off)[both] < 0),
              .groups = "drop")
}
dcit_summary <- bind_rows(dcit_tab(dcit_plots, "all"),
                          dcit_tab(filter(dcit_plots, has_spike), "with a spike species")) %>%
  arrange(set, variable, plots)
print(as.data.frame(dcit_summary), digits = 4)

####################################################################################
###############################   5. Curve plots   #################################
####################################################################################
# Curve without the rule (scaled to max = 1): black = kept by the rule, red =
# removed by the rule. Dashed line = half of the maximum of the kept part
# (spike_rate, the value below which the rule stops). Orange marks at the
# bottom = temperatures with fewer than min_occ_n (5) kernel-weighted
# occurrences. Red vertical line = median, blue dotted = optimum (rule on).
index_curves <- function(cv) cv %>%
  arrange(species, variable, x) %>% group_by(species, variable) %>%
  mutate(j = row_number()) %>% ungroup()
plot_data <- index_curves(off$curves) %>%
  dplyr::select(species, variable, j, x, rate, n_occ_k) %>%
  inner_join(index_curves(m$curves_rc) %>% dplyr::select(species, variable, j, kept = supported),
             by = c("species", "variable", "j")) %>%
  filter(!is.na(rate)) %>%
  mutate(part = ifelse(kept, "kept", "removed by the rule"), panel = paste(species, variable))
to_plot <- bind_rows(
  spike_species %>% transmute(species, variable, group = "1 Spike species (table 3.2)"),
  other_flagged %>% transmute(species, variable, group = "2 Other flagged ends (table 3.3)"),
  trimmed_not_spike %>% filter(trim_C > trim_list) %>%
    transmute(species, variable, group = paste0("3 Trimmed > ", trim_list, " °C, not a spike (table 3.4)"))
) %>%
  distinct(species, variable, .keep_all = TRUE) %>%
  arrange(group, variable, species) %>%
  mutate(panel = paste(species, variable))

curve_page <- function(panels, title) {
  d <- filter(plot_data, panel %in% panels)
  s <- m$niches_rc %>% mutate(panel = paste(species, variable)) %>% filter(panel %in% panels)
  h <- d %>% filter(kept) %>% group_by(panel) %>%
    summarise(y = s07$spike_rate * max(rate), .groups = "drop")
  ggplot(d, aes(x, rate)) +
    geom_hline(data = h, aes(yintercept = y), linetype = 2, colour = "grey50") +
    geom_line(aes(colour = part, group = 1), linewidth = 0.8) +
    geom_rug(data = filter(d, n_occ_k < s07$min_occ_n), sides = "b", colour = "orange") +
    geom_vline(data = s, aes(xintercept = median), colour = "firebrick") +
    geom_vline(data = s, aes(xintercept = optimum), linetype = 3, colour = "steelblue") +
    facet_wrap(~ panel, scales = "free_x", ncol = 4) +
    scale_colour_manual(values = c(kept = "black", "removed by the rule" = "red"), name = NULL) +
    labs(title = title, x = "Microclimate temperature (°C)",
         y = "Relative occurrence rate (rule off, max = 1)") +
    theme_bw() +
    theme(legend.position = "bottom")
}
pdf(paste0(out_prefix, "_Curves.pdf"), width = 11.7, height = 8.3)
for (g in unique(to_plot$group)) {
  panels <- to_plot$panel[to_plot$group == g]
  for (pg in split(panels, ceiling(seq_along(panels) / 12))) print(curve_page(pg, g))
}
dev.off()

####################################################################################
################################   6. Save   #######################################
####################################################################################
definitions <- data.frame(
  term = c(
    "off / on", "end", "truncated", "end_x", "trim_C", "end_rate", "n_occ_end", "spike",
    "rise", "end_rise", "outcome", "in_script08_list", "optimum, median",
    "Summary: n_...", "Summary: n_spike_off_solved", "Summary: n_trimmed_not_spike",
    "Trimmed_not_spike: optimum_shift, median_shift",
    "DeltaCIT: plots", "DeltaCIT: n_excluded_on / _off", "DeltaCIT: n_common",
    "DeltaCIT: mean_dCIT_on / _off", "DeltaCIT: mean_diff, q95_absdiff, max_absdiff",
    "DeltaCIT: r_dCIT", "DeltaCIT: pct_opposite_sign"),
  definition = c(
    "Species curve without (off) and with (on = main of script 07_v2) the occurrence rule at the curve ends. Suffix _off / _on of a column = the version it was calculated from.",
    "cold = lowest, warm = highest temperature of the supported range of the species curve. One row per species, variable (BIO5, BIO6) and end.",
    "TRUE = the curve maximum lies within 1 °C (edge_tol) of this end (edge_side of script 07_v2).",
    "Temperature (°C) of this end of the supported range.",
    "°C removed from this end by the occurrence rule (trim_lo_C / trim_hi_C of script 07_v2).",
    "Curve value at the end, on the curve scaled to maximum = 1 (no unit, 0-1).",
    "Kernel-weighted number of occurrences at the end temperature (Gaussian kernel, SD 0.5 °C, weight 1 at distance 0).",
    paste0("Spike rule of script 08, applied to truncated ends only: the curve has dropped to <= ", spike_drop,
           " at ", spike_zone, " °C inside the end, or further inside there is a second peak >= ", spike_peak,
           " behind a dip <= ", spike_dip, "."),
    "end_rate minus the lowest curve value between the end and the curve maximum (no unit, 0-1). 0 = the curve only rises from the end to its maximum.",
    paste0("TRUE = the end is not truncated and rise >= ", rise_tol, ": the curve goes up again towards this end (second peak at the end)."),
    "State of this end with the rule on: 'spike remains' (spike_on), 'end rise remains' (end_rise_on), 'truncated, no spike' (maximum still at this end, shape not a spike), 'not truncated, no end rise' (solved).",
    "TRUE = BIO5 cold end of one of the 11 spike species named in script 07_v2 (spike_ref, from script 08).",
    "Temperature (°C) of the curve maximum, and median of the curve treated as a density, over the supported range (script 07_v2, curve_stats).",
    "Numbers of species per variable and end: trimmed (trim_C > 0), truncated, spike and end rise, without (off) and with (on) the rule. median_trim_C = median over the trimmed species, max_trim_C = maximum (°C).",
    "Number of species that are a spike without the rule and have outcome 'not truncated, no end rise' with the rule.",
    "Number of species trimmed at this end that were not a spike without the rule.",
    "Optimum (median) with the rule minus without the rule (°C).",
    "'all' = all plots with a survey pair; 'with a spike species' = plots with at least one species of sheet Spike_species (same variable) in the baseline or the resurvey. set: min3 = at least 3 species with a curve in both surveys (main), min5 = at least 5.",
    "Number of plots left out of the analysis set (unsupported fraction > 10% in the baseline or the resurvey) with the rule on / off.",
    "Number of plots in the analysis set with the rule on AND off; all delta CIT columns are over these plots.",
    "Mean over plots of the delta CIT (°C per decade) with the rule on / off.",
    "Mean, and 95th percentile and maximum of the absolute value, of (delta CIT on - delta CIT off) per plot (°C per decade).",
    "Pearson correlation over plots between the delta CIT with the rule on and off.",
    "Plots where the delta CIT has opposite signs with the rule on and off (%)."))
check_settings <- list(script07 = script07, main_file = main_file, min_occ_n = s07$min_occ_n,
                       spike_rate = s07$spike_rate, min_eff_n = s07$min_eff_n, bw = s07$bw,
                       edge_tol = s07$edge_tol, spike_zone = spike_zone, spike_drop = spike_drop,
                       spike_peak = spike_peak, spike_dip = spike_dip, rise_tol = rise_tol,
                       lost_species = lost_species)
save(shapes, rule_summary, spike_species, other_flagged, trimmed_not_spike, dcit_plots,
     dcit_summary, definitions, check_settings, file = paste0(out_prefix, ".RData"))
writexl::write_xlsx(list(Definitions = definitions, Summary = rule_summary,
                         Spike_species = spike_species, Other_flagged = other_flagged,
                         Trimmed_not_spike = trimmed_not_spike, DeltaCIT = dcit_summary),
                    paste0(out_prefix, ".xlsx"))
