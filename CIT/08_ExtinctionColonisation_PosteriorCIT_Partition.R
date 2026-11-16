library(dplyr)
library(tidyr)
library(lme4)

####################################################################################
#   Partition of the plot-level CIT change into extinction and colonisation of
#   cold- and warm-adapted species, for the posterior (product-of-curves) CIT of
#   script 07. Same question, plots, species sets, null model and tests as
#   script 08a (Borderieux et al. 2024, Nat. Ecol. Evol.), which does this for the
#   one-value-per-species CIT (median of the response curve, script 07) as a
#   sensitivity check; no binary range maps since 2026-11-16.
#
#   Why not equation 1 of Borderieux et al.: it is exact for a weighted mean of
#   species values. The posterior CIT is the mean of
#       p(T | species) ∝ prod_i r_i(T)^(k/n)
#   and is not additive over species: how far one gained species moves the CIT
#   depends on the other species (their curve widths, and n through k/n).
#
#   Shapley decomposition. Per plot, the species lost or gained between the
#   baseline (b) and the resurvey (e) form four groups:
#     ext_cold = lost cold-adapted     ext_warm = lost warm-adapted
#     col_cold = gained cold-adapted   col_warm = gained warm-adapted
#   Starting from the baseline list, "applying" a group removes it (losses) or
#   adds it (gains); all four applied = resurvey list. v(S) = posterior CIT
#   with the groups in S applied (16 subsets). Shapley value of group g =
#   its effect v(S + g) - v(S) averaged over the 24 orders of applying the
#   groups. The four values sum exactly to CIT_e - CIT_b (checked below).
#   Persisting species do not change (presence data), but they set how much a
#   gain or loss moves the posterior. ext = ext_cold + ext_warm and
#   col = col_cold + col_warm.
#   Units: deg C per decade (divided by the interval in decades), as in 10.
#
#   Cold / warm relative to the plot (as the "plot" reference of script 08a).
#   A species is cold-adapted in a plot if its curve pulls that plot's
#   baseline CIT down:
#       tilt_i = Cov_pb(T, log r_i(T)) = sum_T p_b(T) (T - CIT_b) log r_i(T)
#   with p_b = baseline posterior of the plot (curve held at its edge value and
#   floored, exactly as used in the CIT). tilt_i < 0 -> cold, otherwise warm.
#   The tilt is NOT from Borderieux et al. (they label species by the sign
#   of T_i - CIT_b, with T_i the species' thermal optimum). It is derived here
#   as the analogue of that sign for the posterior CIT: for small weights w,
#   adding species i shifts the posterior mean by about w * tilt_i (the
#   derivative of the mean of an exponential-family posterior with respect to
#   the weight of log r_i is this covariance). Why not a single position per species (curve mean, median):
#   for curves cut off where the background data end (edge_opt: 35 BIO5 and
#   11 BIO6 species), the mean or median within the data is pulled inward,
#   so a species close to the plot's CIT can get the wrong label. The tilt
#   uses only the part of the curve inside the plot's posterior; beyond the
#   data the curve is held flat and adds nothing. A species with a flat
#   curve there (tilt = 0) is labelled warm, but moves the CIT only through n.
#   Sensitivity "median_labels": cold = niche median < CIT_b, i.e. the labelling
#   rule of Borderieux et al. (sign of T_i - CIT_b) with T_i = median of the
#   species' response curve (column median of niches_rc, script 07). Only the
#   cold / warm LABELS change: the CIT and dCIT are still the posterior of the
#   full curves, so dCIT is identical to main, and so are ext and col up to
#   small Shapley differences.
#   Why: the four parts (ext_cold, ext_warm, col_cold, col_warm) need every
#   lost or gained species labelled cold or warm. The main version labels by
#   the tilt, which is derived here and not taken from any published study.
#   This version repeats the decomposition with the published rule instead.
#   If both give the same picture, the conclusions do not depend on the new
#   tilt rule. Checked 2026-11-06: ext vs col
#   unchanged (r 0.999); for BIO5 about 500 losses switch label and the cold /
#   warm parts shrink by about a quarter, signs unchanged; BIO6 almost unchanged.
#
#   Definitions (section 1, code below cold_cut and spike):
#   - Supported range of a curve: the temperatures where the curve is defined,
#     i.e. at least min_eff_n (30) effective background points (script 07).
#   - Cold-cut species: the curve's maximum lies within edge_tol (1 °C) of an end
#     of the supported range (edge_opt, script 07, curve_stats) AND the
#     optimum is below the niche median, i.e. the maximum is at the COLD end.
#     The curve is still high where the background data stop, so we do not
#     see where it would peak or decline below them. 28 BIO5, 4 BIO6 species.
#   - Spike species: cold-cut species whose high value at the cold end is a
#     narrow end spike, not a gradual decline from the cold end. Rule, on the
#     curve within its supported range scaled to max 1 (the max lies within
#     1 °C of the cold end):
#       (a) r has dropped to <= spike_drop (0.75) at spike_zone (2 °C) inside
#           the cold end, i.e. >= 25% of the curve is lost within 2 °C, or
#       (b) further inside there is a second peak >= spike_peak (0.5),
#           separated from the cold end by a dip <= spike_dip (0.5).
#     The thresholds were set (2026-11-06) to reproduce the classification
#     made by eye from the curve plots of script 07. That classification
#     had 10 BIO5 species (Stellaria nemorum, Circaea x intermedia, Poa
#     remota, Saxifraga hirsuta, Campanula latifolia, Milium effusum,
#     Valeriana pyrenaica, Cardamine glanduligera, Ribes spicatum, Viola
#     mirabilis). The rule finds the same 10 plus Epipogium aphyllum (2 plots).
#     All 4 BIO6 cold-cut species are spikes. The other 17 BIO5 cold-cut
#     species (Oxalis, Paris, Maianthemum, Daphne, ...) decline gradually from
#     the cold end: cool-summer species, plausible curves.
#     Why spikes: the kernel average over few background points at the end
#     of the data is noisy, and min_eff_n = 100 or 300 does not remove them
#     (checked 2026-11-06).
#
#   Sensitivity "excl_cold_cut": the cold-cut species (see above) are left out
#   of both surveys, per variable. A harsh test: they include the most common
#   herbs (Oxalis acetosella in 1799 of 3041 plots), and 468 plots drop below
#   min_species for BIO5. Read it as an upper bound of the cold-edge effect.
#   Sensitivity "excl_spike": only the spike species are left out, i.e. the
#   curves whose cold end is likely an artefact.
#   Background for both: the CIT of plots with many cold-cut species is too
#   cold compared with the plot temperature (T_plot = value of the 2000-2020
#   microclimate BIO5 / BIO6 map at the plot; definition in script 07,
#   section 2, coverage check; checked 2026-11-06: the bias drops
#   from +2.8 to -1.3 °C for BIO5 from 0 to > 50% such species; the median-based
#   CIT shows the same gradient, so it comes from the curves, possibly because
#   forest covers a larger share of the background in cool regions). If ΔCIT
#   and its partition change little without them, the results are robust.
#
#   Plots and species: the intervals chosen in script 07c part 4 (cit_change:
#   longest interval >= min_years with >= min_species species in both
#   surveys), species present in one survey and monitored in the other, as in
#   script 08a. Plots with fewer than min_species species with a curve in one
#   survey are dropped. Herb + shrub layer (H, SH, S), as the main CIT of 07.
####################################################################################

method_tag <- "_RawBG_Product" # output tag of script 07 (main: product of curves)

# Script 07 section 2: plot_species, not_monitored, niches_rc, k_main, log_curves, t_grid
load(paste0("I:/DATA/output/CIT/CIT_SDMresponse_BIO5_BIO6", method_tag, ".RData"))
# Script 07c part 4: the chosen interval per plot (only cit_change is taken)
cit_change_07 <- local({
  load("I:/DATA/output/CIT/CIT_change_boot1000_SDMniche_BIO5_BIO6.RData")
  cit_change
})

min_species <- 3
n_null <- 200 # permutations of the null model (Borderieux et al.: 200)
n_rare <- 200 # runs of the rarefaction model (3b) and the rarefied null (3c) (Borderieux et al.: 200)
# Set test values (e.g. 10) here, not in the console, so that 3, 3b and 3c use
# the same values; section 4 checks the run counts before testing.

norm_name <- function(x) tolower(trimws(gsub("[_ ]+", " ", x)))
dataset_of <- function(x) sub("^(EU_[0-9]+[a-z]?)_.*", "\\1", x)

####################################################################################
#######################   1. Species gained and lost per plot   ####################
####################################################################################
nm <- distinct(not_monitored, sample, species_key)
pres <- distinct(plot_species, sample, species_key)
chosen <- dplyr::select(cit_change_07, plotID, sample_b, sample_e, n_years)

# Present in a survey and monitored in the other survey (as in script 08a)
occ <- full_join(
  chosen %>%
    inner_join(pres, by = c("sample_b" = "sample")) %>%
    anti_join(nm, by = c("sample_e" = "sample", "species_key")) %>%
    transmute(plotID, n_years, species_key, o_b = 1),
  chosen %>%
    inner_join(pres, by = c("sample_e" = "sample")) %>%
    anti_join(nm, by = c("sample_b" = "sample", "species_key")) %>%
    transmute(plotID, n_years, species_key, o_e = 1),
  by = c("plotID", "n_years", "species_key")
) %>%
  mutate(o_b = coalesce(o_b, 0), o_e = coalesce(o_e, 0), dataset = dataset_of(plotID)) %>%
  filter(species_key %in% rownames(log_curves$BIO5),
         species_key %in% rownames(log_curves$BIO6)) %>%
  group_by(plotID) %>%
  filter(sum(o_b) >= min_species, sum(o_e) >= min_species) %>%
  ungroup()

cat("Plots:", n_distinct(occ$plotID), "of", nrow(chosen), "intervals of script 07c\n")

plot_list <- split(occ, occ$plotID)
plot_info <- distinct(occ, plotID, dataset, n_years)

# Niche median per species, in the row order of log_curves (sensitivity labels)
med_niche <- lapply(c(BIO5 = "BIO5", BIO6 = "BIO6"), function(v) {
  d <- niches_rc[niches_rc$variable == v, ]
  unname(setNames(d$median, norm_name(d$species))[rownames(log_curves[[v]])])
})

# Cold-cut species, per variable (as edge_side == "cold" in 07): edge_opt (curve
# maximum within edge_tol = 1 °C of an end of the supported range) with the
# optimum below the niche median, i.e. the maximum is at the cold end
cold_cut <- lapply(c(BIO5 = "BIO5", BIO6 = "BIO6"), function(v) {
  d <- niches_rc[niches_rc$variable == v, ]
  norm_name(d$species[d$edge_opt & d$optimum < d$median])
})
lengths(cold_cut) # expected: BIO5 28, BIO6 4

# Spike species: cold-cut species with a narrow spike at the cold end (rule in
# the header). The supported range is recovered from log_curves: beyond it the
# curve is held at its end value (script 07), so the held cells are constant.
spike_zone <- 2    # °C inside the cold end
spike_drop <- 0.75 # (a) curve at spike_zone <= this -> spike
spike_peak <- 0.5  # (b) second peak further inside >= this ...
spike_dip  <- 0.5  #     ... with a dip between it and the cold end <= this
spike_check <- bind_rows(lapply(c("BIO5", "BIO6"), function(v) {
  x <- t_grid[[v]]
  bind_rows(lapply(cold_cut[[v]], function(s) {
    lr <- log_curves[[v]][s, ]
    a <- which(abs(lr - lr[1]) > 1e-9)[1] - 1                    # cold end
    b <- max(which(abs(lr - lr[length(lr)]) > 1e-9)) + 1         # warm end
    xd <- x[a:b]
    r  <- exp(lr[a:b])
    r  <- r / max(r)                       # max (within edge_tol of the cold end) = 1
    r_zone <- r[which.min(abs(xd - (xd[1] + spike_zone)))]
    inner  <- xd >= xd[1] + spike_zone
    x_peak <- xd[inner][which.max(r[inner])]
    h_peak <- max(r[inner])
    dip    <- min(r[xd <= x_peak])
    second <- x_peak - (xd[1] + spike_zone) > 1 # peak not at the zone border
    data.frame(variable = v, species_key = s, cold_end = xd[1], r_zone = r_zone,
               x_peak = x_peak, h_peak = h_peak, dip = dip,
               spike = r_zone <= spike_drop |
                 (second & h_peak >= spike_peak & dip <= spike_dip))
  }))
}))
spike_check %>% arrange(variable, desc(spike), r_zone) %>% as_tibble() %>% print(n = Inf)
spike <- lapply(c(BIO5 = "BIO5", BIO6 = "BIO6"), function(v)
  spike_check$species_key[spike_check$variable == v & spike_check$spike])
lengths(spike) # expected: BIO5 11, BIO6 4

####################################################################################
##########################   2. Shapley decomposition   ############################
####################################################################################
comp_groups <- c("ext_cold", "ext_warm", "col_cold", "col_warm")

# The 16 subsets of applied groups (bit g = group g applied). Columns of coef:
# persisting, ext_cold, ext_warm, col_cold, col_warm; 1 = species in the list
masks <- 0:15
on <- sapply(1:4, function(g) bitwAnd(masks, 2^(g - 1)) > 0)
coef <- cbind(1, !on[, 1], !on[, 2], on[, 3], on[, 4]) * 1

# Shapley weights: phi = W_sh %*% v. Row m of v = subset with mask m - 1.
size <- rowSums(on)
W_sh <- matrix(0, 4, 16)
for (g in 1:4) {
  for (m in which(!on[, g])) {
    w <- factorial(size[m]) * factorial(3 - size[m]) / factorial(4)
    W_sh[g, m] <- W_sh[g, m] - w
    W_sh[g, m + 2^(g - 1)] <- W_sh[g, m + 2^(g - 1)] + w
  }
}

# Posterior means for several species lists at once: S = summed log curves
# (one row per list), n = species per list. Tempering as in script 07.
post_means <- function(S, n, x, k) {
  wt <- pmin(k, n) / n
  P <- exp(wt * (S - apply(S, 1, max)))
  drop(P %*% x) / rowSums(P)
}

# One plot and one variable. ib / ie: rows of L (log curves) of the baseline
# and resurvey species; med: niche median per row of L
decompose <- function(ib, ie, L, x, k, cls = "tilt", med = NULL) {
  persist <- intersect(ib, ie)
  lost <- setdiff(ib, ie)
  gained <- setdiff(ie, ib)

  # Baseline posterior and CIT of the plot
  nb <- length(ib)
  Sb <- colSums(L[ib, , drop = FALSE])
  pb <- exp(min(k, nb) / nb * (Sb - max(Sb)))
  pb <- pb / sum(pb)
  cit_b <- sum(pb * x)

  # Cold / warm relative to the plot
  turn <- c(lost, gained)
  cold <- if (cls == "tilt") {
    drop(L[turn, , drop = FALSE] %*% (pb * (x - cit_b))) < 0
  } else {
    med[turn] < cit_b
  }
  cold_l <- cold[seq_along(lost)]
  cold_g <- cold[length(lost) + seq_along(gained)]
  grp <- list(persist, lost[cold_l], lost[!cold_l], gained[cold_g], gained[!cold_g])

  # CIT of all 16 lists
  G <- t(vapply(grp, function(i) colSums(L[i, , drop = FALSE]), numeric(length(x))))
  cnt <- lengths(grp)
  S <- coef %*% G
  n <- drop(coef %*% cnt)
  v <- rep(NA_real_, 16)
  ok <- n > 0 # a list without species (no persisting species) has no CIT
  v[ok] <- post_means(S[ok, , drop = FALSE], n[ok], x, k)

  phi <- if (anyNA(v)) rep(NA_real_, 4) else drop(W_sh %*% v)
  c(cit_b = cit_b, dCIT = v[16] - v[1],
    setNames(phi, comp_groups),
    n_lost_cold = cnt[2], n_lost_warm = cnt[3],
    n_gained_cold = cnt[4], n_gained_warm = cnt[5])
}

# Output of decompose(); all NA when a plot has too few species left
out_na <- setNames(rep(NA_real_, 10),
                   c("cit_b", "dCIT", comp_groups, "n_lost_cold", "n_lost_warm",
                     "n_gained_cold", "n_gained_warm"))

# All plots, both variables. src: per dataset, species_key -> species whose
# curve is used (null model); NULL = observed. excl: per variable, species left
# out of both surveys. pl: the plot list (rarefaction model, section 3b, passes
# a thinned copy). Plots with < min_species left in a survey -> NA.
run_partition <- function(src = NULL, cls = "tilt", excl = NULL, pl = plot_list) {
  bind_rows(lapply(names(log_curves), function(v) {
    L <- log_curves[[v]]
    res <- t(vapply(pl, function(d) {
      if (!is.null(excl)) d <- d[!d$species_key %in% excl[[v]], ]
      if (sum(d$o_b) < min_species || sum(d$o_e) < min_species) return(out_na)
      key <- if (is.null(src)) d$species_key else unname(src[[d$dataset[1]]][d$species_key])
      r <- match(key, rownames(L))
      decompose(r[d$o_b == 1], r[d$o_e == 1], L, t_grid[[v]], k_main[[v]], cls, med_niche[[v]])
    }, out_na))
    data.frame(plotID = names(pl), variable = v, res, row.names = NULL)
  }))
}

# Per decade, and the ext / col totals
per_decade <- function(d) {
  d %>%
    left_join(plot_info, by = "plotID") %>%
    mutate(across(c(dCIT, all_of(comp_groups)), ~ .x / (n_years / 10)),
           ext = ext_cold + ext_warm,
           col = col_cold + col_warm)
}
comp_cols <- c("dCIT", "ext", "col", comp_groups)

# version: main (tilt labels), median_labels, excl_cold_cut, excl_spike (see header)
ext_col_rc <- bind_rows(
  per_decade(run_partition(cls = "tilt")) %>% mutate(version = "main"),
  per_decade(run_partition(cls = "median")) %>% mutate(version = "median_labels"),
  per_decade(run_partition(cls = "tilt", excl = cold_cut)) %>% mutate(version = "excl_cold_cut"),
  per_decade(run_partition(cls = "tilt", excl = spike)) %>% mutate(version = "excl_spike")
)

# Checks: the components sum to dCIT; plots without a decomposition (no
# persisting species, or < min_species left in excl_cold_cut / excl_spike)
ext_col_rc %>%
  filter(!is.na(ext_cold)) %>%
  group_by(variable, version) %>%
  summarise(n_plots = n(),
            max_abs_diff = max(abs(ext + col - dCIT)), .groups = "drop")
ext_col_rc %>%
  group_by(variable, version) %>%
  summarise(n_undefined = sum(is.na(ext_cold)), .groups = "drop")

# Species counts per group. main vs median_labels: different counts = species
# whose label changes (mostly edge-truncated species near the plot's CIT)
ext_col_rc %>%
  group_by(variable, version) %>%
  summarise(across(starts_with("n_"), ~ sum(.x, na.rm = TRUE)), .groups = "drop")

# Mean components (deg C per decade) per version
ext_col_rc %>%
  group_by(variable, version) %>%
  summarise(across(all_of(comp_cols), ~ mean(.x, na.rm = TRUE)), .groups = "drop")

# Robustness per plot: main vs each sensitivity version, same plots
ext_col_rc %>%
  dplyr::select(plotID, variable, version, all_of(comp_cols)) %>%
  pivot_longer(all_of(comp_cols), names_to = "component") %>%
  pivot_wider(names_from = version, values_from = value) %>%
  pivot_longer(c(median_labels, excl_cold_cut, excl_spike), names_to = "version", values_to = "sens") %>%
  filter(!is.na(main), !is.na(sens)) %>%
  group_by(variable, version, component) %>%
  summarise(n_plots = n(), r = cor(main, sens),
            mean_main = mean(main), mean_sens = mean(sens), .groups = "drop") %>%
  print(n = Inf)

####################################################################################
#########################   3. Null model: permuted curves   #######################
####################################################################################
# Why a null model: the four parts are not zero without any thermal signal.
# By definition, losing a cold species raises the CIT (ext_cold > 0), losing a
# warm one lowers it (ext_warm < 0), and so on; their size also depends on how
# many species turn over and on curve widths. The question is whether a part is
# LARGER than expected if the lost and gained species had random thermal niches.
# How: as in script 08a, whole curves are permuted among the species of the
# dataset's species pool (regional flora). Which species are lost / gained and
# how many stay as observed; only the curve each species carries is shuffled.
# Then CIT, dCIT, labels and Shapley parts are recomputed (main labels).
# Section 4 tests observed - null (mean of the n_null runs per plot).
# Why 200 runs: as Borderieux et al. (2024), comparable with script 08a. Only
# the null MEAN per plot is used, whose Monte Carlo error is sd / sqrt(200),
# about 7% of the null spread, and is then averaged over ~3000 plots. Per-plot
# permutation p-values would need >= 999 runs; they are not computed here.
pool <- distinct(occ, dataset, species_key)

set.seed(16)
t_null <- Sys.time()
null_runs_rc <- bind_rows(lapply(seq_len(n_null), function(k) {
  if (k %% max(1, n_null %/% 10) == 0)
    cat("Null model:", k, "of", n_null, format(Sys.time(), "(%H:%M)"), "\n")
  perm <- pool %>%
    group_by(dataset) %>%
    mutate(src = species_key[sample.int(n())]) %>%
    ungroup()
  src <- lapply(split(perm, perm$dataset), function(d) setNames(d$src, d$species_key))
  per_decade(run_partition(src = src)) %>%
    dplyr::select(plotID, variable, all_of(comp_cols)) %>%
    mutate(run = k)
}))
t_null <- difftime(Sys.time(), t_null, units = "mins")
cat(sprintf("Null model: %d runs in %.1f min (%.2f min per run; 200 runs ~ %.0f min)\n",
            n_null, as.numeric(t_null), as.numeric(t_null) / n_null,
            200 * as.numeric(t_null) / n_null))

null_mean_rc <- null_runs_rc %>%
  group_by(plotID, variable) %>%
  summarise(across(all_of(comp_cols), ~ mean(.x, na.rm = TRUE)), .groups = "drop")

####################################################################################
####################   3b. Rarefaction model: equal occurrences   ##################
####################################################################################
# Why: more species are lost than gained (BIO5 main: ~10,100 losses vs ~7,700
# gains over ~3000 plots, i.e. richness falls by ~0.8 species per plot). Part
# of this may be methodological (resurveys at a different time of year, other
# observers, species overlooked). In this method the imbalance matters by
# itself: fewer species at the resurvey widen the posterior (tempering k/n),
# and more losses than gains give the extinction parts more weight in the
# Shapley decomposition. The permutation null (section 3) keeps the imbalance
# in both observed and null, so it does not answer: does the result hold if
# richness had not changed? This model does.
# As Borderieux et al. (2024, "rarefaction null model"): within each dataset
# (their ecoregion), occurrences of the survey with more occurrences in total
# are removed at random until both surveys have the same total; repeated
# n_rare times and averaged per plot.
# Adapted to resurveyed plots: only occurrences NOT present in the other
# survey are removed, i.e. random lost species if the baseline has more
# occurrences, random gained species if the resurvey has more. Removing a
# baseline occurrence of a persisting species would turn it into an artificial
# gain. Totals per survey = persisting + lost (baseline) and persisting +
# gained (resurvey), so this gives equal totals: lost = gained per dataset.
# Plots with < min_species left in a survey -> NA in that run.
occ %>%
  summarise(n_lost = sum(o_b == 1 & o_e == 0), n_gained = sum(o_b == 0 & o_e == 1),
            n_persist = sum(o_b == 1 & o_e == 1),
            lost_minus_gained_per_plot = (n_lost - n_gained) / n_distinct(plotID))

# One random thinning of occ: per dataset, random lost (or gained) species
# removed until n_lost = n_gained. Returns the thinned plot list.
thin_occ <- function() {
  o <- occ %>%
    group_by(dataset) %>%
    group_modify(function(d, key) {
      lost   <- which(d$o_b == 1 & d$o_e == 0)
      gained <- which(d$o_b == 0 & d$o_e == 1)
      excess <- length(lost) - length(gained)
      if (excess > 0) d$o_b[lost[sample.int(length(lost), excess)]] <- 0
      if (excess < 0) d$o_e[gained[sample.int(length(gained), -excess)]] <- 0
      d
    }) %>%
    ungroup()
  split(o, o$plotID)
}

set.seed(17)
t_rare <- Sys.time()
rare_runs_rc <- bind_rows(lapply(seq_len(n_rare), function(k) {
  if (k %% max(1, n_rare %/% 10) == 0)
    cat("Rarefaction:", k, "of", n_rare, format(Sys.time(), "(%H:%M)"), "\n")
  per_decade(run_partition(pl = thin_occ())) %>%
    dplyr::select(plotID, variable, all_of(comp_cols)) %>%
    mutate(run = k)
}))
t_rare <- difftime(Sys.time(), t_rare, units = "mins")
cat(sprintf("Rarefaction: %d runs in %.1f min (200 runs ~ %.0f min)\n",
            n_rare, as.numeric(t_rare), 200 * as.numeric(t_rare) / n_rare))

rare_mean_rc <- rare_runs_rc %>%
  group_by(plotID, variable) %>%
  summarise(across(all_of(comp_cols), ~ mean(.x, na.rm = TRUE)), .groups = "drop") %>%
  filter(!is.na(dCIT))

####################################################################################
##############   3c. Null model on the rarefied data (thinned + permuted)   ##########
####################################################################################
# Why: the null model (section 3) is not 0 for ext and col (checked 2026-11-09,
# n_null = 10: BIO6 null ext -0.018, null col +0.022 °C/decade, both p < 0.001
# vs 0; null dCIT ~ 0). First guess: the richness decline. NOT confirmed: the
# rarefied null (this section, n_rare = 10) still has BIO6 ext -0.020 and col
# +0.019 (p < 1e-6 vs 0) with equal losses and gains per dataset. So it is a
# property of the posterior mean itself: with random curves, removing a species
# tends to lower the CIT and adding one to raise it (non-linear in the species
# set), and the two cancel in dCIT. Hence ext and col are only interpretable
# against a null, never against 0. Kept: the rarefied parts
# (3b) cannot be tested against 0 either: they need their own null, with the
# same thinning. Each run here: one random thinning (as 3b) AND one random
# permutation of curves (as 3), then the partition. Averaged per plot ->
# rare_null_mean_rc. Section 4e tests rarefied observed (3b) vs this null.
# Also tells whether the bias in the null ext / col disappears once losses and
# gains are balanced (test against 0 in 4e).
set.seed(18)
t_rnull <- Sys.time()
rare_null_runs_rc <- bind_rows(lapply(seq_len(n_rare), function(k) {
  if (k %% max(1, n_rare %/% 10) == 0)
    cat("Rarefied null:", k, "of", n_rare, format(Sys.time(), "(%H:%M)"), "\n")
  pl <- thin_occ()
  perm <- pool %>%
    group_by(dataset) %>%
    mutate(src = species_key[sample.int(n())]) %>%
    ungroup()
  src <- lapply(split(perm, perm$dataset), function(d) setNames(d$src, d$species_key))
  per_decade(run_partition(src = src, pl = pl)) %>%
    dplyr::select(plotID, variable, all_of(comp_cols)) %>%
    mutate(run = k)
}))
t_rnull <- difftime(Sys.time(), t_rnull, units = "mins")
cat(sprintf("Rarefied null: %d runs in %.1f min (200 runs ~ %.0f min)\n",
            n_rare, as.numeric(t_rnull), 200 * as.numeric(t_rnull) / n_rare))

rare_null_mean_rc <- rare_null_runs_rc %>%
  group_by(plotID, variable) %>%
  summarise(across(all_of(comp_cols), ~ mean(.x, na.rm = TRUE)), .groups = "drop") %>%
  filter(!is.na(dCIT))

####################################################################################
###########################   4. Observed vs null model   ##########################
####################################################################################
# Run counts: 3 must have n_null runs, 3b and 3c n_rare runs each. Stops if a
# section was last run with other settings (found 2026-11-10: 3c had 10 runs
# while 3 and 3b had 200).
run_counts <- c(null_3 = n_distinct(null_runs_rc$run),
                rare_3b = n_distinct(rare_runs_rc$run),
                rare_null_3c = n_distinct(rare_null_runs_rc$run))
print(run_counts)
stopifnot("rerun section 3 (n_null runs)" = run_counts[["null_3"]] == n_null,
          "rerun section 3b (n_rare runs)" = run_counts[["rare_3b"]] == n_rare,
          "rerun section 3c (n_rare runs)" = run_counts[["rare_null_3c"]] == n_rare)

obs_null_rc <- ext_col_rc %>%
  filter(version == "main") %>%
  dplyr::select(plotID, dataset, variable, all_of(comp_cols)) %>%
  pivot_longer(all_of(comp_cols), names_to = "component", values_to = "obs") %>%
  left_join(null_mean_rc %>%
              pivot_longer(all_of(comp_cols), names_to = "component", values_to = "null"),
            by = c("plotID", "variable", "component")) %>%
  filter(!is.na(obs), !is.na(null)) %>%
  mutate(component = factor(component, levels = comp_cols))

# a) Per dataset, paired Wilcoxon across datasets (as Borderieux et al.)
test_dataset_rc <- obs_null_rc %>%
  group_by(dataset, variable, component) %>%
  summarise(obs = mean(obs), null = mean(null), .groups = "drop") %>%
  group_by(variable, component) %>%
  summarise(
    n_datasets = n(),
    mean_obs = mean(obs),
    mean_null = mean(null),
    p_wilcox = wilcox.test(obs, null, paired = TRUE)$p.value,
    .groups = "drop"
  )

# b) Plot level: observed - null, dataset as random intercept, Wald 95% CI
test_plot_rc <- obs_null_rc %>%
  group_by(variable, component) %>%
  group_modify(function(d, key) {
    m <- lmer(I(obs - null) ~ 1 + (1 | dataset), data = d)
    ci <- confint(m, parm = "(Intercept)", method = "Wald")
    tibble(n_plots = nrow(d), mean_obs = mean(d$obs), mean_null = mean(d$null),
           diff = fixef(m)[[1]], diff_lo = ci[1], diff_hi = ci[2])
  }) %>%
  ungroup()

test_dataset_rc %>% print(n = Inf)
test_plot_rc %>% print(n = Inf)

# c) Null model against 0 (as Borderieux et al.: "the absence of significant
# thermophilization in the random thermal optimum model demonstrated a link
# between changes in species occurrences and their thermal optima").
# Only dCIT, ext and col: the four parts have a fixed sign by definition
# (ext_cold > 0, ext_warm < 0, col_cold < 0, col_warm > 0), so a test against
# 0 says nothing for them. Expected: null dCIT, ext, col close to 0, with
# p > 0.05. If not, the method itself creates a trend, e.g. through the
# richness imbalance (see 3b).
test_null0_rc <- obs_null_rc %>%
  filter(component %in% c("dCIT", "ext", "col")) %>%
  group_by(dataset, variable, component) %>%
  summarise(null = mean(null), .groups = "drop") %>%
  group_by(variable, component) %>%
  summarise(n_datasets = n(), mean_null = mean(null),
            p_wilcox_vs0 = wilcox.test(null)$p.value, .groups = "drop")
test_null0_rc %>% print(n = Inf)

# d) Rarefaction model (section 3b) vs observed. Per dataset means, same plots.
#   mean_rare: the parts with equal numbers of losses and gains per dataset
#   p_rare_vs0: is the warming still there? (dCIT, ext, col only, as in c)
#   p_rare_vs_obs: does equalising richness change the result? (paired Wilcoxon)
# Borderieux et al. report the thermophilization still present after
# rarefaction (0.012 °C/yr); here: is mean_rare dCIT still > 0, and does the
# split ext vs col keep its direction?
obs_rare_rc <- ext_col_rc %>%
  filter(version == "main") %>%
  dplyr::select(plotID, dataset, variable, all_of(comp_cols)) %>%
  pivot_longer(all_of(comp_cols), names_to = "component", values_to = "obs") %>%
  inner_join(rare_mean_rc %>%
               pivot_longer(all_of(comp_cols), names_to = "component", values_to = "rare"),
             by = c("plotID", "variable", "component")) %>%
  filter(!is.na(obs), !is.na(rare)) %>%
  mutate(component = factor(component, levels = comp_cols))

test_rare_rc <- obs_rare_rc %>%
  group_by(dataset, variable, component) %>%
  summarise(obs = mean(obs), rare = mean(rare), .groups = "drop") %>%
  group_by(variable, component) %>%
  summarise(
    n_datasets = n(),
    mean_obs = mean(obs),
    mean_rare = mean(rare),
    p_rare_vs0 = if (cur_group()$component %in% c("dCIT", "ext", "col"))
      wilcox.test(rare)$p.value else NA_real_,
    p_rare_vs_obs = wilcox.test(rare, obs, paired = TRUE)$p.value,
    .groups = "drop"
  )
test_rare_rc %>% print(n = Inf)

# e) Rarefied observed (3b) vs rarefied null (3c): the same tests as a) and b),
# with richness change removed. Clean test for ext and col under equal losses
# and gains. Plus the rarefied null against 0 (as c): if the null ext / col
# bias came from the richness imbalance, it should be ~0 here.
rare_obs_null_rc <- rare_mean_rc %>%
  left_join(plot_info %>% dplyr::select(plotID, dataset), by = "plotID") %>%
  pivot_longer(all_of(comp_cols), names_to = "component", values_to = "obs") %>%
  inner_join(rare_null_mean_rc %>%
               pivot_longer(all_of(comp_cols), names_to = "component", values_to = "null"),
             by = c("plotID", "variable", "component")) %>%
  filter(!is.na(obs), !is.na(null)) %>%
  mutate(component = factor(component, levels = comp_cols))

test_rare_dataset_rc <- rare_obs_null_rc %>%
  group_by(dataset, variable, component) %>%
  summarise(obs = mean(obs), null = mean(null), .groups = "drop") %>%
  group_by(variable, component) %>%
  summarise(
    n_datasets = n(),
    mean_rare_obs = mean(obs),
    mean_rare_null = mean(null),
    p_wilcox = wilcox.test(obs, null, paired = TRUE)$p.value,
    p_null_vs0 = if (cur_group()$component %in% c("dCIT", "ext", "col"))
      wilcox.test(null)$p.value else NA_real_,
    .groups = "drop"
  )

test_rare_plot_rc <- rare_obs_null_rc %>%
  group_by(variable, component) %>%
  group_modify(function(d, key) {
    m <- lmer(I(obs - null) ~ 1 + (1 | dataset), data = d)
    ci <- confint(m, parm = "(Intercept)", method = "Wald")
    tibble(n_plots = nrow(d), mean_rare_obs = mean(d$obs), mean_rare_null = mean(d$null),
           diff = fixef(m)[[1]], diff_lo = ci[1], diff_hi = ci[2])
  }) %>%
  ungroup()

test_rare_dataset_rc %>% print(n = Inf)
test_rare_plot_rc %>% print(n = Inf)

# f) Which datasets drive the plot-level means? Plot-level means weight each
# plot equally, so large datasets dominate; dataset-level tests weight each
# dataset equally (checked 2026-11-09: BIO5 col +0.028 at plot level but
# -0.012 at dataset level). Per dataset: number of plots, mean observed and
# null part, and its share of the plot-level sum of (observed - null), i.e.
# how much of the plot-level excess over the null comes from that dataset.
# Shown for dCIT, ext and col; the top 10 datasets by absolute share.
dataset_drivers_rc <- obs_null_rc %>%
  filter(component %in% c("dCIT", "ext", "col")) %>%
  group_by(variable, component, dataset) %>%
  summarise(n_plots = n(), mean_obs = mean(obs), mean_null = mean(null),
            sum_diff = sum(obs - null), .groups = "drop") %>%
  group_by(variable, component) %>%
  mutate(share_of_excess = sum_diff / sum(sum_diff),
         share_of_plots = n_plots / sum(n_plots)) %>%
  ungroup()

dataset_drivers_rc %>%
  group_by(variable, component) %>%
  slice_max(abs(sum_diff), n = 10) %>%
  dplyr::select(-sum_diff) %>%
  print(n = Inf)

save(ext_col_rc, null_runs_rc, obs_null_rc, test_dataset_rc, test_plot_rc,
     test_null0_rc, rare_runs_rc, obs_rare_rc, test_rare_rc,
     rare_null_runs_rc, rare_obs_null_rc, test_rare_dataset_rc, test_rare_plot_rc,
     dataset_drivers_rc,
     file = paste0("I:/DATA/output/CIT/ExtCol_partition_SDMresponse_BIO5_BIO6", method_tag, ".RData"))
