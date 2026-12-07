library(dplyr)
library(tidyr)
library(lme4)
library(ggplot2)

####################################################################################
#   Partition of the plot-level CIT change into extinction and colonisation of
#   colder and warmer species, for the posterior (product-of-curves) CIT of
#   script 07. Same question, plots and species sets as script 08a (Borderieux
#   et al. 2024, Nat. Ecol. Evol.), which does this for the one-value-per-species
#   CIT (median of the response curve, script 07) as a sensitivity check; no
#   binary range maps since 2026-11-16.
#   The null model and rarefaction (former sections 3 and 4) are no longer part
#   of the main analysis (2026-11-17): the delta CIT is validated against the
#   microrefugia indices instead. They are kept in the optional script 08b.
#
#   Why not equation 1 of Borderieux et al.: it is exact for a weighted mean of
#   species values. The posterior CIT is the mean of
#       p(T | species) ∝ prod_i r_i(T)^(k/n)
#   and is not additive over species: how far one gained species moves the CIT
#   depends on the other species (their curve widths, and n through k/n).
#
#   Shapley decomposition. Per plot, the species lost or gained between the
#   baseline (b) and the resurvey (e) form four groups:
#     ext_cold = lost colder species     ext_warm = lost warmer species
#     col_cold = gained colder species   col_warm = gained warmer species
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
#   Colder / warmer species, relative to the plot (wording agreed 2026-11-18;
#   as the "plot" reference of 08a). A species is COLDER if its thermal preference
#   lies below the plot's baseline CIT, WARMER if above. From the whole curve:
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
#   Plots and species: the survey pair chosen in script 07 section 2
#   (survey_pairs: longest interval >= min_years with >= min_species species in
#   both surveys), species present in one survey and monitored in the other, as in
#   script 08a. Plots with fewer than min_species species with a curve in one
#   survey are dropped. Herb + shrub layer (H, SH, S), as the main CIT of 07.
####################################################################################

# min_species: minimum number of species with a curve per survey, as in script
# 07 section 2. 3 = MAIN; 5 = sensitivity check (run section 2 of script 07
# with the same value first). A minimum other than 3 adds "_minSp<n>" to
# method_tag, so that this script reads the matching file of script 07 and
# writes its own outputs (RData, figures, xlsx) under separate names.
min_species <- 3
# Output tag of script 07 (main: product of curves)
method_tag <- paste0("_RawBG_Product", if (min_species != 3) paste0("_minSp", min_species))

# Script 07 section 2: plot_species, not_monitored, niches_rc, k_main, log_curves,
# t_grid, survey_pairs
load(paste0("I:/DATA/output/CIT/CIT_SDMresponse_BIO5_BIO6", method_tag, ".RData"))
# survey_pairs (script 07 section 2): the chosen survey pair per plot
if (!exists("survey_pairs"))
  stop("survey_pairs missing: rerun section 2 of script 07 (version of 2026-11-17 or later)")
# The file must have been made with the same minimum (saved since 2026-12-07)
if (exists("cit_settings") && !is.null(cit_settings$min_species))
  stopifnot(cit_settings$min_species == min_species)

norm_name <- function(x) tolower(trimws(gsub("[_ ]+", " ", x)))
dataset_of <- function(x) sub("^(EU_[0-9]+[a-z]?)_.*", "\\1", x)

####################################################################################
#######################   1. Species gained and lost per plot   ####################
####################################################################################
nm <- distinct(not_monitored, sample, species_key)
pres <- distinct(plot_species, sample, species_key)
chosen <- dplyr::select(survey_pairs, plotID, sample_b, sample_e, n_years)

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

cat("Plots:", n_distinct(occ$plotID), "of", nrow(chosen), "survey pairs of script 07\n")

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
#####################   3. Delta CIT and its parts: summary, figures   #############
####################################################################################
# Main version only: all species, cold / warm labels by the tilt (version ==
# "main"). The versions without cold-cut or spike species are sensitivity
# checks (compared with the main version at the end of section 2).
# Everything is per plot and in °C per decade.
fig_dir <- "I:/Figures_WP3" # folder for the figures (PNG, 300 dpi) and the xlsx table; NULL = only show them
# What the figures of the parts show:
#   "mean" (main text): plain mean over plots, every plot counts the same; no
#          interval is drawn (one computed over plots as if they were
#          independent would be too narrow)
#   "est"  (supplement): estimate of the mixed model with dataset as random
#          intercept, with its 95% interval
fig_value <- "mean"

# cold = ext_cold + col_cold (loss and gain of colder species), warm = ext_warm +
# col_warm (loss and gain of warmer species); cold + warm = delta CIT
main_rc <- filter(ext_col_rc, version == "main") %>%
  mutate(cold = ext_cold + col_cold, warm = ext_warm + col_warm)
part_levels <- c("ext_cold", "ext_warm", "col_cold", "col_warm")

# Mean over plots with a 95% confidence interval that accounts for plots of the
# same dataset being alike: intercept-only mixed model, dataset as random
# intercept (Wald interval). mean = plain mean over plots; est / lo / hi =
# model estimate and interval (est weights large datasets less than the plain
# mean does).
mean_ci <- function(y, dataset) {
  ok <- !is.na(y)
  m <- suppressMessages(lmer(y ~ 1 + (1 | dataset), data = data.frame(y = y[ok], dataset = dataset[ok])))
  ci <- confint(m, parm = "(Intercept)", method = "Wald")
  tibble(n_plots = sum(ok), mean = mean(y[ok]), est = fixef(m)[[1]], lo = ci[1], hi = ci[2])
}

# ---- Delta CIT per decade ----
# n_plots = plots with a survey pair; median, sd = over plots; share_warming =
# share of plots with delta CIT > 0
dcit_summary <- main_rc %>%
  group_by(variable) %>%
  group_modify(~ bind_cols(mean_ci(.x$dCIT, .x$dataset),
                           tibble(median = median(.x$dCIT), sd = sd(.x$dCIT),
                                  share_warming = mean(.x$dCIT > 0)))) %>%
  ungroup()
print(dcit_summary, width = Inf)

# Figure: distribution of delta CIT over plots. Dashed line = 0 (no change),
# solid line = plain mean over plots (the numbers for the caption are in
# dcit_summary). The x axis is cut at the 1st and 99th
# percentile so that a few extreme plots do not hide the bulk.
dcit_lim <- quantile(main_rc$dCIT, c(0.01, 0.99))
p_dcit <- ggplot(main_rc, aes(dCIT)) +
  geom_histogram(binwidth = 0.05, fill = "grey55", colour = "white", linewidth = 0.1) +
  geom_vline(xintercept = 0, linetype = 2, colour = "grey20") +
  geom_vline(data = dcit_summary, aes(xintercept = mean), colour = "black", linewidth = 0.7) +
  facet_wrap(~variable, labeller = as_labeller(c(
    BIO5 = "BIO5: max. temperature of the warmest month",
    BIO6 = "BIO6: min. temperature of the coldest month"))) +
  coord_cartesian(xlim = dcit_lim) +
  labs(x = "Change in community-inferred temperature (°C per decade)", y = "Number of plots") +
  theme_bw() +
  theme(panel.grid.minor = element_blank())
print(p_dcit)

# ---- Parts: loss and gain of colder and warmer species ----
# ext_cold = lost colder species, ext_warm = lost warmer species, col_cold = gained
# colder species, col_warm = gained warmer species; they sum to delta CIT.
# Plots without a persisting species have no partition (NA) and are left out.
# Reading: the sign of each part is largely set by how the groups are defined
# (losing a colder species tends to raise the CIT, gaining one tends to lower
# it), so a bar above or below 0 is not a result in itself. The sign is not
# guaranteed: a species is labelled against the baseline community curve, but
# its contribution is averaged over species lists that differ from the
# baseline list. Checked 2026-12-01: a part has the opposite sign in 3 to 18%
# of the 3,022 plots with a partition, most often col_cold and col_warm; the
# means over plots have the expected signs. What can be read is the balance:
# which pair of opposite bars is larger, and the totals ext and col.
parts_summary <- main_rc %>%
  pivot_longer(all_of(c("dCIT", "ext", "col", "cold", "warm", part_levels)), names_to = "part") %>%
  group_by(variable, part) %>%
  group_modify(~ mean_ci(.x$value, .x$dataset)) %>%
  ungroup() %>%
  mutate(part = factor(part, levels = c("dCIT", "ext", "col", "cold", "warm", part_levels))) %>%
  arrange(variable, part)
print(parts_summary, n = Inf, width = Inf)

# Number of species behind each part (summed over plots), and per plot
species_counts <- main_rc %>%
  group_by(variable) %>%
  summarise(across(c(n_lost_cold, n_lost_warm, n_gained_cold, n_gained_warm),
                   list(total = ~ sum(.x, na.rm = TRUE), per_plot = ~ mean(.x, na.rm = TRUE))),
            .groups = "drop")
print(species_counts, width = Inf)

# Figure: contribution of the four parts (bars) and the totals from losses, from
# gains and delta CIT (points). Values as chosen by fig_value above: the plain
# mean, or the model estimate with its 95% interval. Blue = colder species, red =
# warmer species (named under each bar, so the figure does not rely on colour alone).
part_colours <- c("Colder species" = "#2166AC", "Warmer species" = "#B2182B")
bars <- parts_summary %>%
  filter(part %in% part_levels) %>%
  mutate(process = ifelse(grepl("^ext", part), "Species lost", "Species gained"),
         process = factor(process, levels = c("Species lost", "Species gained")),
         group = ifelse(grepl("cold$", part), "Colder species", "Warmer species"))
totals <- parts_summary %>%
  filter(part %in% c("ext", "col", "dCIT")) %>%
  mutate(label = factor(c(ext = "Net of losses", col = "Net of gains", dCIT = "Delta CIT")[as.character(part)],
                        levels = c("Net of losses", "Net of gains", "Delta CIT")))
stopifnot(fig_value %in% c("mean", "est"))
with_ci <- fig_value == "est"
p_parts <- ggplot(bars, aes(group, .data[[fig_value]], fill = group)) +
  geom_col(width = 0.6) +
  { if (with_ci) geom_errorbar(aes(ymin = lo, ymax = hi), width = 0.15, colour = "grey20") } +
  geom_hline(yintercept = 0, colour = "grey20") +
  facet_grid(variable ~ process) +
  scale_fill_manual(values = part_colours, name = NULL) +
  labs(x = NULL, y = "Contribution to the change in CIT (°C per decade)") +
  theme_bw() +
  theme(panel.grid.minor = element_blank(), panel.grid.major.x = element_blank(),
        legend.position = "none")
p_totals <- ggplot(totals, aes(label, .data[[fig_value]])) +
  geom_hline(yintercept = 0, colour = "grey20") +
  { if (with_ci) geom_linerange(aes(ymin = lo, ymax = hi), colour = "black") } +
  geom_point(colour = "black", size = 2) +
  facet_grid(variable ~ .) +
  labs(x = NULL, y = "°C per decade") +
  theme_bw() +
  theme(panel.grid.minor = element_blank(), panel.grid.major.x = element_blank())
print(p_parts)
print(p_totals)

# Figure: the four parts and their balance in one figure. Bars = contribution
# of colder and warmer species; black point = their sum ("Net": net of
# losses in the left panels, net of gains in the right panels). All values are
# the model estimate (est) with its 95% interval (lo, hi), whatever fig_value.
# Why the net is shown: the two bars of a panel point in opposite
# directions (for the means over plots; not in every single plot), so the question is which one is longer. Their intervals cannot
# answer that (the two parts come from the same plots and are not
# independent); the interval of the net can: if it excludes 0, one bar is
# longer than the other.
net_levels <- c("Colder species", "Warmer species", "Net")
bars_net <- bind_rows(
  bars %>% dplyr::select(variable, process, group, est, lo, hi),
  totals %>%
    filter(part %in% c("ext", "col")) %>%
    transmute(variable,
              process = factor(ifelse(part == "ext", "Species lost", "Species gained"),
                               levels = c("Species lost", "Species gained")),
              group = "Net", est, lo, hi)
) %>%
  mutate(group = factor(group, levels = net_levels))
p_parts_net <- ggplot(bars_net, aes(group, est)) +
  geom_col(data = filter(bars_net, group != "Net"), aes(fill = group), width = 0.6) +
  geom_errorbar(data = filter(bars_net, group != "Net"), aes(ymin = lo, ymax = hi),
                width = 0.15, colour = "grey20") +
  geom_pointrange(data = filter(bars_net, group == "Net"), aes(ymin = lo, ymax = hi),
                  colour = "black", size = 0.45) +
  geom_hline(yintercept = 0, colour = "grey20") +
  facet_grid(variable ~ process) +
  scale_x_discrete(limits = net_levels) +
  scale_fill_manual(values = part_colours, guide = "none") +
  labs(x = NULL, y = "Contribution to the change in CIT (°C per decade)") +
  theme_bw() +
  theme(panel.grid.minor = element_blank(), panel.grid.major.x = element_blank())
print(p_parts_net)

# ---- Figure in the style of De Frenne et al. (2013, PNAS, Fig. 2) ----
#   A  mean delta CIT over all plots, per variable
#   B  mean delta CIT per dataset (their "study region"), sorted
#   C  shift of colder and of warmer species:
#        cold = ext_cold + col_cold (loss and gain of colder species)
#        warm = ext_warm + col_warm (loss and gain of warmer species)
#      cold + warm = delta CIT. As in their Fig. 2C, a positive value means
#      warming: fewer colder species (cold > 0) or more warmer species
#      species (warm > 0).
# Points are plain means over plots, as in De Frenne et al.
# Error bars are NOT theirs. Theirs show the uncertainty of the species'
# temperature preferences (500 resampled preferences), with the plots fixed.
# Here the curves are fixed and the bars show the uncertainty from which plots
# were sampled:
#   A, C  95% interval of the plain mean from a cluster bootstrap: the 76
#         datasets are resampled with replacement (all plots of a drawn dataset
#         together), n_boot times; 2.5th and 97.5th percentile of the means.
#         It keeps the plain mean as the estimate and still respects that
#         plots of one dataset are not independent.
#   B     95% confidence interval of the dataset mean (t distribution over its
#         plots); no interval for datasets with fewer than 3 plots.
# C uses the plots with a partition (plots without a persisting species left out).
# n_boot: checked 2026-11-18 by repeating the whole bootstrap 30 times. With 2,000
# resamples an interval end varies by about 0.001-0.002 °C per decade between
# repeats (SD), with 10,000 by about 0.0005. That matters only where an end
# lies that close to 0 (BIO6 delta CIT, lower end about +0.001).
n_boot <- 10000
cluster_ci <- function(y, dataset) {
  ok <- !is.na(y)
  s <- tapply(y[ok], dataset[ok], sum)   # sum per dataset
  n <- tapply(y[ok], dataset[ok], length) # plots per dataset
  b <- replicate(n_boot, {
    i <- sample.int(length(s), replace = TRUE)
    sum(s[i]) / sum(n[i])
  })
  tibble(n_plots = sum(ok), n_datasets = length(s), mean = mean(y[ok]),
         lo = unname(quantile(b, 0.025)), hi = unname(quantile(b, 0.975)))
}
shift_rc <- main_rc %>%
  transmute(plotID, dataset, variable, dCIT,
            cold = ext_cold + col_cold, warm = ext_warm + col_warm)
set.seed(16)
df_overall <- shift_rc %>%
  pivot_longer(c(dCIT, cold, warm), names_to = "quantity") %>%
  group_by(variable, quantity) %>%
  group_modify(~ cluster_ci(.x$value, .x$dataset)) %>%
  ungroup()
print(df_overall, width = Inf)

df_dataset <- shift_rc %>%
  group_by(variable, dataset) %>%
  summarise(n_plots = n(), mean = mean(dCIT), sd = sd(dCIT), .groups = "drop") %>%
  mutate(half = ifelse(n_plots >= 3, qt(0.975, n_plots - 1) * sd / sqrt(n_plots), NA_real_),
         lo = mean - half, hi = mean + half) %>%
  dplyr::select(-half)
# Datasets with a mean above / below 0 whose interval excludes 0, per variable
df_dataset %>%
  group_by(variable) %>%
  summarise(n_datasets = n(), warming = sum(lo > 0, na.rm = TRUE),
            cooling = sum(hi < 0, na.rm = TRUE),
            unclear = sum(lo <= 0 & hi >= 0, na.rm = TRUE), no_interval = sum(is.na(lo)))

theme_df <- theme_bw() +
  theme(panel.grid.minor = element_blank(), panel.grid.major.x = element_blank(),
        plot.title = element_text(size = 10, face = "bold"))
p_df_a <- ggplot(filter(df_overall, quantity == "dCIT"), aes(variable, mean)) +
  geom_hline(yintercept = 0, linetype = 2, colour = "grey20") +
  geom_pointrange(aes(ymin = lo, ymax = hi), colour = "black", size = 0.4) +
  labs(x = NULL, y = "Delta CIT (°C per decade)", title = "A") +
  theme_df
p_df_c <- ggplot(filter(df_overall, quantity != "dCIT") %>%
                   mutate(group = ifelse(quantity == "cold", "Colder species", "Warmer species")),
                 aes(variable, mean, colour = group)) +
  geom_hline(yintercept = 0, linetype = 2, colour = "grey20") +
  geom_pointrange(aes(ymin = lo, ymax = hi), position = position_dodge(width = 0.5), size = 0.4) +
  scale_colour_manual(values = part_colours, name = "Shift of species") +
  labs(x = NULL, y = "Contribution to delta CIT (°C per decade)", title = "C") +
  theme_df +
  theme(legend.position = "bottom", legend.direction = "vertical")
# B: one panel per variable, each with its own order of the datasets. The x axis
# is cut at +- 1 °C per decade; intervals reaching further are clipped.
p_df_b <- lapply(c(BIO5 = "BIO5", BIO6 = "BIO6"), function(v) {
  d <- df_dataset %>%
    filter(variable == v) %>%
    mutate(dataset = reorder(dataset, -mean))
  ggplot(d, aes(mean, dataset)) +
    geom_vline(xintercept = 0, linetype = 2, colour = "grey20") +
    geom_linerange(aes(xmin = lo, xmax = hi), colour = "grey40", na.rm = TRUE) +
    geom_point(colour = "black", size = 1.2) +
    coord_cartesian(xlim = c(-1, 1)) +
    labs(x = "Delta CIT (°C per decade)", y = NULL,
         title = paste0(if (v == "BIO5") "B  " else "", v)) +
    theme_bw() +
    theme(panel.grid.minor = element_blank(), panel.grid.major.y = element_blank(),
          axis.text.y = element_text(size = 5.5),
          plot.title = element_text(size = 10, face = "bold"))
})
p_defrenne <- cowplot::plot_grid(
  cowplot::plot_grid(p_df_a, p_df_c, ncol = 1, rel_heights = c(1, 1.35)),
  p_df_b$BIO5, p_df_b$BIO6, nrow = 1, rel_widths = c(0.9, 1, 1)
)
print(p_defrenne)

# ---- Plots with a delta CIT but no partition ----
# In these plots no species is shared between the baseline and the resurvey
# (complete turnover of the species with a curve). The partition needs at least
# one persisting species as its reference, so the four parts are NA; delta CIT
# itself is defined and these plots are part of the main delta CIT.
# Complete turnover in plots with few species can be real, or the plot was not
# relocated exactly: check that the conclusions do not depend on them.
no_part <- main_rc %>%
  filter(variable == "BIO5", is.na(ext_cold)) %>%
  pull(plotID)
# Plot coordinates (forestREplot plot data; EU_082 latitude and longitude are
# swapped in v3.1, corrected as in script 07)
load("I:/DATA/input/forestREplot/version3.1/plot.data_forestREplot_V3.1.RData") # plot_data
plot_xy <- plot_data[grepl("^EU_", plot_data$plotID), c("plotID", "latitude", "longitude")]
i82 <- grepl("^EU_082_", plot_xy$plotID)
plot_xy[i82, c("latitude", "longitude")] <- plot_xy[i82, c("longitude", "latitude")]

# One row per plot: survey years, number of species with a curve in the
# baseline (n_species_b) and the resurvey (n_species_e), number in both
# (n_shared, 0 by definition here), and delta CIT (°C per decade)
no_part_plots <- occ %>%
  filter(plotID %in% no_part) %>%
  group_by(plotID, dataset) %>%
  summarise(n_species_b = sum(o_b), n_species_e = sum(o_e),
            n_shared = sum(o_b == 1 & o_e == 1), .groups = "drop") %>%
  inner_join(dplyr::select(survey_pairs, plotID, year_b, year_e), by = "plotID") %>%
  inner_join(main_rc %>%
               dplyr::select(plotID, variable, dCIT) %>%
               pivot_wider(names_from = variable, values_from = dCIT, names_prefix = "dCIT_"),
             by = "plotID") %>%
  inner_join(plot_xy, by = "plotID") %>%
  arrange(dataset, plotID)
print(no_part_plots, n = Inf, width = Inf)
no_part_plots %>% count(dataset, name = "n_plots")

# Mean delta CIT with and without these plots (plain mean over plots)
main_rc %>%
  group_by(variable) %>%
  summarise(n_all = n(), mean_all = mean(dCIT), sd_all = sd(dCIT),
            n_without = sum(!plotID %in% no_part),
            mean_without = mean(dCIT[!plotID %in% no_part]),
            sd_without = sd(dCIT[!plotID %in% no_part]))

# Map: red = plots without a partition, grey = all other plots with a survey
# pair. Label = dataset, with the number of such plots if more than one.
map_xy <- plot_xy %>% filter(plotID %in% main_rc$plotID)
map_lab <- no_part_plots %>%
  group_by(dataset) %>%
  summarise(longitude = mean(longitude), latitude = mean(latitude), n = n(), .groups = "drop") %>%
  mutate(label = ifelse(n > 1, sprintf("%s (%d)", dataset, n), dataset))
# Datasets less than 1.5 degrees apart share one label, so labels do not overlap
map_lab <- map_lab %>%
  mutate(grp = if (n() > 1) cutree(hclust(dist(cbind(longitude, latitude))), h = 1.5) else 1L) %>%
  group_by(grp) %>%
  summarise(longitude = mean(longitude), latitude = mean(latitude),
            label = paste(label, collapse = ", "), .groups = "drop")
p_map <- ggplot() +
  geom_polygon(data = map_data("world"), aes(long, lat, group = group),
               fill = "grey96", colour = "grey75", linewidth = 0.2) +
  geom_point(data = map_xy, aes(longitude, latitude), colour = "grey60", size = 0.5, alpha = 0.5) +
  geom_point(data = no_part_plots, aes(longitude, latitude), colour = "white", size = 3.2) +
  geom_point(data = no_part_plots, aes(longitude, latitude), colour = "#B2182B", size = 2.2) +
  # ggrepel keeps the labels apart; without it labels of nearby datasets can overlap
  (if (requireNamespace("ggrepel", quietly = TRUE)) {
    ggrepel::geom_text_repel(data = map_lab, aes(longitude, latitude, label = label), size = 2.8,
                             colour = "grey15", min.segment.length = 0, box.padding = 0.5, seed = 1)
  } else {
    geom_text(data = map_lab, aes(longitude, latitude, label = label), size = 2.8,
              colour = "grey15", vjust = -1.1)
  }) +
  coord_quickmap(xlim = range(map_xy$longitude) + c(-2, 2), ylim = range(map_xy$latitude) + c(-2, 2),
                 expand = FALSE) +
  labs(x = NULL, y = NULL) +
  theme_bw() +
  theme(panel.grid = element_line(colour = "grey92"))
print(p_map)

# ---- Save figures (PNG) and tables (one xlsx, with a sheet of definitions) ----
if (!is.null(fig_dir)) {
  stopifnot(dir.exists(fig_dir))
  ggsave(file.path(fig_dir, paste0("DeltaCIT_distribution", method_tag, ".png")), p_dcit,
         width = 18, height = 9, units = "cm", dpi = 300)
  ggsave(file.path(fig_dir, paste0("DeltaCIT_parts_", fig_value, method_tag, ".png")), p_parts,
         width = 14, height = 12, units = "cm", dpi = 300)
  ggsave(file.path(fig_dir, paste0("DeltaCIT_totals_", fig_value, method_tag, ".png")), p_totals,
         width = 10, height = 12, units = "cm", dpi = 300)
  ggsave(file.path(fig_dir, paste0("DeltaCIT_parts_net_est", method_tag, ".png")), p_parts_net,
         width = 16, height = 12, units = "cm", dpi = 300)
  ggsave(file.path(fig_dir, paste0("DeltaCIT_overview_DeFrenneStyle", method_tag, ".png")), p_defrenne,
         width = 24, height = 24, units = "cm", dpi = 300)
  ggsave(file.path(fig_dir, paste0("DeltaCIT_plots_without_partition_map", method_tag, ".png")), p_map,
         width = 17, height = 15, units = "cm", dpi = 300)

  definitions <- tibble::tribble(
    ~sheet, ~column, ~definition,
    "All", "general", "Main analysis: CIT = mean of the product of the SDM response curves of the species present (script 07). All species included. A lost or gained species is called colder if its thermal preference lies below the plot's baseline CIT and warmer if it lies above (decided per plot and per variable from the whole response curve, so the same species can be colder in one plot and warmer in another). One survey pair per plot (baseline b, resurvey e). All values in degrees C per decade.",
    "Delta_CIT", "variable", "BIO5 = microclimate maximum temperature of the warmest month; BIO6 = microclimate minimum temperature of the coldest month.",
    "Delta_CIT", "n_plots", "Number of plots with a survey pair.",
    "Delta_CIT", "mean", "Plain mean of delta CIT over plots; every plot counts the same. Delta CIT of a plot = (CIT resurvey - CIT baseline) / (years between surveys / 10).",
    "Delta_CIT", "est", "Estimate of the mean from an intercept-only mixed model with dataset as random intercept (plots of one dataset are not independent). Supplement.",
    "Delta_CIT", "lo, hi", "95% Wald confidence interval of est. An interval that includes 0 = not significantly different from 0 at the 5% level.",
    "Delta_CIT", "median, sd", "Median and standard deviation of delta CIT over plots.",
    "Delta_CIT", "share_warming", "Share of plots with delta CIT > 0.",
    "Parts", "part", "dCIT = delta CIT; ext = contribution of species lost; col = contribution of species gained (ext + col = dCIT); cold = ext_cold + col_cold = loss and gain of colder species; warm = ext_warm + col_warm = loss and gain of warmer species (cold + warm = dCIT); ext_cold / ext_warm = lost colder / warmer species; col_cold / col_warm = gained colder / warmer species (ext = ext_cold + ext_warm; col = col_cold + col_warm). Shapley decomposition, script 08.",
    "Parts", "n_plots", "Plots with a value. Parts are missing for plots without a persisting species (sheet Plots_no_partition).",
    "Parts", "mean, est, lo, hi", "As in sheet Delta_CIT, for each part.",
    "Parts", "note", "The sign of ext_cold (usually > 0), ext_warm (usually < 0), col_cold (usually < 0) and col_warm (usually > 0) is largely set by how the groups are defined: losing a colder species tends to raise the CIT, gaining one tends to lower it. The sign is not guaranteed in a single plot, because a species is labelled against the baseline community curve, whereas its contribution is averaged over species lists that differ from the baseline list (opposite sign in 3 to 18% of plots, depending on part and variable). A part above or below 0 is therefore not a result in itself; compare opposite parts, or parts between plots.",
    "Species_counts", "n_*_total", "Number of species occurrences lost or gained, summed over plots, by colder / warmer label (label specific to the variable).",
    "Species_counts", "n_*_per_plot", "The same, mean per plot.",
    "Overall_bootstrap", "quantity", "dCIT = delta CIT; cold = ext_cold + col_cold (loss and gain of colder species; positive = fewer colder species); warm = ext_warm + col_warm (loss and gain of warmer species; positive = more warmer species). cold + warm = dCIT.",
    "Overall_bootstrap", "mean", "Plain mean over plots.",
    "Overall_bootstrap", "lo, hi", "95% interval of the plain mean from a cluster bootstrap: datasets resampled with replacement (all plots of a drawn dataset together), 10,000 times; 2.5th and 97.5th percentile of the resampled means.",
    "Overall_bootstrap", "n_plots, n_datasets", "Plots and datasets with a value (cold and warm are missing for plots without a persisting species).",
    "Per_dataset", "mean, sd", "Mean and standard deviation of delta CIT over the plots of the dataset.",
    "Per_dataset", "lo, hi", "95% confidence interval of the dataset mean (t distribution over its plots); empty for datasets with fewer than 3 plots.",
    "Plots_no_partition", "general", "Plots with a delta CIT but no partition: no species with a curve is shared between baseline and resurvey.",
    "Plots_no_partition", "n_species_b, n_species_e, n_shared", "Number of species with a curve in the baseline, in the resurvey, and in both.",
    "Plots_no_partition", "year_b, year_e", "Year of the baseline and of the resurvey.",
    "Plots_no_partition", "dCIT_BIO5, dCIT_BIO6", "Delta CIT of the plot (degrees C per decade).",
    "Plots_no_partition", "latitude, longitude", "Plot coordinates (degrees, WGS84; forestREplot v3.1)."
  )
  writexl::write_xlsx(
    list(Definitions = definitions, Delta_CIT = dcit_summary, Parts = parts_summary,
         Species_counts = species_counts, Overall_bootstrap = df_overall,
         Per_dataset = df_dataset, Plots_no_partition = no_part_plots),
    file.path(fig_dir, paste0("DeltaCIT_tables", method_tag, ".xlsx"))
  )
}

####################################################################################
################################   4. Save   #######################################
####################################################################################
# ext_col_rc: one row per plot x variable x version, in °C per decade:
#   dCIT = change of the main CIT; ext + col = dCIT;
#   ext = ext_cold + ext_warm; col = col_cold + col_warm.
# The sign of the four parts is largely set by how the groups are defined
# (usually ext_cold > 0, ext_warm < 0, col_cold < 0, col_warm > 0 for the
# plot's own labels; not guaranteed, opposite sign in 3 to 18% of plots), so
# their size alone does not show a thermal signal. Compare them between plots
# (e.g. against the microrefugia indices), or with the null model of the
# optional script 08b.
# cold_cut, spike: the species left out in versions excl_cold_cut / excl_spike.
save(ext_col_rc, cold_cut, spike, dcit_summary, parts_summary, species_counts, no_part_plots,
     df_overall, df_dataset,
     file = paste0("I:/DATA/output/CIT/ExtCol_partition_SDMresponse_BIO5_BIO6", method_tag, ".RData"))
