####################################################################################
#   OPTIONAL, not part of the main analysis since 2026-11-17: null model and
#   rarefaction for the extinction / colonisation partition of script 08.
#
#   Why it was left out of the main analysis: the delta CIT is validated by
#   relating it to the microrefugia indices (general linear model, later
#   script), so a separate test of delta CIT against random niches is redundant.
#   Why it is kept as a script: the four parts ext_cold, ext_warm, col_cold and
#   col_warm have a sign fixed by construction (losing a cold-adapted species
#   always raises the CIT, and so on), so their size cannot be tested against 0.
#   If a statement such as "fewer cold-adapted colonisers than expected" is
#   wanted, this script gives the reference to compare with.
#
#   This script first runs script 08 (sections 1 and 2: species gained and lost
#   per plot, Shapley partition, about a minute), then:
#     3   null model: curves permuted among the species of the dataset pool
#     3b  rarefaction: equal numbers of lost and gained occurrences per dataset
#     3c  null model on the rarefied data
#     4   tests of observed vs null (per dataset and per plot)
#   Results: I:/DATA/output/CIT/ExtCol_nullmodel_SDMresponse_BIO5_BIO6<tag>.RData
####################################################################################

# Sections 1 and 2 (also sets method_tag and saves the partition)
source("I:/GitHub/Validation_Microrefugia/CIT/08_ExtinctionColonisation_PosteriorCIT_Partition.R")

n_null <- 200 # permutations of the null model (Borderieux et al.: 200)
n_rare <- 200 # runs of the rarefaction model (3b) and the rarefied null (3c) (Borderieux et al.: 200)
# Set test values (e.g. 10) here, not in the console, so that 3, 3b and 3c use
# the same values; section 4 checks the run counts before testing.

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
     file = paste0("I:/DATA/output/CIT/ExtCol_nullmodel_SDMresponse_BIO5_BIO6", method_tag, ".RData"))
