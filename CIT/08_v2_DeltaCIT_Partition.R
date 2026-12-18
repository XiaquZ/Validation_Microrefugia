library(dplyr)
library(tidyr)
library(lme4)
library(ggplot2)
library(future)
library(future.apply)

####################################################################################
#   STEP 2. Partition of delta CIT into losses and gains of colder and warmer
#   species (Shapley decomposition of the product-of-curves CIT).
#
#   Version 2 (2026-12-07) of script 08 (08_ExtinctionColonisation_PosteriorCIT_Partition.R).
#   Reads the output of step 1 (07_v2_ThermalCurves_CIT_DeltaCIT.R).
#   Decisions of 2026-12-07, implemented here:
#     - Plots: the analysis set of step 1 (in_analysis: unsupported fraction <= 10%
#       in baseline and resurvey), per variable. Main set: >= 3 species in both
#       surveys; comparison: set min5.
#     - Colder / warmer label per lost or gained species, per plot and variable:
#       sign of the tilt, tilt_i = Cov_pb(T, log r_i(T)), with p_b the baseline
#       community curve (as in version 1). The tilt is the derivative of the
#       community-curve mean with respect to the weight of species i; its sign
#       matches the sign of the exact effect of adding the species, Cov_pb(T, r_i),
#       except in borderline cases. tilt < 0 -> colder, otherwise warmer.
#     - Neutral species: |tilt| < tilt_tol. They stay in their cold / warm Shapley
#       group (their contribution is close to 0 with the product, k = Inf), but are
#       counted separately, so that the species counts of the groups are not
#       inflated by species that do not move the CIT.
#     - Four groups (ext_cold, ext_warm, col_cold, col_warm), Shapley values over
#       the 24 orders of applying them; they sum exactly to delta CIT.
#     - Summaries: plain mean over plots with a cluster-bootstrap interval
#       (datasets resampled); intercept-only mixed model (dataset random intercept)
#       as supplement.
#   Versions:
#     main          : set min3, tilt labels
#     median_labels : labels by the sign of (niche median - CIT_b) (rule of
#                     Borderieux et al. 2024), to show the labels do not drive results
#     excl_cold_cut : cold-truncated species left out of both surveys (upper bound
#                     of the cold-edge effect; supplementary)
#     min5          : set min5, tilt labels
#   The spike version of script 08 is dropped: spikes are now removed from the
#   curves in step 1 (occurrence rule at the curve ends).
####################################################################################

cit_dir    <- "I:/DATA/output/CIT/"
fig_dir    <- "I:/Figures_WP3" # NULL = only show figures
method_tag <- "_RawBG_Product_v2"
load(file.path(cit_dir, paste0("Step1_CIT_DeltaCIT_BIO5_BIO6", method_tag, ".RData")))

tilt_tol <- 0.01  # °C; |tilt| below this = neutral (counted separately)
n_boot   <- 10000 # cluster-bootstrap resamples

n_workers <- max(1, parallel::detectCores() - 10)
plan(multisession, workers = n_workers)

norm_name <- function(x) tolower(trimws(gsub("[_ ]+", " ", x)))
groups <- c("ext_cold", "ext_warm", "col_cold", "col_warm")

####################################################################################
############################   1. Shapley machinery   ##############################
####################################################################################
# The 16 subsets of applied groups (bit g = group g applied). Columns of coef:
# persisting, ext_cold, ext_warm, col_cold, col_warm; 1 = species in the list.
# Losses are present until applied, gains only after.
masks <- 0:15
on <- sapply(1:4, function(g) bitwAnd(masks, 2^(g - 1)) > 0)
coef <- cbind(1, !on[, 1], !on[, 2], on[, 3], on[, 4]) * 1
size <- rowSums(on)
W_sh <- matrix(0, 4, 16)
for (g in 1:4) {
  for (m in which(!on[, g])) {
    w <- factorial(size[m]) * factorial(3 - size[m]) / factorial(4)
    W_sh[g, m] <- W_sh[g, m] - w
    W_sh[g, m + 2^(g - 1)] <- W_sh[g, m + 2^(g - 1)] + w
  }
}
stopifnot(all(abs(colSums(W_sh)[c(1, 16)] - c(-1, 1)) < 1e-12)) # phi sums to v(all) - v(none)

# Community-curve means for several species lists (rows of S = summed log curves)
post_means <- function(S, x) {
  P <- exp(S - apply(S, 1, max))
  drop(P %*% x) / rowSums(P)
}

# One plot, one variable. ib / ie: rows of L of the baseline / resurvey species.
decompose <- function(ib, ie, L, x, labels = "tilt", med = NULL) {
  persist <- intersect(ib, ie)
  lost <- setdiff(ib, ie)
  gained <- setdiff(ie, ib)
  Sb <- colSums(L[ib, , drop = FALSE])
  pb <- exp(Sb - max(Sb))
  pb <- pb / sum(pb)
  cit_b <- sum(pb * x)

  turn <- c(lost, gained)
  tilt <- drop(L[turn, , drop = FALSE] %*% (pb * (x - cit_b)))
  cold <- if (labels == "tilt") tilt < 0 else med[turn] < cit_b
  neutral <- abs(tilt) < tilt_tol
  il <- seq_along(lost)
  ig <- length(lost) + seq_along(gained)
  grp <- list(persist, lost[cold[il]], lost[!cold[il]], gained[cold[ig]], gained[!cold[ig]])

  G <- t(vapply(grp, function(i) colSums(L[i, , drop = FALSE]), numeric(length(x))))
  S <- coef %*% G
  n <- drop(coef %*% lengths(grp))
  v <- rep(NA_real_, 16)
  ok <- n > 0 # a list without species has no CIT (plots without persisting species)
  v[ok] <- post_means(S[ok, , drop = FALSE], x)
  phi <- if (anyNA(v)) rep(NA_real_, 4) else drop(W_sh %*% v)

  # Counts exclude neutral species; neutral species counted separately
  c(cit_b = cit_b, dCIT = v[16] - v[1], setNames(phi, groups),
    n_lost_cold = sum(cold[il] & !neutral[il]), n_lost_warm = sum(!cold[il] & !neutral[il]),
    n_gained_cold = sum(cold[ig] & !neutral[ig]), n_gained_warm = sum(!cold[ig] & !neutral[ig]),
    n_lost_neutral = sum(neutral[il]), n_gained_neutral = sum(neutral[ig]))
}
out_na <- setNames(rep(NA_real_, 12),
                   c("cit_b", "dCIT", groups, "n_lost_cold", "n_lost_warm", "n_gained_cold",
                     "n_gained_warm", "n_lost_neutral", "n_gained_neutral"))

####################################################################################
###########################   2. Partition per plot   ##############################
####################################################################################
# Niche median per species in the row order of log_curves (median_labels)
med_niche <- lapply(c(BIO5 = "BIO5", BIO6 = "BIO6"), function(v) {
  d <- niches_rc[niches_rc$variable == v, ]
  unname(setNames(d$median, norm_name(d$species))[rownames(log_curves[[v]])])
})
# Cold-truncated species per variable (excl_cold_cut)
cold_cut <- lapply(trunc_info, function(ti) names(ti$side)[ti$side == "cold"])
lengths(cold_cut)

min_sp <- step1_settings$min_species_sets

# Partition of all plots in the analysis set of one species-number set
run_partition <- function(set, labels = "tilt", excl = NULL) {
  bind_rows(lapply(names(log_curves), function(v) {
    keep <- cit_change_all %>% filter(set == !!set, variable == v, in_analysis) %>% pull(plotID)
    d_all <- pair_species %>% filter(set == !!set, plotID %in% keep)
    if (!is.null(excl)) d_all <- filter(d_all, !species_key %in% excl[[v]])
    pl <- split(d_all, d_all$plotID)
    L <- log_curves[[v]]
    x <- t_grid[[v]]
    res <- future_lapply(pl, function(d) {
      if (sum(d$o_b) < min_sp[[set]] || sum(d$o_e) < min_sp[[set]]) return(out_na)
      r <- match(d$species_key, rownames(L))
      decompose(r[d$o_b == 1], r[d$o_e == 1], L, x, labels, med_niche[[v]])
    })
    data.frame(plotID = names(pl), variable = v, do.call(rbind, res), row.names = NULL)
  }))
}

# To °C per decade, and the totals
per_decade <- function(d, set) {
  d %>%
    left_join(cit_change_all %>% filter(set == !!set) %>%
                dplyr::select(plotID, variable, dataset, n_years, dCIT_step1 = dCIT_dec, U),
              by = c("plotID", "variable")) %>%
    mutate(across(c(dCIT, all_of(groups)), ~ .x / (n_years / 10)),
           ext = ext_cold + ext_warm, col = col_cold + col_warm,
           cold = ext_cold + col_cold, warm = ext_warm + col_warm)
}

t0 <- Sys.time()
ext_col_rc <- bind_rows(
  per_decade(run_partition("min3"), "min3") %>% mutate(version = "main"),
  per_decade(run_partition("min3", labels = "median"), "min3") %>% mutate(version = "median_labels"),
  per_decade(run_partition("min3", excl = cold_cut), "min3") %>% mutate(version = "excl_cold_cut"),
  per_decade(run_partition("min5"), "min5") %>% mutate(version = "min5")
)
print(Sys.time() - t0)

# ---- Checks ----
# (1) the parts sum to delta CIT; (2) delta CIT equals step 1 (same species, same
# curves; not for excl_cold_cut, which removes species)
ext_col_rc %>%
  filter(!is.na(ext_cold)) %>%
  group_by(variable, version) %>%
  summarise(n_plots = n(), max_sum_err = max(abs(ext + col - dCIT)),
            max_step1_err = max(abs(dCIT - dCIT_step1)), .groups = "drop")
stopifnot(with(filter(ext_col_rc, version %in% c("main", "median_labels", "min5")),
               max(abs(dCIT - dCIT_step1), na.rm = TRUE) < 1e-8))
# Plots without a partition (no persisting species): delta CIT defined, parts NA
ext_col_rc %>% group_by(variable, version) %>%
  summarise(n_no_partition = sum(is.na(ext_cold)), .groups = "drop")
# Species counts per group, including neutral species
ext_col_rc %>%
  group_by(variable, version) %>%
  summarise(across(starts_with("n_"), ~ sum(.x, na.rm = TRUE)), .groups = "drop") %>%
  print(width = Inf)
# Robustness: main vs each other version, same plots
comp_cols <- c("dCIT", "ext", "col", "cold", "warm", groups)
ext_col_rc %>%
  dplyr::select(plotID, variable, version, all_of(comp_cols)) %>%
  pivot_longer(all_of(comp_cols), names_to = "component") %>%
  pivot_wider(names_from = version, values_from = value) %>%
  pivot_longer(c(median_labels, excl_cold_cut, min5), names_to = "version", values_to = "sens") %>%
  filter(!is.na(main), !is.na(sens)) %>%
  group_by(variable, version, component) %>%
  summarise(n_plots = n(), r = cor(main, sens), mean_main = mean(main),
            mean_sens = mean(sens), .groups = "drop") %>%
  print(n = Inf)

####################################################################################
#######################   3. Summaries and figures (main)   ########################
####################################################################################
main_rc <- filter(ext_col_rc, version == "main")

# Plain mean over plots, 95% interval from a cluster bootstrap (datasets resampled
# with replacement, all plots of a drawn dataset together)
cluster_ci <- function(y, dataset) {
  ok <- !is.na(y)
  s <- tapply(y[ok], dataset[ok], sum)
  n <- tapply(y[ok], dataset[ok], length)
  b <- replicate(n_boot, {
    i <- sample.int(length(s), replace = TRUE)
    sum(s[i]) / sum(n[i])
  })
  tibble(n_plots = sum(ok), n_datasets = length(s), mean = mean(y[ok]),
         lo = unname(quantile(b, 0.025)), hi = unname(quantile(b, 0.975)))
}
# Intercept-only mixed model, dataset random intercept (supplement)
mixed_ci <- function(y, dataset) {
  ok <- !is.na(y)
  m <- suppressMessages(lmer(y ~ 1 + (1 | dataset), data = data.frame(y = y[ok], dataset = dataset[ok])))
  ci <- confint(m, parm = "(Intercept)", method = "Wald")
  tibble(est = fixef(m)[[1]], est_lo = ci[1], est_hi = ci[2])
}

set.seed(16)
parts_summary <- main_rc %>%
  pivot_longer(all_of(comp_cols), names_to = "part") %>%
  group_by(variable, part) %>%
  group_modify(~ bind_cols(cluster_ci(.x$value, .x$dataset), mixed_ci(.x$value, .x$dataset),
                           tibble(median = median(.x$value, na.rm = TRUE),
                                  share_pos = mean(.x$value > 0, na.rm = TRUE)))) %>%
  ungroup() %>%
  mutate(part = factor(part, levels = comp_cols)) %>%
  arrange(variable, part)
print(parts_summary, n = Inf, width = Inf)

species_counts <- main_rc %>%
  group_by(variable) %>%
  summarise(across(starts_with("n_"), list(total = ~ sum(.x, na.rm = TRUE),
                                          per_plot = ~ mean(.x, na.rm = TRUE))),
            .groups = "drop")
print(species_counts, width = Inf)

# Figure 1: distribution of delta CIT; dashed = 0, solid = plain mean
dcit_mean <- filter(parts_summary, part == "dCIT")
p_dcit <- ggplot(main_rc, aes(dCIT)) +
  geom_histogram(binwidth = 0.05, fill = "grey55", colour = "white", linewidth = 0.1) +
  geom_vline(xintercept = 0, linetype = 2, colour = "grey20") +
  geom_vline(data = dcit_mean, aes(xintercept = mean), linewidth = 0.7) +
  facet_wrap(~variable) +
  coord_cartesian(xlim = quantile(main_rc$dCIT, c(0.01, 0.99))) +
  labs(x = "Change in community-inferred temperature (°C per decade)", y = "Number of plots") +
  theme_bw() +
  theme(panel.grid.minor = element_blank())

# Figure 2: the four parts (bars) and the net of losses and of gains (points);
# plain means with cluster-bootstrap intervals. The sign of a bar is largely set
# by the group definition; read the balance (net) and differences between plots.
part_colours <- c("Colder species" = "#2166AC", "Warmer species" = "#B2182B")
bars <- parts_summary %>%
  filter(part %in% groups) %>%
  mutate(process = factor(ifelse(grepl("^ext", part), "Species lost", "Species gained"),
                          levels = c("Species lost", "Species gained")),
         group = ifelse(grepl("cold$", part), "Colder species", "Warmer species"))
nets <- parts_summary %>%
  filter(part %in% c("ext", "col")) %>%
  mutate(process = factor(ifelse(part == "ext", "Species lost", "Species gained"),
                          levels = c("Species lost", "Species gained")),
         group = "Net")
p_parts <- ggplot(bars, aes(group, mean)) +
  geom_col(aes(fill = group), width = 0.6) +
  geom_errorbar(aes(ymin = lo, ymax = hi), width = 0.15, colour = "grey20") +
  geom_pointrange(data = nets, aes(ymin = lo, ymax = hi), size = 0.45) +
  geom_hline(yintercept = 0, colour = "grey20") +
  facet_grid(variable ~ process) +
  scale_x_discrete(limits = c("Colder species", "Warmer species", "Net")) +
  scale_fill_manual(values = part_colours, guide = "none") +
  labs(x = NULL, y = "Contribution to the change in CIT (°C per decade)") +
  theme_bw() +
  theme(panel.grid.minor = element_blank(), panel.grid.major.x = element_blank())
print(p_dcit)
print(p_parts)

if (!is.null(fig_dir)) {
  stopifnot(dir.exists(fig_dir))
  ggsave(file.path(fig_dir, paste0("DeltaCIT_distribution", method_tag, ".png")), p_dcit,
         width = 18, height = 9, units = "cm", dpi = 300)
  ggsave(file.path(fig_dir, paste0("DeltaCIT_parts_net", method_tag, ".png")), p_parts,
         width = 16, height = 12, units = "cm", dpi = 300)
  writexl::write_xlsx(list(Parts = parts_summary, Species_counts = species_counts),
                      file.path(fig_dir, paste0("DeltaCIT_tables", method_tag, ".xlsx")))
}

####################################################################################
################################   4. Save   #######################################
####################################################################################
# ext_col_rc: one row per plot x variable x version, °C per decade.
#   dCIT = ext + col = cold + warm; U = covariate from step 1 (for the plot model).
save(ext_col_rc, parts_summary, species_counts, cold_cut, tilt_tol,
     file = file.path(cit_dir, paste0("Step2_Partition_BIO5_BIO6", method_tag, ".RData")))

plan(sequential)
