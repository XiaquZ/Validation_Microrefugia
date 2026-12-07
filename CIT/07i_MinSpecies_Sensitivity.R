library(dplyr)
library(tidyr)

####################################################################################
#   SENSITIVITY CHECK: minimum number of species per plot-survey (min_species)
#
#   Main analysis: min_species = 3 (scripts 07, 08, 08a). Here its results are
#   compared with those of another minimum (ms_alt = 5). Nothing is recomputed
#   and no file is written: the script only reads saved results and prints
#   tables.
#
#   Run first, with min_species set to ms_alt at the top of each part:
#     1. script 07, section 2  -> CIT_SDMresponse_BIO5_BIO6_RawBG_Product_minSp5.RData
#     2. script 08             -> ExtCol_partition_SDMresponse_BIO5_BIO6_RawBG_Product_minSp5.RData
#     3. script 08a (optional) -> ExtCol_partition_MedianCIT_..._RawBG_Product_minSp5.RData
#   and set min_species back to 3 afterwards. The main files (no "_minSp" in
#   the name) are not touched by these runs.
#
#   What min_species changes:
#     - plot-surveys with fewer species with a curve get no CIT (cit_rc);
#     - the survey pair of a plot needs at least min_species species in both
#       surveys, so a plot can drop out, or keep a CIT change but from another
#       (shorter) pair of surveys.
#   The CIT of a plot-survey that is kept is the same under both minima.
####################################################################################

ms_main <- 3
ms_alt  <- 5
cit_dir <- "I:/DATA/output/CIT/"
base_tag <- "_RawBG_Product"

tag_of <- function(ms) paste0(base_tag, if (ms != 3) paste0("_minSp", ms))
load_env <- function(file) {
  if (!file.exists(file)) return(NULL)
  e <- new.env()
  load(file, envir = e)
  e
}
cit <- lapply(c(main = ms_main, alt = ms_alt), function(ms) {
  f <- paste0(cit_dir, "CIT_SDMresponse_BIO5_BIO6", tag_of(ms), ".RData")
  e <- load_env(f)
  if (is.null(e)) stop("Missing: ", f, " (run section 2 of script 07 with min_species = ", ms, ")")
  e
})
# The alternative file must really come from a run with ms_alt
stopifnot(cit$alt$cit_settings$min_species == ms_alt)
label <- c(main = paste0("min", ms_main), alt = paste0("min", ms_alt))

####################################################################################
#########################   1. Plot-surveys with a CIT   ###########################
####################################################################################
# n_surveys = plot-surveys with a CIT (herb + shrub layer); n_plots = plots with
# at least one such survey; n_datasets = forestREplot datasets they belong to.
dataset_of <- function(x) sub("^(EU_[0-9]+[a-z]?)_.*", "\\1", x)
bind_rows(lapply(names(cit), function(i) {
  d <- cit[[i]]$cit_rc
  tibble(min_species = label[[i]], n_surveys = nrow(d), n_plots = n_distinct(d$plotID),
         n_datasets = n_distinct(dataset_of(d$plotID)),
         median_n_species = median(d$n_species))
}))

####################################################################################
######################   2. Survey pairs and CIT change   ##########################
####################################################################################
# One row per plot. dCIT_*_dec = change of the CIT between the two surveys of
# the pair, in °C per decade (script 07, cit_change_rc).
chg_main <- cit$main$cit_change_rc
chg_alt <- cit$alt$cit_change_rc

# What happens to the plots of the main analysis under ms_alt:
#   same pair    = same baseline and resurvey, so the same CIT change
#   other pair   = still a CIT change, but from another pair of surveys
#   dropped      = no pair with >= ms_alt species in both surveys
fate <- chg_main %>%
  dplyr::select(plotID, sample_b, sample_e, n_years, n_species_b, n_species_e) %>%
  left_join(chg_alt %>% dplyr::select(plotID, sample_b_alt = sample_b, sample_e_alt = sample_e,
                                      n_years_alt = n_years), by = "plotID") %>%
  mutate(fate = case_when(is.na(sample_b_alt) ~ "dropped",
                          sample_b == sample_b_alt & sample_e == sample_e_alt ~ "same pair",
                          TRUE ~ "other pair"),
         dataset = dataset_of(plotID))
stopifnot(all(chg_alt$plotID %in% chg_main$plotID)) # a stricter minimum adds no plot
fate %>% count(fate) %>% mutate(share = n / sum(n))

# Dropped plots per dataset (n_plots = plots of the dataset in the main
# analysis, share_dropped = fraction of them lost): is the loss concentrated
# in a few species-poor datasets?
fate %>%
  group_by(dataset) %>%
  summarise(n_plots = n(), n_dropped = sum(fate == "dropped"),
            share_dropped = n_dropped / n_plots, .groups = "drop") %>%
  filter(n_dropped > 0) %>%
  arrange(desc(share_dropped)) %>%
  print(n = Inf)
cat("Datasets with a CIT change:", n_distinct(fate$dataset), "(main),",
    n_distinct(fate$dataset[fate$fate != "dropped"]), "(min", ms_alt, ")\n")

# Interval length (years between the two surveys) of the plots with another pair
fate %>%
  filter(fate == "other pair") %>%
  summarise(n_plots = n(), median_years_main = median(n_years),
            median_years_alt = median(n_years_alt))

# CIT change over plots, °C per decade, plain mean / SD / median over plots and
# share of plots with a positive change:
#   min3             all plots of the main analysis
#   min3, kept plots main values, only the plots that still have a pair at ms_alt
#                    (separates "other plots" from "other pairs")
#   min5             values of the ms_alt run
dcit_long <- function(d, set) {
  d %>%
    dplyr::select(plotID, BIO5 = dCIT_BIO5_dec, BIO6 = dCIT_BIO6_dec) %>%
    pivot_longer(-plotID, names_to = "variable", values_to = "dCIT") %>%
    mutate(set = set)
}
bind_rows(
  dcit_long(chg_main, label[["main"]]),
  dcit_long(filter(chg_main, plotID %in% chg_alt$plotID), paste0(label[["main"]], ", kept plots")),
  dcit_long(chg_alt, label[["alt"]])
) %>%
  mutate(set = factor(set, levels = unique(set))) %>%
  group_by(variable, set) %>%
  summarise(n_plots = n(), mean = mean(dCIT), sd = sd(dCIT), median = median(dCIT),
            share_warming = mean(dCIT > 0), .groups = "drop")

# Same plots in both runs: Pearson r of the CIT change, and the largest
# absolute difference (°C per decade). Plots with the same pair must agree
# exactly (max_abs_diff = 0); differences come from the plots with another pair.
dcit_long(chg_main, "main") %>%
  inner_join(dcit_long(chg_alt, "alt"), by = c("plotID", "variable"), suffix = c("_main", "_alt")) %>%
  inner_join(dplyr::select(fate, plotID, fate), by = "plotID") %>%
  group_by(variable, fate) %>%
  summarise(n_plots = n(), r = cor(dCIT_main, dCIT_alt),
            max_abs_diff = max(abs(dCIT_main - dCIT_alt)), .groups = "drop")

# Is the CIT change of the dropped (species-poor) plots different? Main values,
# °C per decade, by what happens to the plot.
dcit_long(chg_main, "main") %>%
  inner_join(dplyr::select(fate, plotID, fate), by = "plotID") %>%
  group_by(variable, fate) %>%
  summarise(n_plots = n(), mean = mean(dCIT), sd = sd(dCIT), median = median(dCIT),
            .groups = "drop")

####################################################################################
################   3. Partition into species lost and gained (08)   ################
####################################################################################
# dcit_summary and parts_summary of script 08 (main version: tilt labels), side
# by side. Values in °C per decade; see script 08 for the columns (plain mean
# over plots, and the mixed-model estimate with its 95% interval).
part <- lapply(c(main = ms_main, alt = ms_alt), function(ms)
  load_env(paste0(cit_dir, "ExtCol_partition_SDMresponse_BIO5_BIO6", tag_of(ms), ".RData")))
if (any(vapply(part, is.null, logical(1)))) {
  message("Partition of script 08 not found for both minima: section 3 skipped")
} else {
  bind_rows(lapply(names(part), function(i)
    mutate(part[[i]]$dcit_summary, min_species = label[[i]], .after = variable))) %>%
    arrange(variable, min_species) %>%
    print(width = Inf)
  bind_rows(lapply(names(part), function(i)
    mutate(part[[i]]$parts_summary, min_species = label[[i]], .after = part))) %>%
    arrange(variable, part, min_species) %>%
    print(n = Inf, width = Inf)
  # Plots with a partition per version (main, median_labels, excl_cold_cut,
  # excl_spike): n_plots = plots in the run, n_defined = plots where the
  # partition could be computed
  bind_rows(lapply(names(part), function(i)
    part[[i]]$ext_col_rc %>%
      group_by(variable, version) %>%
      summarise(n_plots = n(), n_defined = sum(!is.na(ext_cold)), .groups = "drop") %>%
      mutate(min_species = label[[i]]))) %>%
    pivot_wider(names_from = min_species, values_from = c(n_plots, n_defined)) %>%
    print(n = Inf, width = Inf)
}

####################################################################################
##############   4. Partition on the response-curve medians (08a)   ################
####################################################################################
# Mean over plots of each component (°C per decade), main version of 08a:
# inverse-width weights, plot reference.
part_med <- lapply(c(main = ms_main, alt = ms_alt), function(ms)
  load_env(paste0(cit_dir, "ExtCol_partition_MedianCIT_SDMresponse_BIO5_BIO6", tag_of(ms), ".RData")))
if (any(vapply(part_med, is.null, logical(1)))) {
  message("Partition of script 08a not found for both minima: section 4 skipped")
} else {
  bind_rows(lapply(names(part_med), function(i)
    part_med[[i]]$ext_col %>%
      filter(weighting == "w", ref == "plot") %>%
      group_by(variable) %>%
      summarise(n_plots = n(),
                across(c(dCIT, ext, col, ext_cold, ext_warm, col_cold, col_warm), mean),
                .groups = "drop") %>%
      mutate(min_species = label[[i]], .after = variable))) %>%
    arrange(variable, min_species) %>%
    print(width = Inf)
}
