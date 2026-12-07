library(dplyr)

####################################################################################
#   SENSITIVITY CHECK: species thermal response curves taken directly from the
#   occurrence and background data, without the SDM ("direct data curves").
#
#   Main analysis (script 07): curve = SDM prediction (raw maxnet output) at the
#   background points, averaged along temperature (kernel SD 0.5 °C).
#   Here: curve = kernel density of the occurrence temperatures divided by the
#   kernel density of the background temperatures (kernel SD 1 °C), i.e. how much
#   more often the species occurs at a temperature than the background does.
#   Same occurrences, same background points and same supported range rule
#   (min_eff_n = 30 background points) as the SDM curve; only the SDM is left out.
#   Why: for some species the SDM curve departs from the data where background
#   points are few (cold-end spikes, heavy tails; script 07g). If the CIT results
#   are the same with the direct curves, they do not depend on the SDM's shape.
#
#   Input: the curves saved by script 07g (Diagnostics_Curves_AllSpecies.rds),
#   so no model files are needed. Output: a niche table and a curve file in the
#   format of script 07 section 1, with their own tag. To run the check:
#     1. run this script;
#     2. in script 07 set method_tag <- "_Direct_Product" and
#        run_method_comparison <- FALSE, and run section 2 only;
#     3. in scripts 08 and 08a set method_tag <- "_Direct_Product" and run them;
#     4. set the tags back to "_RawBG_Product".
####################################################################################

# ---- Paths (adjust) ----
diag_file  <- "I:/DATA/output/CIT/Diagnostics_Curves_AllSpecies.rds" # script 07g
out_dir    <- "G:/SDMs/SDMs_current/ThermalNiche_RawResponseCurve/"  # as script 07
main_tag   <- "_RawBG_Product"  # outputs of 07 (for n_occs, n_bg per species)
method_tag <- "_Direct_Product" # outputs of this script
direct_curve <- "direct occ/bg, bw 1.0" # curve name in the 07g file
edge_tol   <- 1 # as in 07

# Niche statistics from a curve treated as a density over the grid (as in 07)
curve_stats <- function(x, suit) {
  keep <- !is.na(suit)
  x <- x[keep]
  suit <- suit[keep]
  w <- suit / sum(suit)
  cdf <- cumsum(w)
  q <- function(p) x[which(cdf >= p)[1]]
  data.frame(
    Q05 = q(0.05), median = q(0.5), mean = sum(x * w),
    optimum = x[which.max(suit)], Q95 = q(0.95), width = q(0.95) - q(0.05),
    edge_opt = min(abs(x[which.max(suit)] - range(x))) <= edge_tol
  )
}

d <- readRDS(diag_file) %>%
  filter(curve == direct_curve) %>%
  arrange(species, variable, x)
if (!nrow(d)) stop("No direct curves in ", diag_file)

# Curve file in the format of script 07: rate (max = 1), log_rate, supported.
# A rate of exactly 0 (no occurrence within reach of the kernel) gets the
# smallest positive number, so its log is finite; the 0.01 floor of the CIT
# (script 07, section 2) replaces it anyway.
curves_direct <- d %>%
  transmute(species, variable, x,
            rate = ifelse(is.na(rate), NA_real_, pmax(rate, .Machine$double.xmin)),
            log_rate = log(rate), supported = !is.na(rate))

# No NA stretch inside the supported range (script 07 section 2 stops on those)
gaps <- curves_direct %>%
  group_by(species, variable) %>%
  summarise(gap = { s <- which(supported); any(!supported[min(s):max(s)]) }, .groups = "drop") %>%
  filter(gap)
if (nrow(gaps)) stop("Gap inside the supported range: ", paste(gaps$species, collapse = ", "))

main_niches <- read.csv(file.path(out_dir, paste0(
  "Species_ThermalNiche_ResponseCurve_BIO5_BIO6", main_tag, ".csv")))
niches_direct <- curves_direct %>%
  group_by(species, variable) %>%
  group_modify(~ curve_stats(.x$x, .x$rate)) %>%
  ungroup() %>%
  left_join(dplyr::select(main_niches, species, variable, n_occs, n_bg),
            by = c("species", "variable")) %>%
  mutate(n_feat_var = NA_integer_, bw_silverman = NA_real_, tune_args = "direct data curve") %>%
  as.data.frame()
stopifnot(n_distinct(niches_direct$species) == n_distinct(main_niches$species))

write.csv(niches_direct, file.path(out_dir, paste0(
  "Species_ThermalNiche_ResponseCurve_BIO5_BIO6", method_tag, ".csv")), row.names = FALSE)
saveRDS(as.data.frame(curves_direct), file.path(out_dir, paste0(
  "Species_ResponseCurves_BIO5_BIO6", method_tag, ".rds")))

# Direct vs SDM curve per species: difference of the niche median (°C, direct -
# SDM) and number of species with the optimum at an end of the supported range
niches_direct %>%
  inner_join(main_niches, by = c("species", "variable"), suffix = c("_direct", "_sdm")) %>%
  group_by(variable) %>%
  summarise(n_species = n(), r_median = cor(median_direct, median_sdm),
            mean_diff_median = mean(median_direct - median_sdm),
            mean_width_direct = mean(width_direct), mean_width_sdm = mean(width_sdm),
            n_edge_opt_direct = sum(edge_opt_direct), n_edge_opt_sdm = sum(edge_opt_sdm))
