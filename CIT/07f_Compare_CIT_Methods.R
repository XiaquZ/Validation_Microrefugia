library(dplyr)
library(tidyr)

# Four estimators of the community curve, using IDENTICAL log curves, grids and
# species per comparison (the curves of script 07, section 2, before the floor):
#   product_floor     MAIN of script 07: product of the species curves, each
#                     curve floored at 0.01 (rates have max = 1)
#   product_no_floor  same, without the floor
#   k5_floor          product tempered by k / n with k = 5 (the main analysis
#                     until 2026-11-16, then with k chosen by interval coverage)
#   geomean_floor     geometric mean of the curves (k = 1)
# Run after script 07. This script reads its saved results; no SDMs are refitted.
# min_species: taken from script 07 when this script is sourced from it (or
# when it is still in the session); 3 (main) otherwise. As in script 07, a
# minimum other than 3 adds "_minSp<n>" to the input and output names.
min_species <- if (exists("min_species")) min_species else 3
out_tag <- paste0("_RawBG_Product", if (min_species != 3) paste0("_minSp", min_species))
input_file <- paste0("I:/DATA/output/CIT/CIT_SDMresponse_BIO5_BIO6", out_tag, ".RData")
output_prefix <- paste0("I:/DATA/output/CIT/CIT_MethodComparison", out_tag)
interval_mass <- 0.9 # descriptive distribution interval, not calibrated uncertainty
edge_zone <- 1
save_community_curves <- FALSE # TRUE can produce a large file
k_sens <- c(BIO5 = 5, BIO6 = 5) # tempering of the k5_floor sensitivity check

read_comparison_inputs <- function(input_file) {
  e <- new.env(parent = emptyenv())
  if (!file.exists(input_file))
    stop("Missing input: run script 07 (section 2) first")
  load(input_file, envir = e)
  required <- c("log_curves_nofloor", "t_grid", "support_curves", "plot_species", "not_monitored",
                "survey_pairs")
  if (!all(vapply(required, exists, logical(1), envir = e, inherits = FALSE)))
    stop("Input is not the output of the current script 07")
  list(current = e, intervals = e$survey_pairs)
}

method_settings <- function(v, k_sens) {
  data.frame(method = c("product_floor", "product_no_floor", "k5_floor", "geomean_floor"),
             k = c(Inf, Inf, k_sens[[v]], 1), floor = c(0.01, 0, 0.01, 0.01))
}

# Flooring is applied AFTER interpolation, as in script 07.
# Work in log space so no-floor curves retain arbitrarily small finite rates.
evaluate_methods <- function(keys, v, L, grid, support, k_sens,
                             interval_mass = 0.9, edge_zone = 1,
                             keep_curves = FALSE) {
  keys <- unique(keys)
  i <- match(keys, rownames(L))
  if (!length(i) || anyNA(i)) stop("Empty species list or missing curve: ", v)
  if (ncol(L) != length(grid) || any(!is.finite(grid)) || is.unsorted(grid, strictly = TRUE))
    stop("Invalid shared temperature grid")
  if (!identical(dimnames(L), dimnames(support))) stop("Support/curve ordering differs")
  A <- L[i, , drop = FALSE]
  if (any(!is.finite(A))) stop("Non-finite log curve: ", v)
  supported_fraction <- colMeans(support[i, , drop = FALSE])
  cfg <- method_settings(v, k_sens)
  curves <- vector("list", nrow(cfg))
  stats <- lapply(seq_len(nrow(cfg)), function(j) {
    B <- if (cfg$floor[j] > 0) pmax(A, log(cfg$floor[j])) else A
    S <- colSums(B)
    score <- (S - max(S)) * min(cfg$k[j], length(i)) / length(i)
    p <- exp(score); p <- p / sum(p)
    cdf <- cumsum(p)
    mu <- sum(p * grid)
    if (keep_curves) curves[[j]] <<- data.frame(
      method = cfg$method[j], x = grid, probability = p,
      supported_fraction = supported_fraction)
    data.frame(method = cfg$method[j], k = cfg$k[j], floor = cfg$floor[j],
               n_species = length(i), CIT = mu,
               sd = sqrt(sum(p * (grid - mu)^2)),
               lo = grid[which(cdf >= (1 - interval_mass) / 2)[1]],
               hi = grid[which(cdf >= 1 - (1 - interval_mass) / 2)[1]],
               mode = grid[which.max(S)],
               unsupported_fraction = sum(p * (1 - supported_fraction)),
               cold_edge_mass = sum(p[grid <= min(grid) + edge_zone]),
               warm_edge_mass = sum(p[grid >= max(grid) - edge_zone]))
  })
  list(summary = bind_rows(stats), curves = bind_rows(curves))
}

compare_surveys <- function(d, L, grid, support, k_sens, layer,
                            min_species = 3, keep_curves = FALSE) {
  idx <- split(d$species_key, d$sample)
  summaries <- list(); curves <- list(); n <- 0L
  for (sample_id in names(idx)) {
    keys <- unique(idx[[sample_id]])
    if (length(keys) < min_species) next
    for (v in names(L)) {
      a <- evaluate_methods(keys, v, L[[v]], grid[[v]], support[[v]], k_sens,
                            interval_mass, edge_zone, keep_curves)
      n <- n + 1L
      summaries[[n]] <- mutate(a$summary, sample = sample_id, variable = v, layer = layer)
      if (keep_curves) curves[[n]] <- mutate(a$curves, sample = sample_id, variable = v, layer = layer)
    }
  }
  list(summary = bind_rows(summaries), curves = bind_rows(curves))
}

# The survey pair per plot of script 07 (survey_pairs); remove species unmonitored in
# the opposite survey BEFORE estimating either endpoint, identically for methods.
compare_intervals <- function(intervals, pres, not_monitored, L, grid, support,
                              k_sens, min_species = 3) {
  if (anyDuplicated(intervals$plotID)) stop("Expected one chosen interval per plot")
  presence <- split(pres$species_key, pres$sample)
  missing <- split(not_monitored$species_key, not_monitored$sample)
  out <- list(); exclusions <- list(); n <- 0L
  for (j in seq_len(nrow(intervals))) {
    z <- intervals[j, ]
    if (!is.finite(z$n_years) || z$n_years <= 0) stop("Invalid survey interval")
    b <- setdiff(unique(presence[[z$sample_b]]), missing[[z$sample_e]])
    e <- setdiff(unique(presence[[z$sample_e]]), missing[[z$sample_b]])
    if (min(length(b), length(e)) < min_species) {
      exclusions[[length(exclusions) + 1L]] <- data.frame(
        plotID = z$plotID, n_baseline = length(b), n_resurvey = length(e),
        reason = "fewer than min_species after paired monitoring filter")
      next
    }
    for (v in names(L)) {
      B <- evaluate_methods(b, v, L[[v]], grid[[v]], support[[v]], k_sens,
                            interval_mass, edge_zone)$summary
      E <- evaluate_methods(e, v, L[[v]], grid[[v]], support[[v]], k_sens,
                            interval_mass, edge_zone)$summary
      n <- n + 1L
      out[[n]] <- inner_join(B, E, by = "method", suffix = c("_baseline", "_resurvey")) %>%
        mutate(plotID = z$plotID, sample_b = z$sample_b, sample_e = z$sample_e,
               n_years = z$n_years, variable = v,
               dCIT = CIT_resurvey - CIT_baseline,
               dCIT_decade = dCIT / (n_years / 10))
    }
  }
  list(summary = bind_rows(out), excluded = bind_rows(exclusions))
}

paired_contrasts <- function(d, id, value) {
  wide <- d %>% select(all_of(id), method, value = all_of(value)) %>%
    pivot_wider(names_from = method, values_from = value)
  if (!all(c("product_floor", "product_no_floor", "k5_floor", "geomean_floor") %in% names(wide)))
    stop("No complete four-method results to compare")
  bind_rows(
    mutate(wide, contrast = "remove_floor", reference = product_floor, alternative = product_no_floor),
    mutate(wide, contrast = "temper_k5", reference = product_floor, alternative = k5_floor),
    mutate(wide, contrast = "geometric_mean", reference = product_floor, alternative = geomean_floor)
  ) %>% mutate(difference = alternative - reference)
}

summarise_contrasts <- function(d, groups) {
  d %>% group_by(across(all_of(c(groups, "contrast")))) %>% summarise(
    n = n(), mean_difference = mean(difference),
    median_difference = median(difference),
    q95_absolute_difference = unname(quantile(abs(difference), 0.95)),
    max_absolute_difference = max(abs(difference)),
    correlation = if (n() > 1 && sd(reference) > 0 && sd(alternative) > 0)
      cor(reference, alternative) else NA_real_,
    sign_reversal_fraction = mean(reference * alternative < 0), .groups = "drop")
}

inputs <- read_comparison_inputs(input_file)
e <- inputs$current
survey_all <- compare_surveys(e$plot_species, e$log_curves_nofloor, e$t_grid, e$support_curves,
                              k_sens, "herb_shrub", min_species, save_community_curves)
survey_herb <- compare_surveys(filter(e$plot_species, herb), e$log_curves_nofloor, e$t_grid,
                               e$support_curves, k_sens, "herb_only", min_species,
                               save_community_curves)
survey_comparison <- bind_rows(survey_all$summary, survey_herb$summary)
paired <- compare_intervals(inputs$intervals, e$plot_species, e$not_monitored,
                            e$log_curves_nofloor, e$t_grid, e$support_curves, k_sens, min_species)
interval_comparison <- paired$summary
survey_contrasts <- paired_contrasts(survey_comparison, c("sample", "variable", "layer"), "CIT")
delta_contrasts <- paired_contrasts(interval_comparison, c("plotID", "variable"), "dCIT_decade")
survey_summary <- summarise_contrasts(survey_contrasts, c("variable", "layer"))
delta_summary <- summarise_contrasts(delta_contrasts, "variable")
comparison_settings <- list(k_sens = k_sens, reference = "product_floor (main of script 07)",
  curve_file = input_file, intervals = "survey_pairs of script 07", interval_mass = interval_mass,
  min_species = min_species, boundary = "constant", edge_zone = edge_zone,
  methods = method_settings(names(e$t_grid)[1], k_sens)$method,
  note = "Same curves, grid and species for all methods; each contrast = alternative - product_floor")
saveRDS(list(surveys = survey_comparison, intervals = interval_comparison,
             survey_contrasts = survey_contrasts, delta_contrasts = delta_contrasts,
             survey_summary = survey_summary, delta_summary = delta_summary,
             excluded_intervals = paired$excluded, settings = comparison_settings),
        paste0(output_prefix, ".rds"))
write.csv(survey_comparison, paste0(output_prefix, "_surveys.csv"), row.names = FALSE)
write.csv(interval_comparison, paste0(output_prefix, "_intervals.csv"), row.names = FALSE)
write.csv(survey_summary, paste0(output_prefix, "_survey_summary.csv"), row.names = FALSE)
write.csv(delta_summary, paste0(output_prefix, "_delta_summary.csv"), row.names = FALSE)
write.csv(survey_contrasts, paste0(output_prefix, "_survey_contrasts.csv"), row.names = FALSE)
write.csv(delta_contrasts, paste0(output_prefix, "_delta_contrasts.csv"), row.names = FALSE)
write.csv(paired$excluded, paste0(output_prefix, "_excluded_intervals.csv"), row.names = FALSE)
if (save_community_curves) saveRDS(bind_rows(survey_all$curves, survey_herb$curves),
                                  paste0(output_prefix, "_community_curves.rds"))
print(survey_summary, n = Inf)
print(delta_summary, n = Inf)
