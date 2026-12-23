library(dplyr)
library(lme4)
# nlme is used with nlme:: (not attached, it masks functions of lme4 and dplyr)

####################################################################################
#   STEP 3, robustness checks of the models of 09_v2 (written by Xiaqu, 2026-12-18;
#   NOT part of the supervisors' script and NOT in the methods of 2026-12-07).
#   Run 09_v2_Refugia_DeltaCIT_Models.R first: this script reads its saved result
#   (Step3_Refugia_models<tag><out_tag>.RData). It needs no E-OBS files.
#   Order of the scripts: 09a_v2 -> 09b_v2 -> 09c_v2 -> 09_v2 -> this script (09d_v2).
#
#   The model is the main model of 09_v2. Since 2026-12-18 it contains the four
#   soil and light terms (change per decade in the mean EIVE 1.5 values for
#   moisture, nitrogen, reaction and light; change 7 in 09_v2):
#     dCIT ~ W * R + I(W^2) + dC + U + log(n_years) + dM + dN + dR + dL
#            + (1 | dataset)
#   The result looked at is the interaction W x R (negative = buffering).
#   Each check changes ONE thing:
#     main            : as in 09_v2 (must reproduce its estimates; tested below)
#     without_eive    : without the four EIVE terms: the original model of the
#                       methods of 2026-12-07 (all plots with the other variables)
#     eive_no_light   : without the light term (dL), because L is expected to be
#                       correlated with the change in canopy cover (section 6)
#     canopy_log_ratio: dC = log(C_e / C_b) per decade (De Frenne et al. 2013)
#                       instead of the difference in percentage points per decade
#     weight_years    : plots weighted by n_years       (see "Weights" below)
#     weight_years2   : plots weighted by n_years^2
#     weight_estimated: power of n_years estimated from the data (nlme, varPower)
#     interval_gt_min : only plots with more than min_interval years between surveys
#     without_dataset : without the dataset(s) in drop_dataset
#     no_coord_flag   : without plots with imprecise or shared coordinates (09a_v2)
#     Note: the indicator values are computed from the same species changes as
#     delta CIT, so the EIVE terms are not independent of the response.
#   Plus: every dataset left out in turn (sheet Leave_one_dataset_out), and the
#   EIVE terms of the main model with the checks for interval length (section 6,
#   sheet EIVE_model_interval).
#
#   Weights. dCIT is a change per decade: (CIT_e - CIT_b) / (n_years / 10). If the
#   error of CIT_e - CIT_b is about the same for all plots, the error of dCIT is
#   proportional to 1 / n_years and its variance to 1 / n_years^2. lmer() assumes
#   the same residual variance for all plots; with weights = w it assumes
#   residual variance = sigma^2 / w. So:
#     w = n_years^2: the error comes from the two surveys (as reasoned above);
#     w = n_years  : the error accumulates over the years (weight used for change
#                    per year in forest plots, Muller-Landau et al. 2014);
#     estimated    : residual variance = sigma^2 * n_years^(2 * delta), delta
#                    estimated; reported as weight_power = -2 * delta, so that
#                    1 = weight_years and 2 = weight_years2.
#   Only the relative size of the weights matters (they are divided by their mean).
#
#   Residual checks of the main model with the DHARMa package (section 7, added
#   2026-12-21): distribution, dispersion, outliers and relation with interval length.
#
#   Models with t-distributed errors and a residual spread that depends on the
#   interval length (package glmmTMB; section 8, added 2026-12-21).
#
#   Warming W over a window of at least 20 or 30 years ending in the resurvey
#   year, instead of only the years between the surveys (section 9, added
#   2026-12-22): W over a short interval is mostly year-to-year weather.
#
#   Output: one Excel file in fig_dir, with a sheet of definitions, and six
#   figures Refugia_DHARMa<tag><out_tag>_<variable>_<model>.png (sections 7 and 8).
#   Packages needed besides dplyr and lme4: nlme, writexl, tidyr, DHARMa, glmmTMB.
####################################################################################

cit_dir    <- "I:/DATA/output/CIT/"
fig_dir    <- "I:/Figures_WP3"
method_tag <- "_RawBG_Product_v2"
out_tag    <- "_EIVE15" # the out_tag of the 09_v2 run to check (main model: "_EIVE15")
save_output <- TRUE

# ---- Settings (same as in 09_v2) ----
main_index  <- "MF_average_plot"
index_types <- c(MF_average_plot = "climate", MI_offset_max = "climate", MI_offset_min = "climate",
                 MI_fvomc = "climate", MI_bvomc = "climate", MI_warming = "climate",
                 MF_sp_average_plot = "species", MI_sp_pool = "species", MI_sp_sor = "species",
                 MI_sp_turn = "species", MI_sp_nes = "species")
responses <- c("dCIT", "ext_cold", "ext_warm", "col_cold", "col_warm")

# ---- Settings of the checks ----
min_interval <- 20         # years; interval_gt_min keeps plots with n_years > this
drop_dataset <- "EU_039"   # 161 plots, all 18 years apart, BIO6 cooled (-0.8 degrees C per decade)

load(file.path(cit_dir, paste0("Step3_Refugia_models", method_tag, out_tag, ".RData")))
# eive_terms and min_eive_species come from 09_v2 (change 7); model_data holds
# the change per decade in the EIVE values (dM, dN, dR, dL)
stopifnot(canopy_measure == "difference", # the main run of 09_v2
          identical(eive_terms, c("dM", "dN", "dR", "dL")), all(eive_terms %in% names(model_data)))

# Both canopy measures per plot pair (canopy holds both, model_data only the one used)
model_data <- model_data %>%
  left_join(dplyr::select(canopy, plotID, sample_b, sample_e, dC_diff_dec, dC_log_dec),
            by = c("plotID", "sample_b", "sample_e"))
stopifnot(isTRUE(all.equal(model_data$dC_dec, model_data$dC_diff_dec)))

####################################################################################
################################   1. Functions   ##################################
####################################################################################
# As prep() of 09_v2, with the choice of the canopy measure and of the EIVE
# terms (default: those of the main model; character(0) = none). NULL if the
# index has an interquartile range of 0 in these plots (it cannot be scaled then).
prep <- function(d, index, canopy = "difference", eive = eive_terms) {
  d$dC_use <- if (canopy == "log_ratio") d$dC_log_dec else d$dC_diff_dec
  dC_unit <- if (canopy == "log_ratio") 0.1 else 10
  d <- d %>% filter(!is.na(dC_use), !is.na(W), !is.na(.data[[index]]))
  # EIVE terms: complete plots only; centred and divided by their SD (suffix _s)
  if (length(eive)) d <- d %>% filter(if_all(all_of(eive), ~ !is.na(.x))) %>%
      mutate(across(all_of(eive), ~ (.x - mean(.x)) / sd(.x), .names = "{.col}_s"))
  iqr <- IQR(d[[index]])
  if (nrow(d) == 0 || iqr == 0) return(NULL)
  d %>% mutate(Wc = W - mean(W), W2 = Wc^2,
               Rc = (.data[[index]] - mean(.data[[index]])) / iqr,
               dCc = (dC_use - mean(dC_use)) / dC_unit,
               Uc = U - mean(U),
               lny = log(n_years) - mean(log(n_years)))
}

# One model; returns the W x R row. weight: 0 (none), 1, 2 (power of n_years) or
# "estimated". Wald 95% interval and P value, as in 09_v2.
fit_wr <- function(d, resp, weight = 0, REML = TRUE, eive = eive_terms, full = FALSE) {
  rhs <- paste(c("Wc * Rc + W2 + dCc + Uc + lny", if (length(eive)) paste0(eive, "_s")), collapse = " + ")
  empty <- data.frame(n_plots = NA_integer_, n_datasets = NA_integer_, estimate = NA_real_,
                      se = NA_real_, lo = NA_real_, hi = NA_real_, p = NA_real_,
                      weight_power = NA_real_, AIC = NA_real_)
  if (is.null(d)) return(empty)
  d <- d[!is.na(d[[resp]]), ]
  d$y <- d[[resp]]
  if (identical(weight, "estimated")) {
    m <- tryCatch(nlme::lme(as.formula(paste("y ~", rhs)), random = ~ 1 | dataset, data = d,
                            weights = nlme::varPower(form = ~ n_years),
                            method = if (REML) "REML" else "ML"), error = function(e) NULL)
    if (is.null(m)) return(empty)
    s <- summary(m)$tTable["Wc:Rc", ]
    est <- s[["Value"]]; se <- s[["Std.Error"]]
    power <- -2 * as.numeric(coef(m$modelStruct$varStruct, unconstrained = FALSE))
  } else {
    d$wt <- (d$n_years / mean(d$n_years))^weight
    m <- lmer(as.formula(paste("y ~", rhs, "+ (1 | dataset)")), data = d, weights = wt, REML = REML)
    if (full) return(m) # the fitted model (section 6)
    s <- summary(m)$coefficients["Wc:Rc", ]
    est <- s[["Estimate"]]; se <- s[["Std. Error"]]
    power <- weight
  }
  z <- qnorm(0.975)
  data.frame(n_plots = nrow(d), n_datasets = n_distinct(d$dataset), estimate = est, se = se,
             lo = est - z * se, hi = est + z * se, p = 2 * pnorm(-abs(est / se)),
             weight_power = power, AIC = if (REML) NA_real_ else AIC(m))
}

# The checks: which plots, which canopy measure, which weight, which EIVE terms
# (eive not given = the terms of the main model)
checks <- list(
  main             = list(keep = function(d) d, canopy = "difference", weight = 0),
  without_eive     = list(keep = function(d) d, canopy = "difference", weight = 0, eive = character(0)),
  eive_no_light    = list(keep = function(d) d, canopy = "difference", weight = 0,
                          eive = setdiff(eive_terms, "dL")),
  canopy_log_ratio = list(keep = function(d) d, canopy = "log_ratio",  weight = 0),
  weight_years     = list(keep = function(d) d, canopy = "difference", weight = 1),
  weight_years2    = list(keep = function(d) d, canopy = "difference", weight = 2),
  weight_estimated = list(keep = function(d) d, canopy = "difference", weight = "estimated"),
  interval_gt_min  = list(keep = function(d) filter(d, n_years > min_interval),
                          canopy = "difference", weight = 0),
  without_dataset  = list(keep = function(d) filter(d, !dataset %in% drop_dataset),
                          canopy = "difference", weight = 0),
  no_coord_flag    = list(keep = function(d) filter(d, !coord_flag),
                          canopy = "difference", weight = 0))

run_checks <- function(d0, index, resp, REML) {
  bind_rows(lapply(names(checks), function(k) {
    ck <- checks[[k]]
    ev <- if (is.null(ck$eive)) eive_terms else ck$eive
    data.frame(check = k, fit_wr(prep(ck$keep(d0), index, ck$canopy, ev), resp, ck$weight, REML, ev))
  }))
}

####################################################################################
##############   2. Question A: main index, delta CIT and its parts   ##############
####################################################################################
# REML fits on the plots of question A (set min3), as in 09_v2
t0 <- Sys.time()
checks_A <- bind_rows(lapply(c("BIO5", "BIO6"), function(v) {
  d0 <- filter(model_data, set == "min3", variable == v)
  bind_rows(lapply(responses, function(resp)
    data.frame(variable = v, index = main_index, response = resp,
               run_checks(d0, main_index, resp, REML = TRUE))))
}))
checks_A$AIC <- NULL
# The check "main" must give the estimates of 09_v2
ref_A <- res_A %>% filter(set == "min3", term == "Wc:Rc") %>%
  dplyr::select(variable, response, estimate_09 = estimate)
cmp <- checks_A %>% filter(check == "main") %>% inner_join(ref_A, by = c("variable", "response"))
stopifnot(nrow(cmp) == 10, isTRUE(all.equal(cmp$estimate, cmp$estimate_09, tolerance = 1e-6)))
checks_A %>% filter(response == "dCIT") %>% as_tibble() %>% print(n = Inf, width = Inf)

####################################################################################
#################   3. Question B: all indices, delta CIT   ########################
####################################################################################
# ML fits on the plots with all indices (set min3), as in 09_v2. AIC compares
# the indices WITHIN a check (and the weights within an index), not checks that
# use different plots.
data_B <- function(v) filter(model_data, set == "min3", variable == v) %>%
  filter(if_all(all_of(names(index_types)), ~ !is.na(.x)))
checks_B <- bind_rows(lapply(c("BIO5", "BIO6"), function(v) {
  d0 <- data_B(v)
  bind_rows(lapply(names(index_types), function(ix)
    data.frame(variable = v, index = ix, type = index_types[[ix]], response = "dCIT",
               run_checks(d0, ix, "dCIT", REML = FALSE))))
}))
ref_B <- res_B %>% filter(term == "Wc:Rc") %>% dplyr::select(variable, index, estimate_09 = estimate)
cmp <- checks_B %>% filter(check == "main") %>% inner_join(ref_B, by = c("variable", "index"))
stopifnot(nrow(cmp) == 2 * length(index_types),
          isTRUE(all.equal(cmp$estimate, cmp$estimate_09, tolerance = 1e-6)))
# Overview: W x R per index (rows) and check (columns); * = P < 0.05
overview_B <- checks_B %>%
  mutate(value = ifelse(is.na(estimate), "not estimable",
                        paste0(sprintf("%.3f", estimate), ifelse(p < 0.05, "*", "")))) %>%
  dplyr::select(variable, index, type, check, value) %>%
  tidyr::pivot_wider(names_from = check, values_from = value)
overview_B %>% print(n = Inf, width = Inf)

####################################################################################
###################   4. Every dataset left out in turn   ##########################
####################################################################################
# Plots of question B, ML, delta CIT. One row per index: the W x R estimate with
# all datasets, and its range when one dataset is left out.
leave_one_out <- bind_rows(lapply(c("BIO5", "BIO6"), function(v) {
  d0 <- data_B(v)
  bind_rows(lapply(names(index_types), function(ix) {
    all_ds <- fit_wr(prep(d0, ix), "dCIT", 0, REML = FALSE)
    loo <- bind_rows(lapply(unique(prep(d0, ix)$dataset), function(k)
      data.frame(left_out = k, fit_wr(prep(filter(d0, dataset != k), ix), "dCIT", 0, REML = FALSE))))
    ok <- loo[!is.na(loo$estimate), ]
    data.frame(variable = v, index = ix, type = index_types[[ix]],
               estimate_all = all_ds$estimate, p_all = all_ds$p,
               estimate_min = min(ok$estimate), left_out_min = ok$left_out[which.min(ok$estimate)],
               estimate_max = max(ok$estimate), left_out_max = ok$left_out[which.max(ok$estimate)],
               n_fits = nrow(ok), n_not_estimable = nrow(loo) - nrow(ok),
               n_negative = sum(ok$estimate < 0),
               n_negative_sig = sum(ok$estimate < 0 & ok$p < 0.05),
               n_positive_sig = sum(ok$estimate > 0 & ok$p < 0.05))
  }))
}))
leave_one_out %>% as_tibble() %>% print(n = Inf, width = Inf)

####################################################################################
############   5. Why weights: residual spread and interval length   ###############
####################################################################################
# Main model of question A (main index, delta CIT, REML). Spread (SD) of the
# residuals in four groups of plots with about equal numbers, from the shortest
# to the longest intervals. Equal SDs = the assumption of lmer() holds.
residual_sd <- bind_rows(lapply(c("BIO5", "BIO6"), function(v) {
  d <- prep(filter(model_data, set == "min3", variable == v), main_index)
  d <- d[!is.na(d$dCIT), ]
  m <- fit_wr(d, "dCIT", full = TRUE) # the main model
  d$res <- residuals(m)
  d %>% mutate(quarter = ntile(n_years, 4)) %>% group_by(variable = v, quarter) %>%
    summarise(n_plots = n(), years_min = min(n_years), years_max = max(n_years),
              residual_sd = sd(res), .groups = "drop")
}))
print(as.data.frame(residual_sd))
# Fit of the weights (ML, same plots within a variable): lower AIC = better
weights_fit <- checks_B %>%
  filter(index == main_index, check %in% c("main", "weight_years", "weight_years2", "weight_estimated")) %>%
  group_by(variable) %>% mutate(dAIC_vs_no_weight = AIC - AIC[check == "main"]) %>% ungroup() %>%
  dplyr::select(variable, index, check, weight_power, AIC, dAIC_vs_no_weight, estimate, se, p)
print(as.data.frame(weights_fit))
print(Sys.time() - t0)

####################################################################################
#############   6. EIVE terms: effects and relation with canopy change   ###########
####################################################################################
# Main model (main index, delta CIT, plots of question A, REML): all its terms
# (the EIVE terms per SD of the term), with their VIF; and the correlations of
# the EIVE terms with the other predictors.
eive_fit <- lapply(c(BIO5 = "BIO5", BIO6 = "BIO6"), function(v) {
  d <- prep(filter(model_data, set == "min3", variable == v), main_index, eive = eive_terms)
  d <- d[!is.na(d$dCIT), ]
  m <- fit_wr(d, "dCIT", eive = eive_terms, full = TRUE)
  s <- summary(m)$coefficients
  X <- model.matrix(m)[, -1, drop = FALSE]
  vif <- setNames(diag(solve(cor(X))), colnames(X))
  cm <- cor(d[, c(eive_terms, "dC_use", "W", main_index, "dCIT")])
  list(terms = data.frame(variable = v, n_plots = nrow(d), term = rownames(s), estimate = s[, 1], se = s[, 2],
                          p = 2 * pnorm(-abs(s[, 1] / s[, 2])), VIF = vif[rownames(s)],
                          sd_of_term = sapply(rownames(s), function(k)
                            if (sub("_s$", "", k) %in% eive_terms) sd(d[[sub("_s$", "", k)]]) else NA),
                          row.names = NULL),
       cors = data.frame(variable = v, term = rownames(cm), round(cm, 3), row.names = NULL))
})
eive_model <- bind_rows(lapply(eive_fit, `[[`, "terms"))
eive_cors  <- bind_rows(lapply(eive_fit, `[[`, "cors")) %>% rename(canopy_change = dC_use)
eive_cors$term[eive_cors$term == "dC_use"] <- "canopy_change"
print(eive_model, digits = 3)
print(eive_cors)

# The EIVE terms of the main model with the checks for interval length. delta CIT and the EIVE terms are both divided by n_years and
# come from the same species lists, so plots with short intervals can inflate
# their relation. Rows: the four EIVE terms and W x R, per variant.
#   estimate          : per SD of the term in the plots of that variant
#   estimate_per_unit : per 1 unit (0-10 scale) per decade = estimate / sd_of_term;
#                       use this one to compare variants with different plots
eive_variants <- list(
  no_weight        = list(keep = function(d) d, weight = 0),
  weight_years     = list(keep = function(d) d, weight = 1),
  weight_years2    = list(keep = function(d) d, weight = 2),
  weight_estimated = list(keep = function(d) d, weight = "estimated"),
  interval_gt_min  = list(keep = function(d) filter(d, n_years > min_interval), weight = 0))
eive_interval <- bind_rows(lapply(c("BIO5", "BIO6"), function(v) {
  bind_rows(lapply(names(eive_variants), function(k) {
    vr <- eive_variants[[k]]
    d <- prep(vr$keep(filter(model_data, set == "min3", variable == v)), main_index, eive = eive_terms)
    d <- d[!is.na(d$dCIT), ]
    d$y <- d$dCIT
    rhs <- paste(c("Wc * Rc + W2 + dCc + Uc + lny", paste0(eive_terms, "_s")), collapse = " + ")
    if (identical(vr$weight, "estimated")) {
      m <- nlme::lme(as.formula(paste("y ~", rhs)), random = ~ 1 | dataset, data = d,
                     weights = nlme::varPower(form = ~ n_years), method = "REML")
      s <- summary(m)$tTable[, c("Value", "Std.Error")]
      power <- -2 * as.numeric(coef(m$modelStruct$varStruct, unconstrained = FALSE))
    } else {
      s <- summary(fit_wr(d, "dCIT", vr$weight, eive = eive_terms, full = TRUE))$coefficients[, 1:2]
      power <- vr$weight
    }
    rows <- c(paste0(eive_terms, "_s"), "Wc:Rc")
    sds <- c(sapply(eive_terms, function(e) sd(d[[e]])), NA)
    data.frame(variable = v, variant = k, weight_power = power, n_plots = nrow(d), term = rows,
               estimate = s[rows, 1], se = s[rows, 2], p = 2 * pnorm(-abs(s[rows, 1] / s[rows, 2])),
               sd_of_term = sds, estimate_per_unit = s[rows, 1] / sds, row.names = NULL)
  }))
}))
# The variant no_weight must give the model of sheet EIVE_model
cmp <- eive_interval %>% filter(variant == "no_weight") %>%
  inner_join(dplyr::select(eive_model, variable, term, estimate_main = estimate), by = c("variable", "term"))
stopifnot(nrow(cmp) == 10, isTRUE(all.equal(cmp$estimate, cmp$estimate_main, tolerance = 1e-6)))
print(eive_interval, digits = 3)

####################################################################################
############   7. Residuals of the main model (DHARMa)   ###########################
####################################################################################
# lmer() assumes normal residuals with the same spread for all plots. DHARMa
# simulates new responses from the fitted model (dharma_n times) and scales each
# observed value to its place among the simulated ones: with a correct model the
# scaled residuals are uniform between 0 and 1. Models: main index, delta CIT,
# plots of question A, REML; without weights (main) and weighted by n_years^2.
# Tests (P < 0.05 = the data deviate from the model):
#   uniformity: Kolmogorov-Smirnov test of the scaled residuals (shape of the
#               distribution, e.g. heavy tails or skew);
#   dispersion: spread of the residuals, observed / simulated (1 = as expected);
#   outliers  : observed values outside all simulated values;
#   quantiles : scaled residuals against the number of years between surveys
#               (quantile regressions; tests a trend in location or spread).
# With > 2000 plots these tests detect very small deviations: look at the
# figures for their size. One figure per model: QQ plot, residuals against the
# predicted values and against the number of years.
# The responses are simulated here and passed to DHARMa (createDHARMa), because
# simulateResiduals() ignores the weights of a weighted lmer() model. As the
# default of DHARMa, the random intercepts are simulated anew: response =
# fixed part + dataset effect ~ N(0, SD between datasets) + error ~
# N(0, sigma / sqrt(weight)). Without weights this is what simulateResiduals() does.
dharma_n <- 1000
simulate_dharma <- function(m, n_sim) {
  fixed <- as.vector(lme4::getME(m, "X") %*% lme4::fixef(m))
  g <- as.integer(lme4::getME(m, "flist")[[1]])
  sd_dataset <- attr(lme4::VarCorr(m)[[1]], "stddev")[[1]]
  sd_error <- sigma(m) / sqrt(weights(m))
  sims <- replicate(n_sim, fixed + rnorm(max(g), 0, sd_dataset)[g] + rnorm(length(fixed), 0, sd_error))
  DHARMa::createDHARMa(simulatedResponse = sims, observedResponse = lme4::getME(m, "y"),
                       fittedPredictedResponse = fixed, integerResponse = FALSE)
}
set.seed(20261221)
dharma_tests <- bind_rows(lapply(c("BIO5", "BIO6"), function(v) {
  d <- prep(filter(model_data, set == "min3", variable == v), main_index)
  d <- d[!is.na(d$dCIT), ]
  bind_rows(lapply(c(main = 0, weight_years2 = 2), function(w) {
    m <- fit_wr(d, "dCIT", weight = w, full = TRUE)
    sim <- simulate_dharma(m, dharma_n)
    uni <- DHARMa::testUniformity(sim, plot = FALSE)
    dis <- DHARMa::testDispersion(sim, plot = FALSE)
    out <- DHARMa::testOutliers(sim, plot = FALSE)
    qua <- tryCatch(DHARMa::testQuantiles(sim, predictor = d$n_years, plot = FALSE), error = function(e) NULL)
    if (save_output) {
      png(file.path(fig_dir, paste0("Refugia_DHARMa", method_tag, out_tag, "_", v, "_",
                                    if (w == 0) "main" else "weight_years2", ".png")),
          width = 15, height = 5, units = "in", res = 200)
      par(mfrow = c(1, 3))
      DHARMa::plotQQunif(sim)
      DHARMa::plotResiduals(sim)
      DHARMa::plotResiduals(sim, form = d$n_years, xlab = "Years between surveys")
      dev.off()
    }
    data.frame(variable = v, weight_power = w, n_plots = nrow(d),
               uniformity_D = unname(uni$statistic), uniformity_p = uni$p.value,
               dispersion_ratio = unname(dis$statistic), dispersion_p = dis$p.value,
               outliers_n = unname(out$statistic), outliers_pct = 100 * unname(out$estimate),
               outliers_p = out$p.value,
               quantiles_years_p = if (is.null(qua)) NA_real_ else max(0, qua$p.value))
  }), .id = "model")
}))
print(dharma_tests, digits = 3)
print(Sys.time() - t0)

####################################################################################
#######   8. Heavy tails: t-distributed errors and spread by interval (glmmTMB)   ###
####################################################################################
# Section 7 shows two deviations from lmer(): the residual spread decreases with
# the number of years between the surveys, and the residuals have heavier tails
# than a normal distribution. Here both are part of the model (package glmmTMB,
# ML fits on the plots of question B, every index in turn, response delta CIT;
# same fixed terms and random intercept per dataset as the main model):
#   normal       : the main model itself. Must give the W x R of 09_v2 (sheet
#                  Question_B); a difference > 0.001 gives a warning.
#   normal_spread: normal errors; log(residual SD) = a + b * log(n_years), with
#                  b estimated (dispformula = ~ lny). As check weight_estimated.
#   t_spread     : as normal_spread, but with errors from a t-distribution
#                  (family = t_family()). A t-distribution is symmetric and bell
#                  shaped as the normal one, but expects more values far from 0.
#                  How many is set by its degrees of freedom (t_df, estimated):
#                  low (about 2-5) = heavy tails, > 30 = practically normal.
#                  Plots with an extreme delta CIT get less influence on W x R.
#                  With t_df <= 2 the variance of the errors is infinite and the
#                  dispersion test of DHARMa has no meaning.
# spread_power = -2 * b: the residual spread is proportional to
# n_years^(-spread_power / 2); comparable with weight_power (2 = as weights n_years^2).
# For the main index the models are tested with DHARMa as in section 7
# (simulateResiduals() works with glmmTMB models); figures for t_spread.
tmb_models <- c("normal", "normal_spread", "t_spread")
fit_tmb <- function(d, model) {
  f <- as.formula(paste("dCIT ~ Wc * Rc + W2 + dCc + Uc + lny +", paste0(eive_terms, "_s", collapse = " + "),
                        "+ (1 | dataset)"))
  tryCatch(switch(model,
    normal        = glmmTMB::glmmTMB(f, data = d),
    normal_spread = glmmTMB::glmmTMB(f, dispformula = ~ lny, data = d),
    t_spread      = glmmTMB::glmmTMB(f, dispformula = ~ lny, family = glmmTMB::t_family(), data = d)),
    error = function(e) NULL)
}
set.seed(20261222)
heavy_tails <- bind_rows(lapply(c("BIO5", "BIO6"), function(v) {
  d0 <- data_B(v)
  bind_rows(lapply(names(index_types), function(ix) {
    d <- prep(d0, ix)
    if (is.null(d)) return(NULL)
    d <- d[!is.na(d$dCIT), ]
    bind_rows(lapply(tmb_models, function(k) {
      m <- fit_tmb(d, k)
      out <- data.frame(variable = v, index = ix, type = index_types[[ix]], model = k, n_plots = nrow(d))
      if (is.null(m)) return(out)
      s <- summary(m)$coefficients$cond["Wc:Rc", ]
      z <- qnorm(0.975)
      out <- data.frame(out, estimate = s[["Estimate"]], se = s[["Std. Error"]],
                        lo = s[["Estimate"]] - z * s[["Std. Error"]], hi = s[["Estimate"]] + z * s[["Std. Error"]],
                        p = s[["Pr(>|z|)"]], AIC = AIC(m),
                        spread_power = if (k == "normal") 0 else -2 * glmmTMB::fixef(m)$disp[["lny"]],
                        t_df = if (k == "t_spread") unname(glmmTMB::family_params(m))[1] else NA_real_,
                        converged = m$fit$convergence == 0 && isTRUE(m$sdr$pdHess))
      if (ix == main_index) { # DHARMa tests (and figure for t_spread)
        sim <- DHARMa::simulateResiduals(m, n = dharma_n, plot = FALSE)
        uni <- DHARMa::testUniformity(sim, plot = FALSE)
        dis <- DHARMa::testDispersion(sim, plot = FALSE)
        otl <- DHARMa::testOutliers(sim, plot = FALSE)
        out <- data.frame(out, uniformity_D = unname(uni$statistic), uniformity_p = uni$p.value,
                          dispersion_ratio = unname(dis$statistic), dispersion_p = dis$p.value,
                          outliers_pct = 100 * unname(otl$estimate), outliers_p = otl$p.value)
        if (save_output && k == "t_spread") {
          png(file.path(fig_dir, paste0("Refugia_DHARMa", method_tag, out_tag, "_", v, "_t_spread.png")),
              width = 15, height = 5, units = "in", res = 200)
          par(mfrow = c(1, 3))
          DHARMa::plotQQunif(sim)
          DHARMa::plotResiduals(sim)
          DHARMa::plotResiduals(sim, form = d$n_years, xlab = "Years between surveys")
          dev.off()
        }
      }
      out
    }))
  }))
}))
# The model "normal" must give the W x R of 09_v2
cmp <- heavy_tails %>% filter(model == "normal") %>% inner_join(ref_B, by = c("variable", "index"))
if (any(abs(cmp$estimate - cmp$estimate_09) > 1e-3))
  warning("glmmTMB model 'normal' differs from lmer() by > 0.001 for some indices")
heavy_tails %>% filter(index == main_index) %>% as.data.frame() %>% print(digits = 3)
# Overview: W x R per index (rows) and model (columns); * = P < 0.05
overview_tails <- heavy_tails %>%
  mutate(value = ifelse(is.na(estimate), "not fitted",
                        paste0(sprintf("%.3f", estimate), ifelse(p < 0.05, "*", ""),
                               ifelse(converged, "", " (not converged)")))) %>%
  dplyr::select(variable, index, type, model, value) %>%
  tidyr::pivot_wider(names_from = model, values_from = value) %>%
  left_join(heavy_tails %>% filter(model == "t_spread") %>%
              dplyr::select(variable, index, t_df, spread_power_t = spread_power), by = c("variable", "index"))
overview_tails %>% print(n = Inf, width = Inf)
print(Sys.time() - t0)

####################################################################################
##########   9. Warming W over a longer window (added 2026-12-22)   ################
####################################################################################
# In 09_v2, W is the slope of the annual BIO5 / BIO6 (E-OBS) on year over the
# years between the two surveys. With a short interval this slope is mostly
# year-to-year weather: e.g. dataset EU_039 (1989-2007) gets W for BIO6 between
# -1.9 and +0.8 degrees C per decade in neighbouring grid cells. Check: the same
# slope over a window of AT LEAST window_min years that ends in the resurvey
# year. The window starts in the year of the first survey or window_min - 1
# years before the resurvey, whichever is earlier (not before the first E-OBS
# year). Plots with an interval of window_min years or more keep their W.
# No plots are lost; only W changes. For plots with a shorter interval the
# window includes years BEFORE the first survey, so W is then no longer the
# warming during the survey interval: a sensitivity check, not the main model.
# Uses eobs_annual and warming, saved by 09_v2 (no E-OBS files needed).
window_min <- c(20, 30) # years
t0 <- Sys.time()
slope_dec <- function(y, t) { # as in 09_v2 (at least 5 years with a value)
  ok <- is.finite(y)
  if (sum(ok) < 5) return(NA_real_)
  10 * cov(y[ok], t[ok]) / var(t[ok])
}
eobs_by_cell <- split(eobs_annual, eobs_annual$cell)
eobs_first <- min(eobs_annual$year)
# W per plot pair for one minimum window (0 = the survey interval, as in 09_v2)
warming_window <- function(k) {
  w <- warming %>% mutate(y0_w = pmax(pmin(y0, y1 - (k - 1)), eobs_first),
                          window_years = y1 - y0_w + 1)
  s <- t(vapply(seq_len(nrow(w)), function(i) {
    a <- eobs_by_cell[[as.character(w$cell[i])]]
    a <- a[a$year >= w$y0_w[i] & a$year <= w$y1[i], ]
    c(BIO5 = slope_dec(a$BIO5, a$year), BIO6 = slope_dec(a$BIO6, a$year))
  }, numeric(2)))
  data.frame(w[c("plotID", "year_b", "year_e", "window_years")], window_min = k,
             Ww_BIO5 = s[, "BIO5"], Ww_BIO6 = s[, "BIO6"])
}
# Control: a window of 0 years must give the W of 09_v2
w0 <- warming_window(0)
stopifnot(isTRUE(all.equal(w0$Ww_BIO5, warming$W_BIO5)), isTRUE(all.equal(w0$Ww_BIO6, warming$W_BIO6)))
w_windows <- bind_rows(lapply(window_min, warming_window))

# The plots of the question B models (all indices, canopy change and EIVE terms
# present), with W replaced by the W of window k (0 = unchanged)
data_window <- function(v, k) {
  d <- data_B(v) %>% filter(!is.na(dC_diff_dec), if_all(all_of(eive_terms), ~ !is.na(.x)))
  if (k == 0) return(mutate(d, window_years = pmin(floor(year_e), max(eobs_annual$year)) -
                              pmax(floor(year_b), eobs_first) + 1))
  d <- d %>% left_join(filter(w_windows, window_min == k), by = c("plotID", "year_b", "year_e"))
  d$W <- if (v == "BIO5") d$Ww_BIO5 else d$Ww_BIO6
  d
}

# (a) What changes in W: per variable and group of plots (plots of question B)
window_W <- bind_rows(lapply(c("BIO5", "BIO6"), function(v) {
  d0 <- data_window(v, 0)
  grp <- list(all_plots = rep(TRUE, nrow(d0)), interval_lt_20 = d0$n_years < 20,
              interval_20_to_30 = d0$n_years >= 20 & d0$n_years < 30,
              interval_ge_30 = d0$n_years >= 30)
  for (ds in drop_dataset) grp[[paste0("dataset_", ds)]] <- d0$dataset == ds
  bind_rows(lapply(c(0, window_min), function(k) {
    d <- data_window(v, k)
    stopifnot(identical(d$plotID, d0$plotID))
    bind_rows(lapply(names(grp), function(g) {
      i <- grp[[g]]
      data.frame(variable = v, window = if (k == 0) "survey_interval" else paste0("min_", k, "_years"),
                 plots = g, n_plots = sum(i), n_W_changed = sum(abs(d$W[i] - d0$W[i]) > 1e-9),
                 n_window_shorter = sum(d$window_years[i] < k),
                 W_mean = mean(d$W[i]), W_sd = sd(d$W[i]), W_min = min(d$W[i]), W_max = max(d$W[i]),
                 n_W_negative = sum(d$W[i] < 0),
                 cor_with_interval_W = if (sum(i) > 2) cor(d$W[i], d0$W[i]) else NA_real_)
    }))
  }))
}))
window_W %>% as_tibble() %>% print(n = Inf, width = Inf)

# (b) W x R with each W: every index, delta CIT, ML, plots of question B, no weights
window_models <- bind_rows(lapply(c("BIO5", "BIO6"), function(v)
  bind_rows(lapply(c(0, window_min), function(k) {
    d0 <- data_window(v, k)
    bind_rows(lapply(names(index_types), function(ix)
      data.frame(variable = v, index = ix, type = index_types[[ix]],
                 window = if (k == 0) "survey_interval" else paste0("min_", k, "_years"),
                 fit_wr(prep(d0, ix), "dCIT", weight = 0, REML = FALSE))))
  }))))
window_models$weight_power <- NULL
# Control: the survey interval must give the estimates of 09_v2
cmp <- window_models %>% filter(window == "survey_interval") %>% inner_join(ref_B, by = c("variable", "index"))
stopifnot(nrow(cmp) == 2 * length(index_types),
          isTRUE(all.equal(cmp$estimate, cmp$estimate_09, tolerance = 1e-6)))
overview_window <- window_models %>%
  mutate(value = paste0(sprintf("%.3f", estimate), ifelse(p < 0.05, "*", ""))) %>%
  dplyr::select(variable, index, type, window, value) %>%
  tidyr::pivot_wider(names_from = window, values_from = value)
overview_window %>% print(n = Inf, width = Inf)
print(Sys.time() - t0)

####################################################################################
################################   10. Save   ######################################
####################################################################################
definitions <- data.frame(
  item = c("Model", "W x R (estimate)", "se, lo, hi, p", "n_plots, n_datasets",
           "EIVE terms (dM, dN, dR, dL)", "check = main", "check = without_eive", "check = eive_no_light", "check = canopy_log_ratio", "check = weight_years",
           "check = weight_years2", "check = weight_estimated", "weight_power",
           "check = interval_gt_min", "check = without_dataset", "check = no_coord_flag",
           "Sheet EIVE_model", "Sheet EIVE_correlations",
           "Sheet EIVE_model_interval",
           "Sheet Question_A", "Sheet Question_B", "Sheet Question_B_overview",
           "Sheet Leave_one_dataset_out", "Sheet Residual_SD", "Sheet Weights_fit", "AIC",
           "Sheet DHARMa_residuals", "Sheet Heavy_tails", "Sheet Heavy_tails_overview",
           "Sheet Warming_window", "Sheet Warming_window_overview", "Sheet Warming_window_W"),
  definition = c(
    "dCIT ~ W * R + W^2 + dC + U + log(n_years) + dM + dN + dR + dL + (1 | dataset), per variable (BIO5, BIO6), plots of set min3 (at least 3 species per survey). The main model of 09_v2 (since 2026-12-18 with the four EIVE terms).",
    "Interaction of macroclimate warming W (E-OBS, degrees C per decade) and the refugia index R (centred, divided by its interquartile range). Change in the effect of 1 degree C per decade of warming on the response (degrees C per decade) for an index higher by one interquartile range. Negative = buffering.",
    "Standard error, 95% Wald interval and Wald P value of the estimate.",
    "Number of plots and of datasets in the model.",
    paste0("Change per decade in the mean EIVE 1.5 indicator value (0-10) of the species of the herb and shrub layers, for moisture (dM), nitrogen (dN), soil reaction (dR) and light (dL); each centred and divided by its SD. Plots with fewer than ", min_eive_species, " species with EIVE values in a survey are left out. These terms come from the same species changes as delta CIT."),
    "The main model of 09_v2, unchanged (reproduces its estimates).",
    "Without the four EIVE terms: the original model of the methods of 2026-12-07.",
    "Without the light term (dL).",
    "Canopy change as log(cover resurvey / cover baseline) per decade (De Frenne et al. 2013) instead of the difference in percentage points per decade.",
    "Plots weighted by the number of years between the surveys (residual variance proportional to 1 / years).",
    "Plots weighted by the square of the number of years (residual variance proportional to 1 / years^2).",
    paste("Residual variance proportional to years^(-weight_power), with weight_power estimated from the data (nlme::lme, varPower)."),
    "Power of the number of years in the weight: 0 = no weight, 1 = years, 2 = years^2; estimated for weight_estimated.",
    paste0("Only plots with more than ", min_interval, " years between the surveys."),
    paste0("Without dataset ", paste(drop_dataset, collapse = ", "), "."),
    "Without plots flagged in 09a_v2 for imprecise coordinates (3 decimals or fewer) or coordinates shared with another plot.",
    "The main model for the main index and delta CIT (plots of question A, REML): all terms, with their variance inflation factor (VIF). Terms ending in _s are per SD; sd_of_term = that SD (units of the 0-10 scale per decade).",
    "Pearson correlations between the EIVE terms, canopy change (percentage points per decade), warming W, the main index and delta CIT, in the plots of sheet EIVE_model.",
    paste0("The main model (sheet EIVE_model) refitted with the checks for interval length: no_weight (= sheet EIVE_model), plots weighted by years, by years^2, with the estimated power, and only plots with more than ", min_interval, " years between the surveys. Rows: the four EIVE terms and W x R. estimate = effect on delta CIT (degrees C per decade) per SD of the term in the plots of that variant; sd_of_term = that SD; estimate_per_unit = effect per 1 unit of the 0-10 scale per decade (estimate / sd_of_term), comparable between variants with different plots. Empty for W x R, which is per interquartile range of the index."),
    paste0("Main index (", main_index, "); responses: delta CIT and its four Shapley parts. REML fits, plots of question A."),
    "Each index in turn, response delta CIT. ML fits on the plots with all indices (question B).",
    "Sheet Question_B as one row per index: W x R per check; * = P < 0.05; 'not estimable' = the interquartile range of the index is 0 in these plots.",
    "Question B models (no weights) refitted with each dataset left out in turn. estimate_all = all datasets; estimate_min / estimate_max = lowest / highest W x R and the dataset left out; n_negative = number of fits with W x R < 0; n_negative_sig, n_positive_sig = with P < 0.05.",
    "Main model of question A (delta CIT, with the EIVE terms). Standard deviation of the residuals (degrees C per decade) in four groups of plots of about equal size, ordered by the number of years between the surveys (quarter 1 = shortest).",
    "Main index, plots of question B, ML. AIC of the model without weights and with each weight; dAIC_vs_no_weight negative = the weight fits better.",
    "Akaike information criterion of ML fits. Comparable only between models on the same plots.",
    paste0("Residual checks with the DHARMa package (", dharma_n, " simulations) for the main model of question A (main index, delta CIT, REML), without weights (model = main) and weighted by years^2. With a correct model the scaled residuals are uniform between 0 and 1. uniformity_D, uniformity_p = Kolmogorov-Smirnov test of this (shape of the distribution); dispersion_ratio = spread of the residuals, observed / simulated (1 = as expected), with its P value; outliers_n, outliers_pct = plots with a value outside all simulated values (number, % of plots), with the P value of the test against the expected frequency; quantiles_years_p = test of a trend of the scaled residuals with the number of years between surveys (quantile regressions). P < 0.05 = the data deviate from the model; with this many plots also small deviations are significant, see the figures Refugia_DHARMa_*.png for their size."),
    "Models that allow for the two deviations found with DHARMa (package glmmTMB, ML, plots of question B, every index in turn, response delta CIT). model = normal: the main model (as sheet Question_B, check main). normal_spread: normal errors, with log(residual SD) = a + b * log(years between surveys), b estimated. t_spread: as normal_spread, but errors from a t-distribution, which expects more values far from 0 than a normal distribution, so that plots with an extreme delta CIT get less influence. estimate, se, lo, hi, p = W x R as in the other sheets. spread_power = -2 * b: residual spread proportional to years^(-spread_power / 2), comparable with weight_power (2 = as weights years^2). t_df = estimated degrees of freedom of the t-distribution: about 2-5 = heavy tails, > 30 = practically normal; with t_df <= 2 the error variance is infinite and dispersion_ratio has no meaning. converged = the fit converged. For the main index: DHARMa tests as in sheet DHARMa_residuals (uniformity_D and its P value, dispersion_ratio, outliers_pct); figures Refugia_DHARMa_*_t_spread.png. AIC compares the three models within a variable and index (lower = better).",
    "Sheet Heavy_tails as one row per index: W x R per model; * = P < 0.05. t_df and spread_power_t are those of model t_spread.",
    paste0("The main model (ML, no weights, plots of question B, every index in turn, response delta CIT) with another warming W. window = survey_interval: W as in 09_v2, the slope of the annual BIO5 / BIO6 (E-OBS) on year over the years between the two surveys (reproduces sheet Question_B, check main). window = min_K_years (K = ", paste(window_min, collapse = ", "), "): the same slope over a window of at least K years that ends in the resurvey year; the window starts in the year of the first survey or K - 1 years before the resurvey, whichever is earlier, and not before the first E-OBS year (", eobs_first, "). Plots with K or more years between the surveys keep the same W; no plots are left out. For plots with a shorter interval the window includes years before the first survey. estimate, se, lo, hi, p = W x R as in the other sheets. AIC compares the windows within a variable and index (same plots; lower = better)."),
    "Sheet Warming_window as one row per index: W x R per window; * = P < 0.05.",
    paste0("The warming W (degrees C per decade) per window, in the plots of question B and in groups of these plots by the number of years between the surveys (interval_lt_20: fewer than 20; interval_20_to_30: 20 to fewer than 30; interval_ge_30: 30 or more) and for dataset ", paste(drop_dataset, collapse = ", "), ". n_plots = plots in the group; n_W_changed = plots whose W differs from that of the survey interval; n_window_shorter = plots whose window is shorter than K years because E-OBS starts in ", eobs_first, "; W_mean, W_sd, W_min, W_max = mean, standard deviation, lowest and highest W; n_W_negative = plots with cooling (W < 0); cor_with_interval_W = Pearson correlation between this W and the W of the survey interval.")))
out_file <- file.path(fig_dir, paste0("Refugia_models_checks", method_tag, out_tag, ".xlsx"))
if (save_output) {
  writexl::write_xlsx(list(Definitions = definitions, Question_A = checks_A, Question_B = checks_B,
                           Question_B_overview = overview_B, Leave_one_dataset_out = leave_one_out,
                           Residual_SD = residual_sd, Weights_fit = weights_fit,
                           EIVE_model = eive_model, EIVE_correlations = eive_cors,
                           EIVE_model_interval = eive_interval,
                           DHARMa_residuals = dharma_tests,
                           Heavy_tails = heavy_tails, Heavy_tails_overview = overview_tails,
                           Warming_window = window_models, Warming_window_overview = overview_window,
                           Warming_window_W = window_W), out_file)
  cat("Saved:", out_file, "\n")
}
