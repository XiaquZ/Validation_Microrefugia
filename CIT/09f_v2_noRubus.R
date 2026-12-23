library(dplyr)
library(tidyr)
library(lme4)

####################################################################################
#   STEP 3, sensitivity check: bramble (Rubus fruticosus) left out of the EIVE
#   means (written by Xiaqu, 2026-12-22; NOT part of the supervisors' script and
#   NOT in the methods of 2026-12-07).
#   Run 09c_v2 and 09_v2 first. This script changes nothing in the main analysis
#   and overwrites no existing output.
#
#   Why. In 09c_v2 the forestREplot name "Rubus fruticosus" (the bramble
#   aggregate) is matched by hand to the EIVE 1.5 taxon "Rubus sect. Rubus",
#   because the EIVE name list reads it as the single species Rubus plicatus.
#   Bramble is common, so this choice could affect the four soil and light terms
#   of the main model (dM, dN, dR, dL: change per decade in the mean EIVE value
#   of the herb- and shrub-layer species).
#
#   What. The four terms are recomputed with the bramble records left out of the
#   survey means (as if they had no EIVE value), with the same rule of at least
#   min_eive_species species with EIVE values per survey. The main model
#   (main index, delta CIT, REML, plots of question A) is refitted with the old
#   and the new terms on the plots that are in both versions.
#
#   Output: Refugia_models_check_noRubus.xlsx in fig_dir (with definitions).
####################################################################################

cit_dir    <- "I:/DATA/output/CIT/"
fig_dir    <- "I:/Figures_WP3"
eive_dir   <- "I:/DATA/input/EIVs/EIVs"
method_tag <- "_RawBG_Product_v2"
out_tag    <- "_EIVE15"
veg_file   <- "I:/DATA/input/forestREplot/version3.1/veg.data_forestREplot_V3.1.RData" # veg_data
save_output <- TRUE

main_index  <- "MF_average_plot"
indicators  <- c("M", "N", "R", "L")
bramble_taxon <- "Rubus sect. Rubus" # the EIVE taxon of bramble in 09c_v2
# As manual_names in 09c_v2 (names for which the EIVE name list is not used)
manual_names <- c(
  "Rubus fruticosus" = "Rubus sect. Rubus",
  "Atropa belladonna" = "Atropa bella-donna", "Anthriscus nitida" = "Anthriscus nitidus",
  "Deschampsia caespitosa" = "Deschampsia cespitosa",
  "Pulmonaria filarczkyana" = "Pulmonaria filarszkyana",
  "Lithospermum purpureocoeruleum" = "Aegonychon purpurocaeruleum",
  "Hieracium transsilvanicum" = "Hieracium transylvanicum")

# model_data (with dM, dN, dR, dL of the main analysis), eive_terms, min_eive_species
load(file.path(cit_dir, paste0("Step3_Refugia_models", method_tag, out_tag, ".RData")))
stopifnot(identical(eive_terms, c("dM", "dN", "dR", "dL")), all(eive_terms %in% names(model_data)),
          all(c("sample_b", "sample_e", "n_years", "plotID", "set", "variable") %in% names(model_data)))

####################################################################################
####################   1. The match of bramble in 09c_v2   #########################
####################################################################################
load(file.path(eive_dir, "EIVE15res_linear.RData"))     # EIVEres
load(file.path(eive_dir, "EIVE15_TaxonBackbone.RData")) # TaxonBackbone
eive <- EIVEres %>%
  filter(group == "V", indicator %in% indicators) %>%
  dplyr::select(eive_name = TaxonConcept, indicator, opt) %>%
  pivot_wider(names_from = indicator, values_from = opt)
name_map <- TaxonBackbone %>% filter(group == "V") %>% distinct(TaxonName, TaxonConcept)
stopifnot(bramble_taxon %in% eive$eive_name, !anyDuplicated(name_map$TaxonName))

# Species per survey, herb and shrub layers, as in 09c_v2 (9999 = not recorded)
samples <- unique(c(model_data$sample_b, model_data$sample_e))
load(veg_file) # veg_data
sp <- veg_data %>%
  filter(sample %in% samples, layer %in% c("H", "SH", "S"), abundance != 9999) %>%
  distinct(sample, species_name) %>%
  left_join(name_map, by = c("species_name" = "TaxonName")) %>%
  mutate(eive_name = ifelse(species_name %in% names(manual_names), manual_names[species_name], TaxonConcept)) %>%
  dplyr::select(-TaxonConcept) %>%
  left_join(eive, by = "eive_name")
stopifnot(all(samples %in% sp$sample))
sp$is_bramble <- !is.na(sp$eive_name) & sp$eive_name == bramble_taxon

cat("\n--- 1. EIVE entry of bramble ---\n")
bramble_values <- eive %>% filter(eive_name %in% c(bramble_taxon, "Rubus plicatus")) %>%
  dplyr::select(eive_name, all_of(indicators)) %>% as.data.frame()
print(bramble_values)
# Name variants in the data that are matched to this entry
bramble_names <- sp %>% filter(is_bramble) %>% count(species_name, name = "n_surveys") %>%
  mutate(matched_by = ifelse(species_name %in% names(manual_names), "manual table (09c_v2)", "EIVE name list")) %>%
  as.data.frame()
cat("Names in the data matched to", bramble_taxon, ":\n"); print(bramble_names)
# For information: the other Rubus names in the data and their EIVE taxon
other_rubus <- sp %>% filter(grepl("^Rubus", species_name), !is_bramble) %>%
  count(species_name, eive_name, name = "n_surveys") %>% arrange(desc(n_surveys)) %>% as.data.frame()
cat("Other Rubus names in the data (NOT left out in this check):\n"); print(other_rubus)

####################################################################################
###############   2. Survey means with and without bramble   #######################
####################################################################################
# As section 3 of 09c_v2 and lines 330-340 of 09_v2: mean per survey, NA if fewer
# than min_eive_species species have a value (lowest number among M, N, R, L)
survey_means <- function(d) d %>%
  group_by(sample) %>%
  summarise(n_eive = min(sum(!is.na(M)), sum(!is.na(N)), sum(!is.na(R)), sum(!is.na(L))),
            across(all_of(indicators), ~ mean(.x, na.rm = TRUE)), .groups = "drop") %>%
  mutate(across(all_of(indicators), ~ ifelse(is.nan(.x) | n_eive < min_eive_species, NA, .x)))
means_old <- survey_means(sp)
means_new <- survey_means(filter(sp, !is_bramble))
# Surveys with only bramble would be missing from means_new
means_new <- data.frame(sample = samples) %>% left_join(means_new, by = "sample")

delta <- function(md, means, suffix) {
  for (i in indicators) {
    b <- means[[i]][match(md$sample_b, means$sample)]
    e <- means[[i]][match(md$sample_e, means$sample)]
    md[[paste0("d", i, suffix)]] <- (e - b) / (md$n_years / 10)
  }
  md
}
md <- model_data %>% delta(means_old, "_old") %>% delta(means_new, "_new")
# Control: the old terms must be those of the main analysis
for (i in indicators) stopifnot(isTRUE(all.equal(md[[paste0("d", i, "_old")]], md[[paste0("d", i)]])))
bramble_samples <- unique(sp$sample[sp$is_bramble])
md <- md %>% mutate(bramble_b = sample_b %in% bramble_samples, bramble_e = sample_e %in% bramble_samples)

# The plots of the main model (question A: set min3, main index, canopy change,
# warming and the four terms present), per variable
model_plots <- function(v, suffix) {
  d <- md %>% filter(set == "min3", variable == v, !is.na(dC_dec), !is.na(W), !is.na(.data[[main_index]]))
  d[complete.cases(d[paste0("d", indicators, suffix)]), ]
}

cat("\n--- 2. How common is bramble ---\n")
bramble_counts <- bind_rows(lapply(c("BIO5", "BIO6"), function(v) {
  d <- model_plots(v, "_old")
  s <- unique(c(d$sample_b, d$sample_e))
  data.frame(variable = v, n_plots = nrow(d), n_surveys = length(s),
             surveys_with_bramble = sum(s %in% bramble_samples),
             plots_with_bramble = sum(d$bramble_b | d$bramble_e),
             plots_bramble_both_surveys = sum(d$bramble_b & d$bramble_e),
             plots_bramble_gained = sum(!d$bramble_b & d$bramble_e),
             plots_bramble_lost = sum(d$bramble_b & !d$bramble_e))
}))
print(bramble_counts)

####################################################################################
#################   3. Plots lost, and old against new terms   #####################
####################################################################################
cat("\n--- 3. Plots that drop out without bramble (rule: at least", min_eive_species, "species with EIVE values) ---\n")
plots_lost <- bind_rows(lapply(c("BIO5", "BIO6"), function(v) {
  old <- model_plots(v, "_old"); new <- model_plots(v, "_new")
  data.frame(variable = v, n_plots_old = nrow(old), n_plots_new = nrow(new),
             n_dropped = sum(!old$plotID %in% new$plotID), n_in_both = sum(old$plotID %in% new$plotID),
             dropped_plots = paste(old$plotID[!old$plotID %in% new$plotID], collapse = ", "))
}))
print(plots_lost)

cat("\n--- 4. Old against new terms (plots in both versions) ---\n")
term_change <- bind_rows(lapply(c("BIO5", "BIO6"), function(v) {
  d <- model_plots(v, "_old"); d <- d[d$plotID %in% model_plots(v, "_new")$plotID, ]
  bind_rows(lapply(indicators, function(i) {
    o <- d[[paste0("d", i, "_old")]]; n <- d[[paste0("d", i, "_new")]]
    data.frame(variable = v, term = paste0("d", i), n_plots = nrow(d),
               n_plots_changed = sum(abs(n - o) > 1e-12), correlation = cor(o, n),
               sd_old = sd(o), sd_new = sd(n), mean_abs_difference = mean(abs(n - o)),
               max_abs_difference = max(abs(n - o)), plot_of_max = d$plotID[which.max(abs(n - o))])
  }))
}))
print(term_change)

####################################################################################
###########################   4. The main model, refitted   ########################
####################################################################################
# As prep() and the question A model of 09_v2 (REML, no weights). The terms are
# centred and divided by their SD within each version.
fit_main <- function(d, suffix) {
  for (i in indicators) { x <- d[[paste0("d", i, suffix)]]; d[[paste0("d", i, "_s")]] <- (x - mean(x)) / sd(x) }
  d <- d %>% mutate(Wc = W - mean(W), W2 = Wc^2,
                    Rc = (.data[[main_index]] - mean(.data[[main_index]])) / IQR(.data[[main_index]]),
                    dCc = (dC_dec - mean(dC_dec)) / 10, Uc = U - mean(U),
                    lny = log(n_years) - mean(log(n_years)))
  m <- lmer(dCIT ~ Wc * Rc + W2 + dCc + Uc + lny + dM_s + dN_s + dR_s + dL_s + (1 | dataset),
            data = d, REML = TRUE)
  cf <- summary(m)$coefficients[c("dM_s", "dN_s", "dR_s", "dL_s", "Wc:Rc"), ]
  data.frame(term = c("dM", "dN", "dR", "dL", "W x R"), estimate = cf[, "Estimate"], se = cf[, "Std. Error"],
             p = 2 * pnorm(-abs(cf[, "t value"])), row.names = NULL)
}
model_table <- bind_rows(lapply(c("BIO5", "BIO6"), function(v) {
  d <- model_plots(v, "_old"); d <- d[d$plotID %in% model_plots(v, "_new")$plotID, ]
  o <- fit_main(d, "_old"); n <- fit_main(d, "_new")
  data.frame(variable = v, term = o$term, n_plots = nrow(d), n_datasets = n_distinct(d$dataset),
             estimate_old = o$estimate, se_old = o$se, p_old = o$p,
             estimate_new = n$estimate, se_new = n$se, p_new = n$p,
             difference = n$estimate - o$estimate,
             significant_old = o$p < 0.05, significant_new = n$p < 0.05)
}))
cat("\n--- 5. Main model with the old and the new terms ---\n")
print(model_table, digits = 3)

####################################################################################
#################################   5. Save   ######################################
####################################################################################
definitions <- data.frame(
  item = c("This check", "old", "new", "Sheet Model", "Sheet Term_change", "Sheet Bramble_counts",
           "Sheet Plots_lost", "Sheet Bramble_EIVE", "Sheet Bramble_names", "Sheet Other_Rubus"),
  definition = c(
    paste0("Sensitivity check of step 3 (09f_v2_noRubus.R). The four soil and light terms of the main model (dM, dN, dR, dL = change per decade in the mean EIVE 1.5 value, 0-10, of the herb- and shrub-layer species, for moisture, nitrogen, reaction and light) are recomputed with the records of bramble left out. Bramble = the species names matched to the EIVE taxon '", bramble_taxon, "' (sheet Bramble_names). The main analysis is not changed."),
    "The terms of the main analysis (09c_v2 and 09_v2): bramble included, with the EIVE values of the bramble group.",
    paste0("The same terms with the bramble records left out of the survey means, as if they had no EIVE value. Same rule as in the main analysis: a survey needs at least ", min_eive_species, " species with EIVE values, otherwise its plot is left out."),
    paste0("The main model of 09_v2 for the main index (", main_index, "), response delta CIT (degrees C per decade), REML, no weights: dCIT ~ W * R + W^2 + dC + U + log(n_years) + dM + dN + dR + dL + (1 | dataset), fitted with the old and with the new terms on the plots that are in both versions. Rows: the four terms and the interaction W x R. estimate = effect on delta CIT per standard deviation of the term (for W x R: per interquartile range of the index and per degree C per decade of warming); se = standard error; p = Wald P value; difference = estimate_new - estimate_old; significant = p < 0.05. n_plots, n_datasets = plots and datasets in the model."),
    "Old against new terms in the plots of sheet Model. n_plots_changed = plots whose term changed; correlation = Pearson correlation between the old and the new term; sd_old, sd_new = standard deviation (units of the 0-10 scale per decade); mean_abs_difference, max_abs_difference = mean and largest absolute difference (same units); plot_of_max = the plot with the largest difference.",
    "Per variable, in the plots of the main model: n_plots, n_surveys = plots and surveys (two per plot); surveys_with_bramble = surveys in which bramble was recorded in the herb or shrub layer; plots_with_bramble = plots with bramble in at least one survey; plots_bramble_both_surveys = in both surveys; plots_bramble_gained = only in the resurvey; plots_bramble_lost = only in the first survey.",
    paste0("Plots of the main model that drop out when bramble is left out, because a survey then has fewer than ", min_eive_species, " species with EIVE values."),
    "EIVE 1.5 values (0-10) for moisture (M), nitrogen (N), reaction (R) and light (L) of the taxon used for bramble, and of Rubus plicatus, the taxon the EIVE name list gives for the name 'Rubus fruticosus'.",
    "The species names in the data that are matched to the bramble taxon, with the number of surveys and how they are matched.",
    "The other Rubus names in the data, with their EIVE taxon and number of surveys. They are NOT left out in this check."))
out_file <- file.path(fig_dir, "Refugia_models_check_noRubus.xlsx")
if (save_output) {
  stopifnot(!file.exists(out_file) || grepl("noRubus", out_file)) # never another file
  writexl::write_xlsx(list(Definitions = definitions, Model = model_table, Term_change = term_change,
                           Bramble_counts = bramble_counts, Plots_lost = plots_lost,
                           Bramble_EIVE = bramble_values, Bramble_names = bramble_names,
                           Other_Rubus = other_rubus), out_file)
  cat("Saved:", out_file, "\n")
}
