library(dplyr)
library(tidyr)

####################################################################################
#   Soil and light indicators for STEP 3 (written by Xiaqu, 2026-12-18; NOT part
#   of the supervisors' script and NOT in the methods of 2026-12-07; from the
#   model sketch of August 2026: "+ delta EIVE-N/M/R/L").
#
#   EIVE (Ecological Indicator Values for Europe; Dengler et al. 2023, Vegetation
#   Classification and Survey 4: 7-29) gives each plant taxon a value from 0 to
#   10 for M = moisture, N = nitrogen (nutrients), R = reaction (soil pH),
#   L = light. This script uses EIVE 1.5 (files received from the supervisors,
#   2026-12-18; taxon table dated 2026-10-31), not the published EIVE 1.0 used in
#   the first version of this script.
#
#   Per survey, this script computes the mean value of the species present
#   (unweighted: presence, as for the CIT), over all species of the herb and
#   shrub layers (layers H, SH, S; the layers of the CIT in 07_v2). All species
#   are used, not only the species with a thermal response curve.
#   The change per decade between two surveys is computed in 09d_v2.
#
#   1. Reads the EIVE 1.5 values (vascular plants) and its taxon backbone.
#   2. Matches the species names of forestREplot to EIVE: the backbone gives the
#      EIVE taxon (TaxonConcept) of every accepted name and synonym.
#   3. Saves one row per survey: Step3_Input_EIVE_PerSurvey<tag>_EIVE15.csv (in cit_dir).
####################################################################################

cit_dir    <- "I:/DATA/output/CIT/"
eive_dir   <- "I:/DATA/input/EIVs/EIVs"
method_tag <- "_RawBG_Product_v2"
veg_file   <- "I:/DATA/input/forestREplot/version3.1/veg.data_forestREplot_V3.1.RData" # veg_data

eive_file     <- file.path(eive_dir, "EIVE15res_linear.RData")     # EIVEres: one row per taxon and indicator
backbone_file <- file.path(eive_dir, "EIVE15_TaxonBackbone.RData") # TaxonBackbone: name -> EIVE taxon
indicators    <- c("M", "N", "R", "L")

# Names for which the backbone is not used: forestREplot name = EIVE taxon.
#  - "Rubus fruticosus" is the bramble aggregate in forestREplot; the backbone
#    reads it as the single species Rubus plicatus (a species of open, acid sites).
#  - The other names are spelling variants that are not in the backbone.
# Checked by hand (2026-12-18).
manual_names <- c(
  "Rubus fruticosus" = "Rubus sect. Rubus",
  "Atropa belladonna" = "Atropa bella-donna", "Anthriscus nitida" = "Anthriscus nitidus",
  "Deschampsia caespitosa" = "Deschampsia cespitosa",
  "Pulmonaria filarczkyana" = "Pulmonaria filarszkyana",
  "Lithospermum purpureocoeruleum" = "Aegonychon purpurocaeruleum",
  "Hieracium transsilvanicum" = "Hieracium transylvanicum")

####################################################################################
#################################   1. EIVE table   ################################
####################################################################################
load(eive_file)     # EIVEres
load(backbone_file) # TaxonBackbone
# Vascular plants (group "V"); opt = the indicator value (0-10)
eive <- EIVEres %>%
  filter(group == "V", indicator %in% indicators) %>%
  dplyr::select(eive_name = TaxonConcept, indicator, opt) %>%
  pivot_wider(names_from = indicator, values_from = opt)
stopifnot(nrow(eive) > 15000, !anyDuplicated(eive$eive_name), all(manual_names %in% eive$eive_name),
          all(range(eive[indicators], na.rm = TRUE) >= 0), all(range(eive[indicators], na.rm = TRUE) <= 10))
cat("EIVE 1.5, vascular plant taxa:", nrow(eive), "- with a value for all of M, N, R, L:",
    sum(complete.cases(eive)), "\n")

# Backbone: every name (accepted or synonym) points to exactly one EIVE taxon
name_map <- TaxonBackbone %>% filter(group == "V") %>% distinct(TaxonName, TaxonConcept)
stopifnot(!anyDuplicated(name_map$TaxonName))

####################################################################################
############################   2. Species per survey   #############################
####################################################################################
load(file.path(cit_dir, paste0("Step1_CIT_DeltaCIT_BIO5_BIO6", method_tag, ".RData"))) # survey_pairs_sets
samples <- unique(unlist(lapply(survey_pairs_sets, function(p) c(p$sample_b, p$sample_e))))
load(veg_file) # veg_data
# Species present per survey (9999 = not recorded), herb and shrub layers
sp <- veg_data %>%
  filter(sample %in% samples, layer %in% c("H", "SH", "S"), abundance != 9999) %>%
  distinct(sample, species_name)
stopifnot(all(samples %in% sp$sample))

# EIVE taxon per name: manual table first, then the backbone
names_tab <- sp %>% count(species_name, name = "n_surveys") %>%
  left_join(name_map, by = c("species_name" = "TaxonName")) %>%
  mutate(eive_name = ifelse(species_name %in% names(manual_names), manual_names[species_name], TaxonConcept),
         match_type = case_when(species_name %in% names(manual_names) ~ "manual",
                                is.na(eive_name) ~ "name not in backbone",
                                !eive_name %in% eive$eive_name ~ "no EIVE value for this taxon",
                                eive_name == species_name ~ "same name",
                                TRUE ~ "synonym (backbone)")) %>%
  dplyr::select(-TaxonConcept)
sp <- sp %>% left_join(dplyr::select(names_tab, species_name, eive_name), by = "species_name") %>%
  left_join(eive, by = "eive_name")

# Matching. A taxon can have a value for some indicators only, so the number of
# species with a value is counted per indicator.
sp$matched <- rowSums(!is.na(sp[indicators])) > 0
cat("Species records (species x survey):", nrow(sp), "- with EIVE values:",
    round(100 * mean(sp$matched), 1), "%\n")
cat("Records with a value, per indicator (%):\n")
print(round(100 * colMeans(!is.na(sp[indicators])), 1))
cat("Species and records per type of match:\n")
names_tab %>% group_by(match_type) %>%
  summarise(n_species = n(), n_records = sum(n_surveys), .groups = "drop") %>%
  as.data.frame() %>% print()
# Most frequent species without a value (genera and pairs of species)
names_tab %>% filter(match_type %in% c("name not in backbone", "no EIVE value for this taxon")) %>%
  arrange(desc(n_surveys)) %>% dplyr::select(species_name, n_surveys, match_type) %>%
  as.data.frame() %>% head(30) %>% print()

####################################################################################
##########################   3. Mean values per survey   ###########################
####################################################################################
# n_species     : species present in the herb and shrub layers
# n_eive        : of these, species with a value; the lowest number among the
#                 four indicators (used for min_eive_species in 09d_v2)
# share_eive    : n_eive / n_species
# EIVE_M, _N, _R, _L: mean value (0-10) of the species with a value
eive_survey <- sp %>%
  group_by(sample) %>%
  summarise(n_species = n(),
            n_eive = min(sum(!is.na(M)), sum(!is.na(N)), sum(!is.na(R)), sum(!is.na(L))),
            share_eive = n_eive / n_species,
            EIVE_M = mean(M, na.rm = TRUE), EIVE_N = mean(N, na.rm = TRUE),
            EIVE_R = mean(R, na.rm = TRUE), EIVE_L = mean(L, na.rm = TRUE), .groups = "drop") %>%
  mutate(across(starts_with("EIVE_"), ~ ifelse(is.nan(.x), NA, .x)))
print(summary(as.data.frame(eive_survey[, -1])))
cat("Surveys:", nrow(eive_survey), "- fewer than 5 species with values:", sum(eive_survey$n_eive < 5),
    "- less than 80% of the species with values:", sum(eive_survey$share_eive < 0.8), "\n")

out_file <- file.path(cit_dir, paste0("Step3_Input_EIVE_PerSurvey", method_tag, "_EIVE15.csv"))
write.csv(eive_survey, out_file, row.names = FALSE)
cat("Saved:", out_file, "\n")
