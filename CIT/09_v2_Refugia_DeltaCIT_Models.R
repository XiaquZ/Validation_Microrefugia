library(dplyr)
library(tidyr)
library(lme4)
library(ggplot2)
library(terra)
library(future)
library(future.apply)

####################################################################################
#   STEP 3. Do microrefugia buffer thermophilization? (question A), and which
#   refugia index best predicts the observed change (question B).
#
#   Reads step 1 (07_v2) and step 2 (08_v2). Decisions of 2026-12-07:
#     Primary model, per variable (BIO5, BIO6) and per response (delta CIT and
#     its four Shapley parts):
#       dCIT ~ W * R + I(W^2) + dC + U + log(n_years) + (1 | dataset)
#     (since 2026-12-18 with four soil and light terms: see change 7 below)
#     - W  : macroclimate warming at the plot over its own survey interval, from
#            E-OBS: slope of the annual BIO5 / BIO6 on year, °C per decade.
#            Baselines before 1950 (start of E-OBS) start at 1950 (flagged).
#     - R  : climate-based multifunctionality refugia index (1 = most refugial),
#            centred and scaled by its interquartile range (effect per IQR).
#     - W x R: test of the main hypothesis (negative = buffering).
#     - W^2: always in, so that W x R cannot absorb curvature in the response
#            to W (W and R are expected to be correlated).
#     - dC : change in total tree-layer cover, per 10 percentage points per
#            decade (positive = canopy closing). Plots without tree cover in
#            either survey are dropped and reported.
#     - U  : relevance-weighted truncated turnover (step 1).
#     Checks: VIF (> 5 reported; W x R and W^2 not separable if both > 5),
#     correlations (|r| > 0.7 reported), E-OBS vs CHELSA trends (optional),
#     residual correlogram and, if needed, a Matérn model as check of W x R.
#     Question B: the same model with R replaced by each index in turn; W x index
#     per IQR with 95% CI, and delta AIC (ML fits) per index.
#
#   ALL PATHS AND COLUMN NAMES MARKED "PLACEHOLDER" MUST BE FILLED IN.
#
#   CHANGES TO THE ORIGINAL SCRIPT OF 2026-12-07 (Xiaqu, 2026-12-14). Each change
#   is marked in the code with "### CHANGED (XZ 2026-12-14)" ... "### END CHANGE".
#   Everything outside these marks is the original script.
#     1. Settings: tree cover is read from a file made in 09a_v2 (from veg_data,
#        layer "T"), because plot_data has no tree cover columns. Replaces the
#        vector tree_cover_cols.
#     2. Settings: refugia_file, main_index and index_types filled in with the
#        indices of Zhou et al. (2025), extracted in 09a_v2.
#     3. Section 2: tree_cover is read from tree_cover_file instead of being
#        built from columns of plot_data.
#     4. (2026-12-15) Canopy change: log(C_e / C_b) per decade (De Frenne et al.
#        2013) added as alternative to the difference in percentage points per
#        decade. New settings canopy_measure and out_tag; changes in section 2
#        (canopy), in prep() (unit of dCc) and in section 6 (file names).
#        (out_tag: see also change 7.)
#        With canopy_measure = "difference" and out_tag = "" the results and
#        file names are those of the original script.
#     5. (2026-12-16) Printing of res_A and res_B (sections 4 and 5): the original
#        print() of res_A stopped with an error. No effect on the results.
#     6. (2026-12-16) Settings: paths of the E-OBS files filled in (version 34.0e,
#        downloaded with 09b_v2_Download_EOBS.R).
#     7. (2026-12-18) Soil and light terms in the model (decision of 2026-12-18:
#        the model with these terms is the main model). Four terms are added:
#        change per decade in the mean EIVE 1.5 indicator value of the
#        understorey for moisture (dM), nitrogen (dN), soil reaction (dR) and
#        light (dL), each per SD. Model:
#          dCIT ~ W * R + I(W^2) + dC + U + log(n_years) + dM + dN + dR + dL
#                 + (1 | dataset)
#        The indicator values per survey are made in 09c_v2 (run it before this
#        script). New settings eive_file, eive_terms, min_eive_species; changes
#        in section 2 (eive_change), section 3 (model_data, prep(), form()),
#        section 4 (collinearity, Matern formula), section 5 (reference model)
#        and section 6 (objects saved). With eive_terms <- character(0) the
#        model is the original one of 2026-12-07 (then also set out_tag).
#        (2026-12-21) out_tag is "_EIVE15" for the main run, so the saved files
#        are named ..._RawBG_Product_v2_EIVE15.* (before: no out_tag).
#   Order of the scripts: 09a_v2 -> 09b_v2 -> 09c_v2 -> this script (09_v2) -> 09d_v2.
####################################################################################

cit_dir    <- "I:/DATA/output/CIT/"
fig_dir    <- "I:/Figures_WP3"          # NULL = only show figures
method_tag <- "_RawBG_Product_v2"

# ---- PLACEHOLDER: E-OBS daily maximum (tx) and minimum (tn) temperature ----
# One NetCDF per variable covering the whole period (as distributed by
# Copernicus / KNMI), e.g. tx_ens_mean_0.1deg_reg_v29.0e.nc
### CHANGED (XZ 2026-12-16), change 6: placeholders filled in (files from 09b_v2).
### Original:
###   eobs_tx_file <- "PLACEHOLDER/tx_ens_mean_0.1deg_reg_vXX.nc"
###   eobs_tn_file <- "PLACEHOLDER/tn_ens_mean_0.1deg_reg_vXX.nc"
eobs_dir     <- "G:/WP3_Validation/DATA/E-OBS" # same folder and version as in 09b_v2_Download_EOBS.R
eobs_version <- "34.0e"
eobs_tx_file <- file.path(eobs_dir, paste0("tx_ens_mean_0.1deg_reg_v", eobs_version, ".nc"))
eobs_tn_file <- file.path(eobs_dir, paste0("tn_ens_mean_0.1deg_reg_v", eobs_version, ".nc"))
stopifnot(file.exists(eobs_tx_file), file.exists(eobs_tn_file))
### END CHANGE
eobs_first_year <- 1950
min_days_month  <- 20  # a month needs this many valid days, else NA
min_years_trend <- 5   # minimum number of years for a warming trend

# ---- PLACEHOLDER: optional CHELSA check (annual BIO5 / BIO6 per plot) ----
# A table with columns plotID, year, BIO5, BIO6 (e.g. from CHELSA monthly
# tasmax / tasmin, 1979 on). NULL = skip the check.
chelsa_annual_file <- NULL

plot_file <- "I:/DATA/input/forestREplot/version3.1/plot.data_forestREplot_V3.1.RData" # plot_data

### CHANGED (XZ 2026-12-14), change 1: tree cover from a file instead of plot_data.
### Original:
###   # ---- PLACEHOLDER: total tree-layer cover per survey in forestREplot ----
###   # Column of plot_data with total tree-layer cover (%) for each survey type
###   tree_cover_cols <- c(B  = "PLACEHOLDER_tree_cover_baseline",
###                        R1 = "PLACEHOLDER_tree_cover_R1", ..., R5 = "PLACEHOLDER_tree_cover_R5")
# ---- Total tree-layer cover per survey (from veg_data, layer "T"; made in 09a_v2) ----
# plot_data of forestREplot has no tree cover; columns sample, tree_cover (%)
tree_cover_file <- file.path(cit_dir, paste0("Step3_Input_TreeCover", method_tag, ".csv"))
### END CHANGE

### CHANGED (XZ 2026-12-14), change 2: placeholders filled in.
### Original:
###   refugia_file <- "PLACEHOLDER/Refugia_indices_per_plot.csv" # column plotID + indices
###   main_index   <- "PLACEHOLDER_MF_climate"                   # main index (question A)
###   index_types <- c(PLACEHOLDER_MF_climate      = "climate",
###                    PLACEHOLDER_offset          = "climate",
###                    PLACEHOLDER_micro_warming   = "climate",
###                    PLACEHOLDER_micro_velocity  = "climate",
###                    PLACEHOLDER_MF_species      = "species",
###                    PLACEHOLDER_species_index_1 = "species")
# ---- Refugia indices per plot (0-1, 1 = most refugial; made in 09a_v2) ----
# Indices of Zhou et al. (2025): column plotID + coordinate flags + indices
refugia_file <- file.path(cit_dir, paste0("Step3_Input_RefugiaIndices", method_tag, ".csv"))
# Main index (question A): the mean of the five climate-based indices at the
# plot, not rounded (09a_v2). Check: "MF_average", the value of the MF raster,
# which is the same mean rounded to 1 decimal (11 values at most).
main_index   <- "MF_average_plot"
# All indices for question B, with their type (for the figure)
index_types <- c(MF_average_plot = "climate",  # mean of the five indices below
                 MI_offset_max = "climate",  # maximum temperature offset, summer
                 MI_offset_min = "climate",  # minimum temperature offset, winter and spring
                 MI_fvomc      = "climate",  # forward velocity of microclimate change
                 MI_bvomc      = "climate",  # backward velocity of microclimate change
                 MI_warming    = "climate",  # microclimate warming magnitude
                 # Species-based (Zhou et al., submitted), 140 forest specialists
                 MF_sp_average_plot = "species",  # mean of the four indices below
                 MI_sp_pool    = "species",  # change in species pool size
                 MI_sp_sor     = "species",  # 1 - Sorensen dissimilarity
                 MI_sp_turn    = "species",  # 1 - turnover
                 MI_sp_nes     = "species")  # 1 - nestedness
# Also in refugia_file, not used here: the MF raster values (MF_average,
# MF_sp_average), the single-threshold MF (MF_threshold,
# MF_sp_threshold) and the indices of the 48 red-listed species (MF_rl_*, MI_rl_*)
### END CHANGE

# ---- Settings ----
### CHANGED (XZ 2026-12-15), change 4: choice of the canopy change measure (new).
# "difference": change in tree cover in percentage points per decade (main,
#               methods of 2026-12-07); effect per 10 percentage points per decade.
# "log_ratio" : log(cover resurvey / cover baseline) per decade (alternative,
#               De Frenne et al. 2013); effect per 0.1 per decade (about 10%
#               relative change per decade).
# For the alternative, also change out_tag so that the main output is kept.
canopy_measure <- "difference"
### CHANGED (XZ 2026-12-21), change 7: the main output is named after the EIVE
### version of the model. Before: out_tag <- ""
# out_tag is added to the names of the three saved files. "_EIVE15" = main model
# (with the EIVE 1.5 terms). Other runs, e.g. "_EIVE15_CanopyLogRatio" or
# "_NoEIVE" (with eive_terms <- character(0)). Use the same out_tag in 09d_v2.
out_tag <- "_EIVE15"
stopifnot(canopy_measure %in% c("difference", "log_ratio"))
dC_unit <- if (canopy_measure == "log_ratio") 0.1 else 10
### END CHANGE
### CHANGED (XZ 2026-12-18), change 7: soil and light terms from EIVE 1.5 (new).
# Mean indicator value (0-10) of the understorey species per survey (09c_v2):
# columns sample, n_eive, EIVE_M, EIVE_N, EIVE_R, EIVE_L.
eive_file <- file.path(cit_dir, paste0("Step3_Input_EIVE_PerSurvey", method_tag, "_EIVE15.csv"))
# Terms in the model: change per decade in the mean value for moisture (dM),
# nitrogen (dN), soil reaction (dR) and light (dL).
# character(0) = no such terms: the original model of 2026-12-07 (sensitivity;
# then set out_tag, e.g. "_NoEIVE", so that the main output is kept).
eive_terms <- c("dM", "dN", "dR", "dL")
stopifnot(all(eive_terms %in% c("dM", "dN", "dR", "dL")))
# A survey with fewer species with EIVE values than this gets no value
min_eive_species <- 5
### END CHANGE
vif_max <- 5
r_max   <- 0.7
dist_classes_km <- c(0, 5, 25, 100, 250, 500) # correlogram classes
run_matern <- FALSE # set TRUE if the correlogram shows clear autocorrelation

n_workers <- max(1, parallel::detectCores() - 10) # Changed on workstation (2026-12-16) to avoid memory problems with the E-OBS rasters
plan(multisession, workers = n_workers)

load(file.path(cit_dir, paste0("Step1_CIT_DeltaCIT_BIO5_BIO6", method_tag, ".RData")))
load(file.path(cit_dir, paste0("Step2_Partition_BIO5_BIO6", method_tag, ".RData")))
load(plot_file) # plot_data

# Plot coordinates (EU_082 latitude / longitude swapped in v3.1)
plot_xy <- plot_data[grepl("^EU_", plot_data$plotID), c("plotID", "latitude", "longitude")]
i82 <- grepl("^EU_082_", plot_xy$plotID)
plot_xy[i82, c("latitude", "longitude")] <- plot_xy[i82, c("longitude", "latitude")]

####################################################################################
#######################   1. Macroclimate warming W (E-OBS)   ######################
####################################################################################
# Plots of the analysis (both sets, so that min5 can be refitted)
pairs_all <- bind_rows(lapply(names(survey_pairs_sets), function(s)
  mutate(survey_pairs_sets[[s]], set = s)))
plots_needed <- unique(pairs_all$plotID)
pts <- plot_xy %>% filter(plotID %in% plots_needed)

# E-OBS cell of each plot; plots in a cell without data (coast) take the
# nearest cell with data within 2 cells
ref <- rast(eobs_tx_file)
eobs_years <- as.integer(format(time(ref), "%Y"))
eobs_last_year <- max(eobs_years[!is.na(eobs_years)])
ref1 <- ref[[which(eobs_years == 1990)[1]]]
cell <- cellFromXY(ref1, as.matrix(pts[, c("longitude", "latitude")]))
vals_ref <- values(ref1)[, 1]
fix <- which(is.na(vals_ref[cell]))
nb_dir <- matrix(1, 5, 5) # neighbours within 2 cells
nb_dir[3, 3] <- 0
if (length(fix)) {
  for (k in fix) {
    nb <- as.vector(adjacent(ref1, cell[k], directions = nb_dir))
    nb <- nb[!is.na(nb) & !is.na(vals_ref[nb])]
    if (length(nb)) {
      d <- distance(matrix(c(pts$longitude[k], pts$latitude[k]), 1),
                    xyFromCell(ref1, nb), lonlat = TRUE)
      cell[k] <- nb[which.min(d)]
    } else cell[k] <- NA
  }
}
pts$cell <- cell
cat("Plots without an E-OBS cell within 2 cells:", sum(is.na(cell)), "\n")
ucell <- unique(na.omit(cell))
rm(ref, ref1)

# Annual BIO5 (max of monthly mean Tmax) and BIO6 (min of monthly mean Tmin)
# per E-OBS cell; one year per task. Rasters are opened inside each worker.
annual_bio <- function(yr) {
  one <- function(file, fun) {
    r <- rast(file)
    yrs <- as.integer(format(time(r), "%Y"))
    r <- r[[which(yrs == yr)]]
    mon <- as.integer(format(time(r), "%m"))
    v <- as.matrix(terra::extract(r, ucell)) # cells x days
    ok <- !is.na(v)
    v[!ok] <- 0
    M <- outer(mon, 1:12, "==") * 1          # days x months
    n <- ok %*% M
    m <- (v %*% M) / n
    m[n < min_days_month] <- NA
    apply(m, 1, fun)                          # NA if any month is missing
  }
  data.frame(cell = ucell, year = yr,
             BIO5 = one(eobs_tx_file, max), BIO6 = one(eobs_tn_file, min))
}
t0 <- Sys.time()
eobs_annual <- bind_rows(future_lapply(eobs_first_year:eobs_last_year, annual_bio,
                                       future.packages = "terra"))
print(Sys.time() - t0)

# Warming per plot over its interval: slope of annual BIO on year, °C / decade
slope_dec <- function(y, t) {
  ok <- is.finite(y)
  if (sum(ok) < min_years_trend) return(NA_real_)
  10 * cov(y[ok], t[ok]) / var(t[ok])
}
warming <- pairs_all %>%
  distinct(plotID, year_b, year_e) %>%
  inner_join(dplyr::select(pts, plotID, cell), by = "plotID") %>%
  mutate(y0 = pmax(floor(year_b), eobs_first_year), y1 = pmin(floor(year_e), eobs_last_year),
         start_before_eobs = floor(year_b) < eobs_first_year,
         end_after_eobs = floor(year_e) > eobs_last_year)
warming <- bind_cols(warming, t(vapply(seq_len(nrow(warming)), function(i) {
  a <- eobs_annual[eobs_annual$cell == warming$cell[i] &
                     eobs_annual$year >= warming$y0[i] & eobs_annual$year <= warming$y1[i], ]
  c(W_BIO5 = slope_dec(a$BIO5, a$year), W_BIO6 = slope_dec(a$BIO6, a$year))
}, numeric(2))))
warming %>% summarise(n = n(), start_before_eobs = sum(start_before_eobs),
                      end_after_eobs = sum(end_after_eobs),
                      na_W_BIO5 = sum(is.na(W_BIO5)), na_W_BIO6 = sum(is.na(W_BIO6)))

# Optional check: E-OBS vs CHELSA trends for intervals from 1979 on
if (!is.null(chelsa_annual_file)) {
  ch <- read.csv(chelsa_annual_file)
  chk <- warming %>%
    filter(y0 >= 1979) %>%
    rowwise() %>%
    mutate(C_BIO5 = { a <- ch[ch$plotID == plotID & ch$year >= y0 & ch$year <= y1, ]
                      slope_dec(a$BIO5, a$year) },
           C_BIO6 = { a <- ch[ch$plotID == plotID & ch$year >= y0 & ch$year <= y1, ]
                      slope_dec(a$BIO6, a$year) }) %>%
    ungroup()
  print(chk %>% summarise(n = n(), r_BIO5 = cor(W_BIO5, C_BIO5, use = "complete.obs"),
                          r_BIO6 = cor(W_BIO6, C_BIO6, use = "complete.obs")))
}

####################################################################################
#########################   2. Canopy change and indices   #########################
####################################################################################
### CHANGED (XZ 2026-12-14), change 3: tree cover read from the file of 09a_v2.
### Original:
###   stopifnot(all(tree_cover_cols %in% names(plot_data)))
###   tree_cover <- plot_data %>%
###     filter(plotID %in% plots_needed) %>%
###     dplyr::select(plotID, all_of(tree_cover_cols)) %>%
###     pivot_longer(-plotID, names_to = "surveyTyp", values_to = "tree_cover") %>%
###     mutate(sample = paste(plotID, surveyTyp, sep = "_"))
tree_cover <- read.csv(tree_cover_file)
stopifnot(all(c("sample", "tree_cover") %in% names(tree_cover)), !anyDuplicated(tree_cover$sample))
### END CHANGE
canopy <- pairs_all %>%
  distinct(plotID, sample_b, sample_e, n_years) %>%
  left_join(dplyr::select(tree_cover, sample, C_b = tree_cover), by = c("sample_b" = "sample")) %>%
  left_join(dplyr::select(tree_cover, sample, C_e = tree_cover), by = c("sample_e" = "sample")) %>%
  ### CHANGED (XZ 2026-12-15), change 4: log ratio added as alternative measure.
  ### Original:
  ###   mutate(dC_dec = (C_e - C_b) / (n_years / 10)) %>%
  # dC_diff_dec: difference in percentage points per decade (methods of 2026-12-07).
  # dC_log_dec : log(C_e / C_b) per decade (De Frenne et al. 2013, SI): a relative
  #              change, so 50% -> 80% counts more than 150% -> 180%. NA when the
  #              cover of a survey is 0.
  # dC_dec     : the one used in the models (canopy_measure).
  mutate(dC_diff_dec = (C_e - C_b) / (n_years / 10),
         dC_log_dec = ifelse(C_b > 0 & C_e > 0, log(C_e / C_b) / (n_years / 10), NA),
         dC_dec = if (canopy_measure == "log_ratio") dC_log_dec else dC_diff_dec) %>%
  ### END CHANGE
  distinct(plotID, sample_b, sample_e, .keep_all = TRUE)

### CHANGED (XZ 2026-12-18), change 7: change in the EIVE values per decade (new).
# (value at the resurvey - value at the baseline) / decades, as for the canopy.
eive <- read.csv(eive_file)
stopifnot(all(c("sample", "n_eive", "EIVE_M", "EIVE_N", "EIVE_R", "EIVE_L") %in% names(eive)),
          !anyDuplicated(eive$sample))
eive[eive$n_eive < min_eive_species, c("EIVE_M", "EIVE_N", "EIVE_R", "EIVE_L")] <- NA
eive <- eive[, c("sample", "EIVE_M", "EIVE_N", "EIVE_R", "EIVE_L")]
eive_change <- pairs_all %>%
  distinct(plotID, sample_b, sample_e, n_years) %>%
  left_join(rename_with(eive, ~ paste0(.x, "_b"), -sample), by = c("sample_b" = "sample")) %>%
  left_join(rename_with(eive, ~ paste0(.x, "_e"), -sample), by = c("sample_e" = "sample")) %>%
  mutate(dM = (EIVE_M_e - EIVE_M_b) / (n_years / 10), dN = (EIVE_N_e - EIVE_N_b) / (n_years / 10),
         dR = (EIVE_R_e - EIVE_R_b) / (n_years / 10), dL = (EIVE_L_e - EIVE_L_b) / (n_years / 10)) %>%
  distinct(plotID, sample_b, sample_e, .keep_all = TRUE) %>%
  dplyr::select(plotID, sample_b, sample_e, dM, dN, dR, dL)
### END CHANGE

refugia <- read.csv(refugia_file)
stopifnot(main_index %in% names(refugia), all(names(index_types) %in% names(refugia)))
stopifnot(all(unlist(refugia[names(index_types)]) >= 0 & unlist(refugia[names(index_types)]) <= 1,
              na.rm = TRUE))

####################################################################################
##########################   3. Model data per variable   ##########################
####################################################################################
# Shapley parts (main version) and delta CIT, analysis set of step 1
parts <- ext_col_rc %>%
  filter(version %in% c("main", "min5")) %>%
  mutate(set = ifelse(version == "main", "min3", "min5")) %>%
  dplyr::select(set, plotID, variable, all_of(c("ext_cold", "ext_warm", "col_cold", "col_warm")))

model_data <- cit_change_all %>%
  filter(in_analysis) %>%
  dplyr::select(set, plotID, dataset, variable, sample_b, sample_e, year_b, year_e, n_years,
                dCIT = dCIT_dec, U) %>%
  left_join(parts, by = c("set", "plotID", "variable")) %>%
  left_join(dplyr::select(canopy, plotID, sample_b, sample_e, dC_dec),
            by = c("plotID", "sample_b", "sample_e")) %>%
  ### CHANGED (XZ 2026-12-18), change 7: EIVE terms joined (new line).
  left_join(eive_change, by = c("plotID", "sample_b", "sample_e")) %>%
  ### END CHANGE
  left_join(warming %>% dplyr::select(plotID, year_b, year_e, start_before_eobs, W_BIO5, W_BIO6),
            by = c("plotID", "year_b", "year_e")) %>%
  mutate(W = ifelse(variable == "BIO5", W_BIO5, W_BIO6)) %>%
  left_join(refugia, by = "plotID") %>%
  left_join(plot_xy, by = "plotID")

# Plots lost through missing canopy cover, warming or main index
model_data %>%
  group_by(set, variable) %>%
  ### CHANGED (XZ 2026-12-18), change 7: no_eive added. Original:
  ###   summarise(n_analysis_set = n(), no_canopy = sum(is.na(dC_dec)), no_W = sum(is.na(W)),
  ###             no_index = sum(is.na(.data[[main_index]])), .groups = "drop")
  summarise(n_analysis_set = n(), no_canopy = sum(is.na(dC_dec)), no_W = sum(is.na(W)),
            no_index = sum(is.na(.data[[main_index]])),
            no_eive = sum(is.na(dM) | is.na(dN) | is.na(dR) | is.na(dL)), .groups = "drop")
  ### END CHANGE
# Do plots without canopy data differ in the main index? (dataset and R)
model_data %>%
  filter(set == "min3", variable == "BIO5") %>%
  group_by(no_canopy = is.na(dC_dec)) %>%
  summarise(n = n(), n_datasets = n_distinct(dataset),
            R_median = median(.data[[main_index]], na.rm = TRUE), .groups = "drop")

# Centring and scaling within the data of each model. R per IQR; dC per
# 10 percentage points per decade; W in °C per decade.
prep <- function(d, index) {
  d <- d %>% filter(!is.na(dC_dec), !is.na(W), !is.na(.data[[index]]))
  ### CHANGED (XZ 2026-12-18), change 7: EIVE terms (new lines). Plots without a
  ### value are left out; each term is centred and divided by its SD (suffix _s),
  ### so its effect is per SD of the term.
  if (length(eive_terms)) d <- d %>%
      filter(if_all(all_of(eive_terms), ~ !is.na(.x))) %>%
      mutate(across(all_of(eive_terms), ~ (.x - mean(.x)) / sd(.x), .names = "{.col}_s"))
  ### END CHANGE
  iqr <- IQR(d[[index]])
  d %>% mutate(Wc = W - mean(W), W2 = Wc^2,
               Rc = (.data[[index]] - mean(.data[[index]])) / iqr,
               ### CHANGED (XZ 2026-12-15), change 4: unit depends on canopy_measure.
               ### Original:
               ###   dCc = (dC_dec - mean(dC_dec)) / 10,
               dCc = (dC_dec - mean(dC_dec)) / dC_unit,
               ### END CHANGE
               Uc = U - mean(U),
               lny = log(n_years) - mean(log(n_years)))
}
### CHANGED (XZ 2026-12-18), change 7: EIVE terms added to the formula. Original:
###   form <- function(resp) as.formula(paste(resp, "~ Wc * Rc + W2 + dCc + Uc + lny + (1 | dataset)"))
# eive_rhs: " + dM_s + dN_s + dR_s + dL_s", or "" if eive_terms is empty
eive_cols <- if (length(eive_terms)) paste0(eive_terms, "_s") else character(0)
eive_rhs <- paste(sprintf(" + %s", eive_cols), collapse = "")
form <- function(resp) as.formula(paste0(resp, " ~ Wc * Rc + W2 + dCc + Uc + lny", eive_rhs,
                                         " + (1 | dataset)"))
### END CHANGE

####################################################################################
#####################   4. Question A: primary model and checks   ##################
####################################################################################
responses <- c("dCIT", "ext_cold", "ext_warm", "col_cold", "col_warm")

coef_table <- function(m) {
  ci <- confint(m, method = "Wald", parm = "beta_")
  s <- summary(m)$coefficients
  data.frame(term = rownames(s), estimate = s[, 1], se = s[, 2],
             lo = ci[rownames(s), 1], hi = ci[rownames(s), 2],
             p = 2 * pnorm(-abs(s[, 1] / s[, 2])), row.names = NULL)
}
# VIF from the fixed-effects design (random effect ignored)
vif_fixed <- function(m) {
  X <- model.matrix(m)[, -1, drop = FALSE]
  setNames(diag(solve(cor(X))), colnames(X))
}

fits_A <- list()
res_A <- list()
for (s in c("min3", "min5")) {
  for (v in c("BIO5", "BIO6")) {
    d <- prep(filter(model_data, set == s, variable == v), main_index)
    for (resp in if (s == "min3") responses else "dCIT") {
      dd <- d[!is.na(d[[resp]]), ]
      m <- lmer(form(resp), data = dd, REML = TRUE)
      key <- paste(s, v, resp, sep = "|")
      fits_A[[key]] <- m
      res_A[[key]] <- data.frame(set = s, variable = v, response = resp, n_plots = nrow(dd),
                                 n_datasets = n_distinct(dd$dataset), coef_table(m))
    }
  }
}
res_A <- bind_rows(res_A)
# Main result: W x R (per °C/decade of warming and per IQR of the index)
### CHANGED (XZ 2026-12-16), change 5: print(width = Inf) stops with an error on a
### data frame. Original:
###   res_A %>% filter(term == "Wc:Rc") %>% print(width = Inf)
###   res_A %>% filter(set == "min3", response == "dCIT") %>% print(width = Inf)
res_A %>% filter(term == "Wc:Rc") %>% as_tibble() %>% print(n = Inf, width = Inf)
res_A %>% filter(set == "min3", response == "dCIT") %>% as_tibble() %>% print(n = Inf, width = Inf)
### END CHANGE

# ---- Collinearity ----
for (v in c("BIO5", "BIO6")) {
  d <- prep(filter(model_data, set == "min3", variable == v), main_index)
  cat("\n", v, "- correlations (|r| >", r_max, "flagged):\n")
  ### CHANGED (XZ 2026-12-18), change 7: EIVE terms added. Original:
  ###   cm <- cor(d[, c("Wc", "Rc", "dCc", "Uc", "lny")])
  cm <- cor(d[, c("Wc", "Rc", "dCc", "Uc", "lny", eive_cols)])
  ### END CHANGE
  print(round(cm, 2))
  cat("VIF (>", vif_max, "flagged):\n")
  vf <- vif_fixed(fits_A[[paste("min3", v, "dCIT", sep = "|")]])
  print(round(vf, 2))
  if (vf["Wc:Rc"] > vif_max && vf["W2"] > vif_max)
    message(v, ": W x R and W^2 cannot be separated -> report the interaction as inconclusive")
}

# ---- Residual correlogram (Moran's I by distance class) ----
# Residuals averaged per location (plots with identical coordinates);
# binary weights within each distance class; permutation p-value.
morans_correlogram <- function(res, lon, lat, breaks_km, n_perm = 499) {
  loc <- data.frame(res, key = paste(round(lon, 5), round(lat, 5)), lon, lat) %>%
    group_by(key) %>% summarise(res = mean(res), lon = first(lon), lat = first(lat), .groups = "drop")
  D <- terra::distance(as.matrix(loc[, c("lon", "lat")]), lonlat = TRUE) / 1000
  D <- as.matrix(D)
  z <- loc$res - mean(loc$res)
  I_of <- function(z, W) (length(z) / sum(W)) * sum(W * outer(z, z)) / sum(z^2)
  bind_rows(lapply(seq_len(length(breaks_km) - 1), function(k) {
    W <- (D > breaks_km[k] & D <= breaks_km[k + 1]) * 1
    diag(W) <- 0
    if (sum(W) == 0) return(NULL)
    I <- I_of(z, W)
    perm <- replicate(n_perm, I_of(sample(z), W))
    data.frame(class = paste0(breaks_km[k], "-", breaks_km[k + 1], " km"),
               n_pairs = sum(W) / 2, I = I, p = (1 + sum(abs(perm) >= abs(I))) / (n_perm + 1))
  }))
}
correlogram <- bind_rows(lapply(c("BIO5", "BIO6"), function(v) {
  m <- fits_A[[paste("min3", v, "dCIT", sep = "|")]]
  dd <- prep(filter(model_data, set == "min3", variable == v), main_index)
  data.frame(variable = v,
             morans_correlogram(residuals(m), dd$longitude, dd$latitude, dist_classes_km))
}))
print(correlogram)

# ---- Matérn check of W x R (run if the correlogram shows clear autocorrelation) ----
# The W main effect of this model is not interpreted (spatial confounding).
if (run_matern) {
  library(spaMM)
  matern_A <- bind_rows(lapply(c("BIO5", "BIO6"), function(v) {
    d <- prep(filter(model_data, set == "min3", variable == v), main_index)
    xy <- terra::project(terra::vect(d[, c("longitude", "latitude")], geom = c("longitude", "latitude"),
                                     crs = "EPSG:4326"), "EPSG:3035")
    d$x_km <- terra::crds(xy)[, 1] / 1000
    d$y_km <- terra::crds(xy)[, 2] / 1000
    ### CHANGED (XZ 2026-12-18), change 7: EIVE terms added. Original:
    ###   m <- fitme(dCIT ~ Wc * Rc + W2 + dCc + Uc + lny + (1 | dataset) + Matern(1 | x_km + y_km),
    ###              data = d, method = "REML")
    m <- fitme(as.formula(paste0("dCIT ~ Wc * Rc + W2 + dCc + Uc + lny", eive_rhs,
                                 " + (1 | dataset) + Matern(1 | x_km + y_km)")),
               data = d, method = "REML")
    ### END CHANGE
    s <- summary(m, details = FALSE, verbose = FALSE)$beta_table
    data.frame(variable = v, term = rownames(s), estimate = s[, 1], se = s[, 2], row.names = NULL)
  }))
  # Compare W x R with the primary model
  matern_A %>% filter(term == "Wc:Rc") %>%
    left_join(res_A %>% filter(set == "min3", response == "dCIT", term == "Wc:Rc") %>%
                dplyr::select(variable, estimate_lmer = estimate, se_lmer = se), by = "variable") %>%
    print()
}

####################################################################################
#####################   5. Question B: comparison of the indices   #################
####################################################################################
# The same model with R replaced by each index in turn; same plots for all
# indices of a variable (plots with all indices available). ML fits for AIC.
res_B <- bind_rows(lapply(c("BIO5", "BIO6"), function(v) {
  d0 <- filter(model_data, set == "min3", variable == v) %>%
    filter(if_all(all_of(names(index_types)), ~ !is.na(.x)))
  # Reference model without any index
  d_ref <- prep(d0, names(index_types)[1])
  ### CHANGED (XZ 2026-12-18), change 7: EIVE terms added. Original:
  ###   m0 <- lmer(dCIT ~ Wc + W2 + dCc + Uc + lny + (1 | dataset), data = d_ref, REML = FALSE)
  m0 <- lmer(as.formula(paste0("dCIT ~ Wc + W2 + dCc + Uc + lny", eive_rhs, " + (1 | dataset)")),
             data = d_ref, REML = FALSE)
  ### END CHANGE
  out <- future_lapply(names(index_types), function(ix) {
    d <- prep(d0, ix)
    m <- lmer(form("dCIT"), data = d, REML = FALSE)
    ct <- coef_table(m)
    data.frame(variable = v, index = ix, type = index_types[[ix]], n_plots = nrow(d),
               ct[ct$term %in% c("Rc", "Wc:Rc"), ], AIC = AIC(m), dAIC_vs_no_index = AIC(m) - AIC(m0))
  }, future.packages = "lme4")
  bind_rows(out)
})) %>%
  group_by(variable) %>%
  mutate(dAIC_vs_best = AIC - min(AIC)) %>%
  group_by(variable, term) %>%
  mutate(p_holm = p.adjust(p, "holm")) %>%
  ungroup()
### CHANGED (XZ 2026-12-16), change 5: n = Inf added, to print all 22 rows. Original:
###   res_B %>% filter(term == "Wc:Rc") %>% arrange(variable, dAIC_vs_best) %>% print(width = Inf)
res_B %>% filter(term == "Wc:Rc") %>% arrange(variable, dAIC_vs_best) %>%
  as_tibble() %>% print(n = Inf, width = Inf)
### END CHANGE

# Figure: W x index per IQR of the index, with 95% CI; one panel per variable
p_B <- res_B %>%
  filter(term == "Wc:Rc") %>%
  mutate(index = reorder(index, estimate)) %>%
  ggplot(aes(estimate, index, colour = type)) +
  geom_vline(xintercept = 0, linetype = 2, colour = "grey30") +
  geom_pointrange(aes(xmin = lo, xmax = hi)) +
  facet_wrap(~variable) +
  scale_colour_manual(values = c(climate = "#1B7837", species = "#762A83"), name = "Index type") +
  labs(x = "Interaction W × index (change in the ΔCIT response to 1 °C/decade of warming, per IQR of the index)",
       y = NULL) +
  theme_bw() +
  theme(panel.grid.minor = element_blank())
print(p_B)

####################################################################################
################################   6. Save   #######################################
####################################################################################
### CHANGED (XZ 2026-12-15), change 4: out_tag added to the three file names and
### canopy_measure saved. Original file names: paste0(<name>, method_tag, <extension>).
if (!is.null(fig_dir)) {
  ggsave(file.path(fig_dir, paste0("Refugia_index_comparison", method_tag, out_tag, ".png")), p_B,
         width = 20, height = 10, units = "cm", dpi = 300)
  writexl::write_xlsx(list(Question_A = res_A, Question_B = res_B, Correlogram = correlogram),
                      file.path(fig_dir, paste0("Refugia_models", method_tag, out_tag, ".xlsx")))
}
### CHANGED (XZ 2026-12-18), change 7: eive_terms and min_eive_species saved too
### (read by 09d_v2). Original first line:
###   save(warming, eobs_annual, canopy, model_data, res_A, res_B, correlogram, fits_A, canopy_measure,
save(warming, eobs_annual, canopy, model_data, res_A, res_B, correlogram, fits_A, canopy_measure,
     eive_terms, min_eive_species,
     file = file.path(cit_dir, paste0("Step3_Refugia_models", method_tag, out_tag, ".RData")))
### END CHANGE

plan(sequential)
