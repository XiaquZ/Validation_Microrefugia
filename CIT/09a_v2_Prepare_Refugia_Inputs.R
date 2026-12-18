library(dplyr)
library(tidyr)
library(terra)

####################################################################################
#   Inputs for STEP 3 (09_v2_Refugia_DeltaCIT_Models.R). Run this script first.
#
#   1. Plot coordinates of the plots of step 1, with flags for coordinates that
#      are too coarse for a 25 m raster or shared between plots.
#   2. Total tree-layer cover per survey, from veg_data (layer "T").
#   3. Microrefugia indices (MI) and multifunctionality (MF) at the plots,
#      extracted from the 25 m rasters: climate-based (Zhou et al. 2025) and
#      species-based (Zhou et al., submitted; from species distribution models).
#
#   Output (in cit_dir):
#     Step3_Input_PlotCoordinates<tag>.csv   one row per plot
#     Step3_Input_TreeCover<tag>.csv         one row per survey (sample)
#     Step3_Input_RefugiaIndices<tag>.csv    one row per plot (refugia_file of 09_v2)
####################################################################################

cit_dir    <- "I:/DATA/output/CIT/"
method_tag <- "_RawBG_Product_v2"
plot_file  <- "I:/DATA/input/forestREplot/version3.1/plot.data_forestREplot_V3.1.RData" # plot_data
veg_file   <- "I:/DATA/input/forestREplot/version3.1/veg.data_forestREplot_V3.1.RData"  # veg_data

# ---- Settings: coordinates ----
# Coordinates with this many decimals or fewer (in latitude and longitude) are
# flagged: 3 decimals = about 100 m, 2 decimals = about 1 km; a raster cell is 25 m.
max_decimals_imprecise <- 3

# ---- Settings: tree cover ----
# Sum of the cover of the tree-layer species per survey. The sum can exceed 100%
# because crowns overlap. cover_cap = NA: the sum is used as it is (default; the
# methods of 2026-12-07 do not mention a cap, and De Frenne et al. 2013 used the
# sum without a cap: median 116%, 95th percentile 255%). cover_cap = 100 caps it.
# Differences from De Frenne et al. (2013): they summed tree AND shrub species
# and used log(cover_recent / cover_old); here tree layer only and the
# difference in percentage points per decade (methods of 2026-12-07).
# Decision of 2026-12-15: no cap; the log ratio of De Frenne et al. (2013) is
# an alternative measure of canopy change in 09_v2 (canopy_measure). Both versions are saved (tree_cover_sum = sum,
# tree_cover_cap100 = capped); tree_cover is the one used in 09_v2.
cover_cap <- NA
# A single species cannot cover more than 100%: such a value is a data error
# and the survey gets no tree cover.
max_species_cover <- 100

# ---- FILL IN: 25 m index rasters, 1 =s mot refugial ----
# index   : column name in the output (used in 09_v2: main_index, index_types)
# type    : "climate" = Zhou et al. (2025), from microclimate only;
#           "species" = Zhou et al. (submitted), from the species distribution
#           models of 140 forest specialists (sp) and the 48 red-listed ones (rl)
# file    : path to the raster
# divisor : value that brings the raster to 0-1: the number of indices for a
#           single-threshold MF (a count: 0-5 climate, 0-4 species); 100 if a
#           raster is stored as 0-100
# Lines with a file that does not exist stop the script. Remove lines not used.
# Velocity indices (MI_fvomc, MI_bvomc): two versions may exist. Use the one in
# which forest cells without a climate analogue are 0 (made in MF/get0MI_vocc.R,
# as in Fig. 4c-d of Zhou et al. 2025), not the one in which they are NA.
# Check: n_NA_in_forest of these indices must be 0 in the table printed below.
# MF_average is the mean of the available indices (na.rm = TRUE), rounded to
# 1 decimal (MF/MF_average_HPC.R), so it takes 11 values at most.
index_files <- tribble(
  ~index,            ~type,     ~file,                                          ~divisor,
  # Climate-based: MF = mean / count above 0.8 of the five indices below
  "MF_average",      "climate", "G:/Output/Multifunctionality/Multifunctionality/Fig. 5b. MF_Average_5MIs_EU_25m_EPSG3035_V3_2025.tif",            1,
  "MF_threshold",    "climate", "G:/Output/Multifunctionality/Multifunctionality/Fig. 5a. MF_SingleThreshold0.8_5MIs_EU_25m_EPSG3035_V3_2025.tif",  5,
  "MI_offset_max",   "climate", "G:/Output/MicrorefugiaIndex/Offset/MI_MaxTOffset_V2.tif",            1,
  "MI_offset_min",   "climate", "G:/Output/MicrorefugiaIndex/Offset/MI_MinTOffset_V2.tif",            1,
  # Velocity: "_mergeForestMI" = forest cells without a climate analogue are 0
  "MI_fvomc",        "climate", "G:/Output/MicrorefugiaIndex/VoMC/MI_fvomc_mergeForestMI_V2.tif",     1,
  "MI_bvomc",        "climate", "G:/Output/MicrorefugiaIndex/VoMC/MI_bvomc_mergeForestMI_V2.tif",     1,
  "MI_warming",      "climate", "G:/Output/MicrorefugiaIndex/MI_microWarming_euForests_25m.tif",      1,
  # Species-based, all 140 forest specialists: MF = mean / count above 0.8 of
  # the four indices below. MI_sp_pool: log change in species pool size, cut at
  # its 5th and 95th percentile (1 = largest gain). MI_sp_sor / _turn / _nes:
  # 1 - Sorensen dissimilarity / turnover / nestedness between the current and
  # future species pool (1 = no change in composition).
  # Not used: MI_EU_beta_1_minus_beta.tif / MI_EU_RedList_beta_1_minus_beta.tif,
  # the three beta indices as one 3-layer raster (the files below are its layers,
  # SDMs/SeparateSaveRasterStacks.R), and the MF with threshold 0.6 (supplement).
  "MF_sp_average",   "species", "G:/SDMs/Multifunctionality_140species/MF_average_4MIs_AllSpecies_v2.tif",            1,
  "MF_sp_threshold", "species", "G:/SDMs/Multifunctionality_140species/MF_threshold_count_08_4MIs_AllSpecies_v2.tif", 4,
  "MI_sp_pool",      "species", "G:/SDMs/MicrorefugiaIndex_SDM_140species/EU_AllSpeciesPoolsize_logRatio_MI_v2.tif",  1,
  "MI_sp_sor",       "species", "G:/SDMs/MicrorefugiaIndex_SDM_140species/MI_EU_beta_sorensen.tif",                   1,
  "MI_sp_turn",      "species", "G:/SDMs/MicrorefugiaIndex_SDM_140species/MI_EU_beta__simpson_turnover.tif",          1, # two underscores in the file name
  "MI_sp_nes",       "species", "G:/SDMs/MicrorefugiaIndex_SDM_140species/MI_EU_beta_nestedness_loss.tif",            1,
  # Species-based, 48 red-listed species (same indices)
  "MF_rl_average",   "species", "G:/SDMs/Multifunctionality_RedList/MF_average_4MIs_RedList_v2.tif",                  1,
  "MF_rl_threshold", "species", "G:/SDMs/Multifunctionality_RedList/MF_threshold_count_08_4MIs_RL_v2.tif",            4,
  "MI_rl_pool",      "species", "G:/SDMs/MicrorefugiaIndex_SDM_RedList/EU_RLSpeciesPoolsize_logRatio_MI_v2.tif",      1,
  "MI_rl_sor",       "species", "G:/SDMs/MicrorefugiaIndex_SDM_RedList/MI_EU_redlist_beta_sorensen.tif",              1,
  "MI_rl_turn",      "species", "G:/SDMs/MicrorefugiaIndex_SDM_RedList/MI_EU_redlist_beta_simpson_turnover.tif",      1,
  "MI_rl_nes",       "species", "G:/SDMs/MicrorefugiaIndex_SDM_RedList/MI_EU_redlist_beta_nestedness_loss.tif",       1
)
stopifnot(all(index_files$type %in% c("climate", "species")))
# ---- Settings: plots outside the forest mask of the rasters ----
# The rasters have values in forest cells only. mask_index is the index that
# defines "forest": it must have a value in EVERY forest cell. Do not use a
# velocity index (no value where no climate analogue was found within 75 km) or
# a species-based index (no value where the species pool is empty).
mask_index <- "MI_offset_max"
# A plot in a cell that is not forest takes the nearest forest cell within this
# distance; 0 = no search (default: the plot gets no index). All indices are then
# read from that same cell, so a missing value of a velocity or species-based
# index in a forest cell is never replaced by the value of a neighbouring cell.
# The methods of 2026-12-07 have no such rule for the refugia indices: TO DECIDE
# WITH THE SUPERVISORS. Stored per plot: in_forest_mask, shift_m.
max_shift_m <- 0

load(file.path(cit_dir, paste0("Step1_CIT_DeltaCIT_BIO5_BIO6", method_tag, ".RData")))
load(plot_file) # plot_data
load(veg_file)  # veg_data

pairs_all <- bind_rows(lapply(names(survey_pairs_sets), function(s)
  mutate(survey_pairs_sets[[s]], set = s)))
plots_needed <- unique(pairs_all$plotID)
samples_needed <- unique(c(pairs_all$sample_b, pairs_all$sample_e))

####################################################################################
############################   1. Plot coordinates   ###############################
####################################################################################
# EU_082: latitude / longitude swapped in v3.1
plots <- plot_data %>%
  filter(plotID %in% plots_needed) %>%
  dplyr::select(plotID, latitude, longitude)
i82 <- grepl("^EU_082_", plots$plotID)
plots[i82, c("latitude", "longitude")] <- plots[i82, c("longitude", "latitude")]
stopifnot(nrow(plots) == length(plots_needed), !anyDuplicated(plots$plotID),
          !anyNA(plots$latitude), !anyNA(plots$longitude),
          all(plots$latitude > 35 & plots$latitude < 72),
          all(plots$longitude > -11 & plots$longitude < 35))

# Number of decimals of a coordinate (trailing zeros dropped)
n_decimals <- function(x) {
  s <- sub("0+$", "", formatC(x, digits = 8, format = "f"))
  nchar(sub("^.*\\.", "", s))
}
plots <- plots %>%
  mutate(dataset = cit_change_all$dataset[match(plotID, cit_change_all$plotID)],
         coord_decimals = pmin(n_decimals(latitude), n_decimals(longitude))) %>%
  group_by(latitude, longitude) %>%
  mutate(n_plots_same_coord = n()) %>%
  ungroup() %>%
  mutate(coord_imprecise = coord_decimals <= max_decimals_imprecise,
         coord_shared = n_plots_same_coord > 1,
         coord_flag = coord_imprecise | coord_shared)
stopifnot(!anyNA(plots$dataset))

# Coordinates in the projection of the rasters (ETRS89-LAEA, EPSG:3035)
xy <- project(vect(plots, geom = c("longitude", "latitude"), crs = "EPSG:4326"), "EPSG:3035")
plots$x_3035 <- crds(xy)[, 1]
plots$y_3035 <- crds(xy)[, 2]

cat("Plots:", nrow(plots), "\n")
plots %>% summarise(imprecise = sum(coord_imprecise), shared = sum(coord_shared),
                    flagged = sum(coord_flag), datasets_with_flag = n_distinct(dataset[coord_flag]))
plots %>% filter(coord_flag) %>%
  group_by(dataset) %>%
  summarise(n_flagged = n(), imprecise = sum(coord_imprecise), shared = sum(coord_shared),
            .groups = "drop") %>%
  arrange(desc(n_flagged)) %>% print(n = Inf)

####################################################################################
###########################   2. Total tree-layer cover   ##########################
####################################################################################
# One value per survey: the sum of the cover (%) of all species in layer "T".
# No value (NA) when the survey has no tree-layer record, when any tree-layer
# species has no cover (9999), or when a species has a cover above 100%.
# A survey without tree-layer records cannot be told from a survey without
# trees, so it is not set to 0.
tree_cover <- veg_data %>%
  filter(sample %in% samples_needed, layer == "T") %>%
  group_by(sample) %>%
  summarise(n_tree_species = n(),
            n_no_cover = sum(is.na(abundance) | abundance == 9999),
            n_error = sum(abundance > max_species_cover & abundance != 9999, na.rm = TRUE),
            tree_cover_sum = sum(abundance[abundance != 9999], na.rm = TRUE),
            .groups = "drop") %>%
  right_join(data.frame(sample = samples_needed), by = "sample") %>%
  mutate(n_tree_species = coalesce(n_tree_species, 0L),
         status = case_when(n_tree_species == 0 ~ "no tree-layer record",
                            n_error > 0 ~ "species cover above 100%",
                            n_no_cover > 0 ~ "cover not recorded (9999)",
                            TRUE ~ "ok"),
         tree_cover_sum = ifelse(status == "ok", tree_cover_sum, NA),
         above_100 = tree_cover_sum > 100,
         tree_cover_cap100 = pmin(tree_cover_sum, 100),
         tree_cover = if (is.na(cover_cap)) tree_cover_sum else pmin(tree_cover_sum, cover_cap)) %>%
  dplyr::select(sample, tree_cover, tree_cover_sum, tree_cover_cap100, above_100,
                n_tree_species, status) %>%
  arrange(sample)

print(table(tree_cover$status))
cat("Surveys with a sum above 100%:", sum(tree_cover$above_100, na.rm = TRUE), "of",
    sum(tree_cover$status == "ok"), "\n")
print(filter(tree_cover, status == "species cover above 100%"))
# Plots (set min3) with tree cover in both surveys of their pair
survey_pairs_sets$min3 %>%
  mutate(both = sample_b %in% tree_cover$sample[tree_cover$status == "ok"] &
           sample_e %in% tree_cover$sample[tree_cover$status == "ok"]) %>%
  summarise(n_plots = n(), with_tree_cover = sum(both), without = sum(!both))

####################################################################################
##########################   3. Refugia indices at the plots   #####################
####################################################################################
stopifnot(!anyDuplicated(index_files$index))
missing_files <- index_files$file[!file.exists(index_files$file)]
if (length(missing_files)) stop("Raster not found:\n", paste(missing_files, collapse = "\n"))

stopifnot(mask_index %in% index_files$index)

# Location at which each plot is read: its own cell if that is forest in the
# raster of mask_index, else (max_shift_m > 0) the centre of the nearest forest
# cell within max_shift_m. Coordinates in the projection of that raster.
r_mask <- rast(index_files$file[index_files$index == mask_index])
p_mask <- project(vect(plots, geom = c("longitude", "latitude"), crs = "EPSG:4326"), crs(r_mask))
read_xy <- crds(p_mask)
in_mask <- !is.na(terra::extract(r_mask, p_mask, ID = FALSE)[, 1])
shift_m <- ifelse(in_mask, 0, NA_real_)
if (max_shift_m > 0) {
  for (k in which(!in_mask)) {
    win <- crop(r_mask, ext(buffer(p_mask[k], max_shift_m + max(res(r_mask)))))
    cells <- which(!is.na(values(win)[, 1]))
    if (!length(cells)) next
    cxy <- xyFromCell(win, cells)
    d <- sqrt((cxy[, 1] - read_xy[k, 1])^2 + (cxy[, 2] - read_xy[k, 2])^2)
    if (min(d) <= max_shift_m) {
      shift_m[k] <- min(d)
      read_xy[k, ] <- cxy[which.min(d), ]
    }
  }
}
read_pts <- vect(read_xy, type = "points", crs = crs(r_mask))
cat("Plots outside the forest mask:", sum(!in_mask), "of", length(in_mask),
    "| moved to a forest cell within", max_shift_m, "m:", sum(!in_mask & !is.na(shift_m)), "\n")

# All indices at that location; plots that are not in a forest cell get NA
refugia <- plots %>% mutate(in_forest_mask = in_mask, shift_m = shift_m)
for (i in seq_len(nrow(index_files))) {
  r <- rast(index_files$file[i])
  if (nlyr(r) > 1) stop("More than one layer in ", index_files$file[i])
  v <- terra::extract(r, project(read_pts, crs(r)), ID = FALSE)[, 1] / index_files$divisor[i]
  v[is.na(shift_m)] <- NA
  refugia[[index_files$index[i]]] <- v
  cat(index_files$index[i], "done\n")
}

# Unrounded average MF at the plots: the mean of the extracted indices. The MF
# rasters are rounded to 1 decimal (MF/MF_average_HPC.R), so they take 11 values
# at most. <MF>_plot is the same mean without rounding and is used as index in
# 09_v2; the raster value is kept as a check. NA when any component is missing
# (the velocity indices must be the version with 0 in forest cells without a
# climate analogue, see index_files).
mf_parts <- list(
  MF_average    = c("MI_offset_max", "MI_offset_min", "MI_fvomc", "MI_bvomc", "MI_warming"),
  MF_sp_average = c("MI_sp_pool", "MI_sp_sor", "MI_sp_turn", "MI_sp_nes"),
  MF_rl_average = c("MI_rl_pool", "MI_rl_sor", "MI_rl_turn", "MI_rl_nes"))
mf_parts <- mf_parts[sapply(mf_parts, function(p) all(p %in% index_files$index))]
for (mf in names(mf_parts)) {
  new <- paste0(mf, "_plot")
  refugia[[new]] <- rowMeans(refugia[mf_parts[[mf]]])
  index_files <- bind_rows(index_files, tibble(
    index = new, type = index_files$type[index_files$index == mf_parts[[mf]][1]],
    file = NA_character_, divisor = 1))
  # Check against the raster: a difference above 0.05 (the rounding) means that
  # the raster was not made from these index rasters (e.g. other velocity version)
  if (mf %in% names(refugia)) {
    d <- abs(refugia[[new]] - refugia[[mf]])
    cat(new, "vs raster", mf, ": r =", round(cor(refugia[[new]], refugia[[mf]], use = "complete.obs"), 3),
        "| largest difference:", round(max(d, na.rm = TRUE), 3),
        "| plots with a difference above 0.051:", sum(d > 0.051, na.rm = TRUE),
        "| distinct values:", n_distinct(na.omit(refugia[[mf]])), "(raster),",
        n_distinct(na.omit(round(refugia[[new]], 6))), "(plot mean)\n")
  }
}

# Check per index. Every index must lie between 0 and 1 (1 = most refugial).
# n_at_0 / n_at_1: the indices are cut at 0 and 1 (positive maximum offsets = 0;
# velocities, warming and the change in species pool size are cut at their 5th
# and 95th percentile), so many plots can share the end values. IQR = 0 means
# the index cannot be scaled in 09_v2.
# n_NA: plots without a value. n_NA_in_forest: of these, plots that lie in a
# forest cell, so the value is missing in the index itself (velocity: no climate
# analogue within 75 km; species-based: current and future species pool empty).
index_check <- bind_rows(lapply(index_files$index, function(ix) {
  v <- refugia[[ix]]
  data.frame(index = ix, type = index_files$type[index_files$index == ix],
             n_plots = length(v), n_NA = sum(is.na(v)),
             n_NA_in_forest = sum(is.na(v) & !is.na(refugia$shift_m)),
             min = min(v, na.rm = TRUE), median = median(v, na.rm = TRUE),
             max = max(v, na.rm = TRUE), IQR = IQR(v, na.rm = TRUE),
             n_at_0 = sum(v == 0, na.rm = TRUE), n_at_1 = sum(v == 1, na.rm = TRUE))
}))
print(index_check)
stopifnot(all(index_check$min >= 0), all(index_check$max <= 1))
if (any(index_check$IQR == 0)) warning("Index with IQR = 0: ",
                                       paste(index_check$index[index_check$IQR == 0], collapse = ", "))
cat("Plots with all indices:", sum(complete.cases(refugia[index_files$index])), "of", nrow(refugia), "\n")
for (ty in unique(index_files$type)) {
  ix <- index_files$index[index_files$type == ty]
  cat("Plots with all", ty, "indices:", sum(complete.cases(refugia[ix])), "of", nrow(refugia), "\n")
}
# Lines for index_types in 09_v2 (question B uses the plots with all indices listed there)
cat(paste0(index_files$index, ' = "', index_files$type, '"', collapse = ",\n"), "\n")
# Missing values per dataset (velocity: check how cells without analogue are stored)
refugia %>%
  group_by(dataset) %>%
  summarise(n = n(), across(all_of(index_files$index), ~ sum(is.na(.x))), .groups = "drop") %>%
  filter(if_any(all_of(index_files$index), ~ .x > 0)) %>% print(n = Inf, width = Inf)
# Correlations between the indices at the plots
print(round(cor(refugia[index_files$index], use = "pairwise.complete.obs"), 2))

####################################################################################
################################   4. Save   #######################################
####################################################################################
write.csv(plots, file.path(cit_dir, paste0("Step3_Input_PlotCoordinates", method_tag, ".csv")),
          row.names = FALSE)
write.csv(tree_cover, file.path(cit_dir, paste0("Step3_Input_TreeCover", method_tag, ".csv")),
          row.names = FALSE)
# plotID, the coordinate flags and the indices (refugia_file of 09_v2)
refugia %>%
  dplyr::select(plotID, coord_decimals, n_plots_same_coord, coord_imprecise, coord_shared,
                coord_flag, in_forest_mask, shift_m, all_of(index_files$index)) %>%
  write.csv(file.path(cit_dir, paste0("Step3_Input_RefugiaIndices", method_tag, ".csv")),
            row.names = FALSE)
