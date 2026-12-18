library(curl)  # version 5.0 or later (multi_download)
library(terra)

####################################################################################
#   Climate data for STEP 3: E-OBS daily maximum (tx) and minimum (tn)
#   temperature, 0.1 degree (about 10 km), from 1950 on. Run this script once,
#   before 09_v2_Refugia_DeltaCIT_Models.R.
#
#   1. Downloads the two NetCDF files (about 5 GB each, 10 GB together). No
#      account is needed. If the download stops, run the script again: it
#      continues where it stopped, and complete files are not downloaded again.
#   2. Checks that the files are complete and can be read.
#
#   09_v2 computes the annual BIO5 and BIO6 and the warming per plot from these
#   files (its section 1). Set the same eobs_dir and eobs_version there.
#
#   Source: https://surfobs.climate.copernicus.eu/dataaccess/access_eobs.php
#   Use: non-commercial research and education only. Acknowledgement asked for
#   by the providers: "We acknowledge the E-OBS dataset from the EU-FP6 project
#   UERRA (https://www.uerra.eu) and the Copernicus Climate Change Service, and
#   the data providers in the ECA&D project (https://www.ecad.eu)". The page
#   above also gives the paper to cite. Report the version in the Methods.
####################################################################################

# Folder for the files: hard drive G: of the lab workstation (needs at least 11 GB
# free; C: is not allowed there and I: is too full).
eobs_dir     <- "G:/WP3_Validation/DATA/E-OBS"
eobs_version <- "34.0e" # released October 2026, data until 2026-06-30

base_url <- "https://knmi-ecad-assets-prd.s3.amazonaws.com/ensembles/data/Grid_0.1deg_reg_ensemble"
eobs_files <- paste0(c("tx", "tn"), "_ens_mean_0.1deg_reg_v", eobs_version, ".nc")
urls  <- file.path(base_url, eobs_files)
paths <- file.path(eobs_dir, eobs_files)

####################################################################################
#################################   1. Download   ##################################
####################################################################################
dir.create(eobs_dir, recursive = TRUE, showWarnings = FALSE)
stopifnot(dir.exists(eobs_dir))

# Size of each file on the server (bytes), used to check the download
size_server <- vapply(urls, function(u) {
  h <- curl_fetch_memory(u, handle = new_handle(nobody = TRUE))
  if (h$status_code != 200) stop("File not found on the server (check eobs_version): ", u)
  as.numeric(parse_headers_list(h$headers)[["content-length"]])
}, numeric(1), USE.NAMES = FALSE)

is_complete <- function() !is.na(file.size(paths)) & file.size(paths) == size_server

todo <- which(!is_complete())
if (length(todo)) {
  cat("Downloading", length(todo), "file(s),", round(sum(size_server[todo]) / 1e9, 1),
      "GB in total\n")
  # One file after the other; an incomplete file is continued (resume = TRUE)
  for (i in todo) {
    res <- multi_download(urls[i], paths[i], resume = TRUE, progress = TRUE)
    if (!isTRUE(res$success)) stop("Download stopped (", res$error,
                                   "). Run the script again to continue.")
  }
} else cat("Both files are already complete, nothing to download\n")

if (!all(is_complete())) stop("File size differs from the server: ",
                              paste(paths[!is_complete()], collapse = ", "),
                              ". Delete the file and run the script again.")

####################################################################################
##################################   2. Checks   ###################################
####################################################################################
# Per file: first and last day, missing days in the series, and the mean over
# Europe (°C) of one July and one January day (plausibility)
checks <- do.call(rbind, lapply(paths, function(f) {
  r <- rast(f)
  d <- as.Date(time(r))
  day_mean <- function(day) round(global(r[[which(d == as.Date(day))]], "mean", na.rm = TRUE)[1, 1], 1)
  data.frame(file = basename(f), size_GB = round(file.size(f) / 1e9, 2), n_days = nlyr(r),
             first_day = min(d), last_day = max(d),
             n_days_missing = as.integer(max(d) - min(d)) + 1L - length(unique(d)),
             mean_2000_07_15 = day_mean("2000-07-15"),
             mean_2000_01_15 = day_mean("2000-01-15"))
}))
print(checks)
stopifnot(all(checks$first_day == as.Date("1950-01-01")), all(checks$n_days_missing == 0),
          all(checks$last_day >= as.Date("2023-12-31"))) # last resurvey: 2023
cat("E-OBS files are ready. Now run 09_v2 with eobs_dir = \"", eobs_dir, "\"\n", sep = "")
