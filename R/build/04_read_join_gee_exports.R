# ------------------------------------------------------------
# Configuration is read from environment variables (~/.Renviron;
# see .Renviron.example in the repo root). Defaults reproduce the
# original folder layout under ~/Downloads.
# ------------------------------------------------------------
DATA_ROOT   <- Sys.getenv("SYRIA_DATA_ROOT", unset = path.expand("~/Downloads"))
GDRIVE_ROOT <- Sys.getenv("GDRIVE_ROOT",     unset = path.expand("~/Google Drive/My Drive"))

library(tidyverse)
library(readr)
library(fs)

base_dir <- GDRIVE_ROOT
save_dir <- file.path(DATA_ROOT, "/Syria")

dir_create(save_dir)

# -------------------------------------------------
# FIND SENTINEL + FIRE EXPORT FOLDERS
# -------------------------------------------------
folders <- dir_ls(base_dir, type = "directory")

sentinel_folders <- folders[
  str_detect(
    path_file(folders),
    regex("^Syria_Sentinel_Fire_admin1_admin2_admin3_daily", ignore_case = TRUE)
  )
]

fire_folders <- folders[
  str_detect(
    path_file(folders),
    regex("^Syria_FIRE_long_archive_admin1_admin2_admin3_daily", ignore_case = TRUE)
  )
]

message("Sentinel folders: ", length(sentinel_folders))
message("Fire folders: ", length(fire_folders))

all_folders <- c(sentinel_folders, fire_folders)

# -------------------------------------------------
# FIND CSV FILES DIRECTLY INSIDE THOSE FOLDERS
# -------------------------------------------------
csv_files <- map(all_folders, ~ dir_ls(.x, type = "file", glob = "*.csv")) |>
  unlist()

message("Total CSV files: ", length(csv_files))

if (length(csv_files) == 0) {
  stop("No CSV files found inside matched Sentinel or Fire folders.")
}

# -------------------------------------------------
# READ + TAG FILES
# -------------------------------------------------
read_one <- function(f) {
  message("Reading: ", basename(f))

  x <- read_csv(f, show_col_types = FALSE)

  fname <- str_to_lower(basename(f))
  folder_name <- basename(dirname(f))

  x |>
    mutate(
      source_file = basename(f),
      source_folder = folder_name,

      admin_level = case_when(
        "admin_level" %in% names(x) ~ as.character(.data$admin_level),
        str_detect(fname, "subdistrict") ~ "subdistrict",
        str_detect(fname, "district") ~ "district",
        str_detect(fname, "province") ~ "province",
        TRUE ~ NA_character_
      ),

      dataset = case_when(
        str_detect(fname, "s5p_no2") ~ "S5P_NO2",
        str_detect(fname, "s5p_co") ~ "S5P_CO",
        str_detect(fname, "s5p_so2") ~ "S5P_SO2",
        str_detect(fname, "s5p_o3") ~ "S5P_O3",
        str_detect(fname, "s5p_ch4") ~ "S5P_CH4",
        str_detect(fname, "s5p_hcho") ~ "S5P_HCHO",
        str_detect(fname, "fires_modis_terra") ~ "MODIS_Terra",
        str_detect(fname, "fires_modis_aqua") ~ "MODIS_Aqua",
        str_detect(fname, "fires_viirs_snpp") ~ "VIIRS_SNPP",
        str_detect(fname, "fires_viirs_noaa20") ~ "VIIRS_NOAA20",
        TRUE ~ NA_character_
      )
    )
}

all_daily <- map_dfr(csv_files, read_one)

# -------------------------------------------------
# SPLIT ADMIN LEVELS
# -------------------------------------------------
province_daily <- all_daily |> filter(admin_level == "province")
district_daily <- all_daily |> filter(admin_level == "district")
subdistrict_daily <- all_daily |> filter(admin_level == "subdistrict")

sentinel_daily <- all_daily |>
  filter(str_detect(dataset, "^S5P"))

fire_daily <- all_daily |>
  filter(str_detect(dataset, "MODIS|VIIRS"))

# -------------------------------------------------
# SAVE
# -------------------------------------------------
saveRDS(all_daily, file.path(save_dir, "syria_all_sentinel_fire_daily.rds"))
saveRDS(province_daily, file.path(save_dir, "syria_province_daily.rds"))
saveRDS(district_daily, file.path(save_dir, "syria_district_daily.rds"))
saveRDS(subdistrict_daily, file.path(save_dir, "syria_subdistrict_daily.rds"))
saveRDS(sentinel_daily, file.path(save_dir, "syria_sentinel_daily.rds"))
saveRDS(fire_daily, file.path(save_dir, "syria_fire_daily.rds"))

# -------------------------------------------------
# CHECKS
# -------------------------------------------------
count(all_daily, admin_level, dataset)
count(fire_daily, admin_level, dataset)
count(sentinel_daily, admin_level, dataset)
