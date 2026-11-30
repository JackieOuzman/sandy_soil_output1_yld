# 04b_Neat_data_Wharminda_Bonanza_26.R
# Cleans the 2026 Excel data files for site 7: long format, one 'data' sheet per event,
# kg/ha for biomass, raw sheets kept alongside, pt_ids checked against the neat shapefiles.
library(tidyverse)
library(readxl)
library(writexl)
library(sf)

# ---- A. SETTINGS ----
root      <- "H:/Output-1"
site_dir  <- "7.Wharminda_Bonanza"
site_name <- "Wharminda_Bonanza"
yy        <- "26"
epsg      <- 7854

shp_dir  <- file.path(root, site_dir, "4.Sampling", "2.InSeason", yy, "shapefile_neat_jackie")   # neat shapefiles (from 04a)
data_dir <- file.path(root, site_dir, "7.In_Season_data", yy, "data_neat_jackie")                # neat Excel files go here
dir.create(data_dir, showWarnings = FALSE, recursive = TRUE)

# xlsx_in is relative to the SITE folder.
# Establishment: 4 rows x 0.5 m count length, 0.25 m row spacing (field notes: 250 mm). Count length 0.5 m is ASSUMED.
# Flowering: 4 rows x 0.5 m x 0.25 m = 0.5 m2 (field notes: 4 x 50 cm rows, 2 m of crop row, 250 mm spacing).
events <- tribble(
  ~event,              ~date,        ~xlsx_in,                                                                             ~sheet,             ~rows_cut, ~length_cut_m, ~row_spacing_m, ~cut_area_m2,
  "Establishment",     "2026-06-09", "7.In_Season_data/26/Emergence/ACTUAL/RawData/Emergence_Points_BON_2026_ALL.xlsx",     "Sheet1",           4,         0.5,           0.25,           0.5,
  "Biomass_flowering", "2026-08-31", "7.In_Season_data/26/Biomass/BON_Biomass_2026_Field_notes_310826.xlsx",                "Bonanza_BM310826", 4,         0.5,           0.25,           0.5
)
# no Harvest row yet (no 2026 harvest data)

# ---- B. FUNCTIONS ----
get_path <- function(i) file.path(root, site_dir, events$xlsx_in[i])

add_meta <- function(df, i) {
  df %>% mutate(event = events$event[i], year = 2000 + as.integer(yy),
                date_collected = as.Date(events$date[i]),
                rows_cut = events$rows_cut[i], length_cut_m = events$length_cut_m[i],
                row_spacing_m = events$row_spacing_m[i], cut_area_m2 = events$cut_area_m2[i])
}

num <- function(x) suppressWarnings(as.numeric(x))     # text such as "NA" becomes NA

dat <- list(); extra <- list()

# ---- C. ESTABLISHMENT ----
est_raw <- read_excel(get_path(1), sheet = events$sheet[1]) %>%
  mutate(across(c(Row1:Row4, X, Y), num), pt_id = as.integer(pt_id))
counts <- as.matrix(est_raw[, c("Row1", "Row2", "Row3", "Row4")])

# any point with a blank count (the mean uses the rows that were counted)
est_raw %>% filter(if_any(Row1:Row4, is.na)) %>% select(pt_id, Row1:Row4, notes) %>% print()
n_rows <- rowSums(!is.na(counts))

est_wide <- est_raw %>%
  select(pt_id, trt_dsc, cluster, Row1:Row4, any_of("notes")) %>%
  rename(count_row1 = Row1, count_row2 = Row2, count_row3 = Row3, count_row4 = Row4) %>%
  mutate(count_total  = rowSums(counts, na.rm = TRUE),
         count_mean   = count_total / n_rows,
         count_sd     = sqrt(rowSums((counts - count_mean)^2, na.rm = TRUE) / n_rows),     # population SD
         count_cv_pct = ifelse(count_mean > 0, count_sd / count_mean * 100, NA),
         Establishment      = count_mean / (events$row_spacing_m[1] * events$length_cut_m[1]),   # plants per m2
         `Establishment CV` = count_cv_pct) %>%
  add_meta(1)

message("establishment points: ", nrow(est_wide), " (expect 106)")
message("establishment mean plants/m2: ", round(mean(est_wide$Establishment, na.rm = TRUE), 1))

# check: xlsx coordinates vs the neat shapefile, by pt_id (expect 0)
shp_est <- st_read(file.path(shp_dir, paste0(site_name, "_Establishment_", yy, "_pts_", epsg, ".shp")), quiet = TRUE)
shp_xy  <- tibble(pt_id = shp_est$pt_id, sx = st_coordinates(shp_est)[, 1], sy = st_coordinates(shp_est)[, 2])
loc <- est_raw %>% select(pt_id, X, Y) %>% left_join(shp_xy, by = "pt_id") %>%
  mutate(dist_m = sqrt((X - sx)^2 + (Y - sy)^2))
message("establishment location max distance xlsx vs shapefile (m): ", round(max(loc$dist_m, na.rm = TRUE), 3))
message("establishment points more than 1 m from the shapefile: ", sum(loc$dist_m > 1, na.rm = TRUE), " (expect 0)")

dat$Establishment <- est_wide %>%
  select(pt_id, event, year, date_collected, Establishment, `Establishment CV`,
         rows_cut, length_cut_m, row_spacing_m, cut_area_m2) %>%
  pivot_longer(c(Establishment, `Establishment CV`), names_to = "variable", values_to = "value") %>%
  mutate(units = ifelse(variable == "Establishment", "plants_m2", "%"), .after = value) %>%
  arrange(pt_id, match(variable, c("Establishment", "Establishment CV")))
extra$Establishment <- list(raw_counts = est_wide)

# ---- D. BIOMASS AT FLOWERING (field notes sheet) ----
flo_wide <- read_excel(get_path(2), sheet = events$sheet[2], range = cell_cols("A:H")) %>%
  setNames(c("pt_id", "treat_desc", "cluster", "visited", "ndvi", "notes", "dry_weight_g", "biomass_t_ha_sheet")) %>%
  filter(!is.na(num(pt_id))) %>%
  mutate(pt_id = as.integer(pt_id), across(c(ndvi, dry_weight_g, biomass_t_ha_sheet), num)) %>%
  add_meta(2)

message("flowering points: ", nrow(flo_wide), " (expect 36)")
message("flowering t/ha max difference vs sheet: ",
        round(max(abs(flo_wide$dry_weight_g / (flo_wide$cut_area_m2 * 100) - flo_wide$biomass_t_ha_sheet)), 6))

# check: flowering treatments and clusters equal the Establishment ones at the same pt_id (expect 0)
trt_chk <- flo_wide %>% left_join(est_raw %>% select(pt_id, trt_dsc, cluster), by = "pt_id", suffix = c("", "_est"))
message("flowering treatment mismatches vs Establishment: ", sum(trt_chk$treat_desc != trt_chk$trt_dsc, na.rm = TRUE), " (expect 0)")
message("flowering cluster mismatches vs Establishment: ", sum(trt_chk$cluster != trt_chk$cluster_est, na.rm = TRUE), " (expect 0)")

dat$Biomass_flowering <- flo_wide %>%
  mutate(Biomass_flowering = dry_weight_g / cut_area_m2 * 10) %>%     # g/m2 x 10 = kg/ha
  select(pt_id, event, year, date_collected, Biomass_flowering, rows_cut, length_cut_m, row_spacing_m, cut_area_m2) %>%
  pivot_longer(Biomass_flowering, names_to = "variable", values_to = "value") %>%
  mutate(units = "kg/ha", .after = value) %>%
  arrange(pt_id)
extra$Biomass_flowering <- list(raw_weights = flo_wide)

# ---- E. CHECKS ----
shp_ids <- function(ev) st_read(file.path(shp_dir, paste0(site_name, "_", ev, "_", yy, "_pts_", epsg, ".shp")),
                                quiet = TRUE)$pt_id
for (ev in names(dat)) stopifnot(setequal(dat[[ev]]$pt_id, shp_ids(ev)))      # pt_ids match the shapefile

# ---- F. WRITE AND SUMMARISE ----
for (ev in names(dat)) {
  f <- file.path(data_dir, paste0(site_name, "_", ev, "_", yy, ".xlsx"))
  write_xlsx(c(list(data = dat[[ev]]), extra[[ev]]), f)
  message("written: ", f)
}

tibble(Site = site_name, Year = 2000 + as.integer(yy), Event = names(dat),
       Date_collected = events$date, n_rows = map_int(dat, nrow),
       n_points = map_int(dat, ~ n_distinct(.x$pt_id)),
       xlsx_target = paste0(site_name, "_", names(dat), "_", yy, ".xlsx"))

# ---- G. COMBINE ALL 2026 EVENTS INTO ONE FILE, ONE SHEET ----
files <- list.files(data_dir, full.names = TRUE,
                    pattern = paste0("^", site_name, "_(Establishment|Biomass_flowering|Harvest)_", yy, "\\.xlsx$"))

all_data <- map(files, ~ read_excel(.x, sheet = "data")) %>%
  bind_rows() %>%
  mutate(site = site_name, date_collected = as.Date(date_collected),
         comment = case_when(
           event == "Establishment" & pt_id == 56                   ~ "Wind damage (sheet note). Counts from Emergence_Points_BON_2026_ALL.xlsx",
           variable == "Establishment" & !is.na(value) & value == 0 ~ "Zero plants in all 4 rows (as recorded)",
           variable == "Establishment CV" & is.na(value)            ~ "CV not defined: no plants counted",
           event == "Establishment"                                 ~ "Counts from Emergence_Points_BON_2026_ALL.xlsx (all 106 points; the shapefile visited flag says No for 50 points but they have counts). Count length 0.5 m and spacing 0.25 m: length ASSUMED, to confirm.",
           event == "Biomass_flowering"                             ~ "Cut = 4 x 50 cm rows at 250 mm spacing = 0.5 m2 (field notes). Dry weight assumed net of bag. Locations = Plan2 plan points.",
           TRUE ~ "")) %>%
  select(site, year, event, pt_id, date_collected, variable, value, units,
         rows_cut, length_cut_m, row_spacing_m, cut_area_m2, comment)

stopifnot(!anyDuplicated(all_data[c("event", "pt_id", "variable")]))
message("combined rows: ", nrow(all_data), " (expect 248)")

write_xlsx(list(data = all_data),
           file.path(data_dir, paste0(site_name, "_All_sampling_results_", yy, ".xlsx")))

# read back what was written: counts and ranges by event, variable and units
read_excel(file.path(data_dir, paste0(site_name, "_All_sampling_results_", yy, ".xlsx")), sheet = "data") %>%
  group_by(event, variable, units) %>%
  summarise(n = n(), mean = round(mean(value, na.rm = TRUE), 1),
            min = round(min(value, na.rm = TRUE), 1), max = round(max(value, na.rm = TRUE), 1), .groups = "drop")
