# 04b_Neat_data_Wynarka_Tanks_26.R
# Cleans the 2026 Excel data files for site 8: long format, one 'data' sheet per event,
# kg/ha for biomass, raw sheets kept alongside, pt_ids checked against the neat shapefiles.
library(tidyverse)
library(readxl)
library(writexl)
library(sf)

# ---- A. SETTINGS ----
root      <- "H:/Output-1"
site_dir  <- "8.Wynarka_Tanks"
site_name <- "Wynarka_Tanks"
yy        <- "26"
epsg      <- 7854

shp_dir  <- file.path(root, site_dir, "4.Sampling", "2.InSeason", yy, "shapefile_neat_jackie")   # neat shapefiles (from 04a)
data_dir <- file.path(root, site_dir, "7.In_Season_data", yy, "data_neat_jackie")                # neat Excel files go here
dir.create(data_dir, showWarnings = FALSE, recursive = TRUE)

# xlsx_in is relative to the SITE folder.
# Establishment: 4 rows x 0.5 m count length, 0.25 m row spacing (sheet note: 50 cm x 4 rows, row space ~25 cm).
# Flowering: 2 rows x 0.5 m x 0.25 m = 0.25 m2 (sheet header: 2 rows x 50 cm; spacing 0.25 m from the Establishment note).
events <- tribble(
  ~event,              ~date,        ~xlsx_in,                                                                 ~sheet,   ~rows_cut, ~length_cut_m, ~row_spacing_m, ~cut_area_m2,
  "Establishment",     "2026-06-03", "7.In_Season_data/26/Emergence/ACTUAL/Emergence_WYN_Tanks_2026.xlsx",    "Sheet1", 4,         0.5,           0.25,           0.5,
  "Biomass_flowering", "2026-09-10", "7.In_Season_data/26/Biomass/Wynarka_Tanks_Biomass_2026.xlsx",           "Sheet1", 2,         0.5,           0.25,           0.25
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
  mutate(across(c(Row_1:Row_4, Total), num), pt_id = as.integer(pt_id))
counts <- as.matrix(est_raw[, c("Row_1", "Row_2", "Row_3", "Row_4")])

# any point with a blank count (the mean uses the rows that were counted)
est_raw %>% filter(if_any(Row_1:Row_4, is.na)) %>% select(pt_id, Row_1:Row_4, notes) %>% print()
n_rows <- rowSums(!is.na(counts))

est_wide <- est_raw %>%
  select(pt_id, treat, zone, Row_1:Row_4, any_of(c("Total", "notes"))) %>%
  rename(count_row1 = Row_1, count_row2 = Row_2, count_row3 = Row_3, count_row4 = Row_4,
         count_total_sheet = Total) %>%
  mutate(count_total  = rowSums(counts, na.rm = TRUE),
         count_mean   = count_total / n_rows,
         count_sd     = sqrt(rowSums((counts - count_mean)^2, na.rm = TRUE) / n_rows),     # population SD
         count_cv_pct = ifelse(count_mean > 0, count_sd / count_mean * 100, NA),
         Establishment      = count_mean / (events$row_spacing_m[1] * events$length_cut_m[1]),   # plants per m2
         `Establishment CV` = count_cv_pct) %>%
  add_meta(1)

message("establishment points: ", nrow(est_wide), " (expect 80)")
message("establishment total vs sheet Total, max difference: ",
        max(abs(est_wide$count_total - est_wide$count_total_sheet)), " (expect 0)")
message("establishment mean plants/m2: ", round(mean(est_wide$Establishment, na.rm = TRUE), 1), " (expect about 116)")

# check: xlsx coordinates vs the neat shapefile, by pt_id (only if this copy of the xlsx has X and Y)
if (all(c("X", "Y") %in% names(est_raw))) {
  shp_est <- st_read(file.path(shp_dir, paste0(site_name, "_Establishment_", yy, "_pts_", epsg, ".shp")), quiet = TRUE)
  shp_xy  <- tibble(pt_id = shp_est$pt_id, sx = st_coordinates(shp_est)[, 1], sy = st_coordinates(shp_est)[, 2])
  loc <- est_raw %>% mutate(X = num(X), Y = num(Y)) %>% select(pt_id, X, Y) %>% left_join(shp_xy, by = "pt_id") %>%
    mutate(dist_m = sqrt((X - sx)^2 + (Y - sy)^2))
  message("establishment location max distance xlsx vs shapefile (m): ", round(max(loc$dist_m, na.rm = TRUE), 3))
  message("establishment points more than 1 m from the shapefile: ", sum(loc$dist_m > 1, na.rm = TRUE), " (expect 0)")
} else message("this xlsx has no X and Y columns: location check skipped")

dat$Establishment <- est_wide %>%
  select(pt_id, event, year, date_collected, Establishment, `Establishment CV`,
         rows_cut, length_cut_m, row_spacing_m, cut_area_m2) %>%
  pivot_longer(c(Establishment, `Establishment CV`), names_to = "variable", values_to = "value") %>%
  mutate(units = ifelse(variable == "Establishment", "plants_m2", "%"), .after = value) %>%
  arrange(pt_id, match(variable, c("Establishment", "Establishment CV")))
extra$Establishment <- list(raw_counts = est_wide)

# ---- D. BIOMASS AT FLOWERING ----
flo_wide <- read_excel(get_path(2), sheet = events$sheet[2], range = cell_cols("A:D")) %>%
  setNames(c("pt_id", "zone", "treat", "biomass_g_bag")) %>%
  filter(!is.na(num(pt_id))) %>%
  mutate(pt_id = as.integer(pt_id), biomass_g_bag = num(biomass_g_bag)) %>%
  add_meta(2)

message("flowering points: ", nrow(flo_wide), " (expect 27)")

# check: flowering treatment and zone equal the Establishment ones at the same pt_id (expect 0)
trt_chk <- flo_wide %>% left_join(est_raw %>% select(pt_id, treat, zone), by = "pt_id", suffix = c("", "_est"))
message("flowering treatment mismatches vs Establishment: ", sum(trt_chk$treat != trt_chk$treat_est, na.rm = TRUE), " (expect 0)")
message("flowering zone mismatches vs Establishment: ", sum(trt_chk$zone != trt_chk$zone_est, na.rm = TRUE), " (expect 0)")

dat$Biomass_flowering <- flo_wide %>%
  mutate(Biomass_flowering = biomass_g_bag / cut_area_m2 * 10) %>%     # g/m2 x 10 = kg/ha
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
           event == "Establishment" & pt_id == 23                   ~ "Clays on surface (sheet note)",
           event == "Establishment" & pt_id == 49                   ~ "Clays always on surface of Bednar strip (sheet note)",
           event == "Establishment" & pt_id == 65                   ~ "Spade has higher uniformity of emergence, maybe more seedlings but smaller (sheet note)",
           variable == "Establishment" & !is.na(value) & value == 0 ~ "Zero plants in all 4 rows (as recorded)",
           variable == "Establishment CV" & is.na(value)            ~ "CV not defined: no plants counted",
           event == "Establishment"                                 ~ "Counts from Emergence_WYN_Tanks_2026.xlsx: 4 rows x 0.5 m at 0.25 m spacing (sheet note). 2026 count length and spacing to confirm.",
           event == "Biomass_flowering"                             ~ "Cut = 2 rows x 0.5 m x 0.25 m = 0.25 m2 (sheet header). Weight column is 'Biomass (g/bag)': dry or fresh, and bag included or not, are NOT stated, ASSUMED dry and net. Values about 11 t/ha, to confirm. No flowering shapefile: Establishment locations.",
           TRUE ~ "")) %>%
  select(site, year, event, pt_id, date_collected, variable, value, units,
         rows_cut, length_cut_m, row_spacing_m, cut_area_m2, comment)

stopifnot(!anyDuplicated(all_data[c("event", "pt_id", "variable")]))
message("combined rows: ", nrow(all_data), " (expect 187)")

write_xlsx(list(data = all_data),
           file.path(data_dir, paste0(site_name, "_All_sampling_results_", yy, ".xlsx")))

# read back what was written: counts and ranges by event, variable and units
read_excel(file.path(data_dir, paste0(site_name, "_All_sampling_results_", yy, ".xlsx")), sheet = "data") %>%
  group_by(event, variable, units) %>%
  summarise(n = n(), mean = round(mean(value, na.rm = TRUE), 1),
            min = round(min(value, na.rm = TRUE), 1), max = round(max(value, na.rm = TRUE), 1), .groups = "drop")
