# 04b_Neat_data_Crystal_Brook_Randals_26.R
# 2026 Establishment (from the four row counts) and Biomass at flowering, long format, kg/ha.
# No Harvest yet (RAN_Harvest_2026.xlsx is an empty template at 27 Nov 2026).
library(tidyverse)
library(readxl)
library(writexl)
library(sf)

# ---- A. SETTINGS ----
root      <- "H:/Output-1"
site_dir  <- "6.Crystal_Brook_Randals"
site_name <- "Crystal_Brook_Randals"
yy        <- "26"
epsg      <- 7854

shp_dir  <- file.path(root, site_dir, "4.Sampling", "2.InSeason", yy, "shapefile_neat_jackie")
data_dir <- file.path(root, site_dir, "7.In_Season_data", yy, "data_neat_jackie")
dir.create(data_dir, showWarnings = FALSE, recursive = TRUE)

# xlsx_in is relative to the SITE folder.
# Establishment: 4 rows x 0.5 m count length, 0.3 m spacing (ASSUMED: neither is in the 2026 sheet; to confirm with Enqi).
# Flowering: 4 rows x 0.5 m x 0.3 m = 0.6 m2 (from the metadata notes; the sheet has no cut area; to confirm with Enqi).
events <- tribble(
  ~event,              ~date,        ~xlsx_in,                                                          ~sheet,   ~rows_cut, ~length_cut_m, ~row_spacing_m, ~cut_area_m2,
  "Establishment",     "2026-06-11", "7.In_Season_data/26/Emergence/Actual/RAN_Emergence_2026.xlsx",    "Sheet2", 4,         0.5,           0.30,           0.6,
  "Biomass_flowering", "2026-09-09", "7.In_Season_data/26/Biomass/Crystal_Brook_RAN_Biomass_2026.xlsx", "Sheet1", 4,         0.5,           0.30,           0.6
)

get_path <- function(i) file.path(root, site_dir, events$xlsx_in[i])
missing_files <- events$xlsx_in[!file.exists(map_chr(seq_len(nrow(events)), get_path))]
if (length(missing_files) > 0) stop("Input file not found: ", paste(missing_files, collapse = " | "))

add_meta <- function(df, i) {
  df %>% mutate(event = events$event[i], year = 2000 + as.integer(yy),
                date_collected = as.Date(events$date[i]),
                rows_cut = events$rows_cut[i], length_cut_m = events$length_cut_m[i],
                row_spacing_m = events$row_spacing_m[i], cut_area_m2 = events$cut_area_m2[i])
}

# xlsx coordinates against the neat shapefile, matched by pt_id (expect 0 m, up to 0.001 m from rounding)
loc_check <- function(ev, pt_id, x, y) {
  shp <- st_read(file.path(shp_dir, paste0(site_name, "_", ev, "_", yy, "_pts_", epsg, ".shp")), quiet = TRUE)
  xy  <- st_coordinates(shp)
  m   <- match(pt_id, shp$pt_id)
  stopifnot(!anyNA(m))
  message(ev, ": xlsx coordinates vs shapefile, max distance (m): ",
          round(max(sqrt((xy[m, 1] - x)^2 + (xy[m, 2] - y)^2)), 3), " (expect 0)")
}

dat <- list(); extra <- list()

# ---- B. ESTABLISHMENT ----
# plants/m2 = mean of Row1 to Row4 / (spacing x count length)
est_raw <- read_excel(get_path(1), sheet = events$sheet[1]) %>%
  mutate(across(c(Row1, Row2, Row3, Row4, Total), as.numeric), pt_id = as.integer(pt_id))
counts <- as.matrix(est_raw[, c("Row1", "Row2", "Row3", "Row4")])

est_wide <- est_raw %>%
  select(pt_id, treat_desc, cluster, Row1:Row4, any_of("notes"), X, Y) %>%
  rename(count_row1 = Row1, count_row2 = Row2, count_row3 = Row3, count_row4 = Row4) %>%
  mutate(count_total  = rowSums(counts),
         count_mean   = rowMeans(counts),
         count_sd     = sqrt(rowMeans((counts - count_mean)^2)),     # population SD
         count_cv_pct = ifelse(count_mean > 0, count_sd / count_mean * 100, NA),
         Establishment      = count_mean / (events$row_spacing_m[1] * events$length_cut_m[1]),   # plants per m2
         `Establishment CV` = count_cv_pct) %>%
  add_meta(1)

# the sheet's own Total column against ours (expect 0)
message("establishment total max difference vs sheet: ", round(max(abs(est_wide$count_total - est_raw$Total)), 6))
message("establishment mean plants/m2: ", round(mean(est_wide$Establishment), 1), " (2025 was about 250)")

dat$Establishment <- est_wide %>%
  select(pt_id, event, year, date_collected, Establishment, `Establishment CV`,
         rows_cut, length_cut_m, row_spacing_m, cut_area_m2) %>%
  pivot_longer(c(Establishment, `Establishment CV`), names_to = "variable", values_to = "value") %>%
  mutate(units = ifelse(variable == "Establishment", "plants_m2", "%"), .after = value) %>%
  arrange(pt_id, match(variable, c("Establishment", "Establishment CV")))
extra$Establishment <- list(raw_counts = est_wide)

# ---- C. BIOMASS AT FLOWERING ----
# Sheet1 columns A to E: pt_id, trt_dsc, cluster, Net Dry Weight (g), notes
flo_wide <- read_excel(get_path(2), sheet = events$sheet[2], range = cell_cols("A:E")) %>%
  setNames(c("pt_id", "trt_dsc", "cluster", "net_dry_weight_g", "notes")) %>%
  filter(!is.na(pt_id)) %>%
  mutate(pt_id = as.integer(pt_id), net_dry_weight_g = as.numeric(net_dry_weight_g)) %>%
  add_meta(2)

message("flowering points: ", nrow(flo_wide), " (expect 24)")
message("flowering mean net dry weight (g): ", round(mean(flo_wide$net_dry_weight_g), 2), " (sheet pivot says 535.79)")

dat$Biomass_flowering <- flo_wide %>%
  mutate(Biomass_flowering = net_dry_weight_g / cut_area_m2 * 10) %>%     # g/m2 x 10 = kg/ha
  select(pt_id, event, year, date_collected, Biomass_flowering, rows_cut, length_cut_m, row_spacing_m, cut_area_m2) %>%
  pivot_longer(Biomass_flowering, names_to = "variable", values_to = "value") %>%
  mutate(units = "kg/ha", .after = value) %>%
  arrange(pt_id)
extra$Biomass_flowering <- list(raw_weights = flo_wide)

# ---- D. CHECKS ----
shp_ids <- function(ev) st_read(file.path(shp_dir, paste0(site_name, "_", ev, "_", yy, "_pts_", epsg, ".shp")),
                                quiet = TRUE)$pt_id
for (ev in names(dat)) stopifnot(setequal(dat[[ev]]$pt_id, shp_ids(ev)))      # pt_ids match the shapefile
loc_check("Establishment", est_wide$pt_id, est_wide$X, est_wide$Y)

# ---- E. WRITE AND SUMMARISE ----
for (ev in names(dat)) {
  f <- file.path(data_dir, paste0(site_name, "_", ev, "_", yy, ".xlsx"))
  write_xlsx(c(list(data = dat[[ev]]), extra[[ev]]), f)
  message("written: ", f)
}

tibble(Site = site_name, Year = 2000 + as.integer(yy), Event = names(dat),
       Date_collected = events$date, n_rows = map_int(dat, nrow),
       n_points = map_int(dat, ~ n_distinct(.x$pt_id)),
       xlsx_target = paste0(site_name, "_", names(dat), "_", yy, ".xlsx"))

# ---- F. COMBINE ALL 2026 EVENTS INTO ONE FILE, ONE SHEET ----
files <- list.files(data_dir, full.names = TRUE,
                    pattern = paste0("^", site_name, "_(Establishment|Biomass_flowering|Harvest)_", yy, "\\.xlsx$"))

all_data <- map(files, ~ read_excel(.x, sheet = "data")) %>%
  bind_rows() %>%
  mutate(site = site_name, date_collected = as.Date(date_collected),
         comment = case_when(
           event == "Establishment" & pt_id == 31 ~ "Mean of Row1 to Row4 / (0.3 m spacing x 0.5 m count length, both assumed; to confirm with Enqi). The treatment is typed 'a' for this point in the 2026 files (Rip in 2025)",
           event == "Establishment"               ~ "Mean of Row1 to Row4 / (0.3 m spacing x 0.5 m count length, both assumed: not in the 2026 sheet; to confirm with Enqi). Counts are about half the 2025 counts. CV uses the population SD. Same 84 ids and locations as 2025",
           event == "Biomass_flowering"           ~ "Cut = 4 x 0.5 m rows at 0.3 m = 0.6 m2 (metadata notes; the sheet has no cut area; to confirm with Enqi). Net dry weight from the sheet. Locations assumed from the 2025 flowering plan (24 points). No harvest data yet",
           TRUE ~ "")) %>%
  select(site, year, event, pt_id, date_collected, variable, value, units,
         rows_cut, length_cut_m, row_spacing_m, cut_area_m2, comment)

stopifnot(!anyDuplicated(all_data[c("event", "pt_id", "variable")]))
message("combined rows: ", nrow(all_data), " (expect 192)")

write_xlsx(list(data = all_data),
           file.path(data_dir, paste0(site_name, "_All_sampling_results_", yy, ".xlsx")))

# readback: how many rows and valid values per variable
all_data %>% group_by(event, variable, units) %>%
  summarise(n = n(), n_valid = sum(!is.na(value)), mean = round(mean(value, na.rm = TRUE), 1), .groups = "drop")