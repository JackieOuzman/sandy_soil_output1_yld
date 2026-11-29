# 04b_Neat_data_Crystal_Brook_Randals_25.R
# 2025 Establishment (from the four row counts), Biomass at flowering and Harvest, long format, kg/ha.
library(tidyverse)
library(readxl)
library(writexl)
library(sf)

# ---- A. SETTINGS ----
root      <- "H:/Output-1"
site_dir  <- "6.Crystal_Brook_Randals"
site_name <- "Crystal_Brook_Randals"
yy        <- "25"
epsg      <- 7854

shp_dir  <- file.path(root, site_dir, "4.Sampling", "2.InSeason", yy, "shapefile_neat_jackie")
data_dir <- file.path(root, site_dir, "7.In_Season_data", yy, "data_neat_jackie")
dir.create(data_dir, showWarnings = FALSE, recursive = TRUE)

# xlsx_in is relative to the SITE folder. sheet = the raw data sheet (the Jackie tab is used as a check).
# Establishment: 4 rows x 0.5 m count length, 0.3 m spacing (both are in the sheet); area 0.6 m2.
# Flowering: raw net weights are in sheet "Output 1P" (rows with Paddock = Randals); cut 4 x 0.5 m rows x 0.3 m = 0.6 m2.
# Harvest: 2 linear m x 0.3 m = 0.6 m2 (sheet).
events <- tribble(
  ~event,              ~date,        ~xlsx_in,                                                                                      ~sheet,                              ~rows_cut, ~length_cut_m, ~row_spacing_m, ~cut_area_m2,
  "Establishment",     "2025-07-03", "7.In_Season_data/25/Emergence/ACTUAL/Cleaned_data/CB_Rand_Emerg_7854.xlsx",                   "CB_Rand_Emerg_7854",                4,         0.5,           0.30,           0.6,
  "Biomass_flowering", "2025-09-17", "7.In_Season_data/25/Biomass/CSIRO Sands 2.0 DATA ENTRY 2025.xlsx",                            "Output 1P",                         4,         0.5,           0.30,           0.6,
  "Harvest",           "2025-11-11", "7.In_Season_data/25/Maturity/Crystal_Brook_RAN_Maturity_2025_Completed.xlsx",                 "Crystal_Brook_RAN_Maturity_2025",   4,         0.5,           0.30,           0.6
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

# xlsx coordinates against the neat shapefile, matched by pt_id (expect 0 m)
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
# plants/m2 = mean of Row1 to Row4 / (spacing x count length). Intr__1 to Intr__3 are not used (as in the sheet).
est_raw <- read_excel(get_path(1), sheet = events$sheet[1]) %>%
  mutate(across(c(Row1, Row2, Row3, Row4, plants_m2), as.numeric), pt_id = as.integer(pt_id))
counts <- as.matrix(est_raw[, c("Row1", "Row2", "Row3", "Row4")])

est_wide <- est_raw %>%
  select(pt_id, trt_dsc, cluster, Row1:Row4, starts_with("Intr__"), POINT_X, POINT_Y) %>%
  rename(count_row1 = Row1, count_row2 = Row2, count_row3 = Row3, count_row4 = Row4) %>%
  mutate(count_total  = rowSums(counts),
         count_mean   = rowMeans(counts),
         count_sd     = sqrt(rowMeans((counts - count_mean)^2)),     # population SD
         count_cv_pct = ifelse(count_mean > 0, count_sd / count_mean * 100, NA),
         Establishment      = count_mean / (events$row_spacing_m[1] * events$length_cut_m[1]),   # plants per m2
         `Establishment CV` = count_cv_pct) %>%
  add_meta(1)

# our plants/m2 against the sheet's own plants_m2 and the Jackie tab (expect 0)
message("establishment plants/m2 max difference vs sheet plants_m2: ",
        round(max(abs(est_wide$Establishment - est_raw$plants_m2)), 6))
jk_e <- read_excel(get_path(1), sheet = "Jackie") %>%
  mutate(across(-pt_id, ~ suppressWarnings(as.numeric(.x))), pt_id = as.integer(pt_id)) %>%
  inner_join(est_wide %>% select(pt_id, Establishment, `Establishment CV`), by = "pt_id", suffix = c("_jackie", ""))
message("establishment plants/m2 max difference vs Jackie tab: ",
        round(max(abs(jk_e$Establishment - jk_e$Establishment_jackie)), 6))
# the Jackie tab uses the sample SD, ours the population SD: ratio should be 0.866 for every point
message("establishment CV, ours / Jackie tab (expect 0.866): ",
        paste(unique(round(jk_e$`Establishment CV` / jk_e$`Establishment CV_jackie`, 3)), collapse = ", "))

dat$Establishment <- est_wide %>%
  select(pt_id, event, year, date_collected, Establishment, `Establishment CV`,
         rows_cut, length_cut_m, row_spacing_m, cut_area_m2) %>%
  pivot_longer(c(Establishment, `Establishment CV`), names_to = "variable", values_to = "value") %>%
  mutate(units = ifelse(variable == "Establishment", "plants_m2", "%"), .after = value) %>%
  arrange(pt_id, match(variable, c("Establishment", "Establishment CV")))
extra$Establishment <- list(raw_counts = est_wide)

# ---- C. BIOMASS AT FLOWERING ----
# sheet "Output 1P": header on row 4, columns A = Paddock, B = pt_id, C = net dry weight (g), D = cut area, J = kg/ha
flo_all <- read_excel(get_path(2), sheet = events$sheet[2], skip = 3, .name_repair = "unique_quiet")[, c(1, 2, 3, 4, 10)] %>%
  setNames(c("paddock", "pt_id", "net_dry_weight_g", "cut_area_sheet_m2", "biomass_kg_ha_sheet")) %>%
  filter(paddock == "Randals") %>%
  mutate(across(c(pt_id, net_dry_weight_g, cut_area_sheet_m2, biomass_kg_ha_sheet), as.numeric), pt_id = as.integer(pt_id))

# point 36 is in the sheet twice: show both, keep the first (the Jackie tab also takes the first)
flo_all %>% filter(pt_id %in% pt_id[duplicated(pt_id)]) %>% print()
flo_wide <- flo_all %>% distinct(pt_id, .keep_all = TRUE) %>% add_meta(2)
message("flowering points kept: ", nrow(flo_wide), " (expect 24)")

message("flowering kg/ha max difference vs sheet: ",
        round(max(abs(flo_wide$net_dry_weight_g / flo_wide$cut_area_m2 * 10 - flo_wide$biomass_kg_ha_sheet)), 6))
jk_f <- read_excel(get_path(2), sheet = "Jackie")[, 1:2] %>% setNames(c("pt_id", "jackie_kg_ha")) %>%
  mutate(pt_id = as.integer(pt_id), jackie_kg_ha = suppressWarnings(as.numeric(jackie_kg_ha))) %>%
  inner_join(flo_wide, by = "pt_id")
message("flowering max difference vs Jackie tab: ",
        round(max(abs(jk_f$net_dry_weight_g / jk_f$cut_area_m2 * 10 - jk_f$jackie_kg_ha), na.rm = TRUE), 6))

dat$Biomass_flowering <- flo_wide %>%
  mutate(Biomass_flowering = net_dry_weight_g / cut_area_m2 * 10) %>%     # g/m2 x 10 = kg/ha
  select(pt_id, event, year, date_collected, Biomass_flowering, rows_cut, length_cut_m, row_spacing_m, cut_area_m2) %>%
  pivot_longer(Biomass_flowering, names_to = "variable", values_to = "value") %>%
  mutate(units = "kg/ha", .after = value) %>%
  arrange(pt_id)
extra$Biomass_flowering <- list(raw_weights = flo_all)

# ---- D. HARVEST ----
# raw sheet: header on row 5, columns A to L = X, Y, L1, pt_id, trt_dsc, cluster, bag, dry biomass inc. bag, grain, 1000 gw, moisture, protein
hv_raw <- read_excel(get_path(3), sheet = events$sheet[3], skip = 4, .name_repair = "unique_quiet")[, 1:12] %>%
  setNames(c("x", "y", "L1", "pt_id", "trt_dsc", "cluster", "bag_g", "dry_biomass_inc_bag_g",
             "grain_g", "tgw_g", "moisture_pct", "protein_pct")) %>%
  filter(!is.na(pt_id)) %>%
  mutate(across(c(x, y, bag_g, dry_biomass_inc_bag_g, grain_g, tgw_g, moisture_pct, protein_pct), as.numeric),
         pt_id = as.integer(pt_id))

hv_wide <- hv_raw %>% add_meta(3) %>%
  mutate(net_biomass_g          = dry_biomass_inc_bag_g - bag_g,
         Biomass_maturity       = net_biomass_g / cut_area_m2 * 10,     # g/m2 x 10 = kg/ha
         `Grain yield`          = grain_g / cut_area_m2 * 10,
         `Harvest index`        = `Grain yield` / Biomass_maturity * 100,
         `Thousand grain weight` = tgw_g,
         Protein                = protein_pct)

# against the Jackie tab (expect 0; point 72 has no biomass weight so it drops out of the biomass and harvest index checks)
jk_h <- read_excel(get_path(3), sheet = "Jackie") %>% filter(!is.na(pt_id)) %>%
  mutate(pt_id = as.integer(pt_id)) %>%
  inner_join(hv_wide, by = "pt_id", suffix = c("_jackie", ""))
message("harvest max differences vs Jackie tab: biomass ", round(max(abs(jk_h$Biomass_maturity_jackie - jk_h$Biomass_maturity), na.rm = TRUE), 6),
        " | grain yield ", round(max(abs(jk_h$`Grain yield_jackie` - jk_h$`Grain yield`), na.rm = TRUE), 6),
        " | harvest index ", round(max(abs(jk_h$`Harvest index_jackie` - jk_h$`Harvest index`), na.rm = TRUE), 6))
hv_wide %>% filter(is.na(Biomass_maturity) | is.na(`Grain yield`)) %>% select(pt_id, dry_biomass_inc_bag_g, grain_g) %>% print()   # expect point 72 only

dat$Harvest <- hv_wide %>%
  select(pt_id, event, year, date_collected, Biomass_maturity, `Grain yield`, `Harvest index`,
         `Thousand grain weight`, Protein, rows_cut, length_cut_m, row_spacing_m, cut_area_m2) %>%
  pivot_longer(c(Biomass_maturity, `Grain yield`, `Harvest index`, `Thousand grain weight`, Protein),
               names_to = "variable", values_to = "value") %>%
  mutate(units = case_when(variable %in% c("Biomass_maturity", "Grain yield") ~ "kg/ha",
                           variable == "Thousand grain weight" ~ "g",
                           TRUE ~ "%"), .after = value) %>%
  arrange(pt_id, match(variable, c("Biomass_maturity", "Grain yield", "Harvest index", "Thousand grain weight", "Protein")))
extra$Harvest <- list(raw_weights = hv_wide)

# ---- E. CHECKS ----
shp_ids <- function(ev) st_read(file.path(shp_dir, paste0(site_name, "_", ev, "_", yy, "_pts_", epsg, ".shp")),
                                quiet = TRUE)$pt_id
for (ev in names(dat)) stopifnot(setequal(dat[[ev]]$pt_id, shp_ids(ev)))      # pt_ids match the shapefile
loc_check("Establishment", est_wide$pt_id, est_wide$POINT_X, est_wide$POINT_Y)
loc_check("Harvest",       hv_wide$pt_id,  hv_wide$x,        hv_wide$y)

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

# ---- G. COMBINE ALL 2025 EVENTS INTO ONE FILE, ONE SHEET ----
files <- list.files(data_dir, full.names = TRUE,
                    pattern = paste0("^", site_name, "_(Establishment|Biomass_flowering|Harvest)_", yy, "\\.xlsx$"))

all_data <- map(files, ~ read_excel(.x, sheet = "data")) %>%
  bind_rows() %>%
  mutate(site = site_name, date_collected = as.Date(date_collected),
         comment = case_when(
           event == "Establishment"                                          ~ "Mean of Row1 to Row4 / (0.3 m spacing x 0.5 m count length, both from the sheet). Intr__1 to Intr__3 not used (0 at points 1 to 15). CV uses the population SD (the Jackie tab uses the sample SD, about 15% higher). Date 03/07/2025 from the metadata notes; the shapefile name says 20250710 (to confirm)",
           event == "Biomass_flowering" & pt_id == 36                        ~ "Point 36 is in the sheet twice (5369 and 5289 kg/ha); the first was used, as in the Jackie tab. Cut = 4 x 0.5 m rows at 0.3 m = 0.6 m2. Net dry weight from sheet Output 1P",
           event == "Biomass_flowering"                                      ~ "Cut = 4 x 0.5 m rows at 0.3 m = 0.6 m2 (sheet). Net dry weight from sheet Output 1P (Randals rows). Same ids and locations as the Establishment shapefile",
           event == "Harvest" & pt_id == 72 & variable %in% c("Biomass_maturity", "Harvest index") ~ "No biomass weight in the sheet (blank), so biomass and harvest index are NA. Grain weight 234.42 g was recorded",
           event == "Harvest" & variable == "Harvest index" & !is.na(value) & value > 50 ~ "Harvest index above 50% (check). Cut = 2 linear m x 0.3 m = 0.6 m2. Site was resown; sampling used the dominant original seedling line (note in the harvest xlsx)",
           event == "Harvest"                                                ~ "Cut = 2 linear m x 0.3 m = 0.6 m2 (sheet). Net biomass = dry biomass inc. bag minus bag (69.5 g). Site was resown; sampling used the dominant original seedling line (note in the harvest xlsx)",
           TRUE ~ "")) %>%
  select(site, year, event, pt_id, date_collected, variable, value, units,
         rows_cut, length_cut_m, row_spacing_m, cut_area_m2, comment)

stopifnot(!anyDuplicated(all_data[c("event", "pt_id", "variable")]))
message("combined rows: ", nrow(all_data), " (expect 612)")

write_xlsx(list(data = all_data),
           file.path(data_dir, paste0(site_name, "_All_sampling_results_", yy, ".xlsx")))

# readback: how many rows and valid values per variable
all_data %>% group_by(event, variable, units) %>%
  summarise(n = n(), n_valid = sum(!is.na(value)), mean = round(mean(value, na.rm = TRUE), 1), .groups = "drop")