# 04a_Neat_shapefiles_Wynarka_Tanks_26.R
# Copies the sampling points shapefiles into one neat folder:
# correct projection, standard columns, standard names. Shapefiles only.
library(tidyverse)
library(sf)
library(readxl)
library(ggspatial)

# ---- A. SETTINGS ----
root      <- "H:/Output-1"
site_dir  <- "8.Wynarka_Tanks"
site_name <- "Wynarka_Tanks"
yy        <- "26"
epsg      <- 7854

samp_dir <- file.path(root, site_dir, "4.Sampling", "2.InSeason", yy)
out_dir  <- file.path(samp_dir, "shapefile_neat_jackie")
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

# one row per event. shp_in is relative to the site folder.
# NA = no points file of its own; use the points from the event named in copy_from
events <- tribble(
  ~event,                ~date,        ~shp_in,                                                                  ~copy_from,
  "Pre_season_Sampling", "2026-03-25", "4.Sampling/1.Baseline/ACTUAL/RandomSamples_A_Opt_Clusters_7854.shp",    NA,
  "Establishment",       "2026-06-03", "7.In_Season_data/26/Emergence/ACTUAL/Emergence_WYN_Tanks_2026.shp",      NA,
  "Biomass_flowering",   "2026-09-10", NA,                                                                       "Establishment"    # NEW: no flowering shapefile, uses the Establishment points that were cut
)
# no Harvest row yet (no 2026 harvest data)

# the flowering sheet lists the points that were cut
bio_file <- file.path(root, site_dir, "7.In_Season_data", yy, "Biomass", "Wynarka_Tanks_Biomass_2026.xlsx")     # NEW
bio_ids  <- read_excel(bio_file, range = cell_cols("A:A")) %>%                                                  # NEW
  filter(!is.na(suppressWarnings(as.numeric(pt_id)))) %>% pull(pt_id) %>% as.integer()

# ---- B. FUNCTIONS ----
get_pt_id <- function(x) {
  cand <- intersect(c("pt_id", "PT_ID", "Pt_id", "id", "Id", "ID", "Point", "point",
                      "fid", "FID", "pt_ID_Soil", "ID_new", "Sample"), names(x))     # Sample = soil core id
  if (length(cand) == 0) stop("No id column found. Columns are: ", paste(names(x), collapse = ", "))
  v <- x[[cand[1]]]
  if (is.character(v)) v <- readr::parse_number(v)     # soil ids like TAN01 become 1
  as.integer(v)
}

read_pts <- function(shp_in, event, date) {
  x <- st_read(file.path(root, site_dir, shp_in), quiet = TRUE)
  message("\n", event, ": columns = ", paste(names(x), collapse = ", "))
  message(event, ": CRS in = ", st_crs(x)$input, " | n points = ", nrow(x))
  if (is.na(st_crs(x))) stop(event, ": shapefile has no CRS (.prj missing)")
  x <- st_transform(x, epsg)
  x <- st_cast(x, "POINT", warn = FALSE)
  tibble(pt_id = get_pt_id(x), event = event, year = 2000 + as.integer(yy),
         date_coll = as.Date(date)) %>%
    st_sf(geometry = st_geometry(x))
}

# ---- C. BUILD THE POINTS, THEN WRITE ----
pts <- list()
for (i in seq_len(nrow(events))) {
  ev <- events$event[i]
  if (!is.na(events$shp_in[i])) {
    pts[[ev]] <- read_pts(events$shp_in[i], ev, events$date[i])
  } else {
    pts[[ev]] <- pts[[events$copy_from[i]]] %>%
      mutate(event = ev, date_coll = as.Date(events$date[i]))
  }
}
pts$Biomass_flowering <- pts$Biomass_flowering %>% filter(pt_id %in% bio_ids)     # NEW: keep only the 27 cut points

for (ev in names(pts)) {
  f <- file.path(out_dir, paste0(site_name, "_", ev, "_", yy, "_pts_", epsg, ".shp"))
  st_write(pts[[ev]], f, delete_layer = TRUE, quiet = TRUE)
  message("written: ", f)
}

# ---- D. CHECKS AND SUMMARY ----
for (ev in names(pts)) {
  stopifnot(!anyNA(pts[[ev]]$pt_id))
  stopifnot(!anyDuplicated(pts[[ev]]$pt_id))
  stopifnot(st_crs(pts[[ev]])$epsg == epsg)
}
# flowering points should be within the establishment points, and be all the ids in the biomass sheet
stopifnot(all(pts$Biomass_flowering$pt_id %in% pts$Establishment$pt_id))
stopifnot(setequal(pts$Biomass_flowering$pt_id, bio_ids))                         # NEW

tibble(Site = site_name, Year = 2000 + as.integer(yy), Event = names(pts),
       Date_collected = events$date, n_points = map_int(pts, nrow),
       shp_target = paste0(site_name, "_", names(pts), "_", yy, "_pts_", epsg, ".shp"))

# ---- E. ALL SAMPLING LOCATIONS IN ONE FILE (shapefile + csv) ----
all_pts <- bind_rows(pts) %>%
  mutate(x = st_coordinates(geometry)[, 1],
         y = st_coordinates(geometry)[, 2],
         comment = case_when(
           event == "Pre_season_Sampling" ~ "ACTUAL baseline soil cores (Sample = soil core id, separate from plant pt_id). Date from notes sheet",
           event == "Establishment"       ~ "Emergence_WYN_Tanks_2026.shp (identical copy under 4.Sampling and 7.In_Season_data)",
           event == "Biomass_flowering"   ~ "No flowering shapefile: the 27 Establishment points listed in the biomass sheet",
           TRUE ~ ""))

all_name <- paste0(site_name, "_All_sampling_locations_", yy, "_", epsg)

st_write(all_pts, file.path(out_dir, paste0(all_name, ".shp")), delete_layer = TRUE, quiet = TRUE)

all_pts %>% st_drop_geometry() %>% mutate(epsg = epsg) %>%
  write_csv(file.path(out_dir, paste0(all_name, ".csv")))

all_pts %>% st_drop_geometry() %>% count(event, name = "n_rows")     # expect 30, 80, 27

# ---- 04c. CHECK PLOT OF WHAT 04a WROTE ----
neat_dir <- out_dir
files    <- list.files(neat_dir, pattern = "_pts_.*\\.shp$", full.names = TRUE)
pts_chk  <- map(files, st_read, quiet = TRUE) %>% bind_rows()

pts_chk %>% st_drop_geometry() %>% count(event, name = "n_points")

ev_codes <- c("Pre_season_Sampling", "Establishment", "Biomass_flowering", "Harvest")
ev_names <- c("Pre-season soil cores", "Establishment", "Biomass at flowering", "Harvest")
summ <- pts_chk %>% st_drop_geometry() %>% group_by(event) %>%
  summarise(n = n_distinct(pt_id), date = format(first(date_coll), "%d %b %Y"), .groups = "drop")
leg_labels <- setNames(paste0(ev_names, "\n n = ", summ$n[match(ev_codes, summ$event)],
                              " points, ", summ$date[match(ev_codes, summ$event)]), ev_codes)

pts_plot <- pts_chk %>% mutate(event = factor(event, levels = ev_codes)) %>% arrange(desc(event))

p <- ggplot() +
  geom_sf(data = pts_plot, aes(shape = event, size = event, colour = event), stroke = 0.7) +
  scale_shape_manual(values  = c(Pre_season_Sampling = 1, Establishment = 16, Biomass_flowering = 17, Harvest = 0),
                     labels = leg_labels, name = "Sampling event") +
  scale_size_manual(values   = c(Pre_season_Sampling = 2.2, Establishment = 1.8, Biomass_flowering = 3, Harvest = 5),
                    labels = leg_labels, name = "Sampling event") +
  scale_colour_manual(values = c(Pre_season_Sampling = "#8B5A2B", Establishment = "black", Biomass_flowering = "blue", Harvest = "grey20"),
                      labels = leg_labels, name = "Sampling event") +
  scale_x_continuous(expand = expansion(mult = c(0.08, 0.45))) +
  scale_y_continuous(expand = expansion(mult = c(0.06, 0.03))) +
  coord_sf(clip = "off") +
  annotation_north_arrow(location = "br", which_north = "true",
                         pad_x = unit(-3.5, "cm"), pad_y = unit(1.6, "cm"),
                         height = unit(1.2, "cm"), width = unit(1.2, "cm"),
                         style = north_arrow_fancy_orienteering(text_size = 8)) +
  annotation_scale(location = "br", width_hint = 0.3,
                   pad_x = unit(-4.5, "cm"), pad_y = unit(0.6, "cm")) +
  labs(title = paste0(str_replace_all(site_name, "_", " "), " 20", yy, ": sampling locations"),
       subtitle = paste0(nrow(pts_chk), " sampling locations (pre-season soil core ids are separate from plant point ids)"),
       caption = paste0("Biomass at flowering: the 27 Establishment points that were cut. No harvest data yet. Map made ",
                        format(Sys.Date(), "%d %b %Y"))) +
  theme_void() +
  theme(legend.position = "right",
        legend.justification = "top",
        legend.key.height = unit(1.1, "cm"),
        legend.key.width = unit(0.9, "cm"),
        legend.title = element_text(face = "bold", size = 9),
        legend.text = element_text(size = 8, lineheight = 1.1),
        plot.title.position = "plot",
        plot.title = element_text(face = "bold"),
        plot.caption = element_text(size = 8, colour = "grey30", hjust = 1),
        plot.caption.position = "plot",
        plot.margin = margin(8, 8, 8, 8))
p

ggsave(file.path(neat_dir, paste0(site_name, "_sampling_locations_", yy, ".png")), p,
       width = 7, height = 8, dpi = 200, bg = "white")
