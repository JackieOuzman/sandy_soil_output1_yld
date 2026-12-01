# 06_Biomass_map.R
# Indicative map of biomass at flowering, predicted from satellite NDVI.
# High uncertainty: check the R squared and scatter plot for every site.

library(tidyverse)
library(readxl)
library(sf)
library(terra)
library(exactextractr)

# ---- settings ----
run_ids     <- 1:8          # one site first; then 1:8
report_year <- 2026
buffer_m    <- 1
yy <- substr(report_year, 3, 4)

root    <- "H:/Output-1"
meta    <- file.path(root, "0.Site-info",
                     "names of treatments per site 2025 metadata and other info.xlsx")
out_dir <- "H:/Output-1/Jackie notes processing etc/R_markdown_reports/2026_outputs"

fmt_d <- function(d) format(d, "%d %B %Y")

# ---- one site ----
make_biomass_map <- function(site_number) {
  
  site_folder <- list.files(root, pattern = paste0("^", site_number, "\\."), full.names = TRUE)
  site_name   <- sub("^\\d+\\.", "", basename(site_folder))
  message("---- ", site_name, " ----")
  
  # files
  locations_file <- list.files(
    file.path(site_folder, "4.Sampling/2.InSeason", yy, "shapefile_neat_jackie"),
    pattern = paste0("^", site_name, "_All_sampling_locations_", yy, "_\\d+\\.csv$"),
    full.names = TRUE)
  results_file <- file.path(site_folder, "7.In_Season_data", yy, "data_neat_jackie",
                            paste0(site_name, "_All_sampling_results_", yy, ".xlsx"))
  ndvi_files <- list.files(
    file.path(site_folder, "7.In_Season_data", yy, "8.Sentinel_QGIS_Jackie", "NDVI"),
    pattern = "NDVI_10m\\.tif$", full.names = TRUE)
  
  if (length(locations_file) != 1 || !file.exists(results_file) || length(ndvi_files) == 0) {
    message("Skipped: locations, results or NDVI files not found")
    return(NULL)
  }
  
  # points and values
  locations <- read_csv(locations_file, show_col_types = FALSE) %>%
    filter(event == "Biomass_flowering", year == report_year)
  results <- read_excel(results_file) %>%
    filter(variable == "Biomass_flowering", year == report_year, !is.na(value)) %>%
    select(pt_id, date_collected, biomass_kg_ha = value)
  
  if (nrow(locations) == 0 || nrow(results) == 0) {
    message("Skipped: no flowering biomass for ", report_year)
    return(NULL)
  }
  
  biomass_pts <- locations %>%
    inner_join(results, by = "pt_id") %>%
    st_as_sf(coords = c("x", "y"), crs = unique(locations$epsg))
  
  # NDVI image closest to the sampling date
  ndvi_dates <- as.Date(str_extract(basename(ndvi_files), "\\d{4}-\\d{2}-\\d{2}"))
  sample_dates <- as.Date(biomass_pts$date_collected)
  i <- which.min(abs(as.numeric(ndvi_dates - median(sample_dates))))
  r <- rast(ndvi_files[i])
  NAflag(r) <- 0
  
  pts_buffer <- st_transform(st_buffer(biomass_pts, buffer_m), crs(r))
  biomass_pts$ndvi <- exact_extract(r, pts_buffer, fun = "mean", progress = FALSE)
  
  pts_df <- st_drop_geometry(biomass_pts) %>% filter(!is.na(ndvi))
  if (nrow(pts_df) < 5) {
    message("Skipped: fewer than 5 points with NDVI")
    return(NULL)
  }
  
  # relationship and uncertainty
  fit     <- lm(biomass_kg_ha ~ ndvi, data = pts_df)
  r2      <- summary(fit)$r.squared
  p_value <- cor.test(pts_df$ndvi, pts_df$biomass_kg_ha)$p.value
  pred_int <- predict(fit, data.frame(ndvi = mean(pts_df$ndvi)), interval = "prediction")
  half_95  <- unname(pred_int[, "upr"] - pred_int[, "lwr"]) / 2
  
  print(
    ggplot(pts_df, aes(ndvi, biomass_kg_ha)) +
      geom_point(size = 3) +
      geom_smooth(method = "lm", formula = y ~ x) +
      labs(title = site_name, x = "NDVI", y = "Biomass at flowering (kg/ha)") +
      theme_bw()
  )
  
  # clip NDVI to the trial strips
  strips_path <- read_excel(meta, sheet = "file location etc") %>%
    filter(Site == basename(site_folder), variable == "trial.plan") %>%
    pull(`file path`)
  strips <- st_read(paste0(site_folder, "/", strips_path[1]), quiet = TRUE)
  
  trial_area <- st_transform(st_union(strips), crs(r))
  r_trial <- mask(crop(r, vect(trial_area), snap = "out"), vect(trial_area), touches = TRUE)
  names(r_trial) <- "ndvi"
  ndvi_pixels <- st_as_sf(as.polygons(r_trial, round = FALSE, aggregate = FALSE))
  
  # predict each pixel, but not well outside the measured NDVI range
  ndvi_pixels$biomass_pred <- predict(fit, newdata = st_drop_geometry(ndvi_pixels))
  outside <- ndvi_pixels$ndvi < min(pts_df$ndvi) - 0.01 |
    ndvi_pixels$ndvi > max(pts_df$ndvi) + 0.01
  ndvi_pixels$biomass_pred[outside] <- NA
  
 
  # map
  r_value <- cor(pts_df$ndvi, pts_df$biomass_kg_ha)                          # NEW
  relationship <- case_when(                                                 # NEW
    r_value <= 0 | p_value >= 0.05 ~ "No relationship",                      # NEW
    r2 < 0.5 ~ "Poor relationship",                                          # NEW
    TRUE ~ "Moderate relationship")                                          # NEW
  
  caption_text <- paste0(
    "INDICATIVE ONLY - high uncertainty. ", toupper(relationship),           # NEW
    " between NDVI and biomass. Do not use to compare treatments.\n",        # NEW
    "NDVI image: ", fmt_d(ndvi_dates[i]), "\n",
    "Sampling: ", paste(fmt_d(unique(range(sample_dates))), collapse = " to "),
    " (black dots)\n",
    "NDVI explained ", round(100 * r2), "% of biomass variation (n = ", nrow(pts_df), ")\n",
    "95% range for a single sample: about +/- ", round(half_95, -2), " kg/ha\n",
    "Grey = no estimate (NDVI unlike any sampled point)")
  
  # same extent for both maps
  bb <- st_bbox(st_transform(ndvi_pixels, st_crs(biomass_pts)))             # NEW
  same_extent <- coord_sf(crs = st_crs(biomass_pts),                         # NEW
                          xlim = unname(bb[c("xmin", "xmax")]),              # NEW
                          ylim = unname(bb[c("ymin", "ymax")]))              # NEW
  wide <- (bb[["xmax"]] - bb[["xmin"]]) > (bb[["ymax"]] - bb[["ymin"]])      # NEW
  
  pred_map <- ggplot() +
    geom_sf(data = ndvi_pixels, aes(fill = biomass_pred), colour = NA) +
    geom_sf(data = strips, fill = NA, colour = "grey30", linewidth = 0.3) +
    geom_sf(data = biomass_pts, colour = "black", size = 2) +
    scale_fill_distiller(palette = "YlGn", direction = 1, na.value = "grey80",
                         name = "Biomass at flowering\n(kg/ha)") +
    same_extent +                                                            # NEW
    theme_void()
  
  # treatment map                                                            # NEW
  tn <- read_excel(meta, sheet = "treatment names") %>%                      # NEW
    filter(Site == basename(site_folder)) %>%                                # NEW
    transmute(treat_desc = `Treatment Name`, hex = Hex, ord = `Order in Paddock`) %>%  # NEW
    arrange(ord)                                                             # NEW
  cols <- c(setNames(tn$hex, tn$treat_desc), Buffer = "#FFFFFF")             # NEW
  
  unmatched <- setdiff(strips$treat_desc, names(cols))                       # NEW
  if (length(unmatched) > 0) {                                               # NEW
    message("No colour for: ", paste(unmatched, collapse = ", "))            # NEW
  }                                                                          # NEW
  
  treat_map <- ggplot() +                                                    # NEW
    geom_sf(data = strips, aes(fill = treat_desc), colour = "grey30", linewidth = 0.3) +  # NEW
    scale_fill_manual(values = cols, breaks = unique(tn$treat_desc),         # NEW
                      na.value = "grey60", name = "Treatment") +             # NEW
    same_extent +                                                            # NEW
    theme_void()                                                             # NEW
  
  both_maps <- patchwork::wrap_plots(pred_map, treat_map,                    # NEW
                                     ncol = if (wide) 1 else 2) +            # NEW
    patchwork::plot_annotation(                                              # NEW
      caption = caption_text,                                                # NEW
      theme = theme(plot.caption = element_text(hjust = 0, size = 9)))       # NEW
  
  print(both_maps)                                                           # NEW
  
  map_dir <- file.path(out_dir, "maps", site_name)
  dir.create(map_dir, showWarnings = FALSE, recursive = TRUE)
  pred_png <- file.path(map_dir, paste0(site_name, "_biomass_flowering_predicted_map.png"))
  ggsave(pred_png, both_maps,                                                # NEW
         width = if (wide) 9 else 11, height = if (wide) 10 else 8,          # NEW
         dpi = 200, bg = "white")                                            # NEW
  
  tibble(site = site_name,
         n = nrow(pts_df),
         ndvi_date = ndvi_dates[i],
         days_apart = as.numeric(ndvi_dates[i] - median(sample_dates)),
         r = round(r_value, 2),
         r2 = round(r2, 2),
         p = signif(p_value, 2),
         relationship = relationship,                                        # NEW
         half_95 = round(half_95),
         pct_grey = round(100 * mean(outside)),
         saved = file.exists(pred_png))
}

# ---- run ----
map_summary <- bind_rows(lapply(run_ids, make_biomass_map))
print(map_summary, width = Inf)

for (s in map_summary$site) {                                                   # NEW
  write_csv(filter(map_summary, site == s),                                     # NEW
            file.path(out_dir, "maps", s, paste0(s, "_biomass_map_summary.csv")))   # NEW
}                                                                               # NEW

file.exists(file.path(out_dir, "maps", map_summary$site,                        # NEW
                      paste0(map_summary$site, "_biomass_map_summary.csv")))    # NEW
