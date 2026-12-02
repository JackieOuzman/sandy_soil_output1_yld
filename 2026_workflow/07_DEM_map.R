# 07_DEM_map.R - indicative 3D terrain map: soil zones and trial strips
library(tidyverse)
library(readxl)
library(sf)
library(terra)

run_ids  <- 1:8        # one site first; then 1:8
vert_exg <- 8        # vertical exaggeration
theta    <- 22       # view from south-southeast
phi      <- 30       # viewing height (bigger = more from above)

root    <- "//fs1-cbr.nexus.csiro.au/{af-sandysoils-ii}/work/Output-1"
meta    <- "H:/Output-1/0.Site-info/names of treatments per site 2025 metadata and other info.xlsx"
out_dir <- "H:/Output-1/Jackie notes processing etc/R_markdown_reports/2026_outputs"

dem_use <- tribble(
  ~id, ~site, ~zone_field, ~file,
  1, "1.Walpeup_MRS125",             "gridcode", "Elevation.tif",
  2, "2.Crystal_Brook_Brians_House", "cluster",  "Elevation.tif",
  3, "3.Wynarka_Mervs_West",         "fcl_mdl",  "1_Second_DEM.tif",
  4, "4.Wharminda_Woodys",           "fcl_mdl",  "1_Second_DEM_Smoothed.tif",
  5, "5.Walpeup_Gums",               "cluster3", "Walpeup_Gums_Elevation_yield.tif",
  6, "6.Crystal_Brook_Randals",      "cluster",  "1_Second_DEM_Smoothed.tif",
  7, "7.Wharminda_Bonanza",          "cluster",  "Wharminda_Bonanza_Elevation_2025.tif",
  8, "8.Wynarka_Tanks",              "zone",     "Elevation.tif"
)

make_dem_3d <- function(site_id) {
  d <- dem_use %>% filter(id == site_id)
  site_name <- sub("^\\d+\\.", "", d$site)
  message("---- ", site_name, " ----")
  
  get_path <- function(var) {
    p <- read_excel(meta, sheet = "file location etc") %>%
      filter(Site == d$site, variable == var) %>%
      pull(`file path`)
    paste0("H:/Output-1/", d$site, "/", p[1])
  }
  
  # zones and strips, in metres (UTM)
  zones <- st_read(get_path("location of zone shp"), quiet = TRUE) %>% st_zm()
  cen   <- st_coordinates(st_centroid(st_as_sfc(st_bbox(st_transform(zones, 4326)))))
  utm   <- 32700 + floor((cen[1] + 180) / 6) + 1
  zones <- st_transform(zones, utm) %>%
    mutate(zone = as.integer(.data[[d$zone_field]]))
  strips <- st_read(get_path("trial.plan"), quiet = TRUE) %>%
    st_zm() %>%
    st_transform(utm) %>%
    filter(!treat_desc %in% "Buffer")
  
  zl <- read_excel(meta, sheet = "zone_details") %>%
    filter(Site == d$site) %>%
    transmute(zone = as.integer(`zone names`),
              name = trimws(sub("^[0-9]+\\s*=\\s*", "", `zone label names`)),
              hex  = `Hex Code`)
  
  # elevation on a grid covering the paddock
  bb   <- st_bbox(zones)
  cell <- max(10, ceiling(max(bb$xmax - bb$xmin, bb$ymax - bb$ymin) / 300))
  template <- rast(xmin = bb[["xmin"]] - cell, xmax = bb[["xmax"]] + cell,
                   ymin = bb[["ymin"]] - cell, ymax = bb[["ymax"]] + cell,
                   resolution = cell, crs = st_crs(utm)$wkt)
  
  r   <- rast(file.path(root, d$site, "3.Covariates/4.All_Individual", d$file))[[1]]
  dem <- project(r, template, method = "bilinear")
  zr  <- rasterize(vect(zones), template, field = "zone")
  
  in_zone  <- !is.na(values(zr))
  coverage <- 100 * mean(!is.na(values(dem))[in_zone])
  dem <- mask(dem, zr)
  rng <- minmax(dem, compute = TRUE)[, 1]
  
  # hillshade
  slope  <- terrain(dem * vert_exg, "slope", unit = "radians")
  aspect <- terrain(dem * vert_exg, "aspect", unit = "radians")
  hill   <- shade(slope, aspect, angle = 35, direction = 315)
  
  # persp needs matrices running west-east then south-north
  to_m <- function(x) {
    m <- as.matrix(x, wide = TRUE)
    t(m[nrow(m):1, ])
  }
  x0 <- xmin(dem)
  y0 <- ymin(dem)
  x  <- xFromCol(dem, 1:ncol(dem)) - x0
  y  <- rev(yFromRow(dem, 1:nrow(dem))) - y0
  z  <- to_m(dem) - rng[1]
  nx <- length(x)
  ny <- length(y)
  
  # facet colours: zone colour, lightened or darkened by the hillshade
  zone_m <- to_m(zr)[-nx, -ny]
  sh     <- to_m(hill)[-nx, -ny]
  sh[is.na(sh)] <- 0.6
  base_col <- zl$hex[match(as.vector(zone_m), zl$zone)]
  base_col[is.na(base_col)] <- "grey70"
  light <- 0.55 + 0.6 * pmin(pmax(as.vector(sh), 0), 1)
  rgb_m <- col2rgb(base_col) * rep(light, each = 3)
  rgb_m[rgb_m > 255] <- 255
  facet_col <- rgb(t(rgb_m), maxColorValue = 255)
  
  map_dir <- file.path(out_dir, "maps", site_name)
  dir.create(map_dir, showWarnings = FALSE, recursive = TRUE)
  png_file <- file.path(map_dir, paste0(site_name, "_elevation_3D_map.png"))
  
  png(png_file, width = 11, height = 8, units = "in", res = 200)
  par(mar = c(7, 0, 3, 0))                                                   # NEW
  pmat <- persp(x, y, z, theta = theta, phi = phi, scale = FALSE, expand = vert_exg,
                col = facet_col, border = NA, box = FALSE, d = 3)
  
  # drape strip boundaries over the surface
  draw_strip <- function(geom, colour, width) {
    xy <- st_coordinates(st_segmentize(geom, 10))
    part <- apply(xy[, -(1:2), drop = FALSE], 1, paste, collapse = "-")
    for (p in unique(part)) {
      px <- xy[part == p, "X"]
      py <- xy[part == p, "Y"]
      pz <- terra::extract(dem, cbind(px, py), method = "bilinear")[, 1] - rng[1]
      lines(trans3d(px - x0, py - y0, pz + 0.3, pmat), col = colour, lwd = width)
    }
  }
  
  is_control <- grepl("control", strips$treat_desc, ignore.case = TRUE) &
    !grepl("outside", strips$treat_desc, ignore.case = TRUE)
  
  strip_col <- "#D7301F"                                                     # NEW
  for (i in seq_len(nrow(strips))) draw_strip(st_geometry(strips)[i], strip_col, 1.8)  # NEW
  for (i in which(is_control)) {
    draw_strip(st_geometry(strips)[i], "#000000", 5)                         # NEW
    draw_strip(st_geometry(strips)[i], "#FFE066", 3)                         # NEW
  }
  
  title(main = paste0(gsub("_", " ", site_name),
                      " - soil zones and trial strips on paddock topography"))
  n_z <- nrow(zl)
  legend("bottom", inset = -0.03, xpd = NA, horiz = TRUE, bty = "n",         # NEW
         legend = c(zl$name, "Trial strip boundary", "Control strip"),
         pch = c(rep(15, n_z), NA, NA), pt.cex = 2,
         lty = c(rep(NA, n_z), 1, 1), lwd = 3,
         col = c(zl$hex, strip_col, "#FFE066"))                              # NEW
  mtext(paste0("View from the south-southeast | Elevation ", round(rng[1]), "-",
               round(rng[2]), " m | Vertical exaggeration ", vert_exg, "x"),
        side = 1, line = 4, cex = 0.9)                                       # NEW
  mtext(paste0("INDICATIVE ONLY. Elevation data supplied by the project team; ",
               "accuracy not verified."),
        side = 1, line = 5.3, cex = 0.9)                                     # NEW
  dev.off()
  
  tibble(site = site_name,
         min_m = round(rng[1], 1), max_m = round(rng[2], 1),
         paddock_covered_pct = round(coverage),
         control_strips = paste(strips$treat_desc[is_control], collapse = ", "),
         saved = file.exists(png_file))
}

dem_summary <- map_dfr(run_ids, make_dem_3d)
print(dem_summary, width = Inf)
