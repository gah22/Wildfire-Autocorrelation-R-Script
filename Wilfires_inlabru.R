set.seed(13)

packages <- c("INLA", "inlabru", "sf", "sp", "rnaturalearth", "dplyr", "raster", "ggspatial", "ggplot2","viridis","tidyverse","MASS","knitr")
purrr::map(packages, library, character.only = TRUE)


# Load FIRMS data and remove Northern Ireland (NI) points
firms_df <- read.csv("fire_archive_M-C61_628685.csv")
# Keep only non‑zero confidence first
firms_df <- subset(firms_df, confidence > 0)

# Exclude NI using a tighter bounding box (lon in [-8.2, -5.4], lat in [54.0, 55.5])
firms_df <- subset(
  firms_df,
  !(longitude > -8.2 & longitude < -5.4 & latitude > 54.0 & latitude < 55.5)
)

firms_df <- subset(firms_df, confidence > 0)  # Drop 0% confidence
# Check structure and basic summaries
str(firms_df)
summary(firms_df)
table(firms_df$confidence)

# Assuming confidence > 0 filter already appliedmonthly counts for now thank you 
firms_df$month <- format(as.Date(firms_df$acq_date), "%Y-%m")  # Extract year-month

# Count number of detections per month
monthly_counts <- table(firms_df$month)

# ---- Monthly counts barplot (no title, tidy ticks) ----
y <- monthly_counts

# Month labels -> "Apr", "May", ...
labs <- if (!is.null(names(y))) {
  m <- suppressWarnings(as.integer(substr(names(y), 6, 7)))
  if (all(!is.na(m))) month.abb[m] else names(y)
} else seq_along(y)

yt  <- pretty(c(0, max(y, na.rm = TRUE)))
top <- max(yt)

op <- par(mar = c(4.8, 4.2, 1.6, 1) + 0.1, mgp = c(2.0, 0.7, 0))
on.exit(par(op), add = TRUE)

barplot(
  y,
  names.arg = labs,
  las = 1,                 # horizontal month labels
  cex.names = 0.95,
  col = "firebrick",
  border = NA,
  xlab = "Month",
  ylab = "Number of detections",
  ylim = c(0, top),
  yaxs = "i",
  yaxt = "n",
  main = ""                # <-- no in-plot title
)
axis(2, at = yt, labels = yt)

# Save exactly this plot
dev.print(png, file = "monthly_fires.png", width = 800, height = 600, res = 150)


# --- Confidence histogram (no clipping) ---
conf_q <- quantile(firms_df$confidence, probs = c(0.25, 0.5, 0.75), na.rm = TRUE)

brks <- seq(0, 100, by = 5)
h    <- hist(firms_df$confidence, breaks = brks, plot = FALSE)
yt   <- seq(0, ceiling(max(h$counts)/5)*5, by = 5)
top  <- max(yt)

op <- par(mar = c(4.8, 4.2, 2.0, 2.2) + 0.1, mgp = c(2.0, 0.7, 0))  # more top/right room
on.exit(par(op), add = TRUE)

hist(firms_df$confidence,
     breaks = brks, xlim = c(0,100), ylim = c(0, top),
     yaxs = "i", xaxt = "n", yaxt = "s",
     main = "", xlab = "Confidence (%)",
     col = "lightblue", border = "white")
axis(1, at = seq(0, 100, by = 20))

abline(v = conf_q, col = c("red","green","blue"), lwd = 2, lty = 2)

par(xpd = NA)  # allow drawing into margin if needed
legend("topright",
       inset = c(0.02, 0.02),                    # nudge away from edges
       legend = c("1st Quartile", "Median", "3rd Quartile"),
       col = c("red","green","blue"), lty = 2, lwd = 2, bty = "n", cex = 0.9)
par(xpd = FALSE)

# save exactly what you see
dev.print(png, file = "hist_confidence.png", width = 800, height = 600, res = 150)

# --- Confidence histogram: 65% and above ---
conf_65 <- firms_df$confidence[!is.na(firms_df$confidence) & firms_df$confidence >= 65]

if (length(conf_65) == 0) stop("No confidence values >= 65.")

conf_q_65 <- quantile(conf_65, probs = c(0.25, 0.5, 0.75), na.rm = TRUE)

brks_65 <- seq(65, 100, by = 5)
h_65    <- hist(conf_65, breaks = brks_65, plot = FALSE)
yt_65   <- seq(0, ceiling(max(h_65$counts) / 5) * 5, by = 5)
top_65  <- max(yt_65)

op <- par(mar = c(4.8, 4.2, 2.0, 2.2) + 0.1, mgp = c(2.0, 0.7, 0))
on.exit(par(op), add = TRUE)

hist(conf_65,
     breaks = brks_65, xlim = c(65, 100), ylim = c(0, top_65),
     yaxs = "i", xaxt = "n", yaxt = "s",
     main = "", xlab = "Confidence (%)",
     col = "lightblue", border = "white")

axis(1, at = seq(65, 100, by = 5))

abline(v = conf_q_65, col = c("red", "green", "blue"), lwd = 2, lty = 2)

par(xpd = NA)
legend("topright",
       inset = c(0.02, 0.02),
       legend = c("1st Quartile", "Median", "3rd Quartile"),
       col = c("red", "green", "blue"), lty = 2, lwd = 2, bty = "n", cex = 0.9)
par(xpd = FALSE)

dev.print(png, file = "hist_confidence_65plus.png", width = 800, height = 600, res = 150)


# --- Brightness histogram (no title, tidy axes, save) ---
bright_q <- quantile(firms_df$brightness, probs = c(0.25, 0.5, 0.75), na.rm = TRUE)

brks <- seq(300, 370, by = 5)                          # 5 K bins
h    <- hist(firms_df$brightness, breaks = brks, plot = FALSE)
yt   <- seq(0, ceiling(max(h$counts)/5)*5, by = 5)     # y ticks every 5
top  <- max(yt)

op <- par(mar = c(4.8, 4.2, 2.0, 2.2) + 0.1, mgp = c(2.0, 0.7, 0))
on.exit(par(op), add = TRUE)

hist(
  firms_df$brightness,
  breaks = brks,
  xlim   = c(300, 370),
  ylim   = c(0, top),
  yaxs   = "i",
  xaxt   = "n", yaxt = "n",
  main   = "",
  xlab   = "Brightness temperature (K)",
  ylab   = "Frequency",
  col    = "lightblue",
  border = "white"
)
axis(1, at = seq(300, 370, by = 10))
axis(2, at = yt, labels = yt)

abline(v = bright_q, col = c("red","green","blue"), lwd = 2, lty = 2)

par(xpd = NA)  # allow drawing into the right/top margin if needed
legend("topright",
       inset = c(0.02, 0.02),
       legend = c("1st Quartile", "Median", "3rd Quartile"),
       col = c("red","green","blue"), lty = 2, lwd = 2, bty = "n", cex = 0.9)
par(xpd = FALSE)

# Save exactly this plot
dev.print(png, file = "hist_brightness.png", width = 800, height = 600, res = 150)


# x = firms_df$bright_t31
x <- firms_df$bright_t31
bright31_q <- quantile(x, probs = c(0.25, 0.5, 0.75), na.rm = TRUE)

# Align ticks, limits, and bins
x_start <- floor(min(x, na.rm = TRUE) / 5) * 5
x_end   <- ceiling(max(x, na.rm = TRUE) / 5) * 5
x_ticks <- seq(x_start, x_end, by = 5)
brks    <- seq(x_start, x_end, by = 2)   # 2 K bins
h       <- hist(x, breaks = brks, plot = FALSE)
yt      <- seq(0, ceiling(max(h$counts)/5)*5, by = 5)

op <- par(mar = c(4.8, 4.2, 2.0, 2.2) + 0.1, mgp = c(2.0, 0.7, 0))
on.exit(par(op), add = TRUE)

hist(x, breaks = brks,
     xlim = c(x_start, x_end), ylim = c(0, max(yt)),
     yaxs = "i", xaxt = "n", yaxt = "n",
     main = "", xlab = "Brightness temperature (K)", ylab = "Frequency",
     col = "lightblue", border = "white")
axis(1, at = x_ticks)
axis(2, at = yt, labels = yt)

abline(v = bright31_q, col = c("red","green","blue"), lwd = 2, lty = 2)

par(xpd = NA)
legend("topright", inset = c(0.02, 0.02),
       legend = c("1st Quartile", "Median", "3rd Quartile"),
       col = c("red","green","blue"), lty = 2, lwd = 2, bty = "n", cex = 0.9)
par(xpd = FALSE)

dev.print(png, file = "hist_temp.png", width = 800, height = 600, res = 150)

# --- 1. Read shapefiles using provided file paths ---
eng_regions <- st_read("C:/Users/Bear/Desktop/Dissertation/DL_FIRE_M-C61_628685/Regions_December_2023_Boundaries_EN_BUC_9038152234149124948/RGN_DEC_2023_EN_BUC.shp")
uk_countries <- st_read("C:/Users/Bear/Desktop/Dissertation/DL_FIRE_M-C61_628685/Countries_December_2022_UK_BGC_3062977961700027093/CTRY_DEC_2022_UK_BGC.shp")

# --- 2. Transform all to British National Grid (EPSG:27700) ---
eng_regions   <- st_transform(eng_regions, 27700)
uk_countries  <- st_transform(uk_countries, 27700)

# --- 3. Extract Wales & Scotland, add region column to all ---
eng_regions   <- eng_regions %>% mutate(region = RGN23NM) %>% dplyr::select(region, geometry)
wales_poly    <- uk_countries %>% filter(CTRY22NM == "Wales")    %>% mutate(region = "Wales")    %>% dplyr::select(region, geometry)
scotland_poly <- uk_countries %>% filter(CTRY22NM == "Scotland") %>% mutate(region = "Scotland") %>% dplyr::select(region, geometry)

# --- 4. Combine all into a single regions layer ---
all_regions <- rbind(eng_regions, wales_poly, scotland_poly)

# --- 5. Convert fire detections to sf points (WGS84 -> BNG) ---
firepoints_regjoin <- st_as_sf(firms_df, coords = c("longitude", "latitude"), crs = 4326)
firepoints_regjoin <- st_transform(firepoints_regjoin, 27700)

# --- 6. Spatial join: assign region to each fire point ---
firepoints_regjoin <- st_join(firepoints_regjoin, all_regions["region"])

# --- 7. Drop geometry for summary ---
firepoints_regjoin_df <- st_drop_geometry(firepoints_regjoin)

# --- 8. Summarise stats by region ---
summary_by_region <- firepoints_regjoin_df %>%
  group_by(region) %>%
  summarise(
    n_fires = n(),
    conf_median = median(confidence, na.rm = TRUE),
    conf_IQR = IQR(confidence, na.rm = TRUE),
    bright_median = median(brightness, na.rm = TRUE),
    bright_IQR = IQR(brightness, na.rm = TRUE),
    temp_median = median(bright_t31, na.rm = TRUE),
    temp_IQR = IQR(bright_t31, na.rm = TRUE)
  )

# --- 9. View summary table ---
print(summary_by_region)


summary_by_region_table <- firepoints_regjoin_df %>%
  group_by(region) %>%
  summarise(
    n_fires = n(),
    brightness_min = min(brightness, na.rm = TRUE),
    brightness_25 = quantile(brightness, 0.25, na.rm = TRUE),
    brightness_median = median(brightness, na.rm = TRUE),
    brightness_mean = mean(brightness, na.rm = TRUE),
    brightness_75 = quantile(brightness, 0.75, na.rm = TRUE),
    brightness_max = max(brightness, na.rm = TRUE),
    
    confidence_min = min(confidence, na.rm = TRUE),
    confidence_25 = quantile(confidence, 0.25, na.rm = TRUE),
    confidence_median = median(confidence, na.rm = TRUE),
    confidence_mean = mean(confidence, na.rm = TRUE),
    confidence_75 = quantile(confidence, 0.75, na.rm = TRUE),
    confidence_max = max(confidence, na.rm = TRUE),
    
    temp_min = min(bright_t31, na.rm = TRUE),
    temp_25 = quantile(bright_t31, 0.25, na.rm = TRUE),
    temp_median = median(bright_t31, na.rm = TRUE),
    temp_mean = mean(bright_t31, na.rm = TRUE),
    temp_75 = quantile(bright_t31, 0.75, na.rm = TRUE),
    temp_max = max(bright_t31, na.rm = TRUE)
  )

# Check names and count
print(names(summary_by_region_table))
print(ncol(summary_by_region_table))

# Only do this next step if the length is exactly 20 and the order is right
colnames(summary_by_region_table) <- c(
  "Region", "Fires",
  "Brightness Min", "Brightness 25%", "Brightness Median", "Brightness Mean", "Brightness 75%", "Brightness Max",
  "Confidence Min", "Confidence 25%", "Confidence Median", "Confidence Mean", "Confidence 75%", "Confidence Max",
  "Temp Min", "Temp 25%", "Temp Median", "Temp Mean", "Temp 75%", "Temp Max"
)

# Print as LaTeX table (for PDF or .tex output)
knitr::kable(summary_by_region_table, format = "latex", booktabs = TRUE, digits = 2, caption = "Summary statistics for FIRMS fire detections by UK region.")
library(knitr)
latex_code <- knitr::kable(summary_by_region_table, format = "latex", booktabs = TRUE, digits = 2, caption = "Summary statistics for FIRMS fire detections by UK region.")
cat(latex_code, sep = "\n")


firms <- firms_df %>% filter(confidence > 65)

firms_sf <- st_as_sf(firms, coords = c("longitude", "latitude"), crs = 4326)
firms_proj <- st_transform(firms_sf, 27700)
coords <- st_coordinates(firms_proj)
firms_df <- data.frame(x = coords[,1], y = coords[,2])
coordinates(firms_df) <- ~ x + y
proj4string(firms_df) <- CRS("EPSG:27700")

uk_countries <- st_read("C:/Users/Bear/Desktop/Dissertation/DL_FIRE_M-C61_628685/Countries_December_2022_UK_BGC_3062977961700027093/CTRY_DEC_2022_UK_BGC.shp")

# Filter to just Great Britain
gb <- subset(uk_countries, CTRY22NM %in% c("England", "Scotland", "Wales"))

# Plot to confirm
plot(st_geometry(gb))
plot(st_geometry(firms_proj), add = TRUE, col = "red", pch = 20)

saveRDS(gb, "gb_boundary_ons.rds")

# Save image to local machine
png("gb_boundary_ons.png", width = 700, height = 900, res = 150)
plot(st_geometry(gb))
plot(st_geometry(firms_proj), add = TRUE, col = "red", pch = 20)
dev.off()

gb_sp <- as(gb, "Spatial")
boundary <- inla.sp2segment(gb_sp)

gb_union <- st_union(gb)           # dissolve to one GB polygon
gb_sp <- as(gb_union, "Spatial")   # convert to Spatial
boundary <- inla.sp2segment(gb_sp) # convert to INLA boundary


mesh <- inla.mesh.2d(
  loc      = coordinates(firms_df),
  boundary = boundary,
  max.edge = c(20000, 80000),
  cutoff   = 10000
)

plot(mesh, asp = 1, interior = TRUE)

mesh <- inla.mesh.2d(
  loc      = coordinates(firms_df),
  boundary = boundary,
  max.edge = c(20000, 80000),
  cutoff   = 10000
)

plot(mesh, asp = 1, interior = TRUE)

# THIS is the key line
points(coordinates(firms_df)[, 1], coordinates(firms_df)[, 2], col = "red", pch = 20)

pdf("mesh_plot.pdf", width = 7, height = 7)
plot(mesh, asp = 1, interior = TRUE)
points(coordinates(firms_df)[,1],
       coordinates(firms_df)[,2],
       col = "red", pch = 20)
dev.off()


spde <- INLA::inla.spde2.pcmatern(
  mesh = mesh,
  prior.sigma = c(1, 0.01), # P(σ > 1) = 1 %
  prior.range = c(50000, 0.5) # P(range < 50 km) = 50 %
)
cmp <- coordinates ~ field(coordinates, model = spde)

proj4string(firms_df) <- CRS("EPSG:27700")  # Add this!

fit <- lgcp(
  components = cmp,
  data = firms_df,  # now safely projected
  domain = list(coordinates = mesh))
  
## Predict spatial intensity
  
# Create prediction grid
bbox <- mesh$loc[, 1:2]
xrange <- range(bbox[, 1])
yrange <- range(bbox[, 2])
xseq <- seq(xrange[1], xrange[2], length.out = 150)
yseq <- seq(yrange[1], yrange[2], length.out = 150)
pred_grid <- expand.grid(x = xseq, y = yseq)
coordinates(pred_grid) <- ~ x + y
proj4string(pred_grid) <- CRS("EPSG:27700")

# Predict intensity
pred <- predict(fit, newdata = pred_grid, formula = ~ exp(field))

# Convert to raster
r_pred <- rasterFromXYZ(cbind(pred_grid@coords, pred$mean))

# Save LGCP raw prediction raster (old method), sized for the page; clean GB axes in km; no title
png("lgcp_raw_mean.png", width = 6.5, height = 4.5, units = "in", res = 300, type = "cairo", bg = "white")

op <- options(scipen = 999)
par(xaxs = "i", yaxs = "i", mar = c(4.5, 5, 1, 5.5) + 0.1)

plot(
  r_pred,
  axes = FALSE,
  xlim = c(0, 700e3),
  ylim = c(0, 1300e3),
  xlab = "Easting, GB (km)",
  ylab = "Northing, GB (km)",
  col  = rev(heat.colors(50)),
  zlim = range(pred$mean, na.rm = TRUE),
  main = ""
)

axis(1, at = seq(0, 700e3, by = 100e3), labels = seq(0, 700, by = 100))
axis(2, at = seq(0, 1300e3, by = 250e3), labels = seq(0, 1300, by = 250), las = 1)
box()

dev.off()
options(op)

# Ensure gb_sp exists (if not already created earlier)
gb_sp <- as(gb, "Spatial")  # 'gb' is Great Britain sf object

# Crop and mask the raster to GB boundary
r_cropped <- raster::crop(r_pred, gb_sp)
r_clipped <- raster::mask(r_cropped, gb_sp)

# Convert to data frame for ggplot
r_df <- as.data.frame(r_clipped, xy = TRUE)
colnames(r_df) <- c("x", "y", "Intensity")
r_df <- r_df[!is.na(r_df$Intensity), ]

# Convert GB boundary to sf for ggplot
gb_sf <- st_as_sf(gb_sp)

# Plot with perceptually uniform viridis scale
ggplot() +
  geom_raster(data = r_df, aes(x = x, y = y, fill = Intensity)) +
  scale_fill_viridis_c(trans = "log10") +
  geom_sf(data = gb_sf, fill = NA, color = "black", linewidth = 0.3) +
  coord_sf(crs = 27700) +
  labs(
    title = "Predicted fire intensity (LGCP)",
    x = "Easting",
    y = "Northing"
  ) +
  theme_minimal()

str(pred)
summary(pred$mean)

# Calculate cell area in m²
cell_area <- prod(res(r_clipped))  # resolution = cell width × height in metres

# Convert predicted intensity from per m² to per km²
r_km2 <- r_clipped / cell_area * 1e6  # 1e6 m² = 1 km²

# Plot the raster
plot(r_km2,
     main = "Clipped Fire Intensity (fires per km²)",
     col = rev(heat.colors(50)))

# Add GB boundary outline
plot(gb_sp, add = TRUE, border = "black", lwd = 0.8)

# Raster -> data frame
r_df <- as.data.frame(r_km2, xy = TRUE)
names(r_df) <- c("x", "y", "fires_km2")
r_df <- r_df[is.finite(r_df$fires_km2), ]

# Boundary as sf
gb_sf <- sf::st_as_sf(gb_sp)

# Build plot (no in-plot title; curved lat/long grid; degree tick labels)
p <- ggplot() +
  geom_raster(data = r_df, aes(x = x, y = y, fill = fires_km2), interpolate = TRUE) +
  geom_sf(data = gb_sf, fill = NA, color = "black", linewidth = 0.4) +
  scale_fill_gradientn(colours = rev(heat.colors(100)), name = "Fires per km²",
                       breaks = pretty(range(r_df$fires_km2), n = 5)) +
  coord_sf(
    crs = sf::st_crs(27700),
    default_crs = sf::st_crs(27700),
    datum = sf::st_crs(4326),
    xlim = c(0, 700000), ylim = c(0, 1300000), expand = FALSE
  ) +
  labs(x = "Easting", y = "Northing") +
  theme_bw(base_size = 11) +
  theme(
    plot.title = element_blank(),
    panel.grid.major = element_line(colour = "grey80", linewidth = 0.3),
    panel.grid.minor = element_blank()
  )

print(p)  # draw on-screen

# Save using the old method (re-render to file)
png("lgcp_predicted_intensity.png", width = 6.5, height = 9, units = "in", res = 300, type = "cairo", bg = "white")
print(p)
dev.off()


# Summarise values from the raster (fires per km²)
intensity_summary <- summary(values(r_km2))
total_expected_fires <- sum(values(r_km2), na.rm = TRUE)

# Format and display table
kable(
  data.frame(
    Statistic = c(
      "Minimum", "1st Quartile", "Median", "Mean",
      "3rd Quartile", "Maximum", "Missing (masked)",
      "Total expected fires (sum over land)"
    ),
    Value = c(
      round(intensity_summary["Min."], 2),
      round(intensity_summary["1st Qu."], 2),
      round(intensity_summary["Median"], 2),
      round(intensity_summary["Mean"], 2),
      round(intensity_summary["3rd Qu."], 2),
      round(intensity_summary["Max."], 2),
      intensity_summary["NA's"],
      round(total_expected_fires, 1)
    )
  ),
  caption = "Posterior mean fire intensity (fires per km²) across Great Britain"
)


# Load the GB land cover raster (1km aggregated classes)
LC_path <- "C:/Users/Bear/Desktop/Dissertation/DL_FIRE_M-C61_628685/data.landcover.2023/lcm-2023-1km_6023459/aggregate_class/gb2023lcm1km_dominant_aggregate.tif"
LC_dom <- terra::rast(LC_path)

# Check projection (should be EPSG:27700)
terra::crs(LC_dom)


# Basic plot of the GB-only land cover raster
plot(LC_dom,
     main = "2023 Dominant Land Cover (1km², Great Britain only)",
     col = viridis(10),
     axes = TRUE,
     legend = FALSE)


# Define the mapping from 1–10 aggregated classes (AC Identifiers)
agg_classes <- c(
  "1" = "Broadleaf woodland",
  "2" = "Coniferous woodland",
  "3" = "Arable",
  "4" = "Improved grassland",
  "5" = "Semi-natural grassland",
  "6" = "Mountain, heath and bog",
  "7" = "Saltwater",
  "8" = "Freshwater",
  "9" = "Coastal",
  "10" = "Built-up areas and gardens"
)

# Convert merged raster to dataframe for ggplot
lc_df <- as.data.frame(LC_dom, xy = TRUE, na.rm = TRUE)
names(lc_df)[3] <- "code"

# Filter only values in 1:10 (aggregated classes)
lc_df <- lc_df[lc_df$code %in% 1:10, ]

# Assign labels
lc_df$label <- factor(agg_classes[as.character(lc_df$code)],
                      levels = agg_classes)

# Plot
ggplot(lc_df, aes(x = x, y = y, fill = label)) +
  geom_raster() +
  coord_equal() +
  scale_fill_viridis_d(name = "Land cover (aggregated)", option = "D") +
  labs(
    title = "2023 Dominant Land Cover (1km²)",
    subtitle = "UKCEH 10-class aggregated land cover (Great Britain + Northern Ireland)"
  ) +
  theme_minimal() +
  theme(legend.position = "right")

# Aggregated class labels
agg_lookup <- c(
  "1" = "Broadleaf woodland",
  "2" = "Coniferous woodland",
  "3" = "Arable",
  "4" = "Improved grassland",
  "5" = "Semi-natural grassland",
  "6" = "Mountain, heath and bog",
  "7" = "Saltwater",
  "8" = "Freshwater",
  "9" = "Coastal",
  "10" = "Built-up areas and gardens"
)

# Raster -> data frame (BNG coords)
lc_df <- as.data.frame(LC_dom, xy = TRUE, na.rm = TRUE)
names(lc_df)[3] <- "code"
lc_df <- lc_df[lc_df$code %in% 1:10, ]
lc_df$label <- factor(agg_lookup[as.character(lc_df$code)], levels = agg_lookup)

# Boundary as sf
gb_sf <- sf::st_as_sf(gb_sp)

# Colour palette only: brighter broadleaf green; medium brown arable; softer yellow/orange grasslands; deeper purple heath/bog; darker grey built-up
col_map <- c(
  "Broadleaf woodland"         = "#2ECC71", # brighter green
  "Coniferous woodland"        = "#006400", # dark green
  "Arable"                     = "#B77E43", # medium brown/ochre
  "Improved grassland"         = "#F1D54E", # calm yellow
  "Semi-natural grassland"     = "#F39C12", # softer orange
  "Mountain, heath and bog"    = "#7A4E9C", # deeper purple
  "Saltwater"                  = "#1F78B4", # blue
  "Freshwater"                 = "#A6CEE3", # light blue
  "Coastal"                    = "#F4C27A", # sand
  "Built-up areas and gardens" = "#6E6E6E"  # darker grey
)

# Build plot (BNG draw; curved lat/long grid; degree tick labels)
p <- ggplot() +
  geom_raster(data = lc_df, aes(x = x, y = y, fill = label)) +
  geom_sf(data = gb_sf, fill = NA, color = "black", linewidth = 0.4) +
  scale_fill_manual(values = col_map, name = "Land cover (aggregated)", drop = FALSE) +
  coord_sf(
    crs = sf::st_crs(27700),
    default_crs = sf::st_crs(27700),
    datum = sf::st_crs(4326),
    xlim = c(0, 700000), ylim = c(0, 1300000), expand = FALSE
  ) +
  labs(x = "Easting", y = "Northing") +
  theme_bw(base_size = 11) +
  theme(
    plot.title = element_blank(),
    panel.grid.major = element_line(colour = "grey80", linewidth = 0.3),
    panel.grid.minor = element_blank(),
    legend.position = "right",
    legend.title = element_text(size = 10),
    legend.text = element_text(size = 9),
    legend.key.height = grid::unit(0.45, "cm")
  ) +
  guides(fill = guide_legend(ncol = 1, byrow = FALSE, title.position = "top", title.hjust = 0))

print(p)

ggsave("landcover2023_map.pdf", width = 6.5, height = 9, units = "in", dpi = 300)


# Make a copy of fire points data
firms_df_lc <- firms_df

# Extract raster land cover codes at fire locations
extracted <- terra::extract(LC_dom, vect(firms_df_lc))

# Check if any NA values (meaning points outside raster extent)
if(any(is.na(extracted[,2]))) {
  warning("Some fire points fall outside the land cover raster extent!")
}

# Define land cover class lookup (integer codes → labels)
agg_lookup <- c(
  "1" = "Broadleaf woodland",
  "2" = "Coniferous woodland",
  "3" = "Arable",
  "4" = "Improved grassland",
  "5" = "Semi-natural grassland",
  "6" = "Mountain, heath and bog",
  "7" = "Saltwater",
  "8" = "Freshwater",
  "9" = "Coastal",
  "10" = "Built-up areas and gardens"
)

# Add landcover as a factor column to firms_df_lc
firms_df_lc$landcover <- factor(agg_lookup[as.character(extracted[,2])],
                                levels = agg_lookup)

# Check new column
table(firms_df_lc$landcover, useNA = "ifany")

# 1. Set the reference level to something that exists in fire data
firms_df_lc$landcover <- relevel(firms_df_lc$landcover, ref = "Arable")

# 2. Explicitly add a 'coordinates' column to the data (INLABru needs this!)
firms_df_lc@data$coordinates <- coordinates(firms_df_lc)

# 3. Define component formula
cmp_lc <- coordinates ~ 
  landcover(main = landcover, model = "factor_contrast",
            hyper = list(prec = list(prior = "pc.prec", param = c(0.5, 0.01)))) +
  field(coordinates, model = spde)

# 4. Fit the LGCP model with land cover as a covariate
fit_lc <- lgcp(
  components = cmp_lc,
  data = firms_df_lc,
  domain = list(coordinates = mesh)
)

# 5. Extract and format summary of land cover effects
lc_tab <- as.data.frame(fit_lc$summary.random$landcover)
num_cols <- sapply(lc_tab, is.numeric)
lc_tab[, num_cols] <- lapply(lc_tab[, num_cols], round, 3)

# 6. Display the results as a table
knitr::kable(
  lc_tab,
  caption = "LGCP land-cover effects (relative to Arable)"
)

# End-to-end: compute land-cover-only prediction raster -> ggplot map
# (same axes/style as previous maps, no title, legend "Fires per km²"),
# and save using png()+print()+dev.off() to lc_only_prediction.png


# 1) Lookup for aggregated land-cover labels (levels must match model)
agg_lookup <- c(
  "1"="Broadleaf woodland","2"="Coniferous woodland","3"="Arable","4"="Improved grassland",
  "5"="Semi-natural grassland","6"="Mountain, heath and bog","7"="Saltwater","8"="Freshwater",
  "9"="Coastal","10"="Built-up areas and gardens"
)

# 2) Build prediction grid from LC_dom and map to model factor levels
grid_df <- as.data.frame(LC_dom, xy = TRUE, na.rm = FALSE)
names(grid_df)[3] <- "code"
grid_df$landcover <- factor(agg_lookup[as.character(grid_df$code)],
                            levels = levels(firms_df_lc$landcover))
grid_df <- grid_df[!is.na(grid_df$landcover), ]

# 3) Predict land-cover-only effect with fitted model
grid_spdf <- SpatialPointsDataFrame(
  coords = grid_df[, c("x","y")],
  data   = data.frame(landcover = grid_df$landcover),
  proj4string = CRS("+init=epsg:27700")
)
lp_lc <- predict(fit_lc, newdata = grid_spdf, formula = ~ landcover, n.samples = 100)

# 4) Write predictions back to a raster and exponentiate to intensity
logint_lc <- rast(LC_dom); values(logint_lc) <- NA_real_
cells <- cellFromXY(logint_lc, grid_df[, c("x","y")])
values(logint_lc)[cells] <- lp_lc$mean
names(logint_lc) <- "log_intensity"

r_df <- as.data.frame(logint_lc, xy = TRUE, na.rm = TRUE)
r_df$intensity <- exp(r_df$log_intensity)

# 5) Boundary (sp -> sf) for outline
gb_sf <- sf::st_as_sf(gb_sp)

# 6) Plot (BNG draw with curved lat/long grid + degree ticks; no in-plot title)
p <- ggplot() +
  geom_raster(data = r_df, aes(x = x, y = y, fill = intensity)) +
  geom_sf(data = gb_sf, fill = NA, color = "black", linewidth = 0.4) +
  scale_fill_gradientn(
    colours = c("white","yellow","orange","red"),
    name = "Relative intensity (land cover only)",
    na.value = "grey90"
  ) +
  coord_sf(
    crs = sf::st_crs(27700), default_crs = sf::st_crs(27700),
    datum = sf::st_crs(4326), xlim = c(0, 700000), ylim = c(0, 1300000),
    expand = FALSE
  ) +
  labs(x = "Easting", y = "Northing") +
  theme_bw(base_size = 11) +
  theme(
    plot.title = element_blank(),
    panel.grid.major = element_line(colour = "grey80", linewidth = 0.3),
    panel.grid.minor = element_blank()
  )

# 7) Save using the reliable method
print(p)
png("lc_only_prediction.png", width = 6.5, height = 9, units = "in", res = 300, type = "cairo", bg = "white")
print(p)
dev.off()

# Land-cover-only prediction as **fires per km²** (includes intercept), styled like previous maps,
# and saved reliably via png() + print(p) + dev.off().


# 1) Aggregated land-cover lookup (ensure levels match the model)
agg_lookup <- c(
  "1"="Broadleaf woodland","2"="Coniferous woodland","3"="Arable","4"="Improved grassland",
  "5"="Semi-natural grassland","6"="Mountain, heath and bog","7"="Saltwater","8"="Freshwater",
  "9"="Coastal","10"="Built-up areas and gardens"
)

# 2) Prediction grid from land-cover raster (BNG coords)
grid_df <- as.data.frame(LC_dom, xy = TRUE, na.rm = FALSE)
names(grid_df)[3] <- "code"
grid_df$landcover <- factor(agg_lookup[as.character(grid_df$code)],
                            levels = levels(firms_df_lc$landcover))
grid_df <- grid_df[!is.na(grid_df$landcover), ]

grid_spdf <- SpatialPointsDataFrame(
  coords = grid_df[, c("x","y")],
  data   = data.frame(landcover = grid_df$landcover),
  proj4string = CRS("+init=epsg:27700")
)

# 3) Predict land-cover effect; convert to intensity per km^2
lp_lc <- predict(fit_lc, newdata = grid_spdf, formula = ~ landcover, n.samples = 100)

# Intercept mean (fallback for naming)
int_name <- if ("(Intercept)" %in% rownames(fit_lc$summary.fixed)) "(Intercept)" else "Intercept"
beta0    <- fit_lc$summary.fixed[int_name, "mean"]

eta_mean <- lp_lc$mean + beta0                 # linear predictor including intercept
lambda_km2 <- exp(eta_mean) * 1e6              # intensity per km^2 (LGCP is per m^2 → ×1e6)

# 4) Rasterise predictions
int_r <- rast(LC_dom); values(int_r) <- NA_real_
cells <- cellFromXY(int_r, grid_df[, c("x","y")])
values(int_r)[cells] <- lambda_km2
names(int_r) <- "fires_km2"

# 5) Data frame for ggplot + GB boundary as sf
r_df_km2 <- as.data.frame(int_r, xy = TRUE, na.rm = TRUE)
gb_sf <- sf::st_as_sf(gb_sp)

# 6) Plot (BNG draw with curved lat/long grid + degree ticks; no in-plot title)
p <- ggplot() +
  geom_raster(data = r_df_km2, aes(x = x, y = y, fill = fires_km2)) +
  geom_sf(data = gb_sf, fill = NA, color = "black", linewidth = 0.4) +
  scale_fill_gradientn(
    colours = c("white","yellow","orange","red"),
    name = "Fires per km²",
    na.value = "grey90"
  ) +
  coord_sf(
    crs = sf::st_crs(27700), default_crs = sf::st_crs(27700),
    datum = sf::st_crs(4326), xlim = c(0, 700000), ylim = c(0, 1300000),
    expand = FALSE
  ) +
  labs(x = "Easting", y = "Northing") +
  theme_bw(base_size = 11) +
  theme(
    plot.title = element_blank(),
    panel.grid.major = element_line(colour = "grey80", linewidth = 0.3),
    panel.grid.minor = element_blank()
  )

# 7) Save reliably
print(p)
png("lc_only_prediction_km2.png", width = 6.5, height = 9, units = "in", res = 300, type = "cairo", bg = "white")
print(p)
dev.off()




# Assuming:
# - firms_df_lc has coordinates, landcover factor column, and is projected
# - mesh and spde are already defined

# 1. Define model components with landcover covariate + spatial field
cmp_full <- coordinates ~ 
  landcover(main = landcover, model = "factor_contrast",
            hyper = list(prec = list(prior = "pc.prec", param = c(0.5, 0.01)))) +
  field(coordinates, model = spde)

# 2. Fit LGCP model
fit_full <- lgcp(
  components = cmp_full,
  data       = firms_df_lc,
  domain     = list(coordinates = mesh)
)

# 3. Create prediction grid (from LC raster)
grid_df <- as.data.frame(LC_dom, xy = TRUE, na.rm = FALSE)
names(grid_df)[3] <- "landcover"
# Define the mapping: raw raster values to land cover labels
lc_mapping <- c(
  "1"  = "Broadleaved woodland",
  "2"  = "Coniferous woodland",
  "3"  = "Arable",
  "4"  = "Improved grassland",
  "5"  = "Semi-natural grassland",
  "6"  = "Mountain, heath and bog",
  "7"  = "Saltwater",
  "8"  = "Freshwater",
  "9"  = "Coastal",
  "10" = "Built-up areas and gardens"
)

# Convert raster values to factor levels used in the model
grid_df$landcover <- factor(
  lc_mapping[as.character(grid_df$landcover)],
  levels = levels(firms_df_lc$landcover)
)

grid_df$x <- as.numeric(grid_df$x)
grid_df$y <- as.numeric(grid_df$y)

grid_spdf <- SpatialPointsDataFrame(
  coords      = grid_df[, c("x", "y")],
  data        = data.frame(landcover = grid_df$landcover),
  proj4string = CRS("+init=epsg:27700")
)

# 4. Predict log-intensity including spatial field + covariate
lp_full <- predict(
  fit_full,
  newdata   = grid_spdf,
  formula   = ~ landcover + field,
  n.samples = 100
)

# 5. Convert prediction to raster
logint_full_raster <- setValues(rast(LC_dom), lp_full$mean)

# 6. Plot with heat color scale
r_df <- as.data.frame(logint_full_raster, xy = TRUE, na.rm = TRUE)
colnames(r_df)[3] <- "log_intensity"

ggplot(r_df, aes(x = x, y = y, fill = log_intensity)) +
  geom_raster() +
  scale_fill_gradientn(
    colours = rev(RColorBrewer::brewer.pal(9, "YlOrRd")),
    name = "Log-Intensity"
  ) +
  coord_equal() +
  labs(title = "Predicted Log-Intensity (Land Cover + Spatial Field)",
       x = "Easting", y = "Northing") +
  theme_minimal()


# PLOT-ONLY (no refit/no re-predict): rework the visual of existing r_df (x, y, log_intensity)
# to match prior maps (curved lat/long grid, degree tick labels, no in-plot title),
# and save with the reliable png() + print(p) + dev.off() method.

library(ggplot2)
library(sf)

p <- ggplot() +
  geom_raster(data = r_df, aes(x = x, y = y, fill = log_intensity)) +
  scale_fill_gradientn(
    colours = rev(RColorBrewer::brewer.pal(9, "YlOrRd")),
    name = "Log-intensity"
  ) +
  coord_sf(
    crs = sf::st_crs(27700),
    default_crs = sf::st_crs(27700),
    datum = sf::st_crs(4326),             # curved lat/long graticule + degree tick labels
    xlim = c(0, 700000), ylim = c(0, 1300000),
    expand = FALSE
  ) +
  labs(x = "Easting", y = "Northing") +
  theme_bw(base_size = 11) +
  theme(
    plot.title = element_blank(),
    panel.grid.major = element_line(colour = "grey80", linewidth = 0.3),
    panel.grid.minor = element_blank()
  )

print(p)
png("lgcp_full_logintensity.png", width = 6.5, height = 9, units = "in", res = 300, type = "cairo", bg = "white")
print(p)
dev.off()


# Extract raw predicted log-intensity values
log_pred <- lp_full$mean[!is.na(lp_full$mean)]

# Summary of log-intensity
log_summary <- summary(log_pred)

# Exponentiate to get predicted intensity (fires per km², since raster is 1 km² resolution)
intensity <- exp(log_pred)

# Summary of intensity (linear scale)
intensity_summary <- summary(intensity)

# 95th percentile of predicted intensity
intensity_95th <- quantile(intensity, 0.95, na.rm = TRUE)

# Total expected number of fires across GB (sum of expected fires per cell)
total_expected_fires <- sum(intensity, na.rm = TRUE)

# Display all summaries
cat("📊 Summary of predicted log-intensity (raw):\n")
print(log_summary)

cat("\n📊 Summary of predicted intensity (fires per km²):\n")
print(intensity_summary)

cat("\n📈 95th percentile of predicted intensity:\n")
print(intensity_95th)

cat("\n🔥 Total expected fires across GB:\n")
print(round(total_expected_fires, 2))


# Remove NA values
log_pred <- lp_full$mean[!is.na(lp_full$mean)]

# Generate quantiles from 0% to 100% in 1% steps
log_quantiles <- quantile(log_pred, probs = seq(0, 1, by = 0.01))

# Print nicely
print(round(log_quantiles, 2))
# Zoom in on upper 90–100% quantiles
tail_quantiles <- quantile(log_pred, probs = seq(0.90, 1, by = 0.01))
print(round(tail_quantiles, 2))


# Filter for zoom range: log-intensity between 0 and 20
log_pred_zoom <- log_pred[log_pred > 0 & log_pred <= 20]

# Plot refined histogram
hist(
  log_pred_zoom,
  breaks = 100,
  main = "",
  xlab = "Log-Intensity",
  col = "tomato",
  border = "white"
)

# Add reference lines
abline(v = quantile(log_pred, c(0.60, 0.70, 0.80)), col = c("blue", "green", "purple"), lty = 2)
legend("topright", legend = c("60%", "70%", "80%"),
       col = c("blue", "green", "purple"), lty = 2, bty = "n")


# Save the zoomed-in log-intensity histogram
png("log_intensity_histogram_trimmed.png", width = 800, height = 600, res = 120)

# Plot histogram
hist(log_pred[log_pred > 0 & log_pred <= 20],
     breaks = 100,
     main = "",
     xlab = "Log-Intensity",
     col = "tomato",
     border = "white")

# Add quantile reference lines
abline(v = quantile(log_pred, c(0.60, 0.70, 0.80)), col = c("blue", "green", "purple"), lty = 2)
legend("topright", legend = c("60%", "70%", "80%"),
       col = c("blue", "green", "purple"), lty = 2, bty = "n")

dev.off()


# 1. Get raw predicted values
log_pred <- lp_full$mean[!is.na(lp_full$mean)]
intensity <- exp(log_pred)

# 2. Create summary table
summary_table <- data.frame(
  Scale = c("Log-Intensity", "Log-Intensity", "Log-Intensity", "Log-Intensity", "Log-Intensity", "Log-Intensity",
            "Intensity", "Intensity", "Intensity", "Intensity", "Intensity", "Intensity", "Intensity"),
  Statistic = c("Min", "1st Quartile", "Median", "Mean", "3rd Quartile", "Max",
                "Min", "1st Quartile", "Median", "Mean", "3rd Quartile", "Max", "Total Fires"),
  Value = c(
    round(min(log_pred), 2),
    round(quantile(log_pred, 0.25), 2),
    round(median(log_pred), 2),
    round(mean(log_pred), 2),
    round(quantile(log_pred, 0.75), 2),
    round(max(log_pred), 2),
    
    round(min(intensity), 2),
    round(quantile(intensity, 0.25), 2),
    round(median(intensity), 2),
    mean(intensity),  # likely to be Inf
    round(quantile(intensity, 0.75), 2),
    max(intensity),   # likely to be Inf
    sum(intensity, na.rm = TRUE)  # total predicted fires
  )
)

print(summary_table)


# Step 1: Extract prediction values
log_pred_full <- lp_full$mean
log_pred_full <- log_pred_full[!is.na(log_pred_full)]  # remove NA for quantile

# Step 2: Compute 80th percentile on log scale
log_cap_full <- quantile(log_pred_full, 0.70)

# Step 3: Clamp log prediction vector
log_pred_clipped_full <- pmin(lp_full$mean, log_cap_full)

# Step 4: Exponentiate to get intensity
intensity_clipped_full <- exp(log_pred_clipped_full)

# Step 5: Create raster (fires per km²)
r_raster_full <- setValues(rast(LC_dom), intensity_clipped_full)

# Step 6: Mask to GB using raster package for compatibility
r_raster_r_full <- raster::raster(r_raster_full)  # convert to raster format
r_cropped_full <- raster::crop(r_raster_r_full, gb_sp)
r_masked_full <- raster::mask(r_cropped_full, gb_sp)

# Step 7: Already in km², no need to rescale
r_km2_full <- terra::rast(r_masked_full)  # convert back to terra if needed

# Step 8: Plot
plot(r_km2_full,
     main = paste0("Fire Intensity (70th percentile clipped at ", round(exp(log_cap_full), 1), " fires/km²)"),
     col = rev(heat.colors(50)),
     zlim = c(0, round(exp(log_cap_full), 1)))
plot(gb_sp, add = TRUE, border = "black", lwd = 0.8)



# 70th-percentile–clipped intensity map (land cover + field), styled like previous maps:
# - no in-plot title
# - BNG draw with curved lat/long graticule and degree tick labels
# - legend "Fires per km²"
# - save via png() + print(p) + dev.off() to lgcp_fullmap_capped80.png

library(sf)
library(ggplot2)

# Raster -> data frame for ggplot
r_df_full <- as.data.frame(r_km2_full, xy = TRUE, na.rm = TRUE)
names(r_df_full)[3] <- "fires_km2"

# GB outline as sf
gb_sf <- sf::st_as_sf(gb_sp)

# Upper limit from clip (on natural scale)
cap_val <- exp(log_cap_full)

p <- ggplot() +
  geom_raster(data = r_df_full, aes(x = x, y = y, fill = fires_km2)) +
  geom_sf(data = gb_sf, fill = NA, color = "black", linewidth = 0.4) +
  scale_fill_gradientn(
    colours = rev(heat.colors(50)),
    name = "Fires per km²",
    limits = c(0, cap_val),
    oob = scales::squish
  ) +
  coord_sf(
    crs = sf::st_crs(27700),
    default_crs = sf::st_crs(27700),
    datum = sf::st_crs(4326),             # curved lat/long grid + degree tick labels
    xlim = c(0, 700000), ylim = c(0, 1300000),
    expand = FALSE
  ) +
  labs(x = "Easting", y = "Northing") +
  theme_bw(base_size = 11) +
  theme(
    plot.title = element_blank(),
    panel.grid.major = element_line(colour = "grey80", linewidth = 0.3),
    panel.grid.minor = element_blank()
  )

print(p)
png("lgcp_fullmap_capped80.png", width = 6.5, height = 9, units = "in", res = 300, type = "cairo", bg = "white")
print(p)
dev.off()


# Extract values from the *full model* raster (fires per km², 1 km² resolution)
vals_full <- as.numeric(values(r_km2_full))

# Get summary stats
summary_km2_full <- summary(vals_full)
total_expected_fires_full <- sum(vals_full, na.rm = TRUE)

# Format and display table
kable(
  data.frame(
    Statistic = c(
      "Minimum", "1st Quartile", "Median", "Mean",
      "3rd Quartile", "Maximum (clipped)", "Missing (NA)",
      "Total expected fires (over land)"
    ),
    Value = c(
      round(summary_km2_full["Min."], 2),
      round(summary_km2_full["1st Qu."], 2),
      round(summary_km2_full["Median"], 2),
      round(summary_km2_full["Mean"], 2),
      round(summary_km2_full["3rd Qu."], 2),
      round(summary_km2_full["Max."], 2),
      summary_km2_full["NA's"],
      round(total_expected_fires_full, 1)
    )
  ),
  caption = "Posterior mean fire intensity (fires per km²) across Great Britain from the full LGCP model (clipped at 70th percentile)"
)


# same model, just add samples to get sd & CIs
pred <- predict(fit, pred_grid, ~ exp(field), n.samples = 1000)

# you'll have:
# pred$mean, pred$sd, pred$q0.025, pred$q0.975
pred$cv <- pred$sd / pmax(pred$mean, 1e-12)  # optional: relative uncertainty


# 1) Build CV raster from predictions
coords <- sp::coordinates(pred_grid)
cv_xyz <- data.frame(x = coords[,1], y = coords[,2], cv = pred$cv)
r_cv <- raster::rasterFromXYZ(cv_xyz)
raster::crs(r_cv) <- raster::crs(pred_grid)

# 2) Reproject boundary to match raster CRS and mask
gb_sp_bng <- sp::spTransform(gb_sp, raster::crs(r_cv))
r_cv_land <- raster::mask(raster::crop(r_cv, gb_sp_bng), gb_sp_bng)

# 3) Raster -> data frame (same workflow as mean map)
r_df_cv <- as.data.frame(r_cv_land, xy = TRUE)
names(r_df_cv) <- c("x", "y", "cv")
r_df_cv <- r_df_cv[is.finite(r_df_cv$cv), ]

# 4) Plot and save using existing style
gb_sf <- sf::st_as_sf(gb_sp)

p_cv <- ggplot() +
  geom_raster(data = r_df_cv, aes(x = x, y = y, fill = cv), interpolate = TRUE) +
  geom_sf(data = gb_sf, fill = NA, color = "black", linewidth = 0.4) +
  scale_fill_gradientn(colours = rev(heat.colors(100)), name = "CV (sd/mean)",
                       breaks = pretty(range(r_df_cv$cv), n = 5)) +
  coord_sf(
    crs = sf::st_crs(27700),
    default_crs = sf::st_crs(27700),
    datum = sf::st_crs(4326),
    xlim = c(0, 700000), ylim = c(0, 1300000), expand = FALSE
  ) +
  labs(x = "Easting", y = "Northing") +
  theme_bw(base_size = 11) +
  theme(
    plot.title = element_blank(),
    panel.grid.major = element_line(colour = "grey80", linewidth = 0.3),
    panel.grid.minor = element_blank()
  )

print(p_cv)

png("lgcp_relative_uncertainty_cv_land.png", width = 6.5, height = 9,
    units = "in", res = 300, type = "cairo", bg = "white")
print(p_cv)
dev.off()


# Land mask (TRUE on land, FALSE at sea; no NAs)
gb_bng   <- sp::spTransform(gb_sp, sp::CRS(proj4string(pred_grid)))
ov       <- sp::over(pred_grid, gb_bng)     # data.frame of polygon attributes
land_idx <- !is.na(ov[[1]])                 # logical vector

# Land-only CV
cv   <- pred$cv
keep <- land_idx & is.finite(cv)

cv_stats <- data.frame(
  Statistic = c("Min","Q1","Median","Mean","Q3","Max","P90","P99",
                "Share CV<0.5","Share CV<1.0","N (land)","NAs (land)"),
  Value = c(
    min(cv[keep], na.rm = TRUE),
    quantile(cv[keep], 0.25, na.rm = TRUE),
    median(cv[keep], na.rm = TRUE),
    mean(cv[keep], na.rm = TRUE),
    quantile(cv[keep], 0.75, na.rm = TRUE),
    max(cv[keep], na.rm = TRUE),
    quantile(cv[keep], 0.90, na.rm = TRUE),
    quantile(cv[keep], 0.99, na.rm = TRUE),
    mean(cv[keep] < 0.5, na.rm = TRUE),
    mean(cv[keep] < 1.0, na.rm = TRUE),
    sum(keep, na.rm = TRUE),
    sum(land_idx & !is.finite(cv), na.rm = TRUE)
  )
)

cv_stats$Value <- round(cv_stats$Value, 3)

knitr::kable(cv_stats,
             align = c("l","r"),
             caption = "Model 1 — Relative uncertainty (CV = sd/mean) over land pixels")

write.csv(cv_stats, "m1_cv_summary.csv", row.names = FALSE)

# Hyperparameters table unchanged
knitr::kable(fit$summary.hyperpar, digits = 3,
             caption = "Model 1 — SPDE hyperparameters")


# 1) 95% CI width at each grid point
width95 <- pred$q0.975 - pred$q0.025

# 2) Make a raster from prediction grid + width
coords <- sp::coordinates(pred_grid)
w_xyz  <- data.frame(x = coords[,1], y = coords[,2], width95 = width95)
r_w    <- raster::rasterFromXYZ(w_xyz)
raster::crs(r_w) <- raster::crs(pred_grid)

# 3) Mask to land
gb_sp_bng <- sp::spTransform(gb_sp, raster::crs(r_w))
r_w_land  <- raster::mask(raster::crop(r_w, gb_sp_bng), gb_sp_bng)

# 4) Raster -> data frame
r_df_w <- as.data.frame(r_w_land, xy = TRUE)
names(r_df_w) <- c("x", "y", "width95")
r_df_w <- r_df_w[is.finite(r_df_w$width95), ]

# 5) Plot 
gb_sf <- sf::st_as_sf(gb_sp)

p_w <- ggplot() +
  geom_raster(data = r_df_w, aes(x = x, y = y, fill = width95), interpolate = TRUE) +
  geom_sf(data = gb_sf, fill = NA, color = "black", linewidth = 0.4) +
  scale_fill_gradientn(colours = rev(heat.colors(100)),
                       name = "95% CI width",
                       breaks = pretty(range(r_df_w$width95), n = 5)) +
  coord_sf(
    crs = sf::st_crs(27700),
    default_crs = sf::st_crs(27700),
    datum = sf::st_crs(4326),
    xlim = c(0, 700000), ylim = c(0, 1300000), expand = FALSE
  ) +
  labs(x = "Easting", y = "Northing") +
  theme_bw(base_size = 11) +
  theme(
    plot.title = element_blank(),
    panel.grid.major = element_line(colour = "grey80", linewidth = 0.3),
    panel.grid.minor = element_blank()
  )

print(p_w)

png("lgcp_ciwidth_map_m1.png", width = 6.5, height = 9, units = "in",
    res = 300, type = "cairo", bg = "white")
print(p_w)
dev.off()

w <- r_df_w$width95  # land-only values from masked raster->df
w_stats <- data.frame(
  Statistic = c("Min","Q1","Median","Mean","Q3","Max","P90","P99"),
  Value = round(c(min(w,na.rm=TRUE),
                  quantile(w,0.25,na.rm=TRUE),
                  median(w,na.rm=TRUE),
                  mean(w,na.rm=TRUE),
                  quantile(w,0.75,na.rm=TRUE),
                  max(w,na.rm=TRUE),
                  quantile(w,0.90,na.rm=TRUE),
                  quantile(w,0.99,na.rm=TRUE)), 3)
)
knitr::kable(w_stats, align=c("l","r"),
             caption="Model 1 — 95% CI width (fires km$^{-2}$) over land pixels")


# --- insert these lines just before predicting with fit_lc ---

# Give pred_grid a data slot and add the 'coordinates' column expected by field(coordinates, ...)
pred_grid <- SpatialPointsDataFrame(
  pred_grid,
  data = data.frame(coordinates = sp::coordinates(pred_grid))
)

# Add land-cover factor at grid points with the SAME levels as in training
lc_codes <- terra::extract(LC_dom, terra::vect(pred_grid))[, 2]   # integers 1..10
pred_grid$landcover <- factor(
  agg_lookup[as.character(lc_codes)],
  levels = levels(firms_df_lc$landcover)  # keeps "Arable" as reference
)

# Land-cover–only predictions + uncertainty
pred_lc <- predict(fit_lc, pred_grid, ~ exp(landcover), n.samples = 1000)
pred_lc$cv      <- pred_lc$sd / pmax(pred_lc$mean, 1e-12)
pred_lc$width95 <- pred_lc$q0.975 - pred_lc$q0.025


# Build a raster of CV from pred_lc at pred_grid coords
coords <- sp::coordinates(pred_grid)
cv_xyz <- data.frame(x = coords[,1], y = coords[,2], cv = pred_lc$cv)

r_cv <- raster::rasterFromXYZ(cv_xyz)
raster::crs(r_cv) <- raster::crs(pred_grid)

# Mask to GB land
gb_sp_bng <- sp::spTransform(gb_sp, raster::crs(r_cv))
r_cv_land <- raster::mask(raster::crop(r_cv, gb_sp_bng), gb_sp_bng)

# Raster -> data frame
r_df_cv <- as.data.frame(r_cv_land, xy = TRUE)
names(r_df_cv) <- c("x", "y", "cv")
r_df_cv <- r_df_cv[is.finite(r_df_cv$cv), ]

# Plot 
gb_sf <- sf::st_as_sf(gb_sp)

p_cv <- ggplot() +
  geom_raster(data = r_df_cv, aes(x = x, y = y, fill = cv), interpolate = TRUE) +
  geom_sf(data = gb_sf, fill = NA, color = "black", linewidth = 0.4) +
  scale_fill_gradientn(colours = rev(heat.colors(100)),
                       name = "CV (sd/mean)",
                       breaks = pretty(range(r_df_cv$cv), n = 5)) +
  coord_sf(
    crs = sf::st_crs(27700),
    default_crs = sf::st_crs(27700),
    datum = sf::st_crs(4326),
    xlim = c(0, 700000), ylim = c(0, 1300000), expand = FALSE
  ) +
  labs(x = "Easting", y = "Northing") +
  theme_bw(base_size = 11) +
  theme(
    plot.title = element_blank(),
    panel.grid.major = element_line(colour = "grey80", linewidth = 0.3),
    panel.grid.minor = element_blank()
  )

print(p_cv)


png("lgcp_relative_uncertainty_cv_m2.png", width = 6.5, height = 9, units = "in",
    res = 300, type = "cairo", bg = "white")
print(p_cv)
dev.off()

# Land mask using GB boundary and prediction points (BNG)
gb_bng   <- sp::spTransform(gb_sp, sp::CRS(proj4string(pred_grid)))
ov       <- sp::over(pred_grid, gb_bng)         # polygon overlay
land_idx <- !is.na(ov[, 1])                     # TRUE = on land

# Land-only CV vector
cv       <- pred_lc$cv
cv_land  <- cv[land_idx & is.finite(cv)]

# Summary table (land only)
cv_stats_lc <- data.frame(
  Statistic = c("Min","Q1","Median","Mean","Q3","Max","P90","P99",
                "Share CV<0.5","Share CV<1.0","N (land)","NAs (land)"),
  Value = c(
    min(cv_land, na.rm = TRUE),
    quantile(cv_land, 0.25, na.rm = TRUE),
    median(cv_land, na.rm = TRUE),
    mean(cv_land, na.rm = TRUE),
    quantile(cv_land, 0.75, na.rm = TRUE),
    max(cv_land, na.rm = TRUE),
    quantile(cv_land, 0.90, na.rm = TRUE),
    quantile(cv_land, 0.99, na.rm = TRUE),
    mean(cv_land < 0.5, na.rm = TRUE),
    mean(cv_land < 1.0, na.rm = TRUE),
    length(cv_land),
    sum(land_idx & !is.finite(cv), na.rm = TRUE)
  )
)

cv_stats_lc$Value <- round(cv_stats_lc$Value, 3)

knitr::kable(cv_stats_lc,
             align = c("l","r"),
             caption = "Model 2 (land-cover only) — Relative uncertainty (CV = sd/mean) over land pixels")

# Hyperparameters table
knitr::kable(fit_lc$summary.hyperpar, digits = 3,
             caption = "Model 2 (land-cover only) — Hyperparameters")


# 1) 95% CI width at each grid point
width95 <- pred_lc$q0.975 - pred_lc$q0.025

# 2) Make a raster from prediction grid + width
coords <- sp::coordinates(pred_grid)
w_xyz  <- data.frame(x = coords[,1], y = coords[,2], width95 = width95)
r_w    <- raster::rasterFromXYZ(w_xyz)
raster::crs(r_w) <- raster::crs(pred_grid)

# 3) Mask to land
gb_sp_bng <- sp::spTransform(gb_sp, raster::crs(r_w))
r_w_land  <- raster::mask(raster::crop(r_w, gb_sp_bng), gb_sp_bng)

# 4) Raster -> data frame
r_df_w <- as.data.frame(r_w_land, xy = TRUE)
names(r_df_w) <- c("x", "y", "width95")
r_df_w <- r_df_w[is.finite(r_df_w$width95), ]

# 5) Plot
gb_sf <- sf::st_as_sf(gb_sp)

p_w <- ggplot() +
  geom_raster(data = r_df_w, aes(x = x, y = y, fill = width95), interpolate = TRUE) +
  geom_sf(data = gb_sf, fill = NA, color = "black", linewidth = 0.4) +
  scale_fill_gradientn(colours = rev(heat.colors(100)),
                       name = "95% CI width",
                       breaks = pretty(range(r_df_w$width95), n = 5)) +
  coord_sf(
    crs = sf::st_crs(27700),
    default_crs = sf::st_crs(27700),
    datum = sf::st_crs(4326),
    xlim = c(0, 700000), ylim = c(0, 1300000), expand = FALSE
  ) +
  labs(x = "Easting", y = "Northing") +
  theme_bw(base_size = 11) +
  theme(
    plot.title = element_blank(),
    panel.grid.major = element_line(colour = "grey80", linewidth = 0.3),
    panel.grid.minor = element_blank()
  )

print(p_w)

png("lgcp_ciwidth_map_m2.png", width = 6.5, height = 9, units = "in",
    res = 300, type = "cairo", bg = "white")
print(p_w)
dev.off()


# 95% CI width 
width95 <- pred_lc$q0.975 - pred_lc$q0.025

# Land mask (BNG)
gb_bng   <- sp::spTransform(gb_sp, sp::CRS(proj4string(pred_grid)))
ov       <- sp::over(pred_grid, gb_bng)
land_idx <- !is.na(ov[, 1])

# Land-only vector
w <- width95[land_idx & is.finite(width95)]

# Summary table (land only)
w_stats <- data.frame(
  Statistic = c("Min","Q1","Median","Mean","Q3","Max","P90","P99","N (land)","NAs (land)"),
  Value = c(
    min(w, na.rm = TRUE),
    quantile(w, 0.25, na.rm = TRUE),
    median(w, na.rm = TRUE),
    mean(w, na.rm = TRUE),
    quantile(w, 0.75, na.rm = TRUE),
    max(w, na.rm = TRUE),
    quantile(w, 0.90, na.rm = TRUE),
    quantile(w, 0.99, na.rm = TRUE),
    sum(land_idx & is.finite(width95)),
    sum(land_idx & !is.finite(width95))
  )
)

w_stats$Value <- round(w_stats$Value, 3)

knitr::kable(w_stats, align = c("l","r"),
             caption = "Model 2 (land-cover only) — 95% CI width (fires km$^{-2}$) over land pixels")

# optional: save to disk
write.csv(w_stats, "m2_ciwidth_summary.csv", row.names = FALSE)


# Give pred_grid a data slot + 'coordinates' column, and add land-cover factor
pred_grid <- SpatialPointsDataFrame(pred_grid,
                                    data = data.frame(coordinates = sp::coordinates(pred_grid)))
lc_codes <- terra::extract(LC_dom, terra::vect(pred_grid))[,2]
pred_grid$landcover <- factor(agg_lookup[as.character(lc_codes)],
                              levels = levels(firms_df_lc$landcover))

# Keep land-only and valid land-cover cells
gb_bng  <- sp::spTransform(gb_sp, sp::CRS(proj4string(pred_grid)))
on_land <- !is.na(sp::over(pred_grid, gb_bng)[,1])
pg      <- pred_grid[on_land & !is.na(pred_grid$landcover), ]

pred_log <- predict(fit_full, pg, ~ landcover + field)   # returns mean & sd for log λ


coords <- sp::coordinates(pg)
sd_xyz <- data.frame(x = coords[,1], y = coords[,2], sd = pred_log$sd)

r_sd <- raster::rasterFromXYZ(sd_xyz); raster::crs(r_sd) <- raster::crs(pg)
r_df_sd <- as.data.frame(r_sd, xy = TRUE); names(r_df_sd) <- c("x","y","sd")
r_df_sd <- r_df_sd[is.finite(r_df_sd$sd), ]

gb_sf <- sf::st_as_sf(gb_sp)
p_sd <- ggplot() +
  geom_raster(data = r_df_sd, aes(x = x, y = y, fill = sd), interpolate = TRUE) +
  geom_sf(data = gb_sf, fill = NA, color = "black", linewidth = 0.4) +
  scale_fill_gradientn(colours = rev(heat.colors(100)), name = "sd(log \u03BB)",
                       breaks = pretty(range(r_df_sd$sd), n = 5)) +
  coord_sf(crs = sf::st_crs(27700), default_crs = sf::st_crs(27700),
           datum = sf::st_crs(4326), xlim = c(0,700000), ylim = c(0,1300000), expand = FALSE) +
  labs(x = "Easting", y = "Northing") + theme_bw(base_size = 11)

print(p_sd)
png("lgcp_sdlog_map_m3.png", width = 6.5, height = 9, units = "in",
    res = 300, type = "cairo", bg = "white")
print(p_sd); dev.off()


# Predict log-intensity (η) on land-only grid
pred_log <- predict(fit_full, pg, ~ landcover + field)

# sd(log λ) summary over land pixels
sd_vals <- pred_log$sd

sd_stats_full <- data.frame(
  Statistic = c("Min","Q1","Median","Mean","Q3","Max","P90","P99","N (land)"),
  Value = c(
    min(sd_vals, na.rm = TRUE),
    quantile(sd_vals, 0.25, na.rm = TRUE),
    median(sd_vals, na.rm = TRUE),
    mean(sd_vals, na.rm = TRUE),
    quantile(sd_vals, 0.75, na.rm = TRUE),
    max(sd_vals, na.rm = TRUE),
    quantile(sd_vals, 0.90, na.rm = TRUE),
    quantile(sd_vals, 0.99, na.rm = TRUE),
    sum(is.finite(sd_vals))
  )
)

sd_stats_full$Value <- round(sd_stats_full$Value, 3)

knitr::kable(sd_stats_full,
             align = c("l","r"),
             caption = "Model 3 (full) — sd(log λ) over land pixels")

# (Optional: save)
write.csv(sd_stats_full, "m3_sdlog_summary.csv", row.names = FALSE)

# Hyperparameters
knitr::kable(fit_full$summary.hyperpar, digits = 3,
             caption = "Model 3 (full) — Hyperparameters")

# 1) From  existing log-scale predictions
# (if needed: pred_log <- predict(fit_full, pg, ~ landcover + field))
mu    <- pred_log$mean
sigma <- pmax(pred_log$sd, 0)

q025    <- exp(mu + qnorm(0.025) * sigma)
q975    <- exp(mu + qnorm(0.975) * sigma)
width95 <- q975 - q025

# 2) Raster -> df -> ggplot 
coords <- sp::coordinates(pg)
w_xyz  <- data.frame(x = coords[,1], y = coords[,2], width95 = width95)
r_w    <- raster::rasterFromXYZ(w_xyz); raster::crs(r_w) <- raster::crs(pg)

r_df_w <- as.data.frame(r_w, xy = TRUE)
names(r_df_w) <- c("x","y","width95")
r_df_w <- r_df_w[is.finite(r_df_w$width95), ]

gb_sf <- sf::st_as_sf(gb_sp)

p_w <- ggplot() +
  geom_raster(data = r_df_w, aes(x = x, y = y, fill = width95), interpolate = TRUE) +
  geom_sf(data = gb_sf, fill = NA, color = "black", linewidth = 0.4) +
  scale_fill_gradientn(colours = rev(heat.colors(100)),
                       name = "95% CI width",
                       breaks = pretty(range(r_df_w$width95), n = 5)) +
  coord_sf(crs = sf::st_crs(27700), default_crs = sf::st_crs(27700),
           datum = sf::st_crs(4326), xlim = c(0,700000), ylim = c(0,1300000), expand = FALSE) +
  labs(x = "Easting", y = "Northing") +
  theme_bw(base_size = 11)

print(p_w)
png("lgcp_ciwidth_map_m3.png", width = 6.5, height = 9, units = "in",
    res = 300, type = "cairo", bg = "white")
print(p_w); dev.off()


# 95% CI width on intensity scale
mu    <- pred_log$mean
sigma <- pmax(pred_log$sd, 0)
q025  <- exp(mu + qnorm(0.025) * sigma)
q975  <- exp(mu + qnorm(0.975) * sigma)
width95 <- q975 - q025

# 90th percentile threshold (land-only grid 'pg')
thr90 <- quantile(width95, 0.90, na.rm = TRUE)
share_clipped <- mean(width95 > thr90, na.rm = TRUE)  # for caption/log

# Clamp for plotting
coords <- sp::coordinates(pg)
w_xyz  <- data.frame(x = coords[,1], y = coords[,2],
                     width95_p = pmin(width95, thr90))

# Raster -> df -> ggplot 
r_w   <- raster::rasterFromXYZ(w_xyz); raster::crs(r_w) <- raster::crs(pg)
r_df  <- as.data.frame(r_w, xy = TRUE)
names(r_df) <- c("x","y","width95_p")
r_df  <- r_df[is.finite(r_df$width95_p), ]

gb_sf <- sf::st_as_sf(gb_sp)
p_w <- ggplot() +
  geom_raster(data = r_df, aes(x = x, y = y, fill = width95_p), interpolate = TRUE) +
  geom_sf(data = gb_sf, fill = NA, color = "black", linewidth = 0.4) +
  scale_fill_gradientn(colours = rev(heat.colors(100)),
                       name = "95% CI width (P90 clip)",
                       breaks = pretty(range(r_df$width95_p), n = 5)) +
  coord_sf(crs = sf::st_crs(27700), default_crs = sf::st_crs(27700),
           datum = sf::st_crs(4326), xlim = c(0,700000), ylim = c(0,1300000), expand = FALSE) +
  labs(x = "Easting", y = "Northing") +
  theme_bw(base_size = 11)

print(p_w)
png("lgcp_ciwidth_map_m3_p90.png", width = 6.5, height = 9, units = "in",
    res = 300, type = "cairo", bg = "white")
print(p_w); dev.off()


# CI width on intensity scale from log-scale summaries
mu    <- pred_log$mean
sigma <- pmax(pred_log$sd, 0)

q025    <- exp(mu + qnorm(0.025) * sigma)
q975    <- exp(mu + qnorm(0.975) * sigma)
width95 <- q975 - q025

# Land-only vector (pg is already land-only); keep finite values for stats
finite <- is.finite(width95)

w_stats_full <- data.frame(
  Statistic = c("Min","Q1","Median","Mean","Q3","Max","P90","P99","N (land)","Non-finite (land)"),
  Value = round(c(
    min(width95[finite], na.rm = TRUE),
    quantile(width95[finite], 0.25, na.rm = TRUE),
    median(width95[finite], na.rm = TRUE),
    mean(width95[finite], na.rm = TRUE),
    quantile(width95[finite], 0.75, na.rm = TRUE),
    max(width95[finite], na.rm = TRUE),
    quantile(width95[finite], 0.90, na.rm = TRUE),
    quantile(width95[finite], 0.99, na.rm = TRUE),
    sum(finite),
    sum(!finite)
  ), 3)
)

knitr::kable(w_stats_full, align = c("l","r"),
             caption = "Model 3 (full) — 95% CI width (fires km$^{-2}$) over land pixels")


thr90 <- unname(quantile(width95[finite], 0.90, na.rm = TRUE))
share_clipped <- mean(width95[finite] > thr90)



