library(terra)
library(sf)
library(landscapemetrics)
library(tidyverse)
library(ggplot2)
library(tidyterra)
library(writexl)
library(patchwork)

lulc_2002 <- rast("C:/Users/USER/Desktop/lulc/2002_LULC_Raw.tif")
lulc_2015 <- rast("C:/Users/USER/Desktop/lulc/2015_LULC_Raw.tif")
lulc_2025 <- rast("C:/Users/USER/Desktop/lulc/2025_LULC_Raw.tif")

lulc_2002[lulc_2002 == 0] <- NA
lulc_2015[lulc_2015 == 0] <- NA
lulc_2025[lulc_2025 == 0] <- NA

check_landscape(lulc_2002)
check_landscape(lulc_2015)
check_landscape(lulc_2025)



class_labels <- c(
  "1" = "Built-up",
  "2" = "Agriculture",
  "3" = "Grassland",
  "4" = "Woodland",
  "5" = "Bare Land"
)

class_colours <- c(
  "1" = "#C0392B",
  "2" = "#D4A96A",
  "3" = "#52B788",
  "4" = "#1B4332",
  "5" = "#ADB5BD"
)

yr_colours <- c("2002" = "#2c7bb6",
                "2015" = "#4575b4",
                "2025" = "#d73027")

my_metrics <- c(
  "ca", "pland", "lpi",
  "np", "pd", "area_mn",
  "shape_mn", "frac_mn",
  "ed",
  "mesh", "ai",
  "enn_mn",
  "tca", "cpland",
  "split"
)


process_epoch <- function(raster, year) {
  cat("Starting", year, "— please wait...\n")
  result <- calculate_lsm(
    raster,
    level      = "class",
    metric     = my_metrics,
    directions = 8
  ) %>%
    mutate(
      year       = year,
      class_name = class_labels[as.character(class)]
    )
  cat("Done:", year, "— rows:", nrow(result), "\n")
  return(result)
}

results_2002 <- process_epoch(lulc_2002, 2002)
results_2015 <- process_epoch(lulc_2015, 2015)
results_2025 <- process_epoch(lulc_2025, 2025)

all_class_results <- bind_rows(results_2002, results_2015, results_2025)
cat("ALL DONE. Total rows:", nrow(all_class_results), "\n")

# BLOCK 3 — COMPLETE RERUN (replace old Block 3 in your script with this)
process_epoch <- function(raster, year) {
  cat("Starting", year, "— please wait...\n")
  result <- calculate_lsm(
    raster,
    level      = "class",
    metric     = my_metrics,
    directions = 8
  ) %>%
    mutate(
      year       = year,
      class_name = class_labels[as.character(class)]
    )
  cat("Done:", year, "— rows:", nrow(result), "\n")
  return(result)
}

results_2002 <- process_epoch(lulc_2002, 2002)
results_2015 <- process_epoch(lulc_2015, 2015)
results_2025 <- process_epoch(lulc_2025, 2025)

all_class_results <- bind_rows(results_2002, results_2015, results_2025)
cat("ALL DONE. Total rows:", nrow(all_class_results), "\n")
cat("Metrics calculated:", paste(sort(unique(all_class_results$metric)), collapse=", "), "\n")




# BLOCK 3B — Calculate the 4 missing metrics separately
# Paste in R Script below Block 3, run with Ctrl+Enter

missing_4 <- c("area_mn", "enn_mn", "frac_mn", "shape_mn")

get_missing <- function(raster, year) {
  cat("Getting missing metrics for", year, "...\n")
  
  result <- lsm_c_area_mn(raster) %>% mutate(metric = "area_mn") %>%
    bind_rows(lsm_c_enn_mn(raster)   %>% mutate(metric = "enn_mn")) %>%
    bind_rows(lsm_c_frac_mn(raster)  %>% mutate(metric = "frac_mn")) %>%
    bind_rows(lsm_c_shape_mn(raster) %>% mutate(metric = "shape_mn")) %>%
    mutate(
      year       = year,
      class_name = class_labels[as.character(class)]
    )
  
  cat("Done:", year, "— rows:", nrow(result), "\n")
  return(result)
}

missing_2002 <- get_missing(lulc_2002, 2002)
missing_2015 <- get_missing(lulc_2015, 2015)
missing_2025 <- get_missing(lulc_2025, 2025)

all_missing <- bind_rows(missing_2002, missing_2015, missing_2025)

# Merge with existing results
all_class_results <- bind_rows(all_class_results, all_missing)
cat("Combined total rows:", nrow(all_class_results), "\n")
cat("All metrics:", paste(sort(unique(all_class_results$metric)), collapse=", "), "\n")




# BLOCK 4 — Landscape-level metrics
# Paste in R Script below Block 3B, run with Ctrl+Enter

landscape_metrics <- c("shdi", "shei", "contag",
                       "np", "pd", "ed",
                       "ai", "mesh", "split")

process_landscape <- function(raster, year) {
  cat("Landscape metrics:", year, "\n")
  calculate_lsm(
    raster,
    level      = "landscape",
    metric     = landscape_metrics,
    directions = 8
  ) %>% mutate(year = year)
}

land_2002 <- process_landscape(lulc_2002, 2002)
land_2015 <- process_landscape(lulc_2015, 2015)
land_2025 <- process_landscape(lulc_2025, 2025)

all_landscape_results <- bind_rows(land_2002, land_2015, land_2025)
cat("Landscape metrics done. Rows:", nrow(all_landscape_results), "\n")
cat("Metrics:", paste(sort(unique(all_landscape_results$metric)), collapse=", "), "\n")





# BLOCK 4 — Landscape-level metrics
# Paste in R Script below Block 3B, run with Ctrl+Enter

landscape_metrics <- c("shdi", "shei", "contag",
                       "np", "pd", "ed",
                       "ai", "mesh", "split")

process_landscape <- function(raster, year) {
  cat("Landscape metrics:", year, "\n")
  calculate_lsm(
    raster,
    level      = "landscape",
    metric     = landscape_metrics,
    directions = 8
  ) %>% mutate(year = year)
}

land_2002 <- process_landscape(lulc_2002, 2002)
land_2015 <- process_landscape(lulc_2015, 2015)
land_2025 <- process_landscape(lulc_2025, 2025)

all_landscape_results <- bind_rows(land_2002, land_2015, land_2025)
cat("Landscape metrics done. Rows:", nrow(all_landscape_results), "\n")
cat("Metrics:", paste(sort(unique(all_landscape_results$metric)), collapse=", "), "\n")





# BLOCK 5 — Export to Excel
# Paste in R Script below Block 4, run with Ctrl+Enter

class_wide <- all_class_results %>%
  select(year, class_name, metric, value) %>%
  pivot_wider(names_from = metric, values_from = value) %>%
  arrange(year, class_name)

landscape_wide <- all_landscape_results %>%
  select(year, metric, value) %>%
  pivot_wider(names_from = metric, values_from = value) %>%
  arrange(year)

write_xlsx(
  list(
    "Class_Metrics"     = class_wide,
    "Landscape_Metrics" = landscape_wide,
    "Class_Raw"         = all_class_results,
    "Landscape_Raw"     = all_landscape_results
  ),
  "C:/Users/USER/Desktop/lulc/Juja_All_Metrics_FINAL.xlsx"
)
cat("Excel saved to Desktop/lulc/\n")





# ══════════════════════════════════════════════════════════════
# TODO — COME BACK TO THESE AFTER CORE ANALYSIS IS DONE
# 1. Four-panel fragmentation plot (NP, MESH, ENN, ED)
# 2. MESH collapse chart for Agriculture (the "Agricultural Decapitation" story)
# 3. Built-up growth trajectory plot (CA + NP + ENN across 3 years)
# 4. Bare land speculation signal plot
# 5. LULC maps for all 3 years (filtered raster for visual only)
# ══════════════════════════════════════════════════════════════




# ══════════════════════════════════════════════════════════════
# BLOCK 6 — TRANSITION MATRIX
# Shows what each class became between epochs
# ══════════════════════════════════════════════════════════════

make_transition <- function(r_from, r_to, label) {
  cat("Building transition matrix:", label, "\n")
  
  v_from <- values(r_from)[,1]
  v_to   <- values(r_to)[,1]
  valid  <- !is.na(v_from) & !is.na(v_to)
  
  data.frame(from = v_from[valid], to = v_to[valid]) %>%
    count(from, to) %>%
    mutate(
      area_ha   = round(n * 0.09, 2),
      from_name = class_labels[as.character(from)],
      to_name   = class_labels[as.character(to)],
      period    = label
    ) %>%
    arrange(from, to)
}

# Build all three transition periods
trans_02_15 <- make_transition(lulc_2002, lulc_2015, "2002-2015")
trans_15_25 <- make_transition(lulc_2015, lulc_2025, "2015-2025")
trans_02_25 <- make_transition(lulc_2002, lulc_2025, "2002-2025")

# Percentage table — what % of each FROM class went where
make_pct_matrix <- function(trans_df, label) {
  trans_df %>%
    group_by(from_name) %>%
    mutate(
      total_from_ha = sum(area_ha),
      pct           = round(area_ha / total_from_ha * 100, 1)
    ) %>%
    ungroup() %>%
    select(from_name, to_name, area_ha, pct) %>%
    pivot_wider(
      names_from  = to_name,
      values_from = c(area_ha, pct),
      values_fill = 0
    ) %>%
    mutate(period = label)
}

pct_02_15 <- make_pct_matrix(trans_02_15, "2002-2015")
pct_15_25 <- make_pct_matrix(trans_15_25, "2015-2025")
pct_02_25 <- make_pct_matrix(trans_02_25, "2002-2025")

# Export to Excel
write_xlsx(
  list(
    "2002_to_2015_Raw"  = trans_02_15,
    "2015_to_2025_Raw"  = trans_15_25,
    "2002_to_2025_Raw"  = trans_02_25,
    "2002_to_2015_Pct"  = pct_02_15,
    "2015_to_2025_Pct"  = pct_15_25,
    "2002_to_2025_Pct"  = pct_02_25
  ),
  "C:/Users/USER/Desktop/lulc/Juja_Transition_Matrix_FINAL.xlsx"
)
cat("Transition matrix saved\n")

# Print summary in console so you can see key numbers now
cat("\n=== KEY TRANSITIONS 2002-2025 ===\n")
trans_02_25 %>%
  filter(from_name != to_name) %>%
  arrange(desc(area_ha)) %>%
  head(10) %>%
  select(from_name, to_name, area_ha) %>%
  print()



# ══════════════════════════════════════════════════════════════
# BLOCK 7 — CBD GRADIENT ANALYSIS
# 1km concentric rings from Juja Flyover up to 10km
# ══════════════════════════════════════════════════════════════

# Step 1: Define CBD point
cbd <- data.frame(
  name = "Juja_CBD",
  lon  = 37.014363,
  lat  = -1.101865
) %>%
  st_as_sf(coords = c("lon", "lat"), crs = 4326) %>%
  st_transform(32737)

# Step 2: Build clean donut rings 0-1km, 1-2km ... 9-10km
distances <- seq(1000, 10000, by = 1000)

rings <- list()
for (i in seq_along(distances)) {
  outer <- st_buffer(cbd, dist = distances[i])
  if (i == 1) {
    ring <- outer
  } else {
    inner <- st_buffer(cbd, dist = distances[i - 1])
    ring  <- st_difference(outer, inner)
  }
  # Rebuild as clean sf with only needed columns — prevents rbind column mismatch
  rings[[i]] <- st_sf(
    ring_id    = i,
    ring_label = paste0(i - 1, "-", i, "km"),
    geometry   = st_geometry(ring),
    crs        = 32737
  )
}

juja_rings <- do.call(rbind, rings)
st_crs(juja_rings) <- 32737

cat("Rings created:", nrow(juja_rings), "\n")
print(juja_rings$ring_label)

# Step 3: Quick plot to confirm rings look correct
plot(st_geometry(juja_rings), border = "blue",
     main = "Juja CBD Gradient Rings — 1km intervals to 10km")
plot(st_geometry(cbd), add = TRUE, col = "red", pch = 20, cex = 2)

# Step 4: Calculate ALL class-level metrics inside each ring for all 3 years
# Matching your full metric set from Blocks 3/3B:
# ai, ca, cpland, ed, lpi, mesh, np, pd, pland, split, tca, area_mn, enn_mn, frac_mn, shape_mn

ring_metrics <- c("np", "pd", "mesh", "ed", "lpi", "pland",
                  "ca", "ai", "split", "tca", "cpland")

cat("Calculating 2002 ring metrics...\n")
ring_2002 <- sample_lsm(
  lulc_2002,
  y          = vect(juja_rings),
  level      = "class",
  metric     = ring_metrics,
  directions = 8
) %>% mutate(year = 2002)
cat("Done 2002 — rows:", nrow(ring_2002), "\n")

cat("Calculating 2015 ring metrics...\n")
ring_2015 <- sample_lsm(
  lulc_2015,
  y          = vect(juja_rings),
  level      = "class",
  metric     = ring_metrics,
  directions = 8
) %>% mutate(year = 2015)
cat("Done 2015 — rows:", nrow(ring_2015), "\n")

cat("Calculating 2025 ring metrics...\n")
ring_2025 <- sample_lsm(
  lulc_2025,
  y          = vect(juja_rings),
  level      = "class",
  metric     = ring_metrics,
  directions = 8
) %>% mutate(year = 2025)
cat("Done 2025 — rows:", nrow(ring_2025), "\n")

# Step 4B: area_mn, enn_mn, frac_mn, shape_mn — calculated separately per ring
# sample_lsm does not support these via metric name; use a loop

get_ring_meanmetrics <- function(raster, rings_sf, year) {
  cat("Getting mean metrics for", year, "...\n")
  out <- list()
  rings_v <- vect(rings_sf)
  
  for (i in seq_len(nrow(rings_sf))) {
    ring_i <- rings_v[i, ]
    r_crop <- crop(raster, ring_i) %>% mask(ring_i)
    
    if (all(is.na(values(r_crop)))) next  # skip empty rings
    
    tryCatch({
      tmp <- bind_rows(
        lsm_c_area_mn(r_crop)  %>% mutate(metric = "area_mn"),
        lsm_c_enn_mn(r_crop)   %>% mutate(metric = "enn_mn"),
        lsm_c_frac_mn(r_crop)  %>% mutate(metric = "frac_mn"),
        lsm_c_shape_mn(r_crop) %>% mutate(metric = "shape_mn")
      ) %>%
        mutate(plot_id = i, year = year)
      out[[i]] <- tmp
    }, error = function(e) {
      cat("  Skipping ring", i, "—", conditionMessage(e), "\n")
    })
  }
  bind_rows(out)
}

ring_mean_2002 <- get_ring_meanmetrics(lulc_2002, juja_rings, 2002)
ring_mean_2015 <- get_ring_meanmetrics(lulc_2015, juja_rings, 2015)
ring_mean_2025 <- get_ring_meanmetrics(lulc_2025, juja_rings, 2025)

all_ring_mean <- bind_rows(ring_mean_2002, ring_mean_2015, ring_mean_2025)

# Step 5: Combine all ring metrics and label
all_rings <- bind_rows(ring_2002, ring_2015, ring_2025, all_ring_mean) %>%
  mutate(
    class_name = class_labels[as.character(class)],
    ring_label = juja_rings$ring_label[plot_id]
  )

cat("Ring analysis done. Total rows:", nrow(all_rings), "\n")
cat("Metrics present:", paste(sort(unique(all_rings$metric)), collapse = ", "), "\n")

# Step 6: Export — wide format matching your Blocks 3/3B Excel layout
ring_wide <- all_rings %>%
  select(year, ring_label, plot_id, class_name, metric, value) %>%
  group_by(year, ring_label, plot_id, class_name, metric) %>%
  summarise(value = mean(value, na.rm = TRUE), .groups = "drop") %>%  # collapse any duplicates
  pivot_wider(names_from = metric, values_from = value) %>%
  arrange(year, plot_id, class_name)

write_xlsx(
  list(
    "CBD_Gradient_Wide" = ring_wide,
    "CBD_Gradient_Raw"  = all_rings %>%
      select(year, plot_id, ring_label, class_name, metric, value) %>%
      arrange(year, plot_id, class_name, metric)
  ),
  "C:/Users/USER/Desktop/lulc/Juja_CBD_Gradient_FINAL.xlsx"
  
)

# ══════════════════════════════════════════════════════════════
# BLOCK 7C — SHANNON ENTROPY (D5)
# Paste immediately after Block 7 Step 6 write_xlsx
# ══════════════════════════════════════════════════════════════

shannon_entropy <- all_rings %>%
  filter(metric == "pland") %>%
  filter(!is.na(value) & value > 0) %>%
  group_by(year, ring_label, plot_id) %>%
  mutate(p = value / 100) %>%
  summarise(
    H         = -sum(p * log(p), na.rm = TRUE),
    n_classes = n(),
    H_max     = log(n_classes),
    H_rel     = H / H_max,
    .groups   = "drop"
  ) %>%
  arrange(year, plot_id)

write_xlsx(
  list("Shannon_Entropy" = shannon_entropy),
  "C:/Users/USER/Desktop/lulc/outputs/tables/Juja_Shannon_Entropy_D5.xlsx"
)

cat("Shannon Entropy done.\n")
cat("H_rel near 1 = dispersed sprawl | near 0 = compact growth\n")
print(shannon_entropy %>% select(year, ring_label, H, H_rel))

# Shannon Entropy gradient plot
entropy_plot <- shannon_entropy %>%
  mutate(year = factor(year),
         dist_km = as.numeric(str_extract(ring_label, "^\\d+"))) %>%
  ggplot(aes(x = reorder(ring_label, dist_km), y = H_rel,
             colour = year, group = year, shape = year)) +
  geom_line(linewidth = 1.3) +
  geom_point(size = 3.5) +
  geom_hline(yintercept = 0.5, linetype = "dashed",
             colour = "grey50", linewidth = 0.8) +
  annotate("text", x = 1, y = 0.52,
           label = "Sprawl threshold (H_rel = 0.5)",
           hjust = 0, size = 3.2, colour = "grey40") +
  scale_colour_manual(values = c("2002" = "#2166AC",
                                 "2015" = "#F4A100",
                                 "2025" = "#D6001C")) +
  scale_shape_manual(values = c("2002" = 16, "2015" = 17, "2025" = 15)) +
  scale_y_continuous(limits = c(0, 1),
                     labels = scales::number_format(accuracy = 0.01)) +
  labs(
    title    = "Shannon Entropy Gradient — Juja CBD (2002–2025)",
    subtitle = "H_rel near 1 = dispersed sprawl | near 0 = compact/homogeneous",
    x        = "Distance Ring from Juja CBD",
    y        = "Relative Shannon Entropy (H_rel)",
    colour   = "Epoch", shape = "Epoch"
  ) +
  theme_bw(base_size = 13) +
  theme(
    axis.text.x      = element_text(angle = 35, hjust = 1),
    legend.position  = "bottom",
    plot.title       = element_text(face = "bold"),
    plot.subtitle    = element_text(size = 9, colour = "grey40"),
    panel.grid.minor = element_blank()
  )

ggsave("C:/Users/USER/Desktop/lulc/outputs/figures/Fig_Shannon_Entropy_D5.png",
       entropy_plot, width = 11, height = 7, dpi = 300)
cat("✅ Shannon Entropy plot saved.\n")



































#next section is for roads data, not landscape metrics — will be used for spatial overlay and proximity analysis with LULC classes in future steps
# ── USE OSM ROADS (already working) ───────────────────────────
library(sf)
library(tidyverse)

# Load OSM roads
shp_file <- list.files("C:/Users/USER/Desktop/osmroads", 
                       pattern = "\\.shp$", full.names = TRUE)[1]
roads <- st_read(shp_file) %>%
  st_transform(32637) %>%
  st_make_valid()

# Load your Juja boundary and clip
juja_aoi <- st_read("C:/Users/USER/Desktop/lulc/Juja_Subcounty.shp") %>%
  st_transform(32637)

roads_juja <- st_intersection(roads, st_union(juja_aoi))
cat("Roads inside Juja AOI:", nrow(roads_juja), "\n")

# Inspect highway types and names within Juja
cat("\nHighway types in Juja:\n")
print(table(roads_juja$highway))

cat("\nNamed roads in Juja:\n")
print(roads_juja %>% st_drop_geometry() %>%
        filter(!is.na(name)) %>%
        select(name, highway, ref) %>%
        distinct() %>%
        arrange(highway) %>%
        print(n = 80))



# ── Clip using your actual ogr2ogr path ───────────────────────
ogr2ogr_path <- "C:/Program Files/QGIS 3.40.13/bin/ogr2ogr.exe"

cmd <- paste0(
  '"', ogr2ogr_path, '" ',
  '-f "GeoJSON" ',
  '"C:/Users/USER/Desktop/projectdata/roads_juja.geojson" ', # Updated output path
  '"C:/Users/USER/Desktop/projectdata/roads.geojson" ',      # Updated input path
  '-clipsrc 36.95 -1.15 37.20 -0.95'
)

cat("Running command...\n")
result <- system(cmd)
cat("Exit code:", result, "\n")

# Load if successful
if (result == 0) {
  library(sf)
  library(tidyverse)
  
  # Updated path for reading the newly clipped file
  roads_krb <- st_read("C:/Users/USER/Desktop/projectdata/roads_juja.geojson") %>%
    st_make_valid()
  
  cat("Features after clip:", nrow(roads_krb), "\n")
  cat("Columns:", paste(names(roads_krb), collapse = ", "), "\n")
  print(roads_krb %>% st_drop_geometry() %>% head(20))
} else {
  cat("Still failing — paste the full error message\n")
}



# ══════════════════════════════════════════════════════════════
# BLOCK 7B — ROAD PROXIMITY ANALYSIS (FINAL)
# CRS: EPSG:32737 (UTM 37S) — matches your LULC rasters
# Corridors: Thika Superhighway + Kenyatta Road + Eastern Bypass
# Buffers: 0-250m, 250-500m, 500-1000m, 1000-2000m, 2000-3000m
# Metrics: mirrors CBD exactly (11 via sample_lsm + 4 via crop-loop)
# KW test: ALL classes (not just natural veg)
# ══════════════════════════════════════════════════════════════

library(sf)
library(terra)
library(tidyverse)
library(landscapemetrics)
library(writexl)

# ── 0. RELOAD EVERYTHING CLEAN ─────────────────────────────────
lulc_2002 <- rast("C:/Users/USER/Desktop/lulc/2002_LULC_Raw.tif")
lulc_2015 <- rast("C:/Users/USER/Desktop/lulc/2015_LULC_Raw.tif")
lulc_2025 <- rast("C:/Users/USER/Desktop/lulc/2025_LULC_Raw.tif")

lulc_2002[lulc_2002 == 0] <- NA
lulc_2015[lulc_2015 == 0] <- NA
lulc_2025[lulc_2025 == 0] <- NA

cat("LULC raster CRS:\n")
print(crs(lulc_2002, describe = TRUE))  # must show 32737

juja_aoi <- st_read("C:/Users/USER/Desktop/jujashploc/JUJA.shp") %>%
  st_transform(32737)

shp_file <- list.files("C:/Users/USER/Desktop/osmroads",
                       pattern = "\\.shp$", full.names = TRUE)[1]
roads_osm <- st_read(shp_file) %>%
  st_transform(32737) %>%
  st_make_valid()

# Clip OSM roads to Juja AOI
roads_juja <- st_intersection(roads_osm, st_union(juja_aoi))
cat("Roads inside Juja:", nrow(roads_juja), "\n")

# ── 1. CLASS LABELS (matches your full script) ─────────────────
class_labels <- c("1" = "Built-up", "2" = "Agriculture",
                  "3" = "Grassland", "4" = "Woodland", "5" = "Bare Land")

# ── 2. EXTRACT THREE CORRIDORS ─────────────────────────────────

# Thika Superhighway — trunk roads
thika_shw <- roads_juja %>%
  filter(highway %in% c("trunk", "trunk_link")) %>%
  mutate(corridor = "Thika_Superhighway")
cat("Thika Superhighway segments:", nrow(thika_shw), "\n")

# Eastern Bypass — primary roads with Eastern/Bypass in name
eastern_bp <- roads_juja %>%
  filter(str_detect(name, regex("Eastern|Bypass", ignore_case = TRUE)) &
           highway %in% c("primary", "primary_link")) %>%
  mutate(corridor = "Eastern_Bypass")
cat("Eastern Bypass segments:", nrow(eastern_bp), "\n")

# Kenyatta Road — any highway type named Kenyatta
kenyatta_rd <- roads_juja %>%
  filter(str_detect(name, regex("Kenyatta", ignore_case = TRUE))) %>%
  mutate(corridor = "Kenyatta_Road")
cat("Kenyatta Road segments:", nrow(kenyatta_rd), "\n")

# ── 3. DISSOLVE EACH CORRIDOR ──────────────────────────────────
corridor_merged <- bind_rows(
  thika_shw  %>% select(corridor, geometry),
  eastern_bp %>% select(corridor, geometry),
  kenyatta_rd %>% select(corridor, geometry)
) %>%
  group_by(corridor) %>%
  summarise(geometry = st_union(geometry), .groups = "drop")

cat("\nCorridors dissolved:\n")
print(corridor_merged$corridor)

# ── 4. PLOT TO CONFIRM — STOP AND CHECK BEFORE PROCEEDING ──────
plot(st_geometry(juja_aoi), border = "black", lwd = 2,
     main = "Road Corridors — Confirm Before Running Extraction")
plot(st_geometry(corridor_merged[corridor_merged$corridor == "Thika_Superhighway",]),
     col = "red", lwd = 3, add = TRUE)

if ("Eastern_Bypass" %in% corridor_merged$corridor) {
  plot(st_geometry(corridor_merged[corridor_merged$corridor == "Eastern_Bypass",]),
       col = "orange", lwd = 3, add = TRUE)
} else {
  cat("⚠️  Eastern Bypass not found by name — check OSM names\n")
}

plot(st_geometry(corridor_merged[corridor_merged$corridor == "Kenyatta_Road",]),
     col = "blue", lwd = 3, add = TRUE)

legend("topright",
       legend = c("Thika Superhighway", "Eastern Bypass", "Kenyatta Road"),
       col    = c("red", "orange", "blue"),
       lwd = 3, cex = 0.9, bg = "white")

# ── 5. COMPLETENESS STATS ──────────────────────────────────────
cat("\n── Corridor length check ──\n")
for (i in seq_len(nrow(corridor_merged))) {
  len_km <- as.numeric(st_length(corridor_merged$geometry[i])) / 1000
  cat(sprintf("  %-25s %.2f km\n", corridor_merged$corridor[i], len_km))
}

cat("\n*** CHECK PLOT NOW — confirm all roads visible inside Juja ***\n")
cat("Paste the length stats here before running the next section.\n")





# ══════════════════════════════════════════════════════════════
# BLOCK 7B PART 2 — BUFFERS + EXTRACTION + EXPORT
# Run only after confirming corridors look correct above
# ══════════════════════════════════════════════════════════════

# ── 6. BUILD NON-OVERLAPPING BUFFER RINGS ──────────────────────
# Your requested distances: 0-250m, 250-500m, 500-1000m, 1000-2000m, 2000-3000m
buffer_distances <- c(250, 500, 1000, 2000, 3000)
buffer_labels    <- c("0-250m", "250-500m", "500-1000m", "1000-2000m", "2000-3000m")

make_rings <- function(road_geom, corridor_name) {
  rings <- list()
  for (j in seq_along(buffer_distances)) {
    outer <- st_buffer(road_geom, buffer_distances[j])
    ring  <- if (j == 1) outer else {
      st_difference(outer, st_buffer(road_geom, buffer_distances[j-1]))
    }
    rings[[j]] <- st_sf(
      corridor    = corridor_name,
      buffer_tier = buffer_labels[j],
      tier_id     = j,
      geometry    = st_geometry(ring)
    )
  }
  do.call(rbind, rings)
}

road_buffers <- do.call(rbind, lapply(
  seq_len(nrow(corridor_merged)),
  function(i) make_rings(corridor_merged$geometry[i],
                         corridor_merged$corridor[i])
))
st_crs(road_buffers) <- 32737

# Clip to AOI and assign plot_id
road_buffers <- st_intersection(road_buffers, st_union(juja_aoi)) %>%
  mutate(plot_id = row_number())

cat("Buffer zones ready:", nrow(road_buffers), "\n")
cat("Expected: 15 zones (3 corridors × 5 rings)\n")

# ── 7. METRIC EXTRACTION — mirrors CBD structure exactly ────────
# 11 metrics via sample_lsm (same as your CBD ring_metrics)
road_metrics_main <- c("np", "pd", "mesh", "ed", "lpi", "pland",
                       "ca", "ai", "split", "tca", "cpland")

extract_main <- function(raster_layer, year_val) {
  cat("  sample_lsm for", year_val, "...\n")
  sample_lsm(
    landscape  = raster_layer,
    y          = vect(road_buffers),
    level      = "class",
    metric     = road_metrics_main,
    directions = 8,
    plot_id    = road_buffers$plot_id
  ) %>% mutate(year = year_val)
}

# 4 mean metrics via crop-loop (same as your CBD get_ring_meanmetrics)
extract_mean_metrics <- function(raster_layer, buffers_sf, year_val) {
  cat("  Mean metrics crop-loop for", year_val, "...\n")
  out <- list()
  buffers_v <- vect(buffers_sf)
  
  for (i in seq_len(nrow(buffers_sf))) {
    buf_i  <- buffers_v[i, ]
    r_crop <- crop(raster_layer, buf_i) %>% mask(buf_i)
    
    if (all(is.na(values(r_crop)))) next
    
    tryCatch({
      tmp <- bind_rows(
        lsm_c_area_mn(r_crop)  %>% mutate(metric = "area_mn"),
        lsm_c_enn_mn(r_crop)   %>% mutate(metric = "enn_mn"),
        lsm_c_frac_mn(r_crop)  %>% mutate(metric = "frac_mn"),
        lsm_c_shape_mn(r_crop) %>% mutate(metric = "shape_mn")
      ) %>% mutate(plot_id = buffers_sf$plot_id[i], year = year_val)
      out[[i]] <- tmp
    }, error = function(e) {
      cat("  Skipping buffer", i, "—", conditionMessage(e), "\n")
    })
  }
  bind_rows(out)
}

# Run all epochs
cat("Running extraction — takes 10-20 min...\n")

main_2002 <- extract_main(lulc_2002, 2002)
main_2015 <- extract_main(lulc_2015, 2015)
main_2025 <- extract_main(lulc_2025, 2025)

mean_2002 <- extract_mean_metrics(lulc_2002, road_buffers, 2002)
mean_2015 <- extract_mean_metrics(lulc_2015, road_buffers, 2015)
mean_2025 <- extract_mean_metrics(lulc_2025, road_buffers, 2025)

# Combine and label
all_road_results <- bind_rows(
  main_2002, main_2015, main_2025,
  mean_2002, mean_2015, mean_2025
) %>%
  left_join(
    road_buffers %>% st_drop_geometry() %>%
      select(plot_id, corridor, buffer_tier),
    by = "plot_id"
  ) %>%
  mutate(class_name = class_labels[as.character(class)]) %>%
  group_by(year, corridor, buffer_tier, class, class_name, metric) %>%
  summarise(value = mean(value, na.rm = TRUE), .groups = "drop")

cat("Extraction complete. Total rows:", nrow(all_road_results), "\n")
cat("Metrics:", paste(sort(unique(all_road_results$metric)), collapse = ", "), "\n")

# ── 8. EXPORT TO EXCEL ─────────────────────────────────────────
road_wide <- all_road_results %>%
  select(year, corridor, buffer_tier, class_name, metric, value) %>%
  pivot_wider(names_from = metric, values_from = value, values_fill = NA) %>%
  arrange(year, corridor, buffer_tier, class_name)

write_xlsx(
  list(
    "Road_Wide" = road_wide,
    "Road_Raw"  = all_road_results %>%
      select(year, corridor, buffer_tier, class_name, metric, value) %>%
      arrange(year, corridor, buffer_tier, class_name, metric)
  ),
  "C:/Users/USER/Desktop/lulc/Juja_Road_Buffers_FINAL.xlsx"
)
cat("✅ D6 Excel saved: Juja_Road_Buffers_FINAL.xlsx\n")

# ── 9. KRUSKAL-WALLIS — ALL CLASSES ────────────────────────────
kw_results <- all_road_results %>%
  filter(!is.na(value)) %>%
  group_by(year, corridor, class_name, metric) %>%
  filter(n_distinct(buffer_tier) > 1) %>%   # need >1 group to test
  summarise(
    kw_statistic = kruskal.test(value ~ as.factor(buffer_tier))$statistic,
    kw_p_value   = kruskal.test(value ~ as.factor(buffer_tier))$p.value,
    significant  = kruskal.test(value ~ as.factor(buffer_tier))$p.value < 0.05,
    .groups = "drop"
  )

write_xlsx(
  list("KW_All_Classes" = kw_results),
  "C:/Users/USER/Desktop/lulc/Juja_KW_Test_D7.xlsx"
)
cat("✅ D7 KW test saved: Juja_KW_Test_D7.xlsx\n")
cat("Significant results:\n")
print(kw_results %>% filter(significant == TRUE) %>%
        select(year, corridor, class_name, metric, kw_p_value))

# ── 10. GRADIENT PLOTS ─────────────────────────────────────────
tier_order <- c("0-250m","250-500m","500-1000m","1000-2000m","2000-3000m")

# Plot A: Built-up PLAND gradient
pland_plot <- all_road_results %>%
  filter(metric == "pland", class == 1) %>%
  mutate(buffer_tier = factor(buffer_tier, levels = tier_order),
         year = factor(year)) %>%
  ggplot(aes(x = buffer_tier, y = value, colour = year, group = year)) +
  geom_line(linewidth = 1.1) +
  geom_point(size = 3) +
  facet_wrap(~ corridor, ncol = 1, scales = "free_y") +
  scale_colour_manual(values = c("2002" = "#F4A261",
                                 "2015" = "#E76F51",
                                 "2025" = "#9B2226")) +
  labs(title = "Built-up PLAND Gradient by Road Corridor — Juja Sub-County (2002–2025)",
       x = "Distance from Road", y = "Built-up Area (%)", colour = "Epoch") +
  theme_minimal(base_size = 12) +
  theme(strip.text      = element_text(face = "bold"),
        axis.text.x     = element_text(angle = 30, hjust = 1),
        legend.position = "bottom",
        plot.title      = element_text(face = "bold"))

ggsave("C:/Users/USER/Desktop/lulc/Fig_PLAND_Road_Gradient.png",
       pland_plot, width = 10, height = 12, dpi = 300)

# Plot B: Natural vegetation NP + ED fragmentation gradient
frag_plot <- all_road_results %>%
  filter(metric %in% c("np", "ed"), class %in% c(3, 4)) %>%
  mutate(buffer_tier  = factor(buffer_tier, levels = tier_order),
         year         = factor(year),
         metric_label = ifelse(metric == "np",
                               "Number of Patches (NP)",
                               "Edge Density (ED, m/ha)")) %>%
  ggplot(aes(x = buffer_tier, y = value,
             colour = year,
             group  = interaction(year, class_name),
             linetype = class_name)) +
  geom_line(linewidth = 1) +
  geom_point(size = 2.5) +
  facet_grid(metric_label ~ corridor, scales = "free_y") +
  scale_colour_manual(values = c("2002" = "#52B788",
                                 "2015" = "#F4A261",
                                 "2025" = "#9B2226")) +
  labs(title    = "Natural Vegetation Fragmentation by Road Corridor — Juja (2002–2025)",
       x        = "Distance from Road",
       y        = NULL,
       colour   = "Epoch",
       linetype = "Class") +
  theme_minimal(base_size = 11) +
  theme(strip.text      = element_text(face = "bold", size = 9),
        axis.text.x     = element_text(angle = 30, hjust = 1),
        legend.position = "bottom",
        plot.title      = element_text(face = "bold"))

ggsave("C:/Users/USER/Desktop/lulc/Fig_NatVeg_Frag_Gradient.png",
       frag_plot, width = 14, height = 10, dpi = 300)

cat("✅ Both gradient plots saved.\n")
cat("\n══ BLOCK 7B COMPLETE ══\n")
cat("D6: Road_Buffers_FINAL.xlsx + 2 gradient plots ✅\n")
cat("D7: KW_Test_D7.xlsx (all classes) ✅\n")
cat("Next: D4 Moving window maps → D8/D9 LEI\n")





# ── DIAGNOSE THE KW PROBLEM ────────────────────────────────────

# Check how many observations per corridor/buffer combination
cat("Observations per corridor + buffer tier:\n")
all_road_results %>%
  filter(corridor == "Thika_Superhighway", class_name == "Built-up", metric == "pland") %>%
  select(year, corridor, buffer_tier, plot_id, value) %>%
  arrange(year, buffer_tier) %>%
  print(n = 50)

# Check how many unique plot_ids exist
cat("\nUnique plot_ids in results:", n_distinct(all_road_results$plot_id), "\n")
cat("Unique buffer_tiers:", n_distinct(all_road_results$buffer_tier), "\n")
cat("Rows per buffer_tier:\n")
print(table(all_road_results$buffer_tier))

# Check road_buffers object
cat("\nroad_buffers rows:", nrow(road_buffers), "\n")
cat("road_buffers plot_ids:\n")
print(road_buffers %>% st_drop_geometry() %>% select(plot_id, corridor, buffer_tier))

# ══════════════════════════════════════════════════════════════
# FIXED OPTION A — Correct pixel extraction + KW test
# ══════════════════════════════════════════════════════════════

library(terra)
library(sf)
library(tidyverse)
library(writexl)

# ── 1. Extract actual pixels per buffer zone ──────────────────
extract_pixels_correct <- function(raster_layer, buffers_sf, year_val) {
  cat("Extracting pixels for", year_val, "...\n")
  out <- list()
  
  for (i in seq_len(nrow(buffers_sf))) {
    buf    <- vect(buffers_sf[i, ])
    r_crop <- crop(raster_layer, buf) %>% mask(buf)
    px     <- values(r_crop, na.rm = TRUE)[,1]
    px     <- px[!is.na(px) & px > 0]
    
    if (length(px) == 0) next
    
    out[[i]] <- data.frame(
      year        = year_val,
      corridor    = buffers_sf$corridor[i],
      buffer_tier = buffers_sf$buffer_tier[i],
      tier_id     = buffers_sf$tier_id[i],
      pixel_value = as.integer(px)
    )
  }
  bind_rows(out)
}

px_2002 <- extract_pixels_correct(lulc_2002, road_buffers, 2002)
px_2015 <- extract_pixels_correct(lulc_2015, road_buffers, 2015)
px_2025 <- extract_pixels_correct(lulc_2025, road_buffers, 2025)

all_pixels <- bind_rows(px_2002, px_2015, px_2025) %>%
  mutate(class_name = class_labels[as.character(pixel_value)])

cat("Total pixels extracted:", nrow(all_pixels), "\n")
cat("Pixels per buffer tier:\n")
print(table(all_pixels$buffer_tier))

# ── 2. KW test — binary presence per class per buffer tier ────
run_kw <- function(df, yr, corr, cls) {
  sub <- df %>%
    filter(year == yr, corridor == corr) %>%
    mutate(is_class = as.integer(pixel_value == cls))
  
  if (n_distinct(sub$buffer_tier) < 2) return(NULL)
  if (sum(sub$is_class) == 0) return(NULL)
  
  kt <- tryCatch(
    kruskal.test(is_class ~ as.factor(buffer_tier), data = sub),
    error = function(e) NULL
  )
  if (is.null(kt)) return(NULL)
  
  data.frame(
    year         = yr,
    corridor     = corr,
    class_label  = class_labels[as.character(cls)],
    kw_statistic = round(kt$statistic, 4),
    kw_p_value   = round(kt$p.value, 6),
    significant  = kt$p.value < 0.05,
    n_pixels     = nrow(sub)
  )
}

# Run all combinations
combos <- expand.grid(
  yr   = c(2002, 2015, 2025),
  corr = unique(all_pixels$corridor),
  cls  = 1:5,
  stringsAsFactors = FALSE
)

kw_results <- do.call(rbind, lapply(
  seq_len(nrow(combos)),
  function(i) run_kw(all_pixels, combos$yr[i], combos$corr[i], combos$cls[i])
))

cat("\nKW complete. Significant results:\n")
print(kw_results %>% filter(significant == TRUE) %>%
        arrange(corridor, class_label, year))

write_xlsx(
  list("KW_Pixel" = kw_results,
       "KW_Significant" = kw_results %>% filter(significant == TRUE)),
  "C:/Users/USER/Desktop/lulc/Juja_KW_PixelLevel_FIXED.xlsx"
)
cat("✅ KW saved.\n")

# ══════════════════════════════════════════════════════════════
# IMPROVED PLOTS — maximally distinct colours, clear labels
# ══════════════════════════════════════════════════════════════

tier_order <- c("0-250m","250-500m","500-1000m","1000-2000m","2000-3000m")

# Colours: maximally distinct for 3 epochs
epoch_colours <- c("2002" = "#2166AC",   # strong blue
                   "2015" = "#F4A100",   # amber/orange
                   "2025" = "#D6001C")   # strong red

# ── Plot A: Built-up PLAND gradient ───────────────────────────
pland_plot <- all_road_results %>%
  filter(metric == "pland", class == 1) %>%
  mutate(
    buffer_tier = factor(buffer_tier, levels = tier_order),
    year        = factor(year),
    corridor    = recode(corridor,
                         "Thika_Superhighway" = "Thika Superhighway (Tier 1)",
                         "Eastern_Bypass"     = "Eastern Bypass (Tier 1)",
                         "Kenyatta_Road"      = "Kenyatta Road (Tier 2)")
  ) %>%
  ggplot(aes(x = buffer_tier, y = value,
             colour = year, group = year,
             shape  = year)) +
  geom_line(linewidth = 1.4) +
  geom_point(size = 4) +
  facet_wrap(~ corridor, ncol = 1, scales = "free_y") +
  scale_colour_manual(values = epoch_colours) +
  scale_shape_manual(values = c("2002" = 16, "2015" = 17, "2025" = 15)) +
  scale_y_continuous(labels = function(x) paste0(x, "%")) +
  labs(
    title    = "Built-up Area (PLAND) Gradient by Road Corridor\nJuja Sub-County (2002–2025)",
    subtitle = "Distance-decay of urban land cover from road centreline",
    x        = "Distance Band from Road Centreline",
    y        = "Built-up PLAND (%)",
    colour   = "Epoch",
    shape    = "Epoch"
  ) +
  theme_bw(base_size = 13) +
  theme(
    strip.text       = element_text(face = "bold", size = 12),
    strip.background = element_rect(fill = "#E8E8E8"),
    axis.text.x      = element_text(angle = 35, hjust = 1, size = 10),
    legend.position  = "bottom",
    legend.key.width = unit(1.5, "cm"),
    plot.title       = element_text(face = "bold", size = 13),
    plot.subtitle    = element_text(size = 10, colour = "grey40"),
    panel.grid.minor = element_blank()
  )

ggsave("C:/Users/USER/Desktop/lulc/Fig_PLAND_Road_Gradient_v2.png",
       pland_plot, width = 10, height = 13, dpi = 300)
cat("✅ PLAND plot saved.\n")

# ── Plot B: NP + ED for Woodland + Grassland ──────────────────
# Distinct colours per class-epoch combination
frag_plot <- all_road_results %>%
  filter(metric %in% c("np", "ed"), class %in% c(3, 4)) %>%
  mutate(
    buffer_tier  = factor(buffer_tier, levels = tier_order),
    year         = factor(year),
    metric_label = ifelse(metric == "np",
                          "Number of Patches (NP)",
                          "Edge Density (m/ha)"),
    corridor = recode(corridor,
                      "Thika_Superhighway" = "Thika Superhighway",
                      "Eastern_Bypass"     = "Eastern Bypass",
                      "Kenyatta_Road"      = "Kenyatta Road"),
    class_year = paste(class_name, year)
  ) %>%
  ggplot(aes(x = buffer_tier, y = value,
             colour   = year,
             linetype = class_name,
             group    = interaction(year, class_name),
             shape    = class_name)) +
  geom_line(linewidth = 1.2) +
  geom_point(size = 3.5) +
  facet_grid(metric_label ~ corridor, scales = "free_y") +
  scale_colour_manual(values = epoch_colours) +
  scale_linetype_manual(values = c("Grassland" = "dashed",
                                   "Woodland"  = "solid")) +
  scale_shape_manual(values  = c("Grassland" = 17,
                                 "Woodland"  = 16)) +
  labs(
    title    = "Natural Vegetation Fragmentation Gradient by Road Corridor\nJuja Sub-County (2002–2025)",
    subtitle = "NP = patch proliferation; ED = edge complexity of Woodland & Grassland",
    x        = "Distance Band from Road Centreline",
    y        = NULL,
    colour   = "Epoch",
    linetype = "Class",
    shape    = "Class"
  ) +
  theme_bw(base_size = 12) +
  theme(
    strip.text       = element_text(face = "bold", size = 10),
    strip.background = element_rect(fill = "#E8E8E8"),
    axis.text.x      = element_text(angle = 35, hjust = 1, size = 9),
    legend.position  = "bottom",
    legend.box       = "vertical",
    plot.title       = element_text(face = "bold", size = 12),
    plot.subtitle    = element_text(size = 9, colour = "grey40"),
    panel.grid.minor = element_blank()
  )

ggsave("C:/Users/USER/Desktop/lulc/Fig_NatVeg_Frag_Gradient_v2.png",
       frag_plot, width = 14, height = 11, dpi = 300)
cat("✅ Fragmentation plot saved.\n")
cat("\n══ BLOCK 7B COMPLETE (FIXED) ══\n")












# ══════════════════════════════════════════════════════════════
# BLOCK 8 — MOVING WINDOW ANALYSIS (D4)
# Three windows: 11×11 (330m), 31×31 (930m), 51×51 (1530m)
# Primary window: 31×31
# Metrics: SHDI, MESH, ED, AI, NP, CONTAG, SPLIT
# CRS: EPSG:32737 throughout
# ══════════════════════════════════════════════════════════════

library(terra)
library(sf)
library(landscapemetrics)
library(tidyverse)
library(tidyterra)
library(ggplot2)
library(patchwork)

# ── 0. CONFIRM RASTERS LOADED ──────────────────────────────────
stopifnot(exists("lulc_2002"), exists("lulc_2015"), exists("lulc_2025"))
stopifnot(exists("juja_aoi"))

cat("Raster CRS:", crs(lulc_2002, describe=TRUE)$code, "\n")
cat("Raster dimensions:", nrow(lulc_2002), "rows ×", ncol(lulc_2002), "cols\n")
cat("Total pixels:", ncell(lulc_2002), "\n")

# ── 1. DEFINE WINDOWS ──────────────────────────────────────────
windows <- list(
  "W1_11x11_330m" = matrix(1, nrow = 11, ncol = 11),
  "W2_31x31_930m" = matrix(1, nrow = 31, ncol = 31),
  "W3_51x51_1530m"= matrix(1, nrow = 51, ncol = 51)
)

# Metrics to compute
window_metrics <- c(
  "lsm_l_shdi",   # Shannon Diversity
  "lsm_l_mesh",   # Effective Mesh Size
  "lsm_l_ed",     # Edge Density
  "lsm_l_ai",     # Aggregation Index
  "lsm_l_np",     # Number of Patches
  "lsm_l_contag", # Contagion
  "lsm_l_split"   # Splitting Index
)

# Short names for file naming
metric_names <- c("shdi", "mesh", "ed", "ai", "np", "contag", "split")

# ── 2. MOVING WINDOW FUNCTION ──────────────────────────────────
run_window_lsm <- function(raster_layer, window_mat, window_name, year_val) {
  cat(sprintf("  Running %s for %d...\n", window_name, year_val))
  start <- Sys.time()
  
  result <- window_lsm(
    landscape  = raster_layer,
    window     = window_mat,
    what       = window_metrics,
    directions = 8
  )
  
  elapsed <- round(as.numeric(Sys.time() - start, units = "mins"), 1)
  cat(sprintf("  Done %s %d — %.1f min\n", window_name, year_val, elapsed))
  return(result)
}

# ── 3. RUN PRIMARY WINDOW FIRST (W2 31×31) ────────────────────
cat("\n═══ PRIMARY WINDOW: W2 31×31 (930m) ═══\n")
cat("Expected time: 10-25 min per epoch\n\n")

w2_2002 <- run_window_lsm(lulc_2002, windows$W2_31x31_930m, "W2", 2002)
w2_2015 <- run_window_lsm(lulc_2015, windows$W2_31x31_930m, "W2", 2015)
w2_2025 <- run_window_lsm(lulc_2025, windows$W2_31x31_930m, "W2", 2025)

cat("\n✅ Primary window complete. Saving rasters...\n")

# ── 4. SAVE RASTERS ────────────────────────────────────────────
# window_lsm returns a list of lists: result[[1]][[metric_name]]
# Each element is a SpatRaster

save_window_rasters <- function(win_result, year_val, window_name) {
  for (i in seq_along(window_metrics)) {
    metric_short <- metric_names[i]
    r <- win_result[[1]][[i]]   # extract the raster for this metric
    
    if (is.null(r)) {
      cat("  Skipping", metric_short, "— NULL result\n")
      next
    }
    
    fname <- sprintf(
      "C:/Users/USER/Desktop/lulc/outputs/rasters/MW_%s_%s_%d.tif",
      window_name, metric_short, year_val
    )
    writeRaster(r, fname, overwrite = TRUE)
    cat(sprintf("  Saved: MW_%s_%s_%d.tif\n", window_name, metric_short, year_val))
  }
}

save_window_rasters(w2_2002, 2002, "W2")
save_window_rasters(w2_2015, 2015, "W2")
save_window_rasters(w2_2025, 2025, "W2")

# ── 5. DIFFERENCE RASTERS (2025 minus 2002) ───────────────────
cat("\nComputing difference rasters (2025 - 2002)...\n")

compute_difference <- function(win_2025, win_2002, window_name) {
  for (i in seq_along(window_metrics)) {
    metric_short <- metric_names[i]
    r_2025 <- win_2025[[1]][[i]]
    r_2002 <- win_2002[[1]][[i]]
    
    if (is.null(r_2025) | is.null(r_2002)) next
    
    r_diff <- r_2025 - r_2002
    
    fname <- sprintf(
      "C:/Users/USER/Desktop/lulc/outputs/rasters/MW_%s_%s_DIFF_2025minus2002.tif",
      window_name, metric_short
    )
    writeRaster(r_diff, fname, overwrite = TRUE)
  }
  cat(sprintf("  Difference rasters saved for %s\n", window_name))
}

compute_difference(w2_2025, w2_2002, "W2")

# ── 6. MAPS — PRIMARY THESIS FIGURES ──────────────────────────
# Colour palettes
shdi_pal  <- "plasma"    # warm = high diversity = active transition
mesh_pal  <- "viridis"   # dark = low MESH = fragmented
diff_pal  <- "RdBu"      # red = increased fragmentation, blue = decreased

make_mw_map <- function(raster_layer, title, palette, aoi_sf,
                        reverse = FALSE, midpoint = NULL) {
  r_df <- as.data.frame(raster_layer, xy = TRUE) %>%
    rename(value = 3) %>%
    filter(!is.na(value))
  
  p <- ggplot() +
    geom_raster(data = r_df, aes(x = x, y = y, fill = value)) +
    geom_sf(data = aoi_sf, fill = NA, colour = "white",
            linewidth = 0.6) +
    coord_sf(crs = 32737) +
    labs(title = title, x = NULL, y = NULL, fill = NULL) +
    theme_void(base_size = 11) +
    theme(
      plot.title       = element_text(face = "bold", size = 10,
                                      hjust = 0.5, margin = margin(b=4)),
      legend.position  = "bottom",
      legend.key.width = unit(1.8, "cm"),
      legend.key.height= unit(0.35, "cm"),
      plot.background  = element_rect(fill = "white", colour = NA)
    )
  
  if (!is.null(midpoint)) {
    p <- p + scale_fill_gradient2(
      low = "#2166AC", mid = "white", high = "#D6001C",
      midpoint = midpoint, na.value = "transparent"
    )
  } else if (reverse) {
    p <- p + scale_fill_viridis_c(option = palette, direction = -1,
                                  na.value = "transparent")
  } else {
    p <- p + scale_fill_viridis_c(option = palette,
                                  na.value = "transparent")
  }
  return(p)
}

# ── Figure 1: SHDI three-epoch panel ──────────────────────────
cat("Generating SHDI three-epoch map...\n")

shdi_2002 <- w2_2002[[1]][[1]]
shdi_2015 <- w2_2015[[1]][[1]]
shdi_2025 <- w2_2025[[1]][[1]]

p_shdi_2002 <- make_mw_map(shdi_2002, "SHDI 2002 (W2 930m)", "plasma", juja_aoi)
p_shdi_2015 <- make_mw_map(shdi_2015, "SHDI 2015 (W2 930m)", "plasma", juja_aoi)
p_shdi_2025 <- make_mw_map(shdi_2025, "SHDI 2025 (W2 930m)", "plasma", juja_aoi)

shdi_panel <- (p_shdi_2002 | p_shdi_2015 | p_shdi_2025) +
  plot_annotation(
    title    = "Shannon Diversity Index — Moving Window Analysis\nJuja Sub-County (2002–2025), Window = 31×31 cells (930m)",
    subtitle = "High values (yellow) = maximum landscape heterogeneity = active peri-urban transition frontier",
    theme    = theme(
      plot.title    = element_text(face = "bold", size = 13, hjust = 0.5),
      plot.subtitle = element_text(size = 9, colour = "grey40", hjust = 0.5)
    )
  )

ggsave("C:/Users/USER/Desktop/lulc/outputs/figures/Fig_MW_SHDI_ThreeEpoch_W2.png",
       shdi_panel, width = 16, height = 7, dpi = 300)
cat("✅ SHDI panel saved.\n")

# ── Figure 2: MESH three-epoch panel ──────────────────────────
cat("Generating MESH three-epoch map...\n")

mesh_2002 <- w2_2002[[1]][[2]]
mesh_2015 <- w2_2015[[1]][[2]]
mesh_2025 <- w2_2025[[1]][[2]]

p_mesh_2002 <- make_mw_map(mesh_2002, "MESH 2002 (W2 930m)", "viridis", juja_aoi)
p_mesh_2015 <- make_mw_map(mesh_2015, "MESH 2015 (W2 930m)", "viridis", juja_aoi)
p_mesh_2025 <- make_mw_map(mesh_2025, "MESH 2025 (W2 930m)", "viridis", juja_aoi)

mesh_panel <- (p_mesh_2002 | p_mesh_2015 | p_mesh_2025) +
  plot_annotation(
    title    = "Effective Mesh Size (MESH) — Moving Window Analysis\nJuja Sub-County (2002–2025), Window = 31×31 cells (930m)",
    subtitle = "Low values (dark) = highly fragmented habitat | High values (yellow) = large connected patches",
    theme    = theme(
      plot.title    = element_text(face = "bold", size = 13, hjust = 0.5),
      plot.subtitle = element_text(size = 9, colour = "grey40", hjust = 0.5)
    )
  )

ggsave("C:/Users/USER/Desktop/lulc/outputs/figures/Fig_MW_MESH_ThreeEpoch_W2.png",
       mesh_panel, width = 16, height = 7, dpi = 300)
cat("✅ MESH panel saved.\n")

# ── Figure 3: SHDI Difference map (2025 minus 2002) ───────────
cat("Generating SHDI difference map...\n")

shdi_diff <- shdi_2025 - shdi_2002

p_shdi_diff <- make_mw_map(
  shdi_diff,
  "SHDI Change 2002→2025\n(Red = increased diversity/fragmentation)",
  "RdBu", juja_aoi, midpoint = 0
)

# Add road corridors if available
if (exists("corridor_merged")) {
  corr_32737 <- st_transform(corridor_merged, 32737)
  p_shdi_diff <- p_shdi_diff +
    geom_sf(data = corr_32737,
            aes(colour = corridor),
            linewidth = 1.2, show.legend = TRUE) +
    scale_colour_manual(
      values = c("Thika_Superhighway" = "#FF0000",
                 "Eastern_Bypass"     = "#FF8C00",
                 "Kenyatta_Road"      = "#0000FF"),
      name = "Road Corridor"
    ) +
    labs(title = "SHDI Change 2002→2025 with Road Corridors\nJuja Sub-County (W2 930m window)")
}

ggsave("C:/Users/USER/Desktop/lulc/outputs/figures/Fig_MW_SHDI_Difference_W2.png",
       p_shdi_diff, width = 10, height = 10, dpi = 300)
cat("✅ SHDI difference map saved.\n")

# ── Figure 4: MESH Difference map ─────────────────────────────
mesh_diff <- mesh_2025 - mesh_2002

p_mesh_diff <- make_mw_map(
  mesh_diff,
  "MESH Change 2002→2025\n(Blue = habitat connectivity loss)",
  "RdBu", juja_aoi, midpoint = 0
)

ggsave("C:/Users/USER/Desktop/lulc/outputs/figures/Fig_MW_MESH_Difference_W2.png",
       p_mesh_diff, width = 10, height = 10, dpi = 300)
cat("✅ MESH difference map saved.\n")

cat("\n══ BLOCK 8 PRIMARY WINDOW COMPLETE ══\n")
cat("Outputs saved:\n")
cat("  Rasters : outputs/rasters/MW_W2_*.tif\n")
cat("  Figures : outputs/figures/Fig_MW_*.png\n")
cat("\nNext: Run supplementary windows (W1 11×11, W3 51×51) if needed\n")
cat("Then: Block 9 — LEI urban growth typology\n")

# ── 7. SUPPLEMENTARY WINDOWS (run after confirming W2 works) ──
run_supplementary_windows <- FALSE   # set to TRUE when ready

if (run_supplementary_windows) {
  cat("\n═══ SUPPLEMENTARY WINDOW W1: 11×11 (330m) ═══\n")
  w1_2002 <- run_window_lsm(lulc_2002, windows$W1_11x11_330m, "W1", 2002)
  w1_2015 <- run_window_lsm(lulc_2015, windows$W1_11x11_330m, "W1", 2015)
  w1_2025 <- run_window_lsm(lulc_2025, windows$W1_11x11_330m, "W1", 2025)
  save_window_rasters(w1_2002, 2002, "W1")
  save_window_rasters(w1_2015, 2015, "W1")
  save_window_rasters(w1_2025, 2025, "W1")
  compute_difference(w1_2025, w1_2002, "W1")
  
  cat("\n═══ SUPPLEMENTARY WINDOW W3: 51×51 (1530m) ═══\n")
  w3_2002 <- run_window_lsm(lulc_2002, windows$W3_51x51_1530m, "W3", 2002)
  w3_2015 <- run_window_lsm(lulc_2015, windows$W3_51x51_1530m, "W3", 2015)
  w3_2025 <- run_window_lsm(lulc_2025, windows$W3_51x51_1530m, "W3", 2025)
  save_window_rasters(w3_2002, 2002, "W3")
  save_window_rasters(w3_2015, 2015, "W3")
  save_window_rasters(w3_2025, 2025, "W3")
  compute_difference(w3_2025, w3_2002, "W3")
  
  cat("✅ Supplementary windows complete.\n")
}




































