# 20_census_tract_maps.R
# Figure of the Section "Data and Summary Statistics" (bsb2000.png and bsb2010.png):
# census tracts of the Federal District in 2000 and 2010 (harmonized), the estimation
# sample (tracts whose centroid lies within 10 km of the nearest station open in 2010,
# shaded in blue), the Administrative Regions, the subway lines and stations and the
# planned (discarded) alignment.
#
# The sample is dissolved into a single polygon and filled once with an opaque color.
# Drawing each tract with a semi-transparent fill made overlapping polygons (the 2000
# urban and rural tracts overlap) stack into different shades of blue.

generate_census_tract_maps <- function(census_final, stations_sf, lines_sf,
                                       planned_alignment_sf, RAs_sf,
                                       output_dir = NULL) {

  default_crs <- 31983  # SIRGAS 2000 / UTM 23S (meters)

  census_final         <- st_zm(st_transform(census_final,         default_crs))
  stations_sf          <- st_zm(st_transform(stations_sf,          default_crs))
  lines_sf             <- st_zm(st_transform(lines_sf,             default_crs))
  planned_alignment_sf <- st_zm(st_transform(planned_alignment_sf, default_crs))
  RAs_sf               <- st_zm(st_transform(RAs_sf,               default_crs))

  # 2000 polygons with no census data that overlap the detailed tracts are not tracts of
  # their own (see drop_overlapping_nodata_2000 in 2_census_data.R)
  census_final <- drop_overlapping_nodata_2000(census_final)

  df_outline <- st_union(st_make_valid(RAs_sf))

  colors <- c(
    sample   = "#c9e2f3",  # single opaque blue for the estimation sample
    tracts   = "grey72",
    RAs      = "grey12",
    subway   = "#e31a1c",
    planned  = "#1f78b4"
  )

  draw_map <- function(yr) {
    tracts <- census_final %>%
      filter(year == yr) %>%
      mutate(geom = st_collection_extract(st_make_valid(geom), "POLYGON"))

    # The tract polygons leave thin gaps (slivers) between and inside them, mostly in
    # 2010. A 30 m morphological closing (sub-pixel at this scale) removes them from
    # the dissolved sample, so the fill has no white specks.
    sample_union <- tracts %>%
      filter(dummy_subway_10km == 1) %>%
      st_union() %>%
      st_buffer(30) %>%
      st_buffer(-30)

    # Boundaries are drawn from the exterior rings only: interior rings are slivers or
    # enclaves, and an enclave tract draws its own boundary.
    tract_boundaries <- tracts$geom %>%
      st_cast("MULTIPOLYGON") %>%
      st_cast("POLYGON") %>%
      lapply(function(p) st_polygon(p[1])) %>%
      st_sfc(crs = default_crs)

    ggplot() +
      # estimation sample: one dissolved polygon, one color
      geom_sf(data = sample_union, fill = colors[["sample"]], color = NA) +
      # census-tract boundaries
      geom_sf(data = tract_boundaries, fill = NA, color = colors[["tracts"]], linewidth = 0.12) +
      # Administrative Regions and the Federal District boundary
      geom_sf(data = RAs_sf, fill = NA, color = colors[["RAs"]], linewidth = 0.32) +
      geom_sf(data = df_outline, fill = NA, color = colors[["RAs"]], linewidth = 0.45) +
      # planned (discarded) alignment
      geom_sf(data = planned_alignment_sf, color = colors[["planned"]],
              linewidth = 0.75, linetype = "42") +
      # built subway lines and stations
      geom_sf(data = lines_sf, color = colors[["subway"]], linewidth = 0.6) +
      geom_sf(data = stations_sf, shape = 21, fill = colors[["subway"]],
              color = "grey15", size = 1.5, stroke = 0.3) +
      coord_sf(datum = NA, expand = FALSE) +
      theme_void() +
      theme(plot.margin = margin(4, 4, 4, 4))
  }

  # ---- Save into the paper's image folder (paper/images) ----
  if (is.null(output_dir)) {
    output_dir <- here::here("paper", "images")
    dir.create(output_dir, showWarnings = FALSE, recursive = TRUE)
  }
  out <- c(file.path(output_dir, "bsb2000.png"), file.path(output_dir, "bsb2010.png"))
  ggsave(out[1], plot = draw_map(2000), width = 7, height = 4.25, dpi = 300, bg = "white")
  ggsave(out[2], plot = draw_map(2010), width = 7, height = 4.25, dpi = 300, bg = "white")

  return(normalizePath(out))
}
