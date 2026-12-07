create_map <- function(data = data,
                       fill = "prop_missing",
                       country.col.name,
                       color.scale = TRUE,
                       dot_size = 2.5,
                       dot_countries = small_islands$iso_a3) {
  
  # Small island coordinates (lon, lat)
  small_islands <- read_csv("../data/miscellaneous/small_island_point_data.csv") %>%
    extract(
      geometry,
      into    = c("lon", "lat"),
      regex   = "c\\(\\s*(-?[0-9.]+)\\s*,\\s*(-?[0-9.]+)\\s*\\)",
      convert = TRUE,       # converts to numeric
      remove  = TRUE        # drops the original geometry column
    )
  
  robinson_crs <- "+proj=robin +datum=WGS84"
  
  ocean <- st_polygon(list(cbind(
    c(seq(-180, 179, length.out = 100), rep(180, 100),
      seq(179, -180, length.out = 100), rep(-180, 100)),
    c(rep(-90, 100), seq(-89, 89, length.out = 100),
      rep(90, 100), seq(89, -90, length.out = 100))
  ))) %>%
    st_sfc(crs = "WGS84") %>%
    st_as_sf()
  
  ocean_proj <- st_transform(ocean, crs = robinson_crs)
  
  world_map <- ne_countries(scale = "medium", returnclass = "sf") %>%
    mutate(iso_a3 = case_when(
      sovereignt == "Norway" ~ "NOR",
      sovereignt == "France" ~ "FRA",
      TRUE ~ iso_a3
    )) %>%
    left_join(data, by = c("iso_a3" = country.col.name)) %>%
    st_transform(crs = robinson_crs)
  
  # Build island points, join data, project
  island_pts <- small_islands %>%
    filter(iso_a3 %in% dot_countries) %>%
    st_as_sf(coords = c("lon", "lat"), crs = 4326) %>%
    left_join(
      data %>% select(all_of(c(country.col.name, fill))),
      by = c("iso_a3" = country.col.name)
    ) %>%
    st_transform(crs = robinson_crs)
  
  p <- ggplot() +
    geom_sf(data = ocean_proj, fill = "#8080ff80") +
    geom_sf(data = world_map, aes(fill = !!sym(fill)), color = "black") +
    # shape 21 = filled circle with a border, so fill maps to the scale
    geom_sf(data = island_pts, aes(fill = !!sym(fill)),
            shape = 21, color = "black", size = dot_size, stroke = 0.4) +
    coord_sf(crs = robinson_crs, expand = FALSE, default = FALSE) +
    theme_void() +
    theme(
      legend.position = "bottom",
      panel.background = element_rect(fill = NA, colour = NA),
      plot.background  = element_rect(fill = NA, colour = NA),
      panel.grid = element_blank()
    )
  
  if (color.scale) {
    p <- p + scale_fill_viridis_c(option = "plasma")
  }
  
  p
}