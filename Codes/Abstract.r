
c <- read_xlsx("worldcities.xlsx")

world <- ne_countries(scale = "medium", returnclass = "sf")

robinson_crs <- "+proj=robin +lon_0=0 +x_0=0 +y_0=0 +datum=WGS84 +units=m +no_defs"

coastlines <- ne_coastline(scale = "medium", returnclass = "sf") %>%
  st_transform(crs = robinson_crs)


c_sf <- st_as_sf(c, coords = c("lng", "lat"), crs = 4326) %>%
  st_transform(crs = robinson_crs)

c_coords <- st_coordinates(c_sf)
c_transformed <- data.frame(x = c_coords[,1], y = c_coords[,2])

p <- ggplot() +
  geom_sf(data = coastlines, color = "grey50", linewidth = 0.2) +
  geom_point(data = c_transformed, aes(x = x, y = y), 
             color = "black", size = 0.1, alpha = 0.8) +
  coord_sf(crs = robinson_crs, expand = FALSE) +
  theme_void() +
  theme(
    plot.background = element_rect(fill = "white", color = NA)
  )
p
ggsave("Abstract.svg", p)




c <- read_xlsx("worldcities.xlsx")
c <- c[c$capital %in% c("primary","admin"), ]
world <- ne_countries(scale = "medium", returnclass = "sf")

robinson_crs <- "+proj=robin +lon_0=0 +x_0=0 +y_0=0 +datum=WGS84 +units=m +no_defs"

coastlines <- ne_coastline(scale = "medium", returnclass = "sf") %>%
  st_transform(crs = robinson_crs)

c_sf <- st_as_sf(c, coords = c("lng", "lat"), crs = 4326) %>%
  st_transform(crs = robinson_crs)

c_coords <- st_coordinates(c_sf)
c_transformed <- data.frame(x = c_coords[,1], y = c_coords[,2])

p <- ggplot() +
  geom_sf(data = coastlines, color = "grey50", linewidth = 0.2) +
  geom_point(data = c_transformed, aes(x = x, y = y), 
             color = "black", size = 0.1, alpha = 0.8) +
  coord_sf(crs = robinson_crs, expand = FALSE) +
  theme_void() +
  theme(
    plot.background = element_rect(fill = "white", color = NA)
  )
p
ggsave("Abstract1.svg", p)
