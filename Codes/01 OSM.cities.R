

# this is the version to extract polygons of each cities: 
rm(list = ls())

library(countrycode)
pacman::p_load("ggplot2", "dplyr", "tidyr", "ggmap", "sf", "rnaturalearth","rgbif",
               "rnaturalearthdata", "rgeos", "sp", "rgdal", "raster", "spData","osmdata",
               "terra", "purrr","magick","cowplot","gridExtra","xlsx", "readxl","data.table")

citation("osmdata")

setwd("C:/Users/IsmaSA/Desktop/My projects/cities")

cities <- read_xlsx("worldcities.xlsx")
cities <- cities[cities$capital %in% c("primary", "admin"), ]
cities.pred <- readxl::read_xlsx("./NewDatabase/cities.pred.xlsx")
cities <- cities[cities$city %in% cities.pred$city, ]

cities_sf <- cities %>% st_as_sf(coords = c("lng", "lat"), crs = 4326)

city_list <- cities_sf$city %>% unique() %>% sort()
city_polygons_list <- map(city_list[1], get_city_boundary)
city_polygons <- bind_rows(city_polygons_list)

cities <- cities %>% left_join(city_polygons, by = "city")
sum(!is.na(cities$area_km2)) # 937
#save.image(file='Cities_poly.RData') # Use this to save the polygons

load(file='Cities_poly.RData') 

city_polygons <- city_polygons %>% left_join(cities[,c(1,3,4,5,7)], by = "city")
unique(city_polygons$iso3)
elza <- readxl::read_xlsx("C:/Users/IsmaSA/Desktop/ELZA/GLOBAL NNS DATA FINAL.xlsx") 
elza$iso3 <- countrycode(elza$Location, origin = "country.name", destination = "iso3c")
setdiff(city_polygons$iso3, elza$iso3)


city_polygons$country[city_polygons$country == "Kosovo"] <- "Serbia"
city_polygons$iso3[city_polygons$iso3 == "XKS"] <- "SRB"

# Check: Batken , Varakļāni
h<- 721
c <-"Zveçan"
res <- readRDS("OSM.cities.rds")
for(c in unique(city_polygons$city[-c(1:721)]) ) {
  cat("Country:", c, "\n")
  print(paste0(h, " / ", length(unique(city_polygons$city))) )
  h <- h+1
  
  if(c %in% res$city) {
    next
  }
  
  df1 <- city_polygons[city_polygons$city==c, ]
  df1<- df1[!is.na(df1$city), ]
  
  geom_union <- st_union(df1$geometry)
  geom_union <- st_make_valid(geom_union)
  sites_simple <- st_simplify(geom_union, dTolerance = 1000, preserveTopology = TRUE)
  sites_simple <- st_make_valid(sites_simple)
  wkt_poly <- st_as_text(sites_simple)
  
  country <- city_polygons[city_polygons$city==c, ]$iso3
  elza1 <- elza[elza$iso3 == country, ]
  elza1 <- elza1[!is.na(elza1$iso3), ]
  
  if(nrow(elza1) < 1 ) { 
    warning(paste0("The country:", c," DONT FOUND - CHECK")) 
  }
  
  gbif_keys <- unique(elza1$GBIF_key)
  
  if (length(gbif_keys) == 0) next
  
  key <- occ_download(
    pred_and(
      pred_in("taxonKey", gbif_keys),
      pred("hasGeospatialIssue", FALSE),
      pred("hasCoordinate", TRUE),
      pred("occurrenceStatus", "PRESENT"),
      pred_not(pred_in("basisOfRecord", c("FOSSIL_SPECIMEN", "PRESERVED_SPECIMEN"))),
      pred_within(wkt_poly)
    ),
    user = user, pwd = pwd, email = email)
  
  status <- occ_download_meta(key)$status
  while (status != "SUCCEEDED") {
    Sys.sleep(20)
    status <- occ_download_meta(key)$status
    print(status)
  }
  
  z <- occ_download_meta(key)
  z1 <- z %>% as.character()
  z2 <- z1[1]
  z3 <- z1[2]
  
  dat <- occ_download_get(z2, overwrite=T) %>%
    occ_download_import()
  
  occ1 <- dat[,c("species","decimalLatitude","decimalLongitude")]
  occ1 <- occ1[occ1$species !="", ]
  occ1$decimalLatitude <- as.numeric(occ1$decimalLatitude)
  occ1$decimalLongitude <- as.numeric(occ1$decimalLongitude)
  occ_clean <- occ1[!is.na(occ1$decimalLongitude) & !is.na(occ1$decimalLatitude), ]
  if (nrow(occ_clean) == 0) {
    message("No valid coordinates in: ")
    next
  }
  
  spn <- unique(occ_clean$species)
  summary <- data.frame()
  
  for(sp in spn){
    occ_clean1 <- occ_clean[occ_clean$species == sp, ]
    
    valid_coords <- !is.na(occ_clean1$decimalLongitude) & !is.na(occ_clean1$decimalLatitude) &
      occ_clean1$decimalLongitude != 0 & occ_clean1$decimalLatitude != 0
    
    if(sum(valid_coords) == 0) {
      cat("  No valid coordinates for species:", sp, "\n")
      next
    }
    
    occ_clean1 <- occ_clean1[valid_coords, ]
    
    flags <- tryCatch({
      CoordinateCleaner::clean_coordinates(x = occ_clean1,
                                           lon = "decimalLongitude",
                                           lat = "decimalLatitude",
                                           #countries = "countryCode",
                                           species = "species",
                                           tests = c("zeros", "centroids","rounded","duplicates","institutions","gbif"))
    }, error = function(e) {
      cat("  Error in coordinate cleaning for species:", sp, "\n")
      return(NULL)
    })
    
    if(is.null(flags)) {
      occ2 <- occ_clean1
    } else {
      occ2 <- occ_clean1[flags$.summary, ]
    }
    
    if(nrow(occ2) > 0) {
      summary <- rbind(summary, occ2)
    }
  }
  
  summary1 <- summary
  summary1$city <- c
  
  summary2<- summspeciessummary2<- summary1 %>% group_by(species) %>%
    summarise(n = n(), .groups = "drop") %>% filter(n >4)
  
  summary1  <- summary1 [summary1$species %in% summary2$species, ]
  
  if(nrow(summary1) == 0) {
    next }
  
  city_summary <- summary1 %>%
    group_by(city) %>%
    summarise(total_records = n(),
              total_species = n_distinct(species), .groups = "drop")
  
  species_counts <- summary1 %>%
    group_by(city, species) %>%
    summarise(species_records = n(), .groups = "drop")
  
  combined_results <- city_summary %>%
    left_join(
      species_counts %>%  group_by(city) %>%
        summarise( top_species = paste(species, collapse = ", "),
                   most_common_species = species[which.max(species_records)],
                   max_species_count = max(species_records), .groups = "drop" ), by = "city" )
  combined_results$folder <- z2
  combined_results$DOI <- z3
  
  res<- rbind(res, combined_results)
  saveRDS(res,"OSM.cities.rds")
}
write.csv(res, "OSM.cities.csv", row.names = FALSE)
writexl::write_xlsx(res, "sp.cities4.xlsx")

user <- "**"
pwd <- "*"
email <- "*@*"

user <- "**"
pwd <- "**"
email <- "**@*"



# Example: get the administrative boundary for 'Brussels'
city_name <- "Firenze"

# Build OSM query: get polygon where boundary = administrative & admin_level = 8 (city/town level)
q <- opq(city_name) %>%
  # add_osm_feature(key = "landuse", value = "residential")  %>%
  add_osm_feature(key = "boundary", value = "administrative") %>%
  add_osm_feature(key = "admin_level", value = "9") 

# Download
brussels_boundary <- osmdata_sf(q)$osm_multipolygons
brussels_boundary$population <- as.numeric(brussels_boundary$population)
# Inspect
plot(st_geometry(brussels_boundary))
ggplot(data = brussels_boundary) +
  geom_sf(fill = "#ADD8E6", color = "darkblue", lwd = 0.8) +
  labs(title = "Boundary of Brussels") +
  theme_minimal()
ggsave(plot= last_plot(), "Merida.svg", device ="svg" )

bb_df <- getbb(place_name = city_name, format_out = "data.frame")
bb <- as.numeric(bb_df$boundingbox[[1]])

# Reorder: [lat_min, lat_max, lon_min, lon_max] → [xmin, xmax, ymin, ymax]
xmin <- bb[3]  # lon_min
xmax <- bb[4]  # lon_max
ymin <- bb[1]  # lat_min
ymax <- bb[2]  # lat_max

# Build bbox and sf polygon with CRS
bbox_sf <- st_as_sfc(
  st_bbox(c(xmin = xmin, xmax = xmax,
            ymin = ymin, ymax = ymax),
          crs = st_crs(4326))
)

# Check
plot(bbox_sf)

# Transform to equal-area projection for area
bbox_proj <- st_transform(bbox_sf, 4326)
bbox_area_km2 <- as.numeric(st_area(bbox_proj) / 1e6)

bbox_area_km2
plot(st_geometry(bb_poly))
