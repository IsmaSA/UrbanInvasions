get_city_boundary <- function(city_name) {
  message("Processing: ", city_name)
  
  q <- tryCatch(
    opq(city_name),
    error = function(e) {
      message("Bounding box not found for ", city_name)
      return(NULL)
    }
  )
  
  if (is.null(q)) return(NULL)
  
  q <- q %>%
    add_osm_feature(key = "boundary", value = "administrative") %>%
    add_osm_feature(key = "admin_level", value = "9")
  
  result <- tryCatch(
    osmdata_sf(q)$osm_multipolygons,
    error = function(e) {
      message("No multipolygon result for ", city_name)
      return(NULL)
    }
  )
  
  if (is.null(result) || nrow(result) == 0) {
    message("No boundary found for ", city_name)
    return(NULL)
  }
  
  # Drop invalid geometries that can't be fixed
  result_valid <- st_make_valid(result)
  result_valid <- result_valid[st_is_valid(result_valid), ]
  
  if (nrow(result_valid) == 0) {
    message("No valid polygons remain for ", city_name)
    return(NULL)
  }
  
  city_union <- tryCatch(
    st_union(result_valid) %>% st_make_valid(),
    error = function(e) {
      message("Union failed for ", city_name, ": ", e$message)
      return(NULL)
    }
  )
  
  if (is.null(city_union)) return(NULL)
  
  area_km2 <- as.numeric(st_area(city_union) / 1e6)
  
  tibble(
    city = city_name,
    geometry = city_union,
    area_km2 = area_km2
  ) %>% st_as_sf()
}
