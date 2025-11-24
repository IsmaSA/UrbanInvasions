
# Are Warmer Cities More Invaded? A Global Urban Invasion–Heat Relationship
setwd("C:/Users/IsmaSA/Desktop/My projects/cities")

pacman::p_load("ggplot2", "dplyr", "tidyr", "ggmap", "sf", "rnaturalearth","rgbif",
               "rnaturalearthdata", "rgeos", "sp", "rgdal", "raster", "spData",
               "terra", "purrr","magick","cowplot","gridExtra","xlsx", "readxl","data.table")


cities <- read_xlsx("worldcities.xlsx")
cities <- cities[cities$capital %in% c("admin", "primary"),]
head(cities)
cities_sf <- st_as_sf(cities, coords = c("lng", "lat"), crs = 4326)
cities_vect <- vect(st_transform(cities_sf, crs = crs(elevation)))


install.packages('rchelsa', repos = c('https://insileco.r-universe.dev', 'https://cloud.r-project.org'))

rasters <- list.files(pattern="CHELSA")

bio <- rast(rasters)
plot(bio)


clim_vals <- terra::extract(bio, vect(cities_sf))
cities_with_climate <- bind_cols(cities, clim_vals[, -1]) 

elevation <- rast("elevation.tif")
hfp <- rast("./gHM/gHM.tif")
hfp <- terra::project(hfp, elevation)
plot(hfp)

elev_vals <- extract(elevation, cities_vect)[,2]
hfp_vals  <- extract(hfp, cities_vect)[,2]


countries <- unique(cities$country)

install.packages("wbstats")
library(wbstats)

gdp_data <- wb_data(
  indicator = "NY.GDP.MKTP.CD",
  start_date = 2022,
  end_date = 2022,
  return_wide = TRUE)
gdp_data$country[gdp_data$country =="Venezuela, RB"] <- "Venezuela"
gdp_data$country[gdp_data$country =="Yemen, Rep."] <- "Yemen"


cities.pred <- cities_with_climate %>%
  left_join(gdp_data %>% dplyr::select(iso3c, NY.GDP.MKTP.CD), by = c("iso3" = "iso3c")) %>%
  rename(gdp_usd = NY.GDP.MKTP.CD)
writexl::write_xlsx(cities.pred, "cities_pred.xlsx")
check <- cities.pred[is.na(cities.pred$gdp_usd), ]

cities.pred$elevation <- elev_vals
cities.pred$hfp <- hfp_vals


airports <- read.csv("airport.csv")
airports <- airports[!is.na(airports$Airport1Latitude), ]
airports_sf <- st_as_sf(airports, coords = c("Airport1Longitude", "Airport1Latitude"), crs = 4326)

ports <- read.csv("C:/Users/IsmaSA/Downloads/WPI.csv")
ports <- ports[!is.na(ports$Latitude), ]
ports_sf <- st_as_sf(ports, coords = c("Longitude", "Latitude"), crs = 4326)


min_distance <- function(point, others) {
  distances <- distHaversine(st_coordinates(point), st_coordinates(others))
  min(distances)
}
library(geosphere)
# Calculate distance to nearest airport
cities.pred$dist_to_airport_km <- apply(st_coordinates(cities_sf), 1, function(coord) {
  min(distHaversine(coord, st_coordinates(airports_sf))) / 1000
})

# Calculate distance to nearest seaport
cities.pred$dist_to_seaport_km <- apply(st_coordinates(cities_sf), 1, function(coord) {
  min(distHaversine(coord, st_coordinates(ports_sf))) / 1000
})



### Modelling: ------------------
rm(list = ls())
library(lme4)
library(car) 
options(scipen=999)
cities.pred = readRDS("./NewDatabase/OSM.cities.rds") 
cities.pred <- cities.pred[!duplicated(cities.pred$city), ]
nrow(cities.pred) # 607 
cities.pred <- cities.pred[,c(1,2,3)]

cities1 = readxl::read_xlsx("cities_pred.xlsx")

cities.pred <- cities.pred %>% left_join(cities1[,c(1,3,4,5,7,10,15:18,20,22:26,28,29)])
cities.pred <- cities.pred[!duplicated(cities.pred$city), ]

# Need to add GDP at city level -------------
library(terra)
gdp <- rast("C:/Users/IsmaSA/Desktop/My projects/GlobalHotspot/PredictorsSDMs/SSP3/GDP2025_ssp3.tif")
plot(gdp)

cities_sf <- cities.pred %>% st_as_sf(coords = c("lng", "lat"), crs = 4326)
city_list <- cities_sf$city %>% unique() %>% sort()
city_polygons_list <- map(city_list, get_city_boundary)
city_polygons <- bind_rows(city_polygons_list)

city_polygons <- st_transform(city_polygons, crs = crs(gdp))
city_polygons_vect <- vect(city_polygons)
gdp_values <- terra::extract(gdp, city_polygons_vect, fun = mean, na.rm = TRUE)

city_polygons$GDP_2025_ssp3 <- gdp_values[, 2]
cities.pred <- cities.pred %>%
  left_join(st_drop_geometry(city_polygons)[, c("city", "GDP_2025_ssp3")], by = "city")

cities.pred$log_gdp_s <- scale(cities.pred$GDP_2025_ssp3)

pm25 <- rast("C:/Users/IsmaSA/Downloads/GHAP_PM2.5_Y1K_2022_V1.nc")
names(pm25)   # "PM2.5"
city_polygons <- st_transform(city_polygons, crs(pm25))
city_vect <- vect(city_polygons)
pm25_extracted <- terra::extract(pm25, city_polygons_vect, fun = mean, na.rm = TRUE)
pm25_extracted$city <- city_polygons$city
cities.pred <- cities.pred %>%
  left_join(st_drop_geometry(pm25_extracted)[, c("city", "PM2.5")], by = "city")

# Check base on coordiante for four cities:
coords <- data.frame(
  lng = c(105.6728, 73.5089, 14.4147, 29.7333, 14.303),
  lat = c(-10.4261, 4.1753, 46.1382, -2.35, 46.1672))
points_vect <- vect(coords, geom = c("lng", "lat"), crs = "EPSG:4326")
points_vect <- project(points_vect, crs(gdp))
gdp_values <- extract(gdp, points_vect)
gdp_values$gdp.scale <- scale(gdp_values$GDP2025_ssp3)

points_vect <- project(points_vect, crs(pm25))
gdp_values <- extract(pm25, points_vect)
gdp_values$gdp.scale <- scale(gdp_values$PM2.5)


writexl::write_xlsx(cities.pred, "./NewDatabase/cities.pred.xlsx")

cities.pred <- readxl::read_xlsx("./NewDatabase/cities.pred.xlsx")
cities.pred$PM2.5 <- as.numeric(cities.pred$PM2.5)
#cities.pred$lat_s <- scale(cities.pred$lat)
#cities.pred$lng_s <- scale(cities.pred$lng)
#cities.pred$bio10_01_s <- scale(cities.pred$CHELSA_bio10_01)
#cities.pred$bio10_04_s <- scale(cities.pred$CHELSA_bio10_04)
#cities.pred$bio10_12_s <- scale(cities.pred$CHELSA_bio10_12)
#cities.pred$bio10_15_s <- scale(cities.pred$CHELSA_bio10_15)
#cities.pred$log_population_s <- scale(cities.pred$population)
#cities.pred$log_gdp_s <- scale(cities.pred$gdp_usd)
#cities.pred$dist_to_airport_km <- scale(cities.pred$dist_to_airport_km)
#cities.pred$dist_to_seaport_km <- scale(cities.pred$dist_to_seaport_km)

# Check collinearity
vif(lm(total_species ~ lat + lng + bio10_01_s + bio10_12_s # + CHELSA_bio10_12 + CHELSA_bio10_15 
     + log_population_s + log_gdp_s + elevation + hfp + dist_to_airport_km + PM2.5, data = cities.pred))

hist(as.numeric(cities.pred$total_species))

# For overdispersion 
#add:  offset = log(effort),
library(glmmTMB)
library(spdep)
library(spaMM)
model_nb <- glmmTMB(as.numeric(total_species) ~ lat * lng + bio10_01_s + bio10_12_s +
                       log_population_s +
                      log_gdp_s  + elevation + hfp + (1|country) + Matern(1 | lng + lat) + PM2.5 + dist_to_airport_km,
                    data = cities.pred, family = "nbinom2")
summary(model_nb)

resid_nb <- residuals(model_nb, type = "pearson")
coords <- cbind(cities.pred$lng, cities.pred$lat)
city_neighbors <- knearneigh(coords, k = 4)
city_neighbors <- knn2nb(city_neighbors)
city_weights <- nb2listw(city_neighbors, style = "W")
model_data_indices <- as.numeric(rownames(model.frame(model_nb)))
cities_model <- cities.pred[model_data_indices, ]
coords_model <- cbind(cities_model$lng, cities_model$lat)
city_neighbors_model <- knearneigh(coords_model, k = 4)
city_neighbors_model <- knn2nb(city_neighbors_model)
city_weights_model <- nb2listw(city_neighbors_model, style = "W")
moran_test <- moran.test(resid_nb, listw = city_weights_model)
moran_test
moran_mc <- moran.mc(resid_nb, listw = city_weights_model, nsim = 999)


coefs <- summary(model_nb)$coefficients$cond[-1, 1]           # exclude intercept
importance <- abs(coefs)
importance_df <- data.frame(Predictor = names(importance), Importance = importance)
importance_df <- importance_df[order(-importance_df$Importance), ]
print(importance_df)

importance_df$Predictor <- factor(importance_df$Predictor, levels=importance_df$Predictor)
ggplot(importance_df, aes(x=Predictor, y=Importance)) +
  geom_col() +
  coord_flip() +
  labs(title="Variable Importance (|Standardized Coefficient|)", y="Importance", x="Predictor")




save.image(file='model.RData')
install.packages("spaMM")
library(spaMM)
library(RSpectra)
library(parallel)
options(mc.cores = detectCores())
library(doParallel)
spaMM.options(nb_cores = 16)

cities.pred <- cities.pred %>%
  mutate(continent = countrycode(sourcevar = country,
                                 origin = "country.name",
                                 destination = "continent"))
names(cities.pred)
fit_spatial <- fitme(
  as.numeric(total_species) ~  bio10_01_s + bio10_12_s +      #+ bio10_12_s + bio10_15_s + lat + lng +
    log_population_s + log_gdp_s + elevation + hfp +  PM2.5 + dist_to_airport_km + total_records+area+
    Matern(1|lng + lat) + (1|continent/country),
  family = negbin(),
  control.HLfit = list(algebra = "spprec", sparse_precision = TRUE),
  data = cities.pred)

summary(fit_spatial)

# formula: as.numeric(total_species) ~ bio10_01_s + bio10_12_s + log_population_s + 
#  log_gdp_s + elevation + hfp + PM2.5 + dist_to_airport_km + 
#  total_records + area + Matern(1 | lng + lat) + (1 | continent/country)
#Estimation of corrPars, lambda and NB_shape by ML (P_v approximation of logL).
#Estimation of fixed effects by ML (P_v approximation of logL).
#Estimation of lambda and NB_shape by 'outer' ML, maximizing logL.
#family: negbin2(shape=1.845)( link = log ) 
#------------ Fixed effects (beta) ------------
#  Estimate  Cond. SE  t-value
#(Intercept)         1.310e+00 3.550e-01  3.68999
#bio10_01_s         -4.044e-01 1.202e-01 -3.36462
#bio10_12_s          7.971e-03 1.011e-01  0.07881
#log_population_s    5.864e-02 2.763e-02  2.12248
#log_gdp_s           1.748e-01 6.398e-02  2.73287
#elevation           8.732e-06 1.466e-04  0.05958
#hfp                 2.535e+00 4.055e-01  6.25167
#PM2.5              -2.649e-02 1.183e-02 -2.23814
#dist_to_airport_km -1.265e-01 8.109e-02 -1.56046
#total_records       2.670e-06 7.440e-07  3.58915
#area                1.000e-06 4.545e-07  2.20067
#--------------- Random effects ---------------
#  Family: gaussian( link = identity ) 
#--- Correlation parameters:
#  1.nu     1.rho 
#0.4714037 0.3211574 
#--- Variance parameters ('lambda'):
#  lambda = var(u) for u ~ Gaussian; 
#lng + lat  :  0.4311 
#country:c.  :  0.9904 
#continent  :  2.177e-05  
# of obs: 601; # of groups: lng + lat, 601; country:c., 106; continent, 5 
#------------- Likelihood values  -------------
#  logLik
#logL      (P_v(h)): -2814.704



# Here I get an approximation of p-values but it is not the best
coef_summary <- summary(fit_spatial, details = TRUE)
fixed_effects <- coef_summary$beta_table %>% as.data.frame()
fixed_effects$p_value <- 2 * (1 - pnorm(abs(fixed_effects$`t-value`)))



# Variable importance 

importance_data <- data.frame(
  Variable = rownames(fixed_effects)[-1], # Remove intercept
  Coefficient = fixed_effects$Estimate[-1],
  SE = fixed_effects$`Cond. SE`[-1],
  t_value = fixed_effects$`t-value`[-1],
  p_value = fixed_effects$p_value[-1],
  Importance = abs(fixed_effects$`t-value`[-1]) # Use absolute t-value as importance
) %>%
  arrange(desc(Importance))

importance_data$Variable[importance_data$Variable == "hfp"] <- "Human Footprint Index"
importance_data$Variable[importance_data$Variable == "log_population_s"] <- "Human population"
importance_data$Variable[importance_data$Variable == "bio10_01_s"] <- "Annual mean temperature"
importance_data$Variable[importance_data$Variable == "log_gdp_s"] <- "Gross Domestic Product"
importance_data$Variable[importance_data$Variable == "dist_to_airport_km"] <- "Distance to nearest airport"
importance_data$Variable[importance_data$Variable == "elevation"] <- "Elevation"
importance_data$Variable[importance_data$Variable == "bio10_12_s"] <- "Annual precipitation"


importance_plot <- ggplot(importance_data, aes(x = reorder(Variable, Importance), y = Importance)) +
  geom_col(aes(fill = p_value < 0.05), alpha = 0.7, col ="black", size = 0.2) +
  coord_flip() +
  labs(
    x = "",
    y = "Variable Importance",
    fill = "Significant (p < 0.05)"
  ) +
  scale_fill_manual(values = c("FALSE" = "lightgray", "TRUE" = "steelblue")) +
  theme_bw() + theme(legend.position="none")+
  theme(base_size = 12 )
importance_plot



# Model but also split by kingdom
cities.pred <- read_xlsx("./NewDatabase/cities.pred.xlsx")
taxa <- read_xlsx("./NewDatabase/cities.new.xlsx")
taxa<- taxa[,c(1,17)]
taxa1 <- read_xlsx("./NewDatabase/species_taxonomy.xlsx")

clean_sp <- function(x) x |> str_to_lower() |> str_squish()
taxa_lu <- taxa1 %>%
  transmute(
    species_clean = clean_sp(species),
    kingdom
  )

taxa_linked <- taxa %>%
  transmute(city,
            species_clean = clean_sp(Species)) %>%
  distinct() %>%                         # ensure unique city–species
  left_join(taxa_lu, by = "species_clean")


taxa_linked <- taxa_linked %>%
  mutate(group = case_when(
    kingdom == "Plantae"  ~ "Plants",
    kingdom == "Animalia" ~ "Animals",
    TRUE                  ~ "Other"
  ))

city_group_rich <- taxa_linked %>%
  group_by(city, group) %>%
  summarise(n_species = n_distinct(species_clean), .groups = "drop") %>%
  pivot_wider(
    names_from = group,
    values_from = n_species,
    values_fill = 0,
    names_prefix = "sp_"  )

cities.pred2 <- cities.pred %>%
  left_join(city_group_rich, by = "city") %>%
  mutate(across(c(starts_with("sp_")), ~replace_na(.x, 0L)))

names(cities.pred2)

cities.pred2$PM2.5 <- as.numeric(cities.pred2$PM2.5)
cities.pred2 <- cities.pred2 %>%
  mutate(continent = countrycode(sourcevar = country,
                                 origin = "country.name",
                                 destination = "continent"))
fit_spatial1 <- fitme(
  as.numeric(sp_Animals) ~  bio10_01_s + bio10_12_s +  area+    #+ bio10_12_s + bio10_15_s + lat + lng +
    log_population_s + log_gdp_s + elevation + hfp +  PM2.5 + dist_to_airport_km + total_records+
    Matern(1|lng + lat) + (1|continent/country),
  family = negbin(),
  control.HLfit = list(algebra = "spprec", sparse_precision = TRUE),
  data = cities.pred2[cities.pred2$sp_Animals >0, ])

formula: as.numeric(sp_Animals) ~ bio10_01_s + bio10_12_s + area + log_population_s + 
  log_gdp_s + elevation + hfp + PM2.5 + dist_to_airport_km + 
  total_records + Matern(1 | lng + lat) + (1 | continent/country)
Estimation of corrPars, lambda and NB_shape by ML (P_v approximation of logL).
Estimation of fixed effects by ML (P_v approximation of logL).
Estimation of lambda and NB_shape by 'outer' ML, maximizing logL.
family: negbin2(shape=2.706)( link = log ) 
------------ Fixed effects (beta) ------------
  Estimate  Cond. SE  t-value
(Intercept)         8.118e-01 3.001e-01  2.70546
bio10_01_s         -2.125e-01 9.792e-02 -2.17001
bio10_12_s          7.097e-03 7.520e-02  0.09438
area                3.036e-07 3.514e-07  0.86376
log_population_s    7.489e-02 2.023e-02  3.70236
log_gdp_s           1.138e-01 4.740e-02  2.40013
elevation          -3.038e-04 1.129e-04 -2.69158
hfp                 1.673e+00 3.184e-01  5.25643
PM2.5              -1.548e-02 9.042e-03 -1.71170
dist_to_airport_km -1.040e-01 5.745e-02 -1.81120
total_records       1.527e-06 5.407e-07  2.82475
--------------- Random effects ---------------
  Family: gaussian( link = identity ) 
--- Correlation parameters:
  1.nu       1.rho 
12.64888196  0.00654611 
--- Variance parameters ('lambda'):
  lambda = var(u) for u ~ Gaussian; 
lng + lat  :  2.576e-05 
country:c.  :  0.717 
continent  :  0.05295  
# of obs: 584; # of groups: lng + lat, 584; country:c., 104; continent, 5 
------------- Likelihood values  -------------
  logLik
logL      (P_v(h)): -1902.855



fit_spatial2 <- fitme(
  as.numeric(sp_Plants) ~  bio10_01_s + bio10_12_s + area+     #+ bio10_12_s + bio10_15_s + lat + lng +
    log_population_s + log_gdp_s + elevation + hfp +  PM2.5 + dist_to_airport_km + total_records+
    Matern(1|lng + lat) + (1|continent/country),  family = negbin(),
  control.HLfit = list(algebra = "spprec", sparse_precision = TRUE),
  data = cities.pred2[cities.pred2$sp_Plants >0, ])

formula: as.numeric(sp_Plants) ~ bio10_01_s + bio10_12_s + area + log_population_s + 
  log_gdp_s + elevation + hfp + PM2.5 + dist_to_airport_km + 
  total_records + Matern(1 | lng + lat) + (1 | continent/country)
Estimation of corrPars, lambda and NB_shape by ML (P_v approximation of logL).
Estimation of fixed effects by ML (P_v approximation of logL).
Estimation of lambda and NB_shape by 'outer' ML, maximizing logL.
family: negbin2(shape=1.568)( link = log ) 
------------ Fixed effects (beta) ------------
  Estimate  Cond. SE t-value
(Intercept)         1.280e+00 4.056e-01  3.1559
bio10_01_s         -3.831e-01 1.325e-01 -2.8917
bio10_12_s          1.885e-02 1.130e-01  0.1668
area                8.911e-07 4.527e-07  1.9684
log_population_s    6.105e-02 2.968e-02  2.0571
log_gdp_s           1.770e-01 6.879e-02  2.5732
elevation           1.612e-04 1.632e-04  0.9881
hfp                 2.535e+00 4.586e-01  5.5274
PM2.5              -2.147e-02 1.436e-02 -1.4949
dist_to_airport_km -1.152e-01 8.748e-02 -1.3170
total_records       2.793e-06 7.977e-07  3.5017
--------------- Random effects ---------------
  Family: gaussian( link = identity ) 
--- Correlation parameters:
  1.nu     1.rho 
14.154049  1.234896 
--- Variance parameters ('lambda'):
  lambda = var(u) for u ~ Gaussian; 
lng + lat  :  0.3616 
country:c.  :  0.8893 
continent  :  0.001161  
# of obs: 468; # of groups: lng + lat, 468; country:c., 93; continent, 5 
------------- Likelihood values  -------------
  logLik
logL      (P_v(h)): -2328.843

coef_summary <- summary(fit_spatial1, details = TRUE)
fixed_effects <- coef_summary$beta_table %>% as.data.frame()
fixed_effects$p_value <- 2 * (1 - pnorm(abs(fixed_effects$`t-value`)))

coef_summary <- summary(fit_spatial2, details = TRUE)
fixed_effects <- coef_summary$beta_table %>% as.data.frame()
fixed_effects$p_value <- 2 * (1 - pnorm(abs(fixed_effects$`t-value`)))
