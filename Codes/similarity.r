rm(list = ls())

cities.pred <- read_xlsx("./NewDatabase/cities.new.xlsx")
names(cities.pred)
colnames(cities.pred)[17] <- "Species"
cities.pred$Species
cities <- cities.pred
cities$continent <- countrycode(sourcevar = cities$iso3,
                                origin = "iso3c",
                                destination = "region")
cities$continent[cities$iso3 == "XKS"] <- "Europe"        # Kosovo
cities$continent[cities$iso3 == "XGZ"] <- "Asia"          # Gaza Strip
cities$continent[cities$iso3 == "XSV"] <- "Europe"        # Svalbard
cities$continent[cities$iso3 == "SGS"] <- "Africa"    # South Georgia & South Sandwich Islands
cities$continent[cities$iso3 == "MYT"] <- "Africa"   
cities$continent[cities$iso3 == "REU"] <- "Africa"    
cities$continent[cities$iso3 == "SHN"] <- "Africa"    

cities$country <- countrycode(sourcevar = cities$iso3,
                              origin = "iso3c", destination = "country.name")

unique(cities$continent)
cities$continent <- dplyr::case_when(
  cities$continent %in% c("Europe & Central Asia", "Europe") ~ "Europe",
  cities$continent == "Latin America & Caribbean" ~ "South America",
  cities$continent %in% c("Sub-Saharan Africa", "Middle East & North Africa", "Africa") ~ "Africa",
  cities$continent %in% c("East Asia & Pacific", "South Asia", "Asia") ~ "Asia",
  cities$continent == "North America" ~ "North America",
  TRUE ~ NA_character_)

unique(cities$country[cities$continent == "Europe"])
cities$continent <- dplyr::case_when(
  cities$country %in% c("Russia", "Turkey", "Georgia", "Armenia", "Azerbaijan",
                        "Kazakhstan", "Uzbekistan", "Turkmenistan", 
                        "Tajikistan", "Kyrgyzstan") ~ "Asia",
  TRUE ~ cities$continent )


unique(cities$country[cities$continent == "Asia"])
cities$continent <- dplyr::case_when(
  cities$country %in% c("Australia", "New Zealand", "Papua New Guinea", "Fiji",
                        "Vanuatu", "Samoa", "Tonga", "Micronesia (Federated States of)",
                        "Palau", "Kiribati", "Marshall Islands", "Cook Islands",
                        "Niue", "Solomon Islands", "French Polynesia", "Guam",
                        "Northern Mariana Islands", "American Samoa", "New Caledonia",
                        "Norfolk Island", "Christmas Island") ~ "Oceania",
  TRUE ~ cities$continent)

unique(cities$continent)
continent <-c("Oceania"  ,"North America" ,"South America" , "Europe"  , "Africa"  , "Asia")
c<- "Africa"
res<- data.frame()


# SEE OPTION 2 BELOW -------------------------------------------------------


for(c in continent) {
  cities.pred1 <- cities[cities$continent == c, ]
  
  city_species_long <- cities.pred1 %>%
    dplyr::select(city, Species) %>%
    mutate(Species = strsplit(Species, ",\\s*")) %>% 
    unnest(Species) %>%
    mutate(species = trimws(Species)) %>%
    dplyr::select(-Species)
  
  city_species_long <- city_species_long %>%
    mutate(species = as.character(species),presence = 1)
  
  community_matrix <- city_species_long %>%
    distinct(city, species) %>% 
    mutate(presence = 1) %>%
    pivot_wider(
      names_from = species,
      values_from = presence,
      values_fill = 0)
  
  duplicate_count <- city_species_long %>%
    count(city, species) %>%
    filter(n > 1) %>%
    nrow()
  
  
  community_matrix <- city_species_long %>%
    distinct(city, species) %>%
    mutate(presence = 1) %>%
    pivot_wider(
      names_from = species,
      values_from = presence,
      values_fill = 0)
  
  community_mat <- community_matrix %>%
    column_to_rownames("city") %>%
    as.matrix()
  
  
  bsim_mat <- betadiver(community_mat, method = "sim")
  bsim_df <- as.data.frame(as.table(as.matrix(bsim_mat)))
  bsim_df$continent <- c
  bsim_df <- bsim_df[bsim_df$Var1 != bsim_df$Var2, ]
  
  
res <- rbind(res, bsim_df)
  }
  
write.csv(res, "cities_bsim.csv")
  
  
# Option 2 


library(tidyverse)
library(vegan)

within_continent_sim <- data.frame()
among_continent_dissim <- data.frame()

continent <- c("Oceania", "North America", "South America", "Europe", "Africa", "Asia")
c<- "Asia"
for(c in continent) {
  print(c)
  cities.pred1 <- cities[cities$continent == c, ]
  
  city_species_long <- cities.pred1 %>%
    dplyr::select(city, Species) %>%
    mutate(Species = strsplit(Species, ",\\s*")) %>%
    unnest(Species) %>%
    mutate(species = trimws(Species)) %>%
    dplyr::select(-Species) %>%
    mutate(presence = 1)
  
community_matrix <- city_species_long %>%
  distinct(city, species) %>%
  mutate(presence = 1) %>%
  pivot_wider(
    names_from = species,
    values_from = presence,
    values_fill = list(presence = 0)
  )
  
  community_mat <- community_matrix %>%
    column_to_rownames("city") %>%
    as.matrix()
  
  bsim_mat <- betadiver(community_mat, method = "sim")
  bsim_df <- as.data.frame(as.table(as.matrix(bsim_mat)))
  bsim_df <- bsim_df[bsim_df$Var1 != bsim_df$Var2, ]
  bsim_df$continent <- c
  within_continent_sim <- bind_rows(within_continent_sim, bsim_df)
}

continent_species_long <- cities %>%
  dplyr::select(continent, Species) %>%
  mutate(Species = strsplit(Species, ",\\s*")) %>%
  unnest(Species) %>%
  mutate(species = trimws(Species)) %>%
  dplyr::select(-Species) %>%
  distinct() %>%
  mutate(presence = 1)

continent_community_matrix <- continent_species_long %>%
  pivot_wider(names_from = species, values_from = presence, values_fill = 0)

continent_mat <- continent_community_matrix %>%
  column_to_rownames("continent") %>%
  as.matrix()

bdiv_continent_mat <- betadiver(continent_mat, method = "sim")
bdiv_continent_df <- as.data.frame(as.table(as.matrix(bdiv_continent_mat)))
bdiv_continent_df <- bdiv_continent_df[bdiv_continent_df$Var1 != bdiv_continent_df$Var2, ]

among_continent_dissim <- bind_rows(among_continent_dissim, bdiv_continent_df)

list(
  similarity_within_continents = within_continent_sim,
  dissimilarity_among_continents = among_continent_dissim
)
writexl::write_xlsx(within_continent_sim, "./NewDatabase/similarity_within_continents.xlsx")
writexl::write_xlsx(among_continent_dissim, "./NewDatabase/dissimilarity_among_continents.xlsx")




jaccard_dist <- vegdist(community_mat, method = "jaccard", binary = TRUE)
sorensen_dist <- vegdist(community_mat, method = "bray", binary = TRUE)