
# Figures: 
rm(list = ls())

library(sf)
library(tmap)
library(dplyr)
library(rnaturalearth)
library(ggplot)
pacman::p_load(dplyr,reshape,ggplot2,tidyr,stringr,invacost,sf,sp,devtools, rgbif,
            CoordinateCleaner,quiet = TRUE, warn.conflicts = FALSE)

cities <- readRDS("./NewDatabase/OSM.cities.rds") # 607
cities <- cities[!duplicated(cities$city), ]
cities <- cities %>% group_by(city) %>%
  slice_max(order_by = total_records, n = 1, with_ties = FALSE) %>% ungroup()

cities1 = readxl::read_xlsx("worldcities.xlsx")

unique(cities$city)
range(cities$total_species) # 1   1614

cities <- cities %>% left_join(cities1[,c(1,3,4)])
cities <- cities[!duplicated(cities$city), ]

anyNA(cities$lat)
anyNA(cities$lng)


### Figure 1 Urban invasions global plot --------------
countries <- ne_countries(scale = "medium", returnclass = "sf")
cities <- st_as_sf(cities, coords = c("lng", "lat"), crs = 4326)
cities_with_country <- st_join(cities, countries, join = st_within)

countries_with_cities <- countries %>%
  filter(iso_a3 %in% unique(cities_with_country$iso_a3))
cities_with_country <- st_join(cities, countries, join = st_within)

countries_with_cities <- countries %>%
  filter(iso_a3 %in% unique(cities_with_country$iso_a3))

countries <- countries %>%
  mutate(has_city = if_else(iso_a3 %in% countries_with_cities$iso_a3, "yes", "no"))

robin_crs <- "+proj=robin +datum=WGS84"
countries_robin <- st_transform(countries, crs = robin_crs)

world_robin <- ne_countries(scale = "medium", returnclass = "sf") %>%
  st_transform(crs = robin_crs)

cities_robin <- st_transform(cities, crs = robin_crs) %>%
  mutate(
    lon = st_coordinates(.)[, 1],
    lat = st_coordinates(.)[, 2]
  )

p1 <- ggplot() +
  geom_sf(data = world_robin, fill = "#3d4145", color = "grey20", linewidth = 0.05) +
  geom_point(data = cities_robin, aes(x = lon, y = lat, size = total_species), 
             color = "#e25365", alpha = 0.6, stroke = 0.3) +
  scale_size_continuous(
    name = "Number of \nnon-native species",   
  #  color = "white", 
    breaks = c(10, 100,  500,  1000,1500),            
    range = c(0.5, 4)                        
  ) +
  coord_sf(crs = robin_crs, clip = "on") +
  theme_void() +
  theme(
    panel.background = element_rect(fill = "#14213d", color = NA),
    plot.background = element_rect(fill = "#14213d", color = NA),
    legend.position = "right")
p1

library(patchwork)
#p1<- ggMarginal(p_map, type = "histogram", fill = "#e25365", size=10, 
#                xparams = list(bins=40), yparams = list(bins=40))
#p1

hx <- ggplot(cities_robin, aes(x = lon, weight = total_species)) +
  geom_histogram(fill = "#e25365", bins = 40,color="black", size =0.1, alpha=0.5) +
  theme_void()
hy <- ggplot(cities_robin, aes(x = lat, weight = total_species)) +
  geom_histogram(fill = "#e25365", bins = 40, color="black", size =0.1, alpha=0.5) +
  coord_flip() +
  theme_void()

combined_plot <- hx + hy + plot_layout(ncol = 1)

ggsave("marginal.hist.svg", combined_plot, width = 6, height = 8, dpi = 300, bg = "transparent")

## Extra but not needed  ------ 
bbox_europe <- st_as_sfc(st_bbox(c(xmin = -10, xmax = 40, ymin = 35, ymax = 73), crs = 4326))
bbox_europe_robin <- st_transform(bbox_europe, crs = robin_crs)
world_robin_eur <- st_crop(world_robin, bbox_europe_robin)
cities_robin_eur <- cities_robin %>%
  st_crop(bbox_europe_robin)

p_map1 <- ggplot() +
  geom_sf(data = world_robin_eur, fill = "#3d4145", color = "grey20", linewidth = 0.05) +
  geom_point(data = cities_robin_eur, aes(x = lon, y = lat, size = total_species), 
             color = "#e25365", alpha = 0.6, stroke = 0.3) +
  scale_size_continuous(range = c(0.5, 3)) +
  coord_sf(crs = robin_crs, clip = "on") +
  theme_void() +
  theme(
    panel.background = element_rect(fill = "#14213d", color = NA),
    plot.background = element_rect(fill = "#14213d", color = NA),
    legend.position = "right")

p_map1
library(patchwork)
combined_plot <-p_map + p_map1 + plot_layout(ncol = 1, widths = c(2, 1))

ggsave("Figure1.svg", combined_plot, width = 6, height = 8, dpi = 300, bg = "transparent")

# ------------------


### Figure 1b cities vs countries  --------------
folder <- "C:/Users/IsmaSA/Desktop/My projects/cities"
setwd(folder)

library(countrycode)
names(cities1)
cities <- cities %>% left_join(cities1[,c(1,5,7,10)])
cities <- cities[!duplicated(cities$city), ] 

cities$continent <- countrycode(sourcevar = cities$iso3,
                             origin = "iso3c",
                             destination = "region")

cities$continent[cities$iso3 == "REU"] <- "Africa"    


#cities$country <- countrycode(sourcevar = cities$iso3,
 #                             origin = "iso3c", destination = "country.name")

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


library(ggrepel)
options(scipen = 999)

cities <- cities %>% mutate(n =as.numeric(total_species)) %>% 
  arrange(desc(n)) %>%
  mutate(highlight = if_else(row_number() <= 10, city, NA_character_))


cor <- cor.test(cities$total_species,
                cities$total_records,
                method = "spearman", exact= FALSE)  # Spearman rank: 0.9602441; S = 235893784
cor
unique(cities$continent)
col <- c(
  "Europe" = "#1f78b4",
  "Asia" = "#33a02c",
  "Africa" = "#e31a1c",
  "South America" = "#ff7f00",
  "Oceania" = "#6a3d9a",
  "North America" = "#b15928")

cities <- cities %>% left_join(cities1[,c(1,10)])

p2<- ggplot(cities, aes(x = total_species, y = total_records)) +
  geom_point(aes(size = population, fill = continent), 
             shape = 21, color = "black", stroke = 0.3, alpha = 0.85) +
  geom_text_repel(
    aes(label = highlight),
    size = 3.5,
    family = "sans",
    fontface = "bold",
    color = "black",
    box.padding = 0.5,
    point.padding = 0.2,
    segment.color = "grey50",
    min.segment.length = 0
  ) +
scale_size_continuous(
  name = "Number of non-native species",
  range = c(2, 10),
  breaks = c(1, 10, 100, 500, 1000, 1500)) +
  scale_fill_manual(name = "Continent", values = col) +
  labs(
    x = "Number of non-native species in cities",
    y = "Number of GBIF occurrence records"  ) +
  scale_y_continuous(labels = scales::comma,trans = "log10") +
  scale_x_continuous(labels = scales::comma) +
  theme_classic(base_size = 14) +
  theme(
    panel.grid.major = element_line(color = "grey90"),
    panel.grid.minor = element_blank(),
    axis.title = element_text(face = "bold"),
    plot.title = element_text(face = "bold", size = 16, hjust = 0.5),
    plot.subtitle = element_text(size = 12, hjust = 0.5, color = "gray30"),
    legend.position = c(0.02, 0.98),  
    legend.justification = c(0, 1),   
    legend.background = element_rect(fill = alpha("white", 0.9), color = NA),
    legend.title = element_text(face = "bold", size = 11),
    legend.text = element_text(size = 10)
  ) 
  p2
dev.off()

p1_fixed <- patchwork::wrap_elements(p1)
p2fix <- patchwork::wrap_elements(p2)

p1_fixed + p2fix + plot_layout(ncol = 2, widths = c(1, 1))
(p1 + plot_spacer()) / (p2 + plot_spacer()) + plot_layout(heights = c(1, 1))
cowplot::plot_grid(
  p1, p2,
  ncol = 2,
  rel_widths = c(1, 1),       # equal widths
  align = "v",                # align vertically
  axis = "tb"                 # align axes at top and bottom
)

extra<- p1_fixed + p2fix + plot_layout(ncol = 1, widths = c(1, 1))
ggsave("Figure1.svg", extra, width = 6, height = 8, dpi = 300, bg = "transparent")

n_total <- nrow(cities)
n_over_100 <- sum(cities$total_species > 100, na.rm = TRUE)
n_over_1000 <- sum(cities$total_species > 500, na.rm = TRUE)

pct_over_100 <- round((n_over_100 / n_total) * 100, 1)
pct_over_1000 <- round((n_over_1000 / n_total) * 100, 1)

table(cities$continent)
sum(cities$lat < 0 & cities$lat >= -23.5)

cities2 <- cities %>%
  separate_rows(top_species, sep = ",\\s*", convert = FALSE) %>%  mutate(Species = trimws(top_species))

cities2 %>% group_by(continent) %>%
  summarise(total_records = sum(total_records, na.rm = TRUE),
            n = n_distinct(Species, na.rm = TRUE)) %>%
  mutate(ratio = n / total_records) %>%
  arrange(desc(ratio))

nrow(cities) # 3386

cities0 <- cities2
writexl::write_xlsx(cities0, "./NewDatabase/cities.new.xlsx")


### Figure 2  Taxonomic evaluation --------------
rm(list = ls())
taxa <- readxl::read_xlsx("./NewDatabase/species_taxonomy.xlsx")
unique(taxa$Group)
taxa <- taxa %>%
  mutate(Group_clean = case_when(
    Group %in% c("Vascular plants", "Bryophytes") ~ "Plants",
    Group == "Algae" ~ "Algae",
    Group == "Fungi" ~ "Fungi",
    Group %in% c("Dinoflagellata", "Bacteria and protozoans", "Viruses") ~ "Microorganisms",
    Group == "Birds" ~ "Birds",
    Group == "Mammals" ~ "Mammals",
    Group == "Reptiles" ~ "Reptiles",
    Group == "Amphibians" ~ "Amphibians",
    Group == "Fishes" ~ "Fishes",
    Group == "Molluscs" ~ "Molluscs",
    Group == "Crustaceans" ~ "Crustaceans",
    Group %in% c("Insects", "Spiders", "Arthropods p.p. (Myriapods, Diplopods etc.)",
                 "Invertebrates (excl. Arthropods, Molluscs)", "Bryozoa") ~ "Invertebrates",
    Group == "incertae sedis" ~ "Unclassified",
    TRUE ~ "Other"
  ))

taxa <- taxa[!taxa$Group_clean == "Unclassified", ]
taxa <- taxa[!taxa$Group == "incertae sedis", ]

unique(taxa$Group_clean)

colSums(is.na(taxa[, 3:8]))
which_rows_na <- apply(is.na(taxa[, 3:8]), 1, any)
na_rows <- taxa[which_rows_na, ]


phylum_data <- taxa %>%
  filter(!is.na(phylum), !is.na(kingdom)) %>%
  count(kingdom, phylum, name = "phylum_n")

kingdom_totals <- taxa %>%
  filter(!is.na(kingdom)) %>%
  count(kingdom, name = "kingdom_n")

rows <- data.frame("kingdom" = c("Plantae","Animalia","Chromista","Fungi") ,
                   "phylum" = c("Plantae","Animalia","Chromista","Fungi") ,
                   "phylum_n" = c(4572,1283,11,115))


phylum_data <- rbind(phylum_data,rows)

phylum_data <- phylum_data %>%
  arrange(kingdom, desc(phylum_n)) %>%
  mutate(
    id = row_number(),
    angle = 90 - 360 * (id - 0.5) / n(),
    hjust = ifelse(angle < -90, 1, 0),
    angle = ifelse(angle < -90, angle + 180, angle))



kingdom_colors <- c(
  "Animalia" = "#e31a1c",
  "Plantae" = "#33a02c",
  "Fungi" = "#6a3d9a", 
  "Chromista" = "#ff7f00",#1f78b4
  "Bacteria" = "#8dd3c7",
  "Protozoa" = "grey",
  "Viruses" = "khaki2")

phylum_data <- phylum_data %>%
  mutate(circle_size = if_else(id == 1, 7500, 2500)) 

phylum_data$circle_size[phylum_data$phylum =="Animalia"] <- 3500
phylum_data$circle_size[phylum_data$phylum =="Bacteria"] <- 3500
phylum_data$circle_size[phylum_data$phylum =="Chromista"] <- 3500
phylum_data$circle_size[phylum_data$phylum =="Fungi"] <- 3500
phylum_data$circle_size[phylum_data$phylum =="Plantae"] <- 3500
phylum_data$circle_size[phylum_data$phylum =="Viruses"] <- 3500


p1<- ggplot(phylum_data, aes(x = factor(id), y = log10(phylum_n + 1))) +
  geom_segment(aes(xend = factor(id), y = 0, yend = log10(phylum_n + 1), color = kingdom), linewidth = 0.8) +
  geom_point(aes(fill = kingdom, size = circle_size), shape = 21, color = "black", stroke = 0.3) +
  geom_text(aes(
    label = phylum,
    y = log10(phylum_n + 1) + 0.2,
    angle = angle,
    hjust = hjust
  ), size = 2.5, fontface = "bold") +
  coord_polar(start = 0) +
  theme_void() +
  scale_y_log10() +
  scale_size(range = c(2, 5), guide = guide_legend(title = "Total species in kingdom")) +
  scale_color_manual(values = kingdom_colors) +
  scale_fill_manual(values = kingdom_colors) +
  theme(
    plot.margin = margin(3, 3, 3, 3), 
    legend.position = "none",
    legend.text = element_text(size = 9),
    legend.title = element_text(size = 11, face = "bold"),
    plot.title = element_text(size = 16, face = "bold", hjust = 0.5),
    plot.subtitle = element_text(size = 11, hjust = 0.5)
  ) +
  labs(fill = "Kingdom",color = "Kingdom") +
   geom_hline(yintercept = log10(c(10, 100, 1000,3000)), 
               linetype = "dashed", 
               color = "gray70", 
               linewidth = 0.3)+ annotate("text", x = 0, y = log10(c(10, 100, 1000,3000)), 
                                          label = c("10", "100", "1000","3000"), 
                                          color = "gray50", 
                                          size = 3, 
                                          hjust = -0.2)
p1
table(taxa$Group_clean)
table(group$Group_clean)

group <- taxa %>% group_by(Group_clean) %>%
  summarise(total_species = n_distinct(species), .groups = "drop") %>%
  arrange(desc(total_species))


group <- group %>%
  arrange(total_species) %>%
  mutate(Group_clean = factor(Group_clean, levels = Group_clean))

# Optional: Custom color palette
group_colors <- c(
  "Plants" = "#33a02c",
  "Invertebrates" = "#e31a1c",
  "Fishes" = "#1f78b4",
  "Birds" = "grey",
  "Fungi" = "#6a3d9a",
  "Molluscs" = "#b15928",
  "Crustaceans" = "#a6cee3",
  "Mammals" = "#cab2d6",
  "Reptiles" = "#fb9a99",
  "Algae" = "#fdbf6f",
  "Amphibians" = "#b2df8a",
  "Microorganisms" = "#8dd3c7"
)

# Plot
group <- group[group$Group_clean !="NA", ]
group <- group[!is.na(group$Group_clean), ]
p2<- ggplot(group, aes(x = total_species, y = Group_clean, fill = Group_clean)) +
  geom_col(color = "black", width = 0.7) +
  geom_text(aes(label = total_species), hjust = -0.2, size = 3.5, fontface = "bold") +
  scale_fill_manual(values = group_colors, guide = "none") +
  coord_cartesian(xlim = c(0, max(group$total_species) * 1.1)) +
  theme_classic(base_size = 14) +
  theme(
    axis.title.y = element_blank(),
    axis.text.y = element_text(size = 11, face = "bold"),
    axis.title.x = element_text(size = 13, face = "bold"),
    panel.grid.major.x = element_line(color = "gray80", size = 0.4),
    panel.grid.minor.x = element_line(color = "gray90", size = 0.05)
  ) +
  labs(x = "Number of species" )
p2
p1 + p2

ggsave("./Plots/taxonomy.svg", width = 10, height = 6, dpi = 300)



### Most common species  --------------
cities <- read_xlsx("./NewDatabase/cities.new.xlsx")
#cities <- cities %>% group_by(city) %>% slice_max(order_by = total_records, n = 1, with_ties = FALSE) %>% ungroup()

common <- cities %>% group_by(Species) %>% summarise(n =dplyr::n()) %>% arrange(-n)
common <-common[c(1:10), ]
ggplot(common, aes(x = reorder(Species, n), y = n)) +
  geom_col(fill = "#2c7fb8", color  ="black", size =0.2) +
  coord_flip() +
  scale_x_discrete(labels = function(x) parse(text = paste0("italic('", x, "')"))) +
  labs(
       x = "",
       y = "") +
  theme_bw(base_size = 14)

p<- ggplot(common, aes(x = reorder(Species, n), y = n)) +
  geom_col(fill = "#3182bd", color = "black", linewidth = 0.3) +
  geom_text(aes(label = n), hjust = -0.1, size = 4, family = "Arial") +
  coord_flip() +
  scale_x_discrete(labels = function(x) parse(text = paste0("italic('", x, "')"))) +
  labs(
    x = NULL,
    y = NULL,
  ) +
  theme_bw(base_family = "Arial", base_size = 13) +
  theme(
    plot.title = element_text(face = "bold", size = 16),
    plot.subtitle = element_text(margin = margin(b = 10), size = 12),
    axis.text.y = element_text(margin = margin(r = 5)),
    plot.caption = element_text(size = 10, face = "italic"),
    panel.grid.major.y = element_blank(),
    panel.grid.minor = element_blank(),
    plot.margin = margin(10, 20, 10, 10)
  ) +
  expand_limits(y = max(common$n) * 1.1)
p
ggsave(plot= p, "./Plots/Most.common.svg", width = 10, height = 6, dpi = 300)


#### Figure 3 Model representation -------------- 

fit_spatial
coefs <- summary(fit_spatial)$beta

library(tibble)

coef_df <- as.data.frame(coefs) %>%
  rownames_to_column("Variable") %>%
  dplyr::rename(
    Estimate = Estimate,
    SE = `Cond. SE`
  ) %>% as.data.frame() %>% 
  mutate(
    Variable = as.character(Variable),  # <-- this is key!
    Lower = Estimate - 1.96 * SE,
    Upper = Estimate + 1.96 * SE,
    Variable = dplyr::recode(Variable,
                             "(Intercept)" = "Intercept",
                             "bio10_01_s" = "Annual temperature",
                             "bio10_12_s" = "Annual precipitation",
                             "log_population_s" = "Human population",
                             "log_gdp_s" = "Gross Domestic Product",
                             "elevation" = "Elevation",
                             "hfp" = "Human footprint",
                             "PM2.5" = "PM2.5",
                             "area" ="Area",
                             "dist_to_airport_km" = "Distance to airport",
                             "total_records" ="GBIF records"
    ))

coef_df <- coef_df %>%
  filter(Variable != "Intercept") %>%
  mutate(Significance = case_when(
    Lower > 0 ~ "Positive",
    Upper < 0 ~ "Negative",
    TRUE ~ "Non-significant"
  ))
effect_colors <- c(
  "Positive" = "steelblue",
  "Negative" = "firebrick",
  "Non-significant" = "gray70"
)

p1<- ggplot(coef_df, aes(x = reorder(Variable, Estimate), y = Estimate, color = Significance)) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "gray40") +
  geom_point(size = 5) +
geom_pointrange(aes(ymin = Lower, ymax = Upper), size = 0.8, fatten = 2.5) +
  coord_flip() +
  scale_color_manual(values = effect_colors) +
  theme_bw(base_size = 14) +
  theme(legend.position = "none")+
  labs(
    x = NULL,
    y = "Effect size",
    color = "Effect direction",
  )
p1

p2<- coef_df %>%
  filter(Variable != "Intercept") %>%
  mutate(t = abs(Estimate / SE)) %>%
  ggplot(aes(x = reorder(Variable, t), y = t)) +
  geom_col(fill = "grey55", size =0.2, color= "black") +
  coord_flip() +
  labs(
    x = NULL,
    y = "Variable importance") +
  theme_bw(base_size = 14)
library(patchwork)
p1 +p2

p<- p1 +p2
ggsave("./Plots/Model.svg", p, width = 14, height = 7, dpi = 300, bg = "transparent")


# split also by plants and animals--

coefs <- summary(fit_spatial1)$beta

coef_df <- as.data.frame(coefs) %>%
  rownames_to_column("Variable") %>%
  dplyr::rename(
    Estimate = Estimate,
    SE = `Cond. SE`
  ) %>% as.data.frame() %>% 
  mutate(
    Variable = as.character(Variable),  # <-- this is key!
    Lower = Estimate - 1.96 * SE,
    Upper = Estimate + 1.96 * SE,
    Variable = dplyr::recode(Variable,
                             "(Intercept)" = "Intercept",
                             "bio10_01_s" = "Annual temperature",
                             "bio10_12_s" = "Annual precipitation",
                             "log_population_s" = "Human population",
                             "log_gdp_s" = "Gross Domestic Product",
                             "elevation" = "Elevation",
                             "hfp" = "Human footprint",
                             "PM2.5" = "PM2.5",
                             "area" ="Area",
                             "dist_to_airport_km" = "Distance to airport",
                             "total_records" ="GBIF records"
    ))

coef_df <- coef_df %>%
  filter(Variable != "Intercept") %>%
  mutate(Significance = case_when(
    Lower > 0 ~ "Positive",
    Upper < 0 ~ "Negative",
    TRUE ~ "Non-significant"
  ))
effect_colors <- c(
  "Positive" = "steelblue",
  "Negative" = "firebrick",
  "Non-significant" = "gray70"
)

p1<- ggplot(coef_df, aes(x = reorder(Variable, Estimate), y = Estimate, color = Significance)) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "gray40") +
  geom_point(size = 5) +
  geom_pointrange(aes(ymin = Lower, ymax = Upper), size = 0.8, fatten = 2.5) +
  coord_flip() +
  scale_color_manual(values = effect_colors) +
  theme_bw(base_size = 14) +
  theme(legend.position = "none")+
  labs(
    x = NULL,
    y = "Effect size",
    color = "Effect direction",
  )
p1


p2<- coef_df %>%
  filter(Variable != "Intercept") %>%
  mutate(t = abs(Estimate / SE)) %>%
  ggplot(aes(x = reorder(Variable, t), y = t)) +
  geom_col(fill = "grey55", size =0.2, color= "black") +
  coord_flip() +
  labs(
    x = NULL,
    y = "Variable importance") +
  theme_bw(base_size = 14)


coefs <- summary(fit_spatial2)$beta

coef_df <- as.data.frame(coefs) %>%
  rownames_to_column("Variable") %>%
  dplyr::rename(
    Estimate = Estimate,
    SE = `Cond. SE`
  ) %>% as.data.frame() %>% 
  mutate(
    Variable = as.character(Variable),  # <-- this is key!
    Lower = Estimate - 1.96 * SE,
    Upper = Estimate + 1.96 * SE,
    Variable = dplyr::recode(Variable,
                             "(Intercept)" = "Intercept",
                             "bio10_01_s" = "Annual temperature",
                             "bio10_12_s" = "Annual precipitation",
                             "log_population_s" = "Human population",
                             "log_gdp_s" = "Gross Domestic Product",
                             "elevation" = "Elevation",
                             "hfp" = "Human footprint",
                             "PM2.5" = "PM2.5",
                             "dist_to_airport_km" = "Distance to airport",
                             "total_records" ="GBIF records"
    ))

coef_df <- coef_df %>%
  filter(Variable != "Intercept") %>%
  mutate(Significance = case_when(
    Lower > 0 ~ "Positive",
    Upper < 0 ~ "Negative",
    TRUE ~ "Non-significant"
  ))
effect_colors <- c(
  "Positive" = "steelblue",
  "Negative" = "firebrick",
  "Non-significant" = "gray70"
)

p3<- ggplot(coef_df, aes(x = reorder(Variable, Estimate), y = Estimate, color = Significance)) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "gray40") +
  geom_point(size = 5) +
  geom_pointrange(aes(ymin = Lower, ymax = Upper), size = 0.8, fatten = 2.5) +
  coord_flip() +
  scale_color_manual(values = effect_colors) +
  theme_bw(base_size = 14) +
  theme(legend.position = "none")+
  labs(
    x = NULL,
    y = "Effect size",
    color = "Effect direction",
  )
p3
p4<- coef_df %>%
  filter(Variable != "Intercept") %>%
  mutate(t = abs(Estimate / SE)) %>%
  ggplot(aes(x = reorder(Variable, t), y = t)) +
  geom_col(fill = "grey55", size =0.2, color= "black") +
  coord_flip() +
  labs(
    x = NULL,
    y = "Variable importance") +
  theme_bw(base_size = 14)
library(patchwork)
 p <- (p1 + p2) / (p3 + p4)

ggsave(plot=p, filename="Model.taxonomy.svg", width = 10, height = 6, dpi = 300 )

#### Biotic homogenization cities ----------------

bsim <- read_xlsx( "./NewDatabase/similarity_within_continents.xlsx")
bsim1 <- read_xlsx( "./NewDatabase/dissimilarity_among_continents.xlsx")

mean(bsim$Freq)
#bsim$Similarity <- 1 - bsim$Freq

bsim <- bsim %>%
  group_by(continent) %>%
  mutate(mean_dissimilarity = mean(Freq, na.rm = TRUE))
unique(bsim$mean_dissimilarity)

bsim1 <- bsim1 %>%
  group_by(Var1) %>%
  mutate(mean_dissimilarity = mean(Freq, na.rm = TRUE))
unique(bsim1$mean_dissimilarity)

bsim_plot <- bsim %>%
  group_by(continent) %>%
  slice_sample(n = 5000, replace = FALSE) %>%  
  ungroup()

col <- c(
  "Europe" = "#1f78b4",
  "Asia" = "#33a02c",
  "Africa" = "#e31a1c",
  "South America" = "#ff7f00",
  "Oceania" = "#6a3d9a",
  "North America" = "#b15928")
col_darker <- c(
  "Europe" = "navy",        
  "Asia" = "green4",           
  "Africa" = "darkred",         
  "South America" = "orange3",  
  "Oceania" = "purple4",        
  "North America" = "#7a3f1f"  
)
bsim_summary <- bsim_plot %>%
  group_by(continent) %>%
  summarise(mean_dissimilarity = mean(mean_dissimilarity, na.rm = TRUE))
p1<- ggplot(bsim_plot, aes(x = continent, y = Freq, color = continent)) +
  geom_jitter(width = 0.2, alpha = 0.3, size = 1.5) +
  geom_point(aes(y = mean_dissimilarity), 
             color = col_darker[bsim_plot$continent], 
             size = 6, 
             alpha = 0.9,
             stroke = 1.2,
             show.legend = FALSE) +
  geom_point(aes(y = mean_dissimilarity), 
             color = "white", 
             size = 6.5, 
             alpha = 0.3,
             show.legend = FALSE) +
 geom_point(data = bsim_summary,
             aes(x = continent, y = mean_dissimilarity, color = continent),
             size = 6,
             alpha = 1,
             show.legend = FALSE) +
  scale_color_manual(values = col) +
  scale_fill_manual(values = col_darker) +
  theme_bw(base_size = 14) +
  labs(
    x = "Continent",
    y = expression("Dissimilarity"),
    color = "Continent"
  ) +theme(
    axis.title.y = element_text(face = "bold"),
    axis.title.x = element_text(face = "bold"),
    legend.position = "none",
    legend.title = element_text(face = "bold") )

ggsave(plot=p1, "./Plots/Dissimilarity.svg", width = 10, height = 6, dpi = 300,)


library(circlize)
library(dplyr)
library(tibble) 

bsim1<- bsim1 %>%  distinct() 

bsim1_clean <- bsim1 %>%
  rowwise() %>%
  mutate(pair = paste(sort(c(Var1, Var2)), collapse = "_")) %>%
  group_by(pair) %>%
  summarise(
    Var1 = first(sort(c(Var1, Var2))),
    Var2 = last(sort(c(Var1, Var2))),
    Freq = mean(Freq),
    mean_dissimilarity = mean(mean_dissimilarity),
    .groups = "drop"
  )


mat_clean <- bsim1 %>%
  select(Var1, Var2, Freq) %>%
  pivot_wider(names_from = Var2, values_from = Freq, values_fill = 0) %>%
  column_to_rownames("Var1") %>%
  as.matrix()

continents <- rownames(mat_clean)
colors <- col
library(circlize)
library(magick)

mat_clean

continents <- c("Africa", "Asia", "Europe", "North America", "South America", "Oceania")
rownames(mat_clean) <- continents[1:5]
colnames(mat_clean) <- continents[2:6]
mat <- mat_clean
rownames(mat) <- continents
colnames(mat) <- continents

# Aesthetic settings
bg_color <- "white"
text_color <- "black"
continent_colors <-c(
  "Europe" = "#1f78b4",
  "Asia" = "#33a02c",
  "Africa" = "#e31a1c",
  "South America" = "#ff7f00",
  "Oceania" = "#6a3d9a",
  "North America" = "#b15928")
main_continents <- continents
plot_paths <- c()
continent <- "Oceania"
for (continent in main_continents) {
  file_name <- paste0("chord_", gsub(" ", "_", continent), ".svg")

  
  circos.clear()
  par(mar = c(1, 1, 4, 1), bg = bg_color)
  
  grid_colors <- rep("grey80", length(continents))
  names(grid_colors) <- continents
  grid_colors[continent] <- continent_colors[continent]

  # Create color matrix: faded by default, highlight rows from the selected continent
  link_colors <- matrix(adjustcolor("grey85", alpha.f = 0.2), 
                        nrow = nrow(mat), ncol = ncol(mat), 
                        dimnames = dimnames(mat))
  link_colors[continent, ] <- adjustcolor(continent_colors[continent], alpha.f = 0.85)
  
  svg(file = file_name, width = 10, height = 10, bg = bg_color)

  chordDiagram(
    mat,
    grid.col = grid_colors,
    col = link_colors,
    transparency = 0.3,
    directional = 0,
    annotationTrack = "grid",
    annotationTrackHeight = 0.08,
    preAllocateTracks = 1,
    link.sort = TRUE,
    link.decreasing = TRUE,
    link.largest.ontop = TRUE,
    link.border = "grey50",
    link.lwd = 0.5
  )
  
  circos.trackPlotRegion(track.index = 1, panel.fun = function(x, y) {
    sector.name <- get.cell.meta.data("sector.index")
    circos.text(
      x = mean(get.cell.meta.data("xlim")),
      y = get.cell.meta.data("ylim")[1] + 0.3,
      labels = sector.name,
      facing = "clockwise",
      niceFacing = TRUE,
      col = text_color,
      adj = c(0, 0.5),
      cex = 1.0,
      font = 1
    )
  }, bg.border = NA)
  
  title(main = continent, cex.main = 2.5, col.main = text_color, font.main = 2, line = 1)
  dev.off()
  plot_paths <- c(plot_paths, file_name)
  circos.clear()
}


####    Taxonomy!!!!!!!!!!!!!!!!!!!!!!1
rm(list = ls())
library(ggrepel)
taxa <- readxl::read_xlsx("./NewDatabase/species_taxonomy.xlsx")
str(taxa)
taxa <- taxa[!duplicated(taxa$species), ]

elza <-readxl::read_xlsx("C:/Users/IsmaSA/Desktop/ELZA/GLOBAL NNS DATA FINAL.xlsx") 
str(elza)

group_colors <- c(
  "Kingdom" = "#ff6f69",  # Coral Red
  "Phylum"   = "#ffcc5c",  # Mustard
  "Family"   = "#88d8b0"   # Mint
)
names(elza)
names(taxa)

colnames(taxa)[3] <-"Kingdom"
colnames(taxa)[4] <-"Phylum"
colnames(taxa)[6] <-"Family"

elza1<- elza[elza$Kingdom %in%  taxa$Kingdom, ] 
elza2<- elza[elza$Phylum %in%  taxa$Phylum, ] 
elza3<- elza[elza$Family %in%  taxa$Family, ] 


# Summarize counts
phylum_comp <- full_join(
  taxa %>% count(Phylum, name = "Ponto_NNS"),
  elza2 %>% count(Phylum, name = "Global_NNS"),
  by = "Phylum"
) %>%
  replace_na(list(Ponto_NNS = 0, Global_NNS = 0)) %>%
  mutate(Global_Prop = Global_NNS / sum(Global_NNS),
         Expected = sum(Ponto_NNS) * Global_Prop) %>%
  filter(Ponto_NNS > 0)

# Binomial CI envelope over expected range
alpha <- 0.01
n_taxa <- nrow(phylum_comp)
alpha_corrected <- alpha / n_taxa
total_ponto <- sum(phylum_comp$Ponto_NNS)

# Generate smooth envelope points
x_seq <- seq(min(phylum_comp$Expected), max(phylum_comp$Expected), length.out = 300)
prop_seq <- x_seq / total_ponto

ribbon_df <- data.frame(
  Expected = x_seq,
  Lower_CI = qbinom(alpha_corrected / 2, size = total_ponto, prob = prop_seq),
  Upper_CI = qbinom(1 - alpha_corrected / 2, size = total_ponto, prob = prop_seq)
)

phylum_comp <- phylum_comp %>%
  rowwise() %>%
  mutate(
    Lower_CI = qbinom(p = alpha_corrected / 2, size = total_ponto, prob = Global_Prop),
    Upper_CI = qbinom(p = 1 - alpha_corrected / 2, size = total_ponto, prob = Global_Prop),
    Over_Rep = Ponto_NNS > Upper_CI,
    Under_Rep = Ponto_NNS < Lower_CI
  ) %>%
  ungroup()

phylum_sorted <- phylum_comp %>%
  arrange(Expected)

ci_polygon <- rbind(
  data.frame(Expected = phylum_sorted$Expected, CI = phylum_sorted$Lower_CI),
  data.frame(Expected = rev(phylum_sorted$Expected), CI = rev(phylum_sorted$Upper_CI))
)

p1<- ggplot(phylum_sorted, aes(x = Expected, y = Ponto_NNS)) +
  geom_polygon(data = ci_polygon, aes(x = Expected, y = CI),
               fill = "#ffcc5c", alpha = 0.4, inherit.aes = FALSE) +
  geom_abline(slope = 1, intercept = 0, color = "black", linetype = "dashed") +
  geom_point(data = phylum_sorted, aes(color = Over_Rep | Under_Rep), size = 3) +
  geom_label_repel(data = subset(phylum_sorted, Over_Rep | Under_Rep),
                   aes(label = Phylum),
                   box.padding = 0.35, point.padding = 0.3,
                   segment.color = 'grey50', size = 3.5, max.overlaps = 15) +
  scale_color_manual(values = c("FALSE" = "grey60", "TRUE" = "#ff6600")) +
  scale_x_log10() +
  scale_y_log10() +
  labs(
    x = "Global non-native species",
    y = "Observed non-native species"
  ) +
  theme_bw(base_size = 14) +
  theme(legend.position = "none")
p1

family_comp <- full_join(
  taxa %>% count(Family, name = "Ponto_NNS"),
  elza3 %>% count(Family, name = "Global_NNS"),
  by = "Family" ) %>% 
  replace_na(list(Ponto_NNS = 0, Global_NNS = 0)) %>%
  mutate(Global_Prop = Global_NNS / sum(Global_NNS),
         Expected = sum(Ponto_NNS) * Global_Prop) %>% filter(Ponto_NNS >0) 

alpha <- 0.01
n_taxa <- nrow(family_comp)
alpha_corrected <- alpha / n_taxa
total_ponto <- sum(family_comp$Ponto_NNS)

x_seq <- seq(min(family_comp$Expected), max(family_comp$Expected), length.out = 300)
prop_seq <- x_seq / total_ponto

ribbon_df <- data.frame(
  Expected = x_seq,
  Lower_CI = qbinom(alpha_corrected / 2, size = total_ponto, prob = prop_seq),
  Upper_CI = qbinom(1 - alpha_corrected / 2, size = total_ponto, prob = prop_seq))

family_comp <- family_comp %>%
  rowwise() %>%
  mutate(
    Lower_CI = qbinom(p = alpha_corrected / 2, size = total_ponto, prob = Global_Prop),
    Upper_CI = qbinom(p = 1 - alpha_corrected / 2, size = total_ponto, prob = Global_Prop),
    Over_Rep = Ponto_NNS > Upper_CI,
    Under_Rep = Ponto_NNS < Lower_CI
  ) %>%
  ungroup()

family_sorted <- family_comp %>%
  arrange(Expected)

ci_polygon <- rbind(
  data.frame(Expected = family_sorted$Expected, CI = family_sorted$Lower_CI),
  data.frame(Expected = rev(family_sorted$Expected), CI = rev(family_sorted$Upper_CI))
)


p2<- ggplot(family_sorted, aes(x = Expected, y = Ponto_NNS)) +
  geom_polygon(data = ci_polygon, aes(x = Expected, y = CI),
               fill = "#ff6f69", alpha = 0.4, inherit.aes = FALSE) +
  geom_abline(slope = 1, intercept = 0, color = "black", linetype = "dashed") +
  geom_point(data = family_sorted, aes(color = Over_Rep | Under_Rep), size = 3) +
  geom_label_repel(data = subset(family_sorted, Over_Rep | Under_Rep),
                   aes(label = Family),
                   box.padding = 0.35, point.padding = 0.3,
                   segment.color = 'grey50', size = 3.5, max.overlaps = 15) +
  scale_color_manual(values = c("FALSE" = "grey60", "TRUE" = "#ff6f69")) +
  scale_x_log10() +
  scale_y_log10() +
  labs(
    x = "Global non-native species",
    y = "Observed non-native species"
  ) +
  theme_bw(base_size = 14) +
  theme(legend.position = "none")

p2

library(patchwork)
c<- p1 + p2 

ggsave(
  filename = "./Plots/Taxa.Compo.svg",  
  plot = c,
  width = 12,                       # adjust width in inches
  height = 6,                       # adjust height in inches
  dpi = 300,                        # 300 dpi for publication quality
  units = "in",
  bg = "white"                      # optional: ensures transparent background
)


















occurrence_sf <- st_as_sf(test, coords = c("decimalLongitude", "decimalLatitude"), crs = 4326)
intersecting <- st_intersects(occurrence_sf, sites_buff, sparse = TRUE)

buffer_index <- sapply(intersecting, function(x) if (length(x) > 0) x[1] else NA)
occurrence_data$buffer_city <- ifelse(is.na(buffer_index), "No buffer", sites_buff$city[buffer_index])

occurrence_data <- occurrence_data %>%
  filter(species != "") %>%
  filter(!is.na(buffer_city), buffer_city != "No buffer")

city_summary <- occurrence_data %>%
  group_by(buffer_city) %>%
  summarise(
    total_records = n(),
    total_species = n_distinct(species),
    .groups = "drop")

species_counts <- occurrence_data %>%
  group_by(buffer_city, species) %>%
  summarise(
    species_records = n(),
    .groups = "drop")

combined_results <- city_summary %>%
  left_join(
    species_counts %>%
      group_by(buffer_city) %>%
      summarise(
        top_species = paste(species, collapse = ", "),
        most_common_species = species[which.max(species_records)],
        max_species_count = max(species_records),
        .groups = "drop"
      ),
    by = "buffer_city"
  )









# The continents for the background: 
library(ggplot2)
library(sf)
library(rnaturalearth)
library(rnaturalearthdata)
library(dplyr)

col <- c(
  "Europe" = "#1f78b4",
  "Asia" = "#33a02c",
  "Africa" = "#e31a1c",
  "South America" = "#ff7f00",
  "Oceania" = "#6a3d9a",
  "North America" = "#b15928")

world <- ne_countries(scale = "medium", returnclass = "sf")


world_robinson <- st_transform(world, crs = "+proj=robin")
ggplot(world_robinson) +
  geom_sf(aes(fill = continent), color = "gray30", size = 0.1) +
  scale_fill_manual(values = col, name = "Continent") +
  coord_sf(crs = "+proj=robin", datum = NA) +
  theme_minimal(base_size = 14) +
  theme(
    legend.position = "none",
    legend.title = element_text(face = "bold"),
    panel.background = element_rect(fill = "white"),
    panel.grid = element_blank(),
    axis.text = element_blank(),
    axis.ticks = element_blank()
  ) 


### Number of cities in countries vs global taxa  ----------------------------
cities <- read_xlsx("./NewDatabase/cities.new.xlsx")

cities1= cities %>% group_by(country,iso3) %>% summarise(
  n = n_distinct(Species))

elza <-readxl::read_xlsx("C:/Users/IsmaSA/Desktop/ELZA/GLOBAL NNS DATA FINAL.xlsx") 
elza1= elza %>% group_by(Location) %>% summarise(
  n = n_distinct(Taxon))

elza1$iso3 = countrycode(elza1$Location, origin = 'country.name', destination = 'iso3c')

setdiff(cities1$iso3, elza1$iso3)

cities2= cities1 %>% left_join(elza1, by ='iso3')
cities2$Perc = (cities2$n.x / cities2$n.y) *100

