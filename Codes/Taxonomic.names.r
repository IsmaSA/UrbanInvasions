
## Taxonomic information 
rm(list = ls())

sp <- read_xlsx("./Newdatabase/cities.new.xlsx")
colnames(sp)[4] <- "Species"

species <- sp$Species %>%
str_split(",\\s*") %>%  unlist() %>%   str_trim() %>% unique() 
length(species) # 6132

res <- tibble()
s <- species[50]
for (s in species) {
  data <- tryCatch(rgbif::name_backbone(name = s), error = function(e) NULL)
  
  if (!is.null(data)) {
    row <- tibble(
      usageKey = data$usageKey %||% NA_integer_,
      status = data$status %||% NA_integer_,
      kingdom = data$kingdom %||% NA_character_,
      phylum = data$phylum %||% NA_character_,
      order = data$order %||% NA_character_,
      family = data$family %||% NA_character_,
      genus = data$genus %||% NA_character_,
      species = data$species %||% NA_character_,
      scientificName = data$scientificName %||% NA_character_
    )
    res <- rbind(res, row)
  }
}

elza <- readxl::read_xlsx("C:/Users/IsmaSA/Desktop/ELZA/GLOBAL NNS DATA FINAL.xlsx") 
names(elza)

res1 <- res %>% left_join(elza[,c("Taxon","Group...23")], by = c("species" = "Taxon")) 
head(res1)
res1 <- res1[!duplicated(res1$species),]
nrow(res1)

writexl::write_xlsx(res1, "./NewDatabase/species_taxonomy.xlsx")

taxa <- readxl::read_xlsx("./NewDatabase/species_taxonomy.xlsx")
taxa <- taxa[!is.na(taxa$usageKey), ]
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

table(taxa$Group_clean)

writexl::write_xlsx(taxa, "./NewDatabase/species_taxonomy.xlsx")





