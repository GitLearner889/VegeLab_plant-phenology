source(here::here("programs/libraries.R"))

#### 1. Data importation ####
# Sites
data_sites = read.csv2(here("data/data_evolville/data_sites/ sites_temp_mngt_infos.csv"))
data_sites_position = read_excel(here("data/data_evolville/data_sites/site.xlsx")) |> 
  rename(site_lon = site_lon_flora,
         site_lat = site_lat_flora) |> 
  dplyr::select(site_id, site_lon, site_lat) |> 
  mutate(site_id = as.numeric(site_id),
         site_lon = as.numeric(site_lon),
         site_lat = as.numeric(site_lat))
data_sites = data_sites |> 
  left_join(data_sites_position, by = "site_id")
rm(data_sites_position)  
# Seed collected
data_seeds = read.csv2(here("data/data_field/field-seeds-collection.csv"))
data_seeds_long = data_seeds |> 
  filter(!is.na(date) & date != "") |> 
  dplyr::select(-Commentaires) |> 
  pivot_longer(cols = c("A..millefo","D..glom","L..corni","P..lance","T..praten","T..repens"), 
               names_to = "spe_name", 
               values_to = "nb_ind" ) |> 
  mutate(spe_name = factor(spe_name, 
                           levels = c("A..millefo","D..glom","L..corni","P..lance","T..praten","T..repens"), 
                           labels = c("Achillea millefolium","Dactylis glomerata","Lotus corniculatus","Plantago lanceolata","Trifolium pratense","Trifolium repens")),
         nb_ind = as.numeric(ifelse(nb_ind == ">10", 12, nb_ind)))

# Creation of palettes
pal_site_categories = c("Fr/NF" = "#2166AC","Fr/F"  = "#67A9CF",  "Ch/NF" = "#EF8A62",  "Ch/F"  = "#B2182B")
pal_target_species = c("Achillea millefolium" = "#90D3AA",
                       "Dactylis glomerata" = "#D88692",
                       "Lotus corniculatus"= "#E6C11C",
                       "Plantago lanceolata"= "#734B1A",
                       "Trifolium pratense"= "#B55291",
                       "Trifolium repens"= "#BAB8B8")

#### 2. Graphs ####

# For each species look which sites were sampled according to mean night temperature and management intensity
data_seeds_long |> 
  left_join(data_sites |> 
              dplyr::select(site_id, mean_mngt_class,mean_temperature_Night), 
            by = "site_id") |> 
  mutate(nb_ind = ifelse(nb_ind == 0, NA, nb_ind)) |> 
  ggplot(aes(x = mean_mngt_class, y = mean_temperature_Night, size = nb_ind)) +
  geom_point(alpha = 0.7) +
  facet_wrap(~spe_name) +
  geom_hline(yintercept = 12) +
  geom_vline(xintercept = 4) +
  theme_bw() +
  labs(x = "Intensité de gestion", y = "Temperature nocturne moyenne", size = "Individus\ndifférents") +
  theme(axis.title = element_text(size = 16),
        axis.text = element_text(size = 14),
        legend.text = element_text(size = 12),
        legend.title = element_text(size = 16))

# Distribution of site according to night temperature and management intensity
data_sites |> 
  filter(site_id %in% data_seeds_long$site_id) |> 
  ggplot(aes(x = mean_mngt_class, y = mean_temperature_Night, label = site_id)) +
  geom_point() +
  geom_text_repel(size = 5) +
  geom_hline(yintercept = 12) +
  geom_vline(xintercept = 4) +
  theme_bw() +
  labs(x = "Intensité de gestion", y = "Temperature nocturne moyenne") +
  theme(axis.title = element_text(size = 16),
        axis.text = element_text(size = 14))

# For each site, number of species collected 
data_seeds_long |>
  mutate(presence_abs = ifelse(nb_ind ==0, 0, 1) ) |> 
  group_by(site_id) |> 
  mutate(nb_spe = sum(presence_abs)) |> 
  ungroup() |> 
  filter(presence_abs == 1) |> 
  ggplot(aes(x = as.factor(site_id), y = nb_spe/nb_spe, fill = spe_name)) +
  geom_col() +
  scale_fill_manual(values = pal_target_species) +
  theme_minimal() +
  labs(x = "Sites", y = "Nombre d'espèces présentes et récoltées", fill = "Espèces") +
  theme(axis.title = element_text(size = 16),
        axis.text = element_text(size = 14),
        legend.text = element_text(size = 12),
        legend.title = element_text(size = 16))

# Map of sampled sites
df_sites_map <- data_sites |> 
  filter(site_id %in% data_seeds_long$site_id) |> 
  st_as_sf(coords = c("site_lon", "site_lat"), crs = 4326) |> 
  st_transform(3857)

basemap <- maptiles::get_tiles(st_buffer(df_sites_map, dist = 1000),
                     provider = "OpenStreetMap", 
                     zoom = 12, 
                     crop = TRUE)
df_sites_map |> ggplot() +
  layer_spatial(basemap) +
  geom_sf(size = 3, color = "black") +
  geom_text_repel(aes(geometry = geometry, label = site_id),
                  stat = "sf_coordinates",
                  size = 4,
                  box.padding = 0.4,
                  fontface = "bold",
                  seed = 1312) +
  coord_sf() +
  theme_void()




# Per species, number of sites of each category where seed were found (when over 3 individuals sampled)
table_presence = data_nb_spe_per_cate|> 
  pivot_wider(names_from = spe_name,
              values_from = n,
              values_fill = 0)
print(table_presence)
# Associated graph (side)
data_nb_spe_per_cate = data_seeds_long |> 
  filter(nb_ind >= 3) |> 
  distinct(site_id, gradient, spe_name) |> 
  count(gradient, spe_name) 
data_nb_spe_per_cate |> 
  ggplot(aes(x =spe_name, y =n, fill = gradient)) +
  geom_col(position = position_dodge(width = 0.65), width = 0.65) +
  scale_fill_manual(values = pal_site_categories) +
  theme_minimal() +
  labs(fill = "Catégories", x = "", y = "Nombre de sites") +
  theme(axis.title = element_text(size = 16),
        axis.text.y = element_text(size = 14),
        axis.text.x = element_text(size = 10),
        legend.text = element_text(size = 12),
        legend.title = element_text(size = 16))
# Associated graph (stack)
data_nb_spe_per_cate |> 
  ggplot(aes(x =spe_name, y =n, fill = gradient)) +
  geom_col(position = "stack") +
  scale_fill_manual(values = pal_site_categories) +
  theme_minimal() +
  labs(fill = "Catégories", x = "", y = "Nombre de sites")

