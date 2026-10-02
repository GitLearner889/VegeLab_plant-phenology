source(here::here("programs/libraries.R"))

data_sites = read.csv2(here("data/data_evolville/data_sites/ sites_temp_mngt_infos.csv"))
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
  labs(x = "Intensité de gestion", y = "Temperature nocturne moyenne", size = "Individus\ndifférents")

data_sites |> 
  filter(site_id %in% data_seeds_long$site_id) |> 
  ggplot(aes(x = mean_mngt_class, y = mean_temperature_Night, label = site_id)) +
  geom_point() +
  geom_text_repel(size = 5) +
  geom_hline(yintercept = 12) +
  geom_vline(xintercept = 4) +
  theme_bw() +
  labs(x = "Intensité de gestion", y = "Temperature nocturne moyenne")

data_seeds_long |>
  mutate(presence_abs = ifelse(nb_ind ==0, 0, 1) ) |> 
  group_by(site_id) |> 
  mutate(nb_spe = sum(presence_abs)) |> 
  ungroup() |> 
  filter(presence_abs == 1) |> 
  ggplot(aes(x = as.factor(site_id), y = nb_spe/nb_spe, fill = spe_name)) +
  geom_col() +
  theme_minimal() +
  labs(x = "Site", y = "Nombre d'espèces présentes et récoltées", fill = "Espèces")


