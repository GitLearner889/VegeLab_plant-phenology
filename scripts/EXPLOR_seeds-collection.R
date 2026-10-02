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




