library(tidyverse)
library(sf)
library(writexl)

model_a_district <- district_wards |> 
  as_tibble() |> 
  select(wd25nm, pcon22nm, pct) |> 
  arrange(pcon22nm) |> 
  mutate(pct = round(pct, 0)) |> 
  rename(`Ward name` = wd25nm,
         `District name` = pcon22nm,
         `% of ward in district` = pct)

model_b_district <- pcon_wards |> 
  as_tibble() |> 
  select(wd25nm, pcon_name, pct) |> 
  arrange(pcon_name) |> 
  mutate(pct = round(pct, 0)) |> 
  rename(`Ward name` = wd25nm,
         `District name` = pcon_name,
         `% of ward in district` = pct)

model_c_district <- ward_district_locality_lookup |> 
  select(ward, district) |> 
  arrange(district) |> 
  mutate(pct = 100) |> 
  rename(`Ward name` = ward,
         `District name` = district,
         `% of ward in district` = pct)

model_d_district <- district_wards_best_fit |> 
  select(wd25nm, district_name) |> 
  arrange(district_name) |> 
  mutate(pct = 100) |> 
  rename(`Ward name` = wd25nm,
         `District name` = district_name,
         `% of ward in district` = pct)

model_a_locality <- locality_wards |> 
  as_tibble() |> 
  select(wd25nm, locality, pct) |> 
  arrange(locality) |> 
  mutate(pct = round(pct, 0)) |> 
  rename(`Ward name` = wd25nm,
         `Locality name` = locality,
         `% of ward in locality` = pct)

model_b_locality <- locality_pcon24_wards |> 
  as_tibble() |> 
  select(wd25nm, locality, pct) |> 
  arrange(locality) |> 
  mutate(pct = round(pct, 0)) |> 
  rename(`Ward name` = wd25nm,
         `Locality name` = locality,
         `% of ward in locality` = pct)

model_c_locality <- ward_district_locality_lookup |> 
  select(ward, locality) |> 
  arrange(locality) |> 
  mutate(pct = 100) |> 
  rename(`Ward name` = ward,
         `Locality name` = locality,
         `% of ward in locality` = pct)

model_d_locality <- district_wards_best_fit |> 
  left_join(ward_district_locality_lookup |> select(district, locality) |> distinct(district, .keep_all = T),
            by = join_by("district_name" == "district")) |> 
  select(wd25nm, locality) |> 
  arrange(locality) |> 
  mutate(pct = 100) |> 
  rename(`Ward name` = wd25nm,
         `Locality name` = locality,
         `% of ward in district` = pct)

model_table_list <- list(`Model A - Districts` = model_a_district,
                         `Model A - Localities` = model_a_locality,
                         `Model B - Districts` = model_b_district,
                         `Model B - Localities` = model_b_locality,
                         `Model C - Districts` = model_c_district,
                         `Model C - Localities` = model_c_locality,
                         `Model D - Districts` = model_d_district,
                         `Model D - Localities` = model_d_locality)

write_xlsx(model_table_list,
           path = "output/model lookup tables.xlsx")

# write new ward-up district models to geojson files
library(sf)
st_write(proposed_bham_districts, "model_c.geojson")
st_write(proposed_bham_districts_best_fit, "model_d.geojson")

# write new ward-up locality models to geojson
locality_wards_best_fit_sf |> 
  group_by(locality) |> 
  summarise(do_union = T) |> 
  st_write("model_d_localities.geojson")


# Create postcode to district lookups -------------------------------------

postcode_centroids <- read_sf(paste0(shape_file_path, "onspd_postcode_centroids_oct26.geojson")) |> 
  janitor::clean_names() |> 
  filter(lad26cd == "E08000025")

# assign postcodes to model a (current) districts
model_a_postcode_lookup <- data.frame()

for (district in districts){
  temp_postcode_matrix <- bham_district22_boundaries |> 
    filter(pcon22nm == district) |> 
    st_contains(postcode_centroids,
                sparse = F)
  
  row.names(temp_postcode_matrix) <- district
  
  colnames(temp_postcode_matrix) <- postcode_centroids$pcds
  
  temp_postcode_matrix <- temp_postcode_matrix |> 
    as_tibble(rownames = "district_model_a") |> 
    pivot_longer(cols = !district_model_a,
                 names_to = "postcode",
                 values_to = "in_district") |> 
    filter(in_district == T)
  
  model_a_postcode_lookup <- rbind(model_a_postcode_lookup,
                                   temp_postcode_matrix)
}

# add locality using case_when
model_a_postcode_lookup <- model_a_postcode_lookup |> 
  mutate(locality_model_a = case_when(district_model_a == "Sutton Coldfield" ~ "North",
                              district_model_a == "Erdington" ~ "North",
                              district_model_a == "Perry Barr" ~ "West",
                              district_model_a == "Ladywood" ~ "West",
                              district_model_a == "Hodge Hill" ~ "East",
                              district_model_a == "Yardley" ~ "East",
                              district_model_a == "Edgbaston" ~ "South",
                              district_model_a == "Northfield" ~ "South",
                              district_model_a == "Hall Green" ~ "Central",
                              district_model_a == "Selly Oak" ~ "Central")) |> 
  select(-in_district)

# assign postcodes to model d districts
model_d_postcode_lookup <- data.frame()

for (district in districts){
  temp_postcode_matrix <- proposed_bham_districts_best_fit |> 
    filter(district_name == district) |> 
    st_contains(postcode_centroids,
                sparse = F)
  
  row.names(temp_postcode_matrix) <- district
  
  colnames(temp_postcode_matrix) <- postcode_centroids$pcds
  
  temp_postcode_matrix <- temp_postcode_matrix |> 
    as_tibble(rownames = "district_model_d") |> 
    pivot_longer(cols = !district_model_d,
                 names_to = "postcode",
                 values_to = "in_district") |> 
    filter(in_district == T)
  
  model_d_postcode_lookup <- rbind(model_d_postcode_lookup,
                                   temp_postcode_matrix)
}

# add locality using case_when
model_d_postcode_lookup <- model_d_postcode_lookup |> 
  mutate(locality_model_d = case_when(district_model_d == "Sutton Coldfield" ~ "North",
                                      district_model_d == "Erdington" ~ "North",
                                      district_model_d == "Perry Barr" ~ "West",
                                      district_model_d == "Ladywood" ~ "West",
                                      district_model_d == "Hodge Hill" ~ "East",
                                      district_model_d == "Yardley" ~ "East",
                                      district_model_d == "Edgbaston" ~ "South",
                                      district_model_d == "Northfield" ~ "South",
                                      district_model_d == "Hall Green" ~ "Central",
                                      district_model_d == "Selly Oak" ~ "Central")) |> 
  select(-in_district)

# combine dfs
postcode_district_lookup <- model_a_postcode_lookup |> 
  left_join(model_d_postcode_lookup,
            by = "postcode") |> 
  relocate(postcode,
           .before = district_model_a) |> 
  mutate(districts_match = case_when(district_model_a == district_model_d ~ TRUE,
                                       .default = F))


write_xlsx(postcode_district_lookup,
           path = "output/postcode to district lookup.xlsx")
