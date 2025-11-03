############################################################
# DATA CLEANING AND FEATURE ENGINEERING: DEMOGRAPHIC, HEALTH,
# AND ANIMAL INTERACTION DATA
############################################################

library(tidyverse)

# --- 1. Load Raw Data ---
demographic_health_data <- read.csv(
  "/Users/levkolinski/Library/CloudStorage/Box-Box/EEID_Data_public/clean_data_tables/NIH Human Surveys/Survey_Demographic_Health.csv"
)
animal_interaction_data <- read.csv(
  "/Users/levkolinski/Library/CloudStorage/Box-Box/EEID_Data_public/clean_data_tables/NIH Human Surveys/Survey_Animal_Interaction.csv"
)

# --- 2. Clean Demographic & Health Data ---
# Convert selected Yes/No columns to binary 1/0
demographic_health_data_cleaned <- demographic_health_data |> 
  mutate(across(
    starts_with(c(
      "attend_school", "own_", "banking", "grew_crops", "smoke", "fever", "diarrhea",
      "coughed_blood", "surgery", "difficulty_breathing", "treat", "crops", "cert_member"
    )),
    ~ ifelse(. == "Yes", 1L, 0L)
  ))

# --- 3. Clean Animal Interaction Data ---
# Convert all non-ID columns to binary 1/0
animal_interaction_data_cleaned <- animal_interaction_data |>  
  mutate(across(-starts_with("social_netid"), ~ ifelse(. == "Yes", 1L, 0L)))

# Check the dimensions of the animal data
dim(animal_interaction_data_cleaned)

# --- 4. Merge Demographic/Health and Animal Interaction Data ---
merged_df <- inner_join(
  demographic_health_data_cleaned,
  animal_interaction_data_cleaned,
  by = "social_netid"
)

# --- 5. Feature Engineering ---
merged_df <- suppressWarnings(
  merged_df |> 
    # --- Wall Material Index ---
    mutate(material_wall_index = 0) |> 
    mutate(material_wall_index = if_else(material_wall %in% c("bamboo","rafia","ravenala","mud","compacted_earth"), 0, material_wall_index)) |> 
    mutate(material_wall_index = if_else(material_wall == "wood_planks", 1, material_wall_index)) |> 
    mutate(material_wall_index = if_else(material_wall %in% c("brick_unfired","brick_fired"), 2, material_wall_index)) |> 
    mutate(material_wall_index = if_else(material_wall == "metal_sheets", 3, material_wall_index)) |> 
    mutate(material_wall_index = if_else(material_wall == "cement", 4, material_wall_index)) |> 
    mutate(material_wall_index = scale(material_wall_index)) |>  # Standardize
    
    # --- Roof Material Index ---
    mutate(material_roof_index = 0) |> 
    mutate(material_roof_index = if_else(material_roof %in% c("bamboo","thatch"), 0, material_roof_index)) |> 
    mutate(material_roof_index = if_else(material_roof == "metal_sheets", 1, material_roof_index)) |> 
    mutate(material_roof_index = if_else(material_roof == "cement", 2, material_roof_index)) |> 
    mutate(material_roof_index = scale(material_roof_index)) |> 
    
    # --- Floor Material Index ---
    mutate(material_floor_index = 0) |> 
    mutate(material_floor_index = if_else(material_floor %in% c("dirt","bamboo","rafia","ravinala"), 0, material_floor_index)) |> 
    mutate(material_floor_index = if_else(material_floor == "wood_planks", 1, material_floor_index)) |> 
    mutate(material_floor_index = if_else(material_floor == "cement", 2, material_floor_index)) |> 
    mutate(material_floor_index = scale(material_floor_index)) |> 
    
    # --- House Quality Index ---
    mutate(house_sol = material_wall_index + material_roof_index + material_floor_index) |> 
    
    # --- Commercial Goods Index ---
    mutate(commercial_goods = own_cellphone + own_tv + own_bicycle + own_refrigerator +
             own_motorcycle + own_computer + own_generator) |> 
    
    # --- Other Features ---
    # Total animal interactions
    mutate(total_animal_interactions = sum(c_across(pet_dogs:dead_goats_sheep)), na.rm = TRUE) |> 
    
    # Employment category
    mutate(employment_category = if_else(
      grepl("farm_crops|farm_mixed", main_activity), "Farmer",
      if_else(
        grepl("student|teacher", main_activity), "Education",
        if_else(
          grepl("unemployed|retired_teacher", main_activity), "Unemployed",
          "Other"
        )
      )
    )) |> 
    
    # High-risk exposures count
    mutate(num_high_risk_exposures = sum(across(contains(c("shared_water","scratched_bitten","feces", "dead",
                                                           "raw_undercooked", "eaten_sick"))), na.rm = TRUE)) |> 
    mutate(high_risk_exposures_binary = ifelse(num_high_risk_exposures == 0L, 0L, 1L)) |> 
    
    # Village coding
    mutate(village_number = ifelse(village == "Mandena", "Village 1",
                                   ifelse(village == "Sarahandrano", "Village 2",
                                          ifelse(grepl("Andatsakala|Ampandrana", village), "Village 3", NA)))) |> 
    
    # Farmer binary
    mutate(farmer_binary = ifelse(employment_category == "Farmer", 1L, 0L)) |> 
    
    # School level numeric
    mutate(school_level_numbered = case_when(
      school_level == "None" ~ 0L,
      school_level == "Primary" ~ 1L,
      school_level == "Secondary" ~ 2L,
      school_level == "Higher" ~ 3L,
      TRUE ~ NA_real_
    )) |> 
    
    # --- Disease Outcomes ---
    # SARI = fever + cough + shortness of breath
    mutate(SARI = ifelse(symptoms_fever == 1 & symptoms_cough == 1 & symptoms_short_of_breath == 1, 1L, 0L)) |> 
    
    # ILI = fever + cough OR muscle aches OR sore throat
    mutate(ILI = ifelse(symptoms_fever == 1 & symptoms_cough == 1 | symptoms_muscle_aches == 1 | symptoms_sore_throat == 1, 1L, 0L))
)
