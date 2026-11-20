#' model comparison lab

pacman::p_load(tidyverse,
               patchwork,
               palmerpenguins,
               janitor,
               MuMIn)

## clean names in penguins_raw
df_pen <- penguins_raw %>% 
  clean_names()

## convert column information, drop NA rows in certain columns
sp <- unique(df_pen$species)

df_pen <- df_pen %>% 
  mutate(
    ## Yes No to 1/0 info
    clutch_completion = ifelse(clutch_completion == "Yes",
                               1, 0),
    ## simplify species name
    species = case_when(species == sp[1] ~ "adelie",
                        species == sp[2] ~ "gentoo",
                        species == sp[3] ~ "chinstrap")
  ) %>% 
  drop_na(
    culmen_length_mm,
    culmen_depth_mm,
    flipper_length_mm,
    body_mass_g
  )

## full model for model selection with dredge()
m <- glm(clutch_completion ~ 
           species + 
           culmen_length_mm + 
           culmen_depth_mm + 
           flipper_length_mm + 
           body_mass_g,
         data = df_pen,
         family = "binomial")

## model selection
options(na.action = "na.fail")
m_set <- dredge(m, rank = "AIC")
m_sub <- subset(m_set, delta < 2)

list_m <- get.models(object = m_set, subset = delta < 2)
list_m[[1]] # access to the first list element