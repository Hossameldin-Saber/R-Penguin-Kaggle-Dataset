#data cleaning
library(tidyverse)
library(dplyr)
library(readr)
library(tidyr)

#setting working directory and importing data
setwd("D:/DA/PROJECTS/kaggle-dive into dplyr")

#making sure to assign the right variable types
penguins <- read_csv("penguins_size.csv", col_types = cols(
  species = col_character(),
  island = col_character(),
  culmen_length_mm = col_double(),
  culmen_depth_mm = col_double(),
  flipper_length_mm = col_double(),
  body_mass_g = col_double(),
  sex = col_character() ))

# Data check out
glimpse(penguins)
head(penguins)
summary(penguins)
names(penguins)

penguins %>% 
  filter(island=="Torgersen") %>% 
  head()
penguins %>% 
  arrange(culmen_length_mm) %>% 
  head()
penguins %>% 
  arrange(desc(species))

# subsetting
set.seed(406)
penguins_subset <- penguins%>% sample_n(12)

penguins_subset %>%
  arrange(species)
penguins_subset %>%
  arrange(desc(culmen_length_mm))
penguins_subset %>%
  arrange(desc(species))
penguins_subset %>% 
  filter(culmen_length_mm>39)
penguins_subset %>% 
  filter(island=="Dream")
penguins_subset %>%
  filter(between(culmen_depth_mm, 16.2, 18.1 ))
penguins_subset %>%
  arrange(culmen_length_mm)
penguins_subset %>% 
  filter(between(culmen_depth_mm, 17, 18))
penguins_subset %>% 
  select(species,island,sex)
penguins_subset %>% 
  select(where(is.character))
penguins_subset %>% 
  select(where(is.numeric))
penguins_subset %>% 
  select(!where(is.numeric))
glimpse(penguins_subset)

#using mutate to create new variable
penguins_subset %>% 
  mutate(body_mass_kg = body_mass_g/1000)

#mutate and assign to keep the altered version of data
penguins_subset_alt <- penguins_subset %>% 
  mutate(body_mass_kg = body_mass_g/1000) %>% 
  select(species,body_mass_g,body_mass_kg,everything())

#summarize
mean(penguins_subset_alt$body_mass_kg)
penguins_subset_alt %>% 
  summarise(avg_body_mass = mean(body_mass_kg))

penguins %>% 
  mutate(body_mass_kg = body_mass_g/1000) %>% 
  drop_na(body_mass_kg) %>% 
  summarise(avg_body_mass = mean(body_mass_kg))

penguins %>% 
  mutate(body_mass_kg = body_mass_g/1000) %>% 
  summarise(avg_body_mass = mean(body_mass_kg, na.rm=TRUE))

#group by
penguins %>% 
  mutate(body_mass_kg = body_mass_g/1000) %>% 
  group_by(species) %>% 
  summarise(avg_body_mass = mean(body_mass_kg, na.rm = T))

penguins %>% 
  mutate(body_mass_kg = body_mass_g/1000) %>% 
  group_by(species,island) %>% 
  summarise(avg_body_mass = mean(body_mass_kg, na.rm = T))
