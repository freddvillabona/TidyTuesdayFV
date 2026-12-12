#libraries

library(tidyverse) 
library(sf)
library(readxl)
library(janitor)
library(stringr)
library(here)
library(tmap)
library(tmaptools)
library(tidycensus)
library(tigris)
library(sf)
library(tidycensus) 

# Cargar fuentes de letra

font_add_google("Fira Sans","fira")
showtext_auto()

#Cargar capas de parroquías de CCS 

capa <- st_read("CB04_PARROQUIA.shp", quiet = TRUE)

ggplot(capa) +
  geom_sf()


