
#libraries
{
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
library(sysfonts)
library(showtext)
library(png)
library(jpeg)
library(grid)
}
# Cargar fuentes de letra

font_add_google("Fira Sans","fira")
showtext_auto()

#Cargar capas de parroquías de CCS 

capa <- st_read("CB04_PARROQUIA.shp", quiet = TRUE)

capa$NOMBRE <- gsub("PARROQUIA", "", capa$NOMBRE, fixed = TRUE)

ggplot(capa) +
  geom_sf()

puntos_terremoto <- data.frame(
  nombre = "Hora 17:21",
  lat = 10.674,
  long = -66.751)

puntos_sf <- st_as_sf(puntos_terremoto, coords = c("long", "lat"), crs = 4326)
# Ya no se necesita st_transform: ambas capas están en 4326

logo <- readJPEG("eu.jpg")

A + annotation_custom(
  rasterGrob(logo,
             x = unit(0.97, "npc"), y = unit(0.01, "npc"),
             width = unit(0.01, "npc"),
             hjust = 1, vjust = 0)
)


A <- ggplot() +
  geom_sf(data = capa, fill = "#5B6475", color = "white", linewidth = 0.01) +
 # geom_sf_label(data = capa, aes(label = MUNICIPI0),size = 3, fill = alpha("white", 0.7), label.size = 0, family="fira") +
  geom_sf(data = capa, aes(fill = KM2), color = "white", linewidth = 0.01) +
  scale_fill_gradient(low = "#E4E7EE", high = "#1B2233", trans = "log10", na.value = "grey85", name = "Habitantes") +
  scale_fill_gradient(low = "#E4E7EE", high = "#1B2233", trans = "log10", na.value = "grey85", name = "Habitantes", labels = scales::label_number(big.mark = ".", decimal.mark = ","), breaks = c(10, 100, 1000)) +
  guides(fill = guide_colorbar(title.position = "top", title.hjust = 0.5)) +
  # Ondas y epicentro
  geom_sf(data = puntos_sf, color = "red", size = 1, alpha = 1) +
  coord_sf(crs = 4326) +
  #geom_sf(data = puntos_sf, color = "red", size = 15, alpha = 0.30, fill= NA) +
  #geom_sf(data = puntos_sf, color = "red", size = 25, alpha= 0.10, fill= NA) +
  #coord_sf(crs = 4326,   xlim = c(-67.3, -65.9),   # ajusta según tu capa
  #         ylim = c(10, 10.80),   ) +
  # sube el límite norte para que quepa el halo
  labs(title = "Sismo en Venezuela 10-12-2026", x = NULL, y = NULL,
    subtitle = "\n4.6 Mw | 17:21 Hora local - 21:21:00 UTC | 10,70° N, 66,69° O",
    caption = "\nEL UNIVERSAL") +
  theme_void() +
  theme(
legend.key.width = unit(4, "cm"),
legend.key.height = unit(0.5, "cm"),
legend.title = element_text(face = "bold", size = 16, family = "fira"),
legend.text = element_text(size = 14, family = "fira"),
    legend.title = element_text(face = "bold", size = 20, family = "fira"),
    legend.text = element_text(size = 18, family = "fira"),
    plot.title = element_text(hjust = 0, face = "bold", size = 45, family = "fira"),
    plot.subtitle = element_text(hjust = 0, face = "bold", size = 20, family = "fira"),
    plot.caption = element_text(hjust = 1, face = "bold", size = 20, family = "fira"),
    plot.background = element_rect(fill = "#FFFFFF", color = NA),
    plot.margin = margin(10, 10, 10, 10)
  ) 
A







#libraries
{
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
library(sysfonts)
library(showtext)
library(png)
library(jpeg)
library(grid)
}
# Cargar fuentes de letra

font_add_google("Fira Sans","fira")
showtext_auto()

#Cargar capas de parroquías de CCS 

capa <- st_read("CB04_PARROQUIA.shp", quiet = TRUE)

capa$NOMBRE <- gsub("PARROQUIA", "", capa$NOMBRE, fixed = TRUE)

ggplot(capa) +
  geom_sf()

puntos_terremoto <- data.frame(
  nombre = "Hora 17:21",
  lat = 10.674,
  long = -66.751)

puntos_sf <- st_as_sf(puntos_terremoto, coords = c("long", "lat"), crs = 4326)
# Ya no se necesita st_transform: ambas capas están en 4326

logo <- readJPEG("eu.jpg")

A + annotation_custom(
  rasterGrob(logo,
             x = unit(0.97, "npc"), y = unit(0.01, "npc"),
             width = unit(0.01, "npc"),
             hjust = 1, vjust = 0)
)


A <- ggplot() +
  geom_sf(data = capa, fill = "#5B6475", color = "white", linewidth = 0.01) +
 # geom_sf_label(data = capa, aes(label = MUNICIPI0),size = 3, fill = alpha("white", 0.7), label.size = 0, family="fira") +
  geom_sf(data = capa, aes(fill = KM2), color = "white", linewidth = 0.01) +
  scale_fill_gradient(low = "#E4E7EE", high = "#1B2233", trans = "log10", na.value = "grey85", name = "Habitantes") +
  scale_fill_gradient(low = "#E4E7EE", high = "#1B2233", trans = "log10", na.value = "grey85", name = "Habitantes", labels = scales::label_number(big.mark = ".", decimal.mark = ","), breaks = c(10, 100, 1000)) +
  guides(fill = guide_colorbar(title.position = "top", title.hjust = 0.5)) +
  # Ondas y epicentro
  geom_sf(data = puntos_sf, color = "red", size = 1, alpha = 1) +
  coord_sf(crs = 4326) +
  #geom_sf(data = puntos_sf, color = "red", size = 15, alpha = 0.30, fill= NA) +
  #geom_sf(data = puntos_sf, color = "red", size = 25, alpha= 0.10, fill= NA) +
  #coord_sf(crs = 4326,   xlim = c(-67.3, -65.9),   # ajusta según tu capa
  #         ylim = c(10, 10.80),   ) +
  # sube el límite norte para que quepa el halo
  labs(title = "Sismo en Venezuela 10-12-2026", x = NULL, y = NULL,
    subtitle = "\n4.6 Mw | 17:21 Hora local - 21:21:00 UTC | 10,70° N, 66,69° O",
    caption = "\nEL UNIVERSAL") +
  theme_void() +
  theme(
legend.key.width = unit(4, "cm"),
legend.key.height = unit(0.5, "cm"),
legend.title = element_text(face = "bold", size = 16, family = "fira"),
legend.text = element_text(size = 14, family = "fira"),
    legend.title = element_text(face = "bold", size = 20, family = "fira"),
    legend.text = element_text(size = 18, family = "fira"),
    plot.title = element_text(hjust = 0, face = "bold", size = 45, family = "fira"),
    plot.subtitle = element_text(hjust = 0, face = "bold", size = 20, family = "fira"),
    plot.caption = element_text(hjust = 1, face = "bold", size = 20, family = "fira"),
    plot.background = element_rect(fill = "#FFFFFF", color = NA),
    plot.margin = margin(10, 10, 10, 10)
  ) 
A

###

A <- ggplot() +
  geom_sf(data = capa, aes(fill = POBLACION_), color = "white", linewidth = 0.01) +
  scale_fill_gradient(
    low = "#E4E7EE", high = "#1B2233", trans = "log10", na.value = "grey85",
    name = "Habitantes",
    labels = scales::label_number(big.mark = ".", decimal.mark = ","),
    breaks = c(1000, 10000, 100000)
  ) +
  guides(fill = guide_colorbar(title.position = "top", title.hjust = 0.5)) +
  geom_sf(data = puntos_sf, color = "red", size = 1, alpha = 1) +
  coord_sf(crs = 4326) +
  labs(title = "Sismo en Venezuela 10-12-2026", x = NULL, y = NULL,
       subtitle = "\n4.6 Mw | 17:21 Hora local - 21:21:00 UTC | 10,70° N, 66,69° O",
       caption = "\nEL UNIVERSAL") +
  theme_void() +
  theme(
    legend.position = "bottom",
    legend.key.width = unit(4, "cm"),
    legend.key.height = unit(0.4, "cm"),
    legend.title = element_text(face = "bold", size = 16, family = "fira"),
    legend.text = element_text(size = 14, family = "fira"),
    plot.title = element_text(hjust = 0, face = "bold", size = 45, family = "fira"),
    plot.subtitle = element_text(hjust = 0, face = "bold", size = 20, family = "fira"),
    plot.caption = element_text(hjust = 1, face = "bold", size = 20, family = "fira"),
    plot.background = element_rect(fill = "#FFFFFF", color = NA),
    plot.margin = margin(10, 10, 10, 10)
  )
A




# A <- ggplot() +
#  geom_sf(data = capa, fill = "#5B6475", color = "white", linewidth = 0.1) +
  
  # Ondas y epicentro
#  geom_sf(data = puntos_sf, color = "red", size = .1, alpha = 0.10) +
#  geom_sf(data = puntos_sf, color = "red", size = 15, alpha = 0.20) +
 # geom_sf(data = puntos_sf, color = "red", size = 2.5) +
  
 # geom_label_repel(
#    data = puntos_sf
 #   aes(label = nombre, geometry = geometry),
#    stat = "sf_coordinates",
#    nudge_y = 1.5,
#    min.segment.length = 0,
#    segment.color = "red",
#    size = 3,
#    fontface = "bold"
#  ) +
  
# coord_sf(crs = 4326) +
#  labs(title = "Sismo en Venezuela", x = NULL, y = NULL) +
#  theme_void() +
#  theme(
#    plot.title = element_text(hjust = 0.5, face = "bold", size = 15),
#    plot.background = element_rect(fill = "#FFFFFF", color = NA),
#    plot.margin = margin(10, 10, 10, 10)
#  )

#A

