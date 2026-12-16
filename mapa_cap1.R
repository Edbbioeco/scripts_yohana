# Pacotes ----

library(geobr)

library(tidyverse)

library(sf)

library(maptiles)

library(terra)

library(tidyterra)

library(ggspatial)

library(patchwork)

library(googledrive)

# Dados -----

## Brasil ----

### Importando ----

br <- geobr::read_state(year = 2019)

### Visualizando ----

br

ggplot() +
  geom_sf(data = br, color = "black", fill = "white")

## Paraná ----

### Importando ----

parana <- br |>
  dplyr::filter(name_state == "Paraná")

### Visualizando ----

parana

ggplot() +
  geom_sf(data = br, color = "black", fill = "white") +
  geom_sf(data = parana, color = "black", fill = "gray")

## Campina do Simão ----

### Importando ----

camp_sim <- geobr::read_municipality(year = 2019) |>
  dplyr::filter(name_muni == "Campina do Simão")

### Visualizando ----

camp_sim

ggplot() +
  geom_sf(data = br, color = "black", fill = "white") +
  geom_sf(data = parana, color = "black", fill = "gray") +
  geom_sf(data = camp_sim, color = "darkgreen")

## ESEC ----

### Importando ----

uc_capivara <- sf::st_read("uc_municipal_ceuc_outros_construcao.shp") |>
  dplyr::filter(nome |> stringr::str_detect("Capivara"))

### Visualizando ----

uc_capivara

ggplot() +
  geom_sf(data = camp_sim, color = "darkgreen") +
  geom_sf(data = uc_capivara)

## Imagem de satélite ----

### Importando ----

maptiles::get_providers()

img_sat <- uc_capivara |>
  maptiles::get_tiles(provider = "Esri.WorldImagery",
                      zoom = 15)

### Visualizando ----

img_sat

ggplot() +
  tidyterra::geom_spatraster_rgb(data = img_sat) +
  geom_sf(data = uc_capivara, color = "red", fill = NA, linewidth = 1)

### Exportando ----

img_sat |> terra::writeRaster("imagem_satelite_esec.tif",
                              overwrite = TRUE)

# Mapa ----

## Mapa 1 ----

mapa1 <- ggplot() +
  geom_sf(data = br, fill = "white",
          color = "black", linewidth = 1) +
  geom_sf(data = parana, fill = "grey",
          color = "black", linewidth = 1) +
  geom_sf(data = camp_sim, fill = "forestgreen",
          color = "darkgreen", linewidth = 1) +
  scale_fill_manual(values = c("Brazil" = "white",
                               "Paraná" = "grey",
                               "Campina do Simão" = "forestgreen"),
                    breaks = c("Brazil", "Paraná", "Campina do Simão")) +
  coord_sf(label_graticule = "NW") +
  labs(fill = NULL) +
  theme_bw() +
  theme(axis.text = element_text(color = "black", size = 20),
        axis.title = element_text(color = "black", size = 20),
        legend.text = element_text(color = "black", size = 20),
        legend.position = "none")

mapa1

## Mapa 2 ----

mapa2 <- ggplot() +
  geom_sf(data = br, aes(fill = "Brazil"),
          color = "black", linewidth = 1) +
  geom_sf(data = parana, aes(fill = "Paraná"),
          color = "black", linewidth = 1) +
  geom_sf(data = camp_sim, aes(fill = "Campina do Simão"),
          color = "darkgreen", linewidth = 1) +
  geom_sf(data = uc_capivara, aes(fill = "ESEC Municipal Capivara"),
          color = "red", linewidth = 1) +
  scale_fill_manual(values = c("Brazil" = "white",
                               "Paraná" = "grey",
                               "Campina do Simão" = "forestgreen",
                               "ESEC Municipal Capivara" = NA),
                    breaks = c("Brazil", "Paraná", "Campina do Simão",
                               "ESEC Municipal Capivara")) +
  coord_sf(xlim = c(-51.8951, -51.6376),
           ylim = c(-25.23296, -24.9872)) +
  scale_x_continuous(breaks = seq(-51.8951, -51.6376, 0.1)) +
  labs(fill = NULL) +
  theme_bw() +
  theme(axis.text = element_text(color = "black", size = 20),
        axis.title = element_text(color = "black", size = 20),
        legend.text = element_text(color = "black", size = 20),
        legend.position = "bottom")

mapa2

## Mapa 3 ----

mapa3 <- ggplot() +
  tidyterra::geom_spatraster_rgb(data = img_sat) +
  geom_sf(data = uc_capivara, color = "red", fill = NA, linewidth = 1) +
  coord_sf(expand = FALSE, label_graticule = "NES") +
  scale_fill_manual(values = c("gold")) +
  labs(fill = NULL) +
  scale_x_continuous(breaks = seq(-51.85, -51.81458, 0.01)) +
  ggspatial::annotation_scale(text_cex = 1.5,
                              text_face = "bold",
                              text_col = "gold",
                              bar_cols = c("black", "gold"),
                              height = unit(0.5, "cm")) +
  theme_bw() +
  theme(axis.text = element_text(color = "black", size = 20),
        axis.title = element_text(color = "black", size = 20),
        plot.margin = grid::unit(c(0, 0, 0, 0), "cm"),
        legend.text = element_text(color = "black", size = 20),
        legend.position = "bottom")

mapa3

## Mapa final ----

((mapa1 / mapa2) | mapa3) +
  patchwork::plot_layout(guides = "collect") &
  theme(legend.position = "bottom")

ggsave(filename = "mapa_cap1.png",
       height = 14, width = 16)

## Exportar para o Google Drive ----

### Autenticar Google Drive ----

googledrive::drive_auth("edson.nilton@ufpe.br")

### Subir para o Google Drive ----

googledrive::drive_upload(media = "mapa_cap1.png",
                          path = Sys.getenv("pasta_artigo_rhinella"),
                          name = "mapa_cap1.png",
                          overwrite = TRUE)
