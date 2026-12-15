# Pacotes ----

library(geobr)

library(tidyverse)

library(sf)

library(terra)

library(tidyterra)

library(ggspatial)

library(cowplot)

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

img_sat <- terra::rast("imagem_satelite_esec.tif")

### Visualizando ----

img_sat

ggplot() +
  tidyterra::geom_spatraster_rgb(data = img_sat) +
  geom_sf(data = uc_capivara, color = "red", fill = NA, linewidth = 1)

### Recortar ----

img_sat_crop <- img_sat |>
  terra::crop(uc_capivara |>
                dplyr::summarise(do.union = FALSE) |>
                sf::st_union() |>
                sf::st_as_sf()) |>
  terra::mask(uc_capivara |>
                dplyr::summarise(do.union = FALSE) |>
                sf::st_union() |>
                sf::st_as_sf())

img_sat_crop

ggplot() +
  tidyterra::geom_spatraster_rgb(data = img_sat_crop) +
  geom_sf(data = uc_capivara, color = "red", fill = NA, linewidth = 1)

# Mapa ----

## insetmap ----

insetmap <- ggplot(data = br) +
  geom_sf(fill = "white",
          color = "black", linewidth = 0.5) +
  geom_sf(data = parana, fill = "grey",
          color = "black", linewidth = 0.5) +
  geom_sf(data = camp_sim, fill = "forestgreen",
          color = "darkgreen", linewidth = 0.5) +
  scale_fill_manual(values = c("Brazil" = "white",
                               "Paraná" = "grey",
                               "Campina do Simão" = "forestgreen"),
                    breaks = c("Brazil", "Paraná", "Campina do Simão")) +
  geom_sf(data = uc_capivara, color = "red", fill = NA, linewidth = 1) +
  labs(fill = NULL) +
  theme_void() +
  ggmagnify::geom_magnify(from = camp_sim |>
                            sf::st_bbox() %>%
                            .[c("xmin", "xmax", "ymin", "ymax")],
                          to = c(-45, -45 + 0.2575 * 45,
                                 -30, -30 + 0.24572 * 45),
                          colour = "red",
                          linewidth = 1,
                          proj.fill = alpha(colour = "red",
                                            alpha = 0.5))

insetmap

## Mapa 3 ----

mapa_principal <- ggplot() +
  geom_sf(data = br, aes(fill = "Brazil"),
          color = "black", linewidth = 1, alpha = 0) +
  geom_sf(data = parana, aes(fill = "Paraná"),
          color = "black", linewidth = 1, alpha = 0) +
  geom_sf(data = camp_sim, aes(fill = "Campina do Simão"),
          color = "darkgreen", linewidth = 1, alpha = 0) +
  tidyterra::geom_spatraster_rgb(data = img_sat_crop) +
  geom_sf(data = uc_capivara, aes(fill = "ESEC Municipal Capivara"),
          color = "red", linewidth = 1) +
  scale_fill_manual(values = c("Brazil" = "white",
                               "Paraná" = "grey",
                               "Campina do Simão" = "forestgreen",
                               "ESEC Municipal Capivara" = NA,
                               "Sampling locality" = "gold"),
                    breaks = c("Brazil", "Paraná", "Campina do Simão",
                               "ESEC Municipal Capivara", "Sampling locality")) +
  coord_sf(expand = FALSE,
           xlim = c(-51.85547, -51.81153),
           ylim = c(-25.11551, -25.06),
           label_graticule = "NWSE") +
  scale_x_continuous(breaks = seq(-51.85, -51.81458, 0.01)) +
  guides(fill = guide_legend(override.aes = list(alpha = 1))) +
  ggspatial::annotation_scale(text_cex = 1.5,
                              text_face = "bold",
                              text_col = "black",
                              bar_cols = c("black", "gold"),
                              height = unit(0.5, "cm")) +
  labs(fill = NULL) +
  theme_bw() +
  theme(axis.text = element_text(color = "black", size = 20),
        axis.title = element_text(color = "black", size = 20),
        plot.margin = grid::unit(c(0, 0, 0, 0), "cm"),
        legend.text = element_text(color = "black", size = 20),
        legend.position = "bottom")

mapa_principal

## Mapa final ----

cowplot::ggdraw(mapa_principal) +
  cowplot::draw_plot(insetmap,
                     x = 0.225,
                     y = 0.09,
                     height = 0.35,
                     width = 0.35)

ggsave(filename = "mapa_cap2.png",
       height = 12, width = 16)

## Exportar para o Google Drive ----

### Ativar Google Drive ----

googledrive::drive_auth("edson.nilton@ufpe.br")

### Exportar mapa ----

googledrive::drive_upload(media = "mapa_cap2.png",
                          path = "Artigo pererecas",
                          name = "mapa_cap2.png",
                          overwrite = TRUE)
