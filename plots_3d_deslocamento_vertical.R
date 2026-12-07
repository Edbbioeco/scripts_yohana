# Pacotes ----

library(googledrive)

library(readxl)

library(tidyverse)

library(parzer)

library(geosphere)

library(sf)

library(plotly)

# Dados ----

## Dados de movimentação ----

### Ativar Google Drive ----

googledrive::drive_auth("edson.nilton@ufpe.br")

### Importar ----

mov <- purrr::pmap_dfr(
  "Artigo pererecas" |>
    googledrive::drive_get() |>
    googledrive::drive_ls() |>
    dplyr::filter(name |> stringr::str_detect("Dados ")) |>
    dplyr::select(id, name) |>
    dplyr::rename("arquivo" = 1,
                  "nome" = 2),
  \(arquivo, nome){

    arquivo |>
      googledrive::drive_download(file = _,
                                  path = tempfile(fileext = ".xlsx")) |>
      dplyr::pull(local_path) |>
      readxl::read_xlsx() |>
      dplyr::mutate(Especie = nome |>
                      stringr::str_remove_all("Dados |.xlsx"))

  },
  .progress = TRUE)

### Visualizar ----

mov

mov |> dplyr::glimpse()

### Converter coordenadas ----

mov <- mov |>
  dplyr::mutate(Longitude = Longitude |> parzer::parse_lon(),
                Latitude = Latitude |> parzer::parse_lat())

mov

### Complear as coordenadas ----

mov <- purrr::reduce(
  .x = 1:nrow(mov),
  .init = mov,
  .f = \(dados, linha){

    if(is.na(dados$Longitude[linha]) || is.na(dados$Latitude[linha])){

      destino <- geosphere::destPoint(
        p = c(dados$Longitude[linha - 1], dados$Latitude[linha - 1]),
        b = dados$`Angulo de virada`[linha - 1],
        d = dados$`Distância (m)`[linha - 1]
      )

      dados$Longitude[linha] <- destino[1]

      dados$Latitude[linha] <- destino[2]

    }

    dados

  }
)

mov

### Transformar em shapefile ----

mov_sf <- mov |>
  sf::st_as_sf(coords = c(2:3, 6),
               dim = "XYZ",
               crs = 4674)

mov_sf

ggplot() +
  geom_sf(data = mov_sf, aes(color = Especie))

# Mapas 3D ----

## Transformar shapefile de pontos em shapefiles de linhas ----

mov_sf_linhas <- mov_sf |>
  dplyr::group_by(Especie, ID) |>
  dplyr::summarise(do_union = FALSE) |>
  sf::st_cast("LINESTRING")

mov_sf_linhas

ggplot() +
  geom_sf(data = mov_sf_linhas, aes(color = Especie))

## Mapa interativo por espécie ----

### Criar mapas ----

plot_3d_especies <- purrr::map(
  mov_sf_linhas$Especie |> unique(),
  \(especie){

    df <- mov_sf_linhas |>
      dplyr::filter(Especie == especie) |>
      sf::st_coordinates() |>
      tibble::as_tibble() |>
      dplyr::left_join(mov_sf_linhas |>
                         dplyr::filter(Especie == especie) |>
                         sf::st_drop_geometry() |>
                         tibble::rowid_to_column(var = "L1"),
                       by = "L1")

    ids <- df |>
      dplyr::pull(ID) |>
      unique() |>
      stringr::str_sort(numeric = TRUE)

    df |>
      dplyr::group_by(ID) |>
      dplyr::mutate(contagem = dplyr::row_number()) |>
      dplyr::ungroup() |>
      dplyr::mutate(ID = ID |>
                      forcats::fct_relevel(ids)) |>
      dplyr::arrange(ID) |>
      plotly::plot_ly(x = ~X, y = ~Y, z = ~Z,
                      type = "scatter3d",
                      mode = "lines+text",
                      color = ~ID,
                      text = ~contagem,
                      textposition = "top center",
                      textfont = list(size = 10),
                      hoverinfo = "text",
                      line = list(width = 4)) |>
      plotly::layout(scene = list(xaxis = list(title = "Longitude (°)"),
                                  yaxis = list(title = "Latitude (°)"),
                                  zaxis = list(title = "Height (m)")),
                     title = paste0("<i>", especie, "</i>"))

    },
  .progress = TRUE) |>
  purrr::set_names(mov_sf_linhas$Especie |> unique())

plot_3d_especies

### Exportar mapas ----

dir.create("./mapas_3d", recursive = TRUE)

purrr::imap(
  plot_3d_especies,
  \(mapa, especie){

    htmlwidgets::saveWidget(widget = mapa,
                            file = paste0("./mapas_3d/",
                                          especie,
                                          ".html"),
                            selfcontained = TRUE)

    },
  .progress = TRUE)

## Mapas interativos por indivíduo ----

### Criar mapas intrativos ----

plot_3d_inds <- purrr::map(
  mov_sf_linhas$ID |> unique(),
  \(id){

    especie <- mov_sf_linhas |>
      dplyr::filter(ID == id) |>
      dplyr::pull(Especie)

    mov_sf_linhas |>
      dplyr::filter(ID == id) |>
      sf::st_coordinates() |>
      tibble::as_tibble() |>
      dplyr::left_join(mov_sf_linhas |>
                         dplyr::filter(ID == id) |>
                         sf::st_drop_geometry() |>
                         tibble::rowid_to_column(var = "L1"),
                       by = "L1") |>
      dplyr::mutate(contagem = dplyr::row_number()) |>
      plotly::plot_ly(x = ~X, y = ~Y, z = ~Z,
                      type = "scatter3d",
                      mode = "lines+text",
                      color = ~ID,
                      text = ~contagem,
                      textposition = "top center",
                      textfont = list(size = 10),
                      hoverinfo = "text",
                      line = list(width = 4)) |>
      plotly::layout(scene = list(xaxis = list(title = "Longitude (°)"),
                                  yaxis = list(title = "Latitude (°)"),
                                  zaxis = list(title = "Height (m)")),
                     title = paste0("<i>", especie, "</i>: ", id))

    },
  .progress = TRUE) |>
  purrr::set_names(mov_sf_linhas$ID |> unique())

plot_3d_inds

### Exportar mapas ----

purrr::imap(
  plot_3d_inds,
  \(mapa, id){

    htmlwidgets::saveWidget(widget = mapa,
                            file = paste0("./mapas_3d/",
                                          id,
                                          ".html"),
                            selfcontained = TRUE)

    },
  .progress = TRUE)

## Subir mapas para o Google Drive ----

### Criar diretório ----

googledrive::drive_mkdir(name = "mapas_3d",
                         path = "Artigo pererecas",
                         overwrite = TRUE)

### Exportar os arquivos ----

purrr::map(
  list.files(path = "./mapas_3d/",
             pattern = ".html$",
             full.names = TRUE),
  \(arquivo){

    arquivo |>
      googledrive::drive_upload(path = "Artigo pererecas/mapas_3d",
                                name = arquivo |> basename(),
                                overwrite = TRUE)

    },
  .progress = TRUE)
