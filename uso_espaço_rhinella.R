# Pacotes ----

library(googledrive)

library(readxl)

library(tidyverse)

library(tidytext)

library(ggimage)

library(patchwork)

# Dados ----

## Importar ----

googledrive::drive_auth("edson.nilton@ufpe.br")

caminho <- Sys.getenv("pasta_artigo_rhinella") |>
  googledrive::drive_get() |>
  googledrive::drive_ls() |>
  dplyr::filter(name |> stringr::str_detect("Uso do")) |>
  dplyr::slice(1) |>
  (\(x) googledrive::drive_download(file = x,
                                    path = paste0("./", x$name),
                                    overwrite = TRUE))() |>
  dplyr::pull(local_path)

uso <- readxl::read_xlsx(caminho)

## Visualizar ----

uso

uso |> dplyr::glimpse()

# Gráfico ----

## Tratar ----

uso_trat <- uso |>
  dplyr::filter(Espécie |> stringr::str_detect("Rhinella")) |>
  tidyr::pivot_longer(cols = dplyr::where(is.numeric),
                      names_to = "Habitat",
                      values_to = "Presença") |>
  dplyr::summarise(`Número de indivíduos` = Presença |> sum(),
                   .by = c(Espécie, Habitat)) |>
  dplyr::filter(`Número de indivíduos` > 0) |>
  dplyr::mutate(Espécie = dplyr::if_else(
    Espécie |> stringr::str_detect("americanus"),
    "Odontophrynus asper",
    Espécie) |>
      forcats::fct_relevel(c("Rhinella crucifer",
                             "Rhinella icterica")),
    Habitat = dplyr::case_match(
      Habitat,
      "Árvore" ~ "Tree",
      "Bambu" ~ "Bambu",
      "Borda de brejo" ~ "Marsh edge",
      "Chão" ~ "Clear Ground",
      "Embaixo da serrapilheira" ~ "Under leaf-litter",
      "Embaixo de tronco" ~ "Under fallen tree",
      "Enterrado" ~ "Burried",
      "Toca no solo" ~ "Burriend in he ground"
    ) |>
      tidytext::reorder_within(by = `Número de indivíduos`,
                               within = Espécie,
                               fun = sum)) |>
  as.data.frame()

uso_trat

## Imagens transparentes ----

imagens_sps <- tibble::tibble(x = 6,
                              y = 1.15,
                              sps = paste0(c("Rhinella icterica",
                                             "Rhinella crucifer"),
                                           ".png"),
                              Espécie = c("Rhinella icterica",
                                          "Rhinella crucifer"))

imagens_sps

## Gráfico ----

purrr::map(
  uso_trat$Espécie |> unique(),
  \(especie){

    ggplot(data = uso_trat |>
             dplyr::filter(Espécie == especie),
           aes(`Número de indivíduos`, Habitat)) +
      geom_col(width = 0.5) +
      ggimage::geom_image(data = imagens_sps |>
                            dplyr::filter(Espécie == especie),
                          aes(x, y, image = sps),
                          size = 0.225) +
      tidytext::scale_y_reordered() +
      facet_wrap(~Espécie, scales = "free_y") +
      labs(y = "Resting habitat",
           x = "Count of individuals") +
      scale_x_continuous(breaks = seq(0, 9, 1),
                         limits = c(0, 9)) +
      theme_bw() +
      theme(axis.text = element_text(color = "black", size = 20),
            axis.title = element_text(color = "black", size = 20),
            strip.text = element_text(color = "black", size = 20,
                                      face = "italic"),
            strip.background = element_rect(color = "black", linewidth = 1),
            panel.background = element_rect(color = "black", linewidth = 1))

    },
  .progress = TRUE) |>
  purrr::set_names(uso_trat$Espécie |> unique()) |>
  patchwork::wrap_plots() +
  patchwork::plot_annotation(tag_levels = "A") &
  theme(plot.tag = element_text(size = 35, face = "bold"))

ggsave(filename = "uso_habitat_especies.png",
       height = 12, width = 20)

"uso_habitat_especies.png" |>
  googledrive::drive_upload(path = Sys.getenv("pasta_artigo_rhinella"),
                            name = "uso_habitat_especies.png",
                            overwrite = TRUE)
