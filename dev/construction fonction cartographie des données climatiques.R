
library(meteo4Vilaine)

config <- read_db_config(
  "C:/workspace/gwilenalim/yaml/config.yml"
)

con <- connect_postgis(config)


sim2_grid <- sf::st_read(
  con,
  query = "
    SELECT DISTINCT ON (lambx, lamby)
      *
    FROM meteo.sim2_grille
    WHERE lambx IS NOT NULL
      AND lamby IS NOT NULL
  ",
  quiet = TRUE
)

statistiques <- get_sim2_hydrological_statistics(
  con = con,
  sim2_grid = sim2_grid,
  date_debut_hydro_year = as.Date("2025-09-01"),
  variable = "precip",
  mode_affichage = "valeur"
)

donnees_carto <- .sim2_prepare_map_data(
  sim2_grid = sim2_grid,
  statistiques = statistiques,
  variable = "precip",
  mode_affichage = "valeur"
)
