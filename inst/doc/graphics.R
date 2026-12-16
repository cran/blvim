## ----include = FALSE----------------------------------------------------------
knitr::opts_chunk$set(
  collapse = TRUE,
  comment = "#>"
)

## ----setup--------------------------------------------------------------------
library(blvim)
## we use ggplot2 for graphical representations
library(ggplot2)
## the minimal theme of ggplot2 for all the figures
theme_set(theme_minimal())

## -----------------------------------------------------------------------------
distances <- french_cities_distances[1:15, 1:15] / 1000 ## convert to km
production <- rep(1, 15)
positions <- as.matrix(french_cities[1:15, c("th_longitude", "th_latitude")])
colnames(positions) <- c("longitude", "latitude")
locations <- list(names = french_cities$name[1:15], positions = positions)
set.seed(1)
model <- blvim(distances, production, 1.25, 1 / 125, blvim_initialise(n = 20),
  bipartite = FALSE, origin_data = locations, destination_data = locations,
  control = blvim_gradient_control(history = TRUE), keep_runs = TRUE
)

## ----full_matrix--------------------------------------------------------------
autoplot(model, with_names = TRUE)

## ----destination_bars---------------------------------------------------------
autoplot(model, "destination", with_names = TRUE)

## ----nodal_matrix-------------------------------------------------------------
autoplot(model, "nodal", with_names = TRUE)

## -----------------------------------------------------------------------------
has_borders <- requireNamespace("rnaturalearth", quietly = TRUE) &&
  requireNamespace("rnaturalearthdata", quietly = TRUE)
country_borders <- if (has_borders) {
  geom_sf(
    data = rnaturalearth::ne_countries(
      scale = "medium", continent = "Europe", returnclass = "sf"
    ),
    fill = "grey95", colour = "grey70", linewidth = 0.2,
    inherit.aes = FALSE
  )
}
## the limits of the maps (in degrees): mainland France, with the margins
## added by coord_sf(), leaving out Corsica, where the data have no city
france <- list(longitude = c(-5.2, 7.8), latitude = c(42.3, 51.1))

## ----full_map-----------------------------------------------------------------
autoplot(model, with_positions = TRUE, background = country_borders) +
  coord_sf(crs = "epsg:4326", xlim = france$longitude, ylim = france$latitude)

## ----full_map_disks-----------------------------------------------------------
autoplot(model,
  with_positions = TRUE, show_attractiveness = TRUE, with_names = TRUE,
  background = country_borders
) +
  coord_sf(crs = "epsg:4326", xlim = france$longitude, ylim = france$latitude)

## ----destination_map----------------------------------------------------------
autoplot(model, "destination",
  with_positions = TRUE, with_names = TRUE, background = country_borders
) +
  coord_sf(crs = "epsg:4326", xlim = france$longitude, ylim = france$latitude)

## ----nodal_map----------------------------------------------------------------
autoplot(model, "nodal",
  with_positions = TRUE, show_destination = TRUE, with_names = TRUE,
  background = country_borders
) +
  coord_sf(crs = "epsg:4326", xlim = france$longitude, ylim = france$latitude)

## ----nodal_map_all_names------------------------------------------------------
autoplot(model, "nodal",
  with_positions = TRUE, show_attractiveness = TRUE, with_names = TRUE,
  name_locations = "all",
  background = country_borders
) +
  coord_sf(crs = "epsg:4326", xlim = france$longitude, ylim = france$latitude)

## ----full_map_terminals-------------------------------------------------------
terminal <- is_terminal(model)
autoplot(model,
  with_positions = TRUE, show_production = TRUE, with_names = TRUE,
  disk_colour_by = terminal, disk_size = 4,
  background = country_borders
) +
  coord_sf(crs = "epsg:4326", xlim = france$longitude, ylim = france$latitude)

## ----main_map_default---------------------------------------------------------
autoplot(model, "main",
  with_positions = TRUE, show_destination = TRUE, with_names = TRUE,
  name_locations = "all",
  background = country_borders
) +
  coord_sf(crs = "epsg:4326", xlim = france$longitude, ylim = france$latitude)

## ----main_map-----------------------------------------------------------------
autoplot(model, "main",
  with_positions = TRUE, show_destination = TRUE, with_names = TRUE,
  name_locations = "all", main_tolerance = 0.7,
  background = country_borders
) +
  coord_sf(crs = "epsg:4326", xlim = france$longitude, ylim = france$latitude)

## ----full_map_sqrt------------------------------------------------------------
autoplot(model,
  with_positions = TRUE, show_attractiveness = TRUE,
  flow_transform = "sqrt", flow_linewidth = c(0, 2),
  background = country_borders
) +
  coord_sf(crs = "epsg:4326", xlim = france$longitude, ylim = france$latitude)

## ----full_matrix_sqrt---------------------------------------------------------
autoplot(model, with_names = TRUE, flow_transform = "sqrt")

## ----full_map_cut_off---------------------------------------------------------
autoplot(model,
  with_positions = TRUE, show_attractiveness = TRUE, cut_off = 0.05,
  background = country_borders
) +
  coord_sf(crs = "epsg:4326", xlim = france$longitude, ylim = france$latitude)

## ----destination_map_cut_off--------------------------------------------------
autoplot(model, "destination",
  with_positions = TRUE, with_names = TRUE, cut_off = 1.5
) +
  coord_sf(crs = "epsg:4326")

## ----destination_map_adjust_limits--------------------------------------------
autoplot(model, "destination",
  with_positions = TRUE, with_names = TRUE, cut_off = 1.5,
  adjust_limits = TRUE
) +
  coord_sf(crs = "epsg:4326")

## ----full_map_arrows----------------------------------------------------------
autoplot(model,
  with_positions = TRUE, show_attractiveness = TRUE, with_names = TRUE,
  cut_off = 0.02, arrow = arrow(length = unit(2, "mm"), angle = 20),
  separation = 1, exclusion_radius = 3, flow_colour = "darkblue",
  flow_alpha = 0.6,
  background = country_borders
) +
  coord_sf(crs = "epsg:4326", xlim = france$longitude, ylim = france$latitude)

## ----destination_map_labels---------------------------------------------------
autoplot(model, "attractiveness",
  with_positions = TRUE, with_names = TRUE, with_labels = TRUE,
  background = country_borders
) +
  coord_sf(crs = "epsg:4326", xlim = france$longitude, ylim = france$latitude)

## ----location_autoplot--------------------------------------------------------
balance <- destination_flow(model) - production(model)
location_autoplot(model, balance,
  with_positions = TRUE, with_names = TRUE, background = country_borders
) +
  coord_sf(crs = "epsg:4326", xlim = france$longitude, ylim = france$latitude)

## ----location_autoplot_categorical--------------------------------------------
main_destination <- destination_names(model)[apply(flows(model), 1, which.max)]
location_autoplot(model, main_destination, "origin",
  with_positions = TRUE, with_names = TRUE,
  background = country_borders
) +
  coord_sf(crs = "epsg:4326", xlim = france$longitude, ylim = france$latitude) +
  labs(fill = "main destination")

## ----logs_staircase-----------------------------------------------------------
logs <- sim_logs(model)
autoplot(logs)

## ----logs_scatter-------------------------------------------------------------
autoplot(logs, type = "scatter")

## ----history------------------------------------------------------------------
history <- sim_history(sim_runs(model))
autoplot(history, what = c("gap", "n_active"))

## ----stability_spectrum-------------------------------------------------------
stability <- sim_stability(model)
autoplot(stability)

## ----stability_eigenvector----------------------------------------------------
autoplot(stability, "eigenvector",
  with_positions = TRUE, with_names = TRUE, background = country_borders
) +
  coord_sf(crs = "epsg:4326", xlim = france$longitude, ylim = france$latitude)

## ----sensitivity--------------------------------------------------------------
sensitivity <- sim_sensitivity(model)
autoplot(sensitivity, with_names = TRUE)

## -----------------------------------------------------------------------------
models <- grid_blvim(distances, production,
  alphas = seq(1.05, 1.5, length.out = 10),
  betas = 1 / seq(25, 250, length.out = 10),
  bipartite = FALSE, origin_data = locations, destination_data = locations,
  search = "greedy"
)
models_df <- sim_df(models)

## ----sim_df-------------------------------------------------------------------
autoplot(models_df)

## ----sim_df_active------------------------------------------------------------
models_df$active <- rowSums(grid_sim_active(models_df$sim))
autoplot(models_df, active) +
  labs(fill = "active\ndestinations")

## ----sim_list_full------------------------------------------------------------
intermediate <- models[round(1 / models_df$beta) %in% c(75, 100)]
autoplot(intermediate, with_names = TRUE)

## ----sim_list_destination_bars------------------------------------------------
autoplot(intermediate, "destination", with_names = TRUE)

## ----sim_list_destination_map-------------------------------------------------
autoplot(intermediate, "destination",
  with_positions = TRUE, with_names = TRUE,
  background = country_borders
) +
  coord_sf(crs = "epsg:4326", xlim = france$longitude, ylim = france$latitude)

## ----sim_list_flow_map--------------------------------------------------------
autoplot(intermediate,
  with_positions = TRUE, with_names = TRUE, cut_off = 0.02,
  background = country_borders
) +
  coord_sf(crs = "epsg:4326", xlim = france$longitude, ylim = france$latitude)

## ----sim_list_activity_map----------------------------------------------------
autoplot(intermediate, "activity",
  with_positions = TRUE, with_names = TRUE, background = country_borders
) +
  coord_sf(crs = "epsg:4326", xlim = france$longitude, ylim = france$latitude)

## ----sim_list_coactivation----------------------------------------------------
autoplot(intermediate, "coactivation", with_names = TRUE)

## ----sim_list_conditional_activity--------------------------------------------
autoplot(intermediate, "coactivation",
  with_names = TRUE, coactivation_measure = "conditional"
)

## ----sim_list_nodal_map-------------------------------------------------------
autoplot(intermediate, "nodal",
  with_positions = TRUE, with_names = TRUE, name_locations = "all",
  background = country_borders
) +
  coord_sf(crs = "epsg:4326", xlim = france$longitude, ylim = france$latitude)

## ----sim_list_main_matrix-----------------------------------------------------
autoplot(intermediate, "main", with_names = TRUE)

## ----sim_list_presence_map----------------------------------------------------
autoplot(intermediate, "presence",
  with_positions = TRUE, with_names = TRUE, presence_threshold = 0.1,
  background = country_borders
) +
  coord_sf(crs = "epsg:4326", xlim = france$longitude, ylim = france$latitude)

## ----grid_autoplot------------------------------------------------------------
selected <- round(models_df$alpha, 2) == 1.25 &
  round(1 / models_df$beta) %in% c(50, 100, 150, 200)
some_models <- models_df[selected, ]
grid_autoplot(some_models, 1 / beta,
  with_positions = TRUE, show_attractiveness = TRUE,
  flow_transform = "sqrt", fw_params = list(labeller = "label_both"),
  background = country_borders
) +
  coord_sf(crs = "epsg:4326", xlim = france$longitude, ylim = france$latitude) +
  theme(axis.text = element_blank(), axis.ticks = element_blank())

## ----grid_var_autoplot--------------------------------------------------------
models_df$scale <- cut(1 / models_df$beta, c(0, 100, 175, 250),
  labels = c("short", "medium", "long")
)
grid_var_autoplot(models_df, scale,
  flows = "activity", with_positions = TRUE, disk_size = 4,
  background = country_borders
) +
  coord_sf(crs = "epsg:4326", xlim = france$longitude, ylim = france$latitude) +
  theme(axis.text = element_blank(), axis.ticks = element_blank())

## -----------------------------------------------------------------------------
head(fortify(model, flows = "destination", with_names = TRUE))

## -----------------------------------------------------------------------------
head(fortify(model, flows = "full", with_positions = TRUE, cut_off = 0.01))

## ----custom-------------------------------------------------------------------
autoplot(model, "attractiveness",
  with_positions = TRUE, with_names = TRUE, disk_size = 10,
  background = country_borders
) +
  coord_sf(crs = "epsg:4326", xlim = france$longitude, ylim = france$latitude) +
  labs(title = "Attractiveness") +
  theme_light()

## ----colours------------------------------------------------------------------
autoplot(model,
  with_positions = TRUE, show_attractiveness = TRUE, with_names = TRUE,
  flow_colour = "grey50", disk_colour = "darkred",
  background = country_borders
) +
  coord_sf(crs = "epsg:4326", xlim = france$longitude, ylim = france$latitude)

## ----colours_signs------------------------------------------------------------
autoplot(sim_stability(model), "eigenvector",
  with_positions = TRUE, with_names = TRUE,
  sign_colours = c("+" = "darkred", "-" = "steelblue"),
  background = country_borders
) +
  coord_sf(crs = "epsg:4326", xlim = france$longitude, ylim = france$latitude)

## -----------------------------------------------------------------------------
region_names <- c(
  "11" = "Île-de-France", "28" = "Normandie", "32" = "Hauts-de-France",
  "44" = "Grand Est", "52" = "Pays de la Loire", "53" = "Bretagne",
  "75" = "Nouvelle-Aquitaine", "76" = "Occitanie",
  "84" = "Auvergne-Rhône-Alpes", "93" = "Provence-Alpes-Côte d'Azur"
)
destination_variables(model) <- data.frame(
  region = factor(region_names[as.character(french_cities$region[1:15])]),
  population = french_cities$population[1:15]
)

## -----------------------------------------------------------------------------
names(fortify(model,
  with_positions = TRUE, with_names = TRUE, with_variables = TRUE
))

## ----colour_by_disks----------------------------------------------------------
autoplot(model, "nodal",
  with_positions = TRUE, show_destination = TRUE, with_names = TRUE,
  disk_colour_by = region,
  background = country_borders
) +
  coord_sf(crs = "epsg:4326", xlim = france$longitude, ylim = france$latitude)

## ----colour_by_arrows---------------------------------------------------------
autoplot(model, "nodal",
  with_positions = TRUE, show_destination = TRUE, with_names = TRUE,
  disk_colour_by = region, flow_colour_by = destination_region,
  background = country_borders
) +
  scale_colour_discrete(aesthetics = c("colour", "fill")) +
  coord_sf(crs = "epsg:4326", xlim = france$longitude, ylim = france$latitude) +
  labs(colour = "region", fill = "region")

## ----colour_by_expression-----------------------------------------------------
autoplot(model,
  with_positions = TRUE, cut_off = 0.02,
  flow_colour_by = origin_region == destination_region,
  background = country_borders
) +
  scale_colour_manual(
    values = c("TRUE" = "darkred", "FALSE" = "grey60"),
    labels = c("TRUE" = "within a region", "FALSE" = "between regions")
  ) +
  coord_sf(crs = "epsg:4326", xlim = france$longitude, ylim = france$latitude) +
  labs(colour = "flows")

