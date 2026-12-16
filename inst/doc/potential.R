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
attractiveness <- rep(1, 15)

## -----------------------------------------------------------------------------
algorithms <- c("automatic", "gradient_z", "linear", "quadratic")
compare_algorithms <- function(kappa = 1) {
  models <- lapply(algorithms, function(algorithm) {
    blvim(distances, production, 1.5, 1 / 50, attractiveness,
      kappa = kappa, bipartite = FALSE, algorithm = algorithm
    )
  })
  data.frame(
    algorithm = algorithms,
    potential = sapply(models, sim_potential),
    iterations = sapply(models, sim_iterations),
    status = sapply(models, function(model) sim_diagnostic(model)$cd$status),
    active = sapply(models, function(model) sum(sim_active(model))),
    diversity = sapply(models, diversity)
  )
}
compare_algorithms()

## -----------------------------------------------------------------------------
compare_algorithms(kappa = seq(0.5, 2, length.out = 15))

## -----------------------------------------------------------------------------
model <- blvim(distances, production, 1.5, 1 / 50, attractiveness,
  bipartite = FALSE,
  control = blvim_gradient_control(history = TRUE)
)
summary(sim_history(model))

## ----fig.width = 7, fig.height = 5--------------------------------------------
autoplot(sim_history(model))

## -----------------------------------------------------------------------------
linear_model <- blvim(distances, production, 1.5, 1 / 50, attractiveness,
  bipartite = FALSE, algorithm = "linear",
  control = blvim_gradient_control(history = TRUE)
)
sim_diagnostic(linear_model)

## ----fig.width = 7, fig.height = 3--------------------------------------------
autoplot(sim_history(linear_model), c("gap", "n_active"))

## -----------------------------------------------------------------------------
set.seed(1)
model <- blvim(distances, production, 1.5, 1 / 50, blvim_initialise(n = 20),
  bipartite = FALSE, keep_runs = TRUE
)
summary(sim_logs(model))

## -----------------------------------------------------------------------------
destination_names(model) <- french_cities$name[1:15]
head(sim_configurations(model))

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

## ----fig.width = 7, fig.height = 8--------------------------------------------
positions <- as.matrix(french_cities[1:15, c("th_longitude", "th_latitude")])
colnames(positions) <- c("longitude", "latitude")
destination_positions(model) <- positions
grid_autoplot(sim_df_runs(model, unique = TRUE), round(potential, 4),
  with_positions = TRUE, flow_transform = "sqrt", background = country_borders
) +
  coord_sf(crs = "epsg:4326", xlim = france$longitude, ylim = france$latitude) +
  theme(axis.text = element_blank(), axis.ticks = element_blank())

## -----------------------------------------------------------------------------
near_optimal <- sim_df_runs(model, unique = TRUE, max_loss = 1e-3)
near_optimal[c("potential", "configuration", "n_runs", "n_active")]
active <- grid_sim_active(sim_column(near_optimal))
colnames(active) <- french_cities$name[1:15]
## Marseille, Toulon, Lyon and Saint-Étienne
active[, c(2, 12, 3, 14)]

## -----------------------------------------------------------------------------
worst <- which.min(sim_logs(model)$potential)
set.seed(2)
local_model <- blvim(distances, production, 1.5, 1 / 50,
  attractiveness(sim_runs(model)[[worst]]),
  bipartite = FALSE, search = "local"
)
local_logs <- sim_logs(local_model)
local_logs[
  local_logs$move == "start" | local_logs$accepted,
  c("potential", "move", "destinations", "n_active")
]

## -----------------------------------------------------------------------------
set.seed(2)
restarted_model <- blvim(distances, production, 1.5, 1 / 50,
  attractiveness(sim_runs(model)[[worst]]),
  bipartite = FALSE, search = "local",
  greedy_control = blvim_greedy_control(
    improvement = "best", random_restarts = 10, perturbation_restarts = 10
  )
)
restarted_logs <- sim_logs(restarted_model)
table(restarted_logs$move, restarted_logs$accepted)

## -----------------------------------------------------------------------------
newton_model <- blvim(distances, production, 0.99, 1 / 500, attractiveness,
  bipartite = FALSE
)
sim_diagnostic(newton_model)

## -----------------------------------------------------------------------------
vertex_model <- blvim(distances, production, 0.99, 1 / 500,
  c(15, rep(0, 14)),
  bipartite = FALSE
)
max(abs(attractiveness(vertex_model) / attractiveness(newton_model) - 1))

## -----------------------------------------------------------------------------
set.seed(2)
newton_runs <- blvim(distances, production, 0.99, 1 / 500,
  blvim_initialise(n = 20),
  bipartite = FALSE
)
nrow(sim_logs(newton_runs))

## -----------------------------------------------------------------------------
signif(sort(attractiveness(newton_model)), 3)
sum(sim_active(newton_model))

## -----------------------------------------------------------------------------
sqp_model <- blvim(distances, production, 1, 1 / 150, attractiveness,
  bipartite = FALSE
)
gradient_model <- blvim(distances, production, 1, 1 / 150, attractiveness,
  bipartite = FALSE, algorithm = "gradient_z"
)
data.frame(
  algorithm = c("automatic", "gradient_z"),
  potential = c(sim_potential(sqp_model), sim_potential(gradient_model)),
  iterations = c(sim_iterations(sqp_model), sim_iterations(gradient_model)),
  active = c(sum(sim_active(sqp_model)), sum(sim_active(gradient_model)))
)

