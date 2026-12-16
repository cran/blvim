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
set.seed(1)
model <- blvim(distances, production, 1.5, 1 / 50, blvim_initialise(n = 20),
  bipartite = FALSE
)
destination_names(model) <- french_cities$name[1:15]
positions <- as.matrix(french_cities[1:15, c("th_longitude", "th_latitude")])
colnames(positions) <- c("longitude", "latitude")
destination_positions(model) <- positions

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

## -----------------------------------------------------------------------------
autoplot(model,
  flows = "full", with_positions = TRUE,
  show_attractiveness = TRUE, with_names = TRUE,
  background = country_borders
) +
  coord_sf(crs = "epsg:4326", xlim = france$longitude, ylim = france$latitude)

## -----------------------------------------------------------------------------
shares <- flows(model)
diag(shares) <- 0
links <- which(shares > 0.02, arr.ind = TRUE)
links <- data.frame(
  from = rownames(shares)[links[, 1]],
  to = colnames(shares)[links[, 2]],
  share = round(shares[links], 3)
)
links <- links[order(links$share, decreasing = TRUE), ]
rownames(links) <- NULL
links

## -----------------------------------------------------------------------------
stability <- sim_stability(model)
stability

## -----------------------------------------------------------------------------
autoplot(stability)

## -----------------------------------------------------------------------------
active <- stability$active
jacobian <- sim_residual_jacobian(model, active_only = TRUE) /
  sim_conversion(model)[active]
eigen(jacobian, only.values = TRUE)$values

## -----------------------------------------------------------------------------
round(stability$slowest_direction, 3)

## -----------------------------------------------------------------------------
autoplot(stability, "eigenvector",
  with_positions = TRUE, with_names = TRUE, background = country_borders
) +
  coord_sf(crs = "epsg:4326", xlim = france$longitude, ylim = france$latitude)

## -----------------------------------------------------------------------------
autoplot(stability, "eigenvector", which = 3, with_names = TRUE)

## -----------------------------------------------------------------------------
sensitivity <- sim_sensitivity(model)

## -----------------------------------------------------------------------------
autoplot(sensitivity,
  with_positions = TRUE, with_names = TRUE, background = country_borders
) +
  coord_sf(crs = "epsg:4326", xlim = france$longitude, ylim = france$latitude)

## -----------------------------------------------------------------------------
summary(sensitivity)

## -----------------------------------------------------------------------------
h <- 1e-5
perturbed_equilibrium <- function(beta) {
  attractiveness(blvim(distances, production, 1.5, beta,
    attractiveness(model),
    bipartite = FALSE, precision = 1e-12
  ))
}
finite_difference <- (perturbed_equilibrium(1 / 50 + h) -
  perturbed_equilibrium(1 / 50 - h)) / (2 * h)
round(cbind(sensitivity, finite_difference), 3)

## -----------------------------------------------------------------------------
elasticities <- sim_sensitivity(model, elasticity = TRUE)
active <- sim_active(model)
round(elasticities[active, ], 3)
cor(elasticities[active, "alpha"], elasticities[active, "beta"])

## -----------------------------------------------------------------------------
by_ratio <- sim_sensitivity(model,
  cost_parameter = "beta/alpha",
  elasticity = TRUE
)
autoplot(by_ratio,
  with_positions = TRUE, with_names = TRUE, background = country_borders
) +
  coord_sf(crs = "epsg:4326", xlim = france$longitude, ylim = france$latitude)

## -----------------------------------------------------------------------------
set.seed(1)
models <- grid_blvim(distances, production,
  alphas = seq(1.1, 1.8, length.out = 8),
  betas = 1 / seq(25, 200, length.out = 8),
  Z = blvim_initialise(n = 20), bipartite = FALSE
)
models_df <- sim_df(models)

## -----------------------------------------------------------------------------
autoplot(models_df, grid_sim_stability_margin(sim)) +
  labs(fill = "margin")

