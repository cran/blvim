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
idf <- french_cities$region == 11
cities <- french_cities[idf, ]
times <- french_cities_times[idf, idf] / 60
rownames(times) <- cities$name
colnames(times) <- cities$name
trips <- cities$population / 1000

## -----------------------------------------------------------------------------
head(cities[c("name", "population")])
sum(cities$population[-1])

## -----------------------------------------------------------------------------
locations <- location_data(cities,
  names = name,
  positions = c(longitude = th_longitude, latitude = th_latitude)
)

## -----------------------------------------------------------------------------
scales <- c(1, 2, 3, 4, 5, 6, 8, 10, 15)
static_times <- sapply(scales, function(scale) {
  mean_cost(static_blvim(times, trips, 1.2, 1 / scale,
    Z = rep(1, nrow(cities)), bipartite = FALSE
  ))
})

## ----cost_scale, fig.width = 6, fig.height = 3.5------------------------------
median_time <- median(times[upper.tri(times)])
ggplot(
  data.frame(scale = scales, mean_time = static_times),
  aes(scale, mean_time)
) +
  geom_line() +
  geom_point() +
  geom_hline(yintercept = median_time, linetype = "dashed") +
  labs(x = "cost scale (minutes)", y = "mean travel time (minutes)")

## -----------------------------------------------------------------------------
local_shares <- c(0.95, 0.75, 0.5, 0.25)
data.frame(
  local_share = local_shares,
  scale = 1 / calibrate_beta(times, trips, local_share = local_shares)
)
1 / calibrate_beta(times, trips, mean_cost = 10)

## -----------------------------------------------------------------------------
model <- blvim(times, trips, 1.2, 1 / 4,
  bipartite = FALSE,
  origin_data = locations, destination_data = locations
)
model

## -----------------------------------------------------------------------------
sim_converged(model)
sim_diagnostic(model)

## -----------------------------------------------------------------------------
set.seed(10)
random_model <- blvim(times, trips, 1.2, 1 / 4,
  Z = blvim_initialise(n = 50),
  bipartite = FALSE,
  origin_data = locations, destination_data = locations
)
summary(sim_logs(random_model))

## ----random_runs, fig.width = 6, fig.height = 3.5-----------------------------
autoplot(sim_logs(random_model))

## -----------------------------------------------------------------------------
start <- initial_attractiveness(random_model)
names(start)[start == 0]

## -----------------------------------------------------------------------------
on_faces <- function(context, n, size) {
  sample_weighted_simplex(context$kappa, context$X_tot, n,
    support_size = size
  )$Z
}
set.seed(10)
face_model <- blvim(times, trips, 1.2, 1 / 4,
  Z = blvim_initialise(on_faces, n = 50, size = 20),
  bipartite = FALSE,
  origin_data = locations, destination_data = locations
)
sim_potential(face_model)

## -----------------------------------------------------------------------------
with_production <- function(context, ...) {
  random <- blvim_simplex_initialise(context, ...)$Z
  rbind(context$X / context$kappa, random)
}
set.seed(10)
model <- blvim(times, trips, 1.2, 1 / 4,
  Z = blvim_initialise(with_production, n = 49),
  bipartite = FALSE, keep_runs = TRUE,
  origin_data = locations, destination_data = locations
)
logs <- sim_logs(model)
logs$configuration[1:10]
which(logs$selected)

## -----------------------------------------------------------------------------
configurations <- sim_df_runs(model, unique = TRUE)
configurations[c("configuration", "potential", "n_active", "n_runs")]

## -----------------------------------------------------------------------------
competitors <- sim_configurations(model)
in_minutes <- competitors$loss * return_to_scale(model) /
  inverse_cost(model)
cbind(competitors[c("configuration", "n_active", "moved")], in_minutes)

## -----------------------------------------------------------------------------
Z <- attractiveness(model)
active <- sim_active(model)
round(sort(Z[active], decreasing = TRUE))

## -----------------------------------------------------------------------------
departments <- readRDS(
  system.file("extdata", "idf_departments.rds", package = "blvim")
)
department_borders <- geom_sf(
  data = departments, fill = NA, colour = "grey60", linewidth = 0.3,
  inherit.aes = FALSE
)

## ----idf_map, fig.width = 7, fig.height = 6-----------------------------------
autoplot(model,
  with_positions = TRUE, show_destination = TRUE, with_names = TRUE,
  cut_off = 1, background = department_borders
) +
  coord_sf(crs = "epsg:4326")

## -----------------------------------------------------------------------------
setequal(names(terminals(model)), names(which(active)))

## -----------------------------------------------------------------------------
nodal <- nd_graph(model)
all(nodal$to %in% terminals(model))
catchments <- split(cities$name[nodal$from], cities$name[nodal$to])
lengths(catchments)

## ----idf_nodal, fig.width = 7, fig.height = 6---------------------------------
autoplot(model, "nodal",
  with_positions = TRUE, show_attractiveness = TRUE, with_names = TRUE,
  flow_colour_by = destination_name, background = department_borders
) +
  coord_sf(crs = "epsg:4326") +
  labs(colour = "centre")

## -----------------------------------------------------------------------------
destination_variables(model) <- data.frame(department = cities$department)

## ----idf_departments, fig.width = 7, fig.height = 7.5-------------------------
autoplot(model, "nodal",
  with_positions = TRUE, show_attractiveness = TRUE,
  disk_colour_by = department,
  flow_colour_by = origin_department == destination_department,
  background = department_borders
) +
  scale_colour_manual(
    values = c("TRUE" = "grey50", "FALSE" = "darkred"),
    labels = c("TRUE" = "same department", "FALSE" = "other department")
  ) +
  coord_sf(crs = "epsg:4326") +
  labs(colour = "nodal flow")

## -----------------------------------------------------------------------------
diversity(model)
mean_cost(model)

## -----------------------------------------------------------------------------
summary(model)

## -----------------------------------------------------------------------------
set.seed(10)
models <- grid_blvim(times, trips,
  alphas = c(1.1, 1.2, 1.3), betas = 1 / c(3, 4, 5, 6),
  Z = blvim_initialise(with_production, n = 49),
  bipartite = FALSE, shared_start = TRUE,
  origin_data = locations, destination_data = locations
)
models_df <- sim_df(models)
models_df$scale <- 1 / models_df$beta
models_df$active <- rowSums(grid_sim_active(models))
models_df$paris_share <- sapply(models, function(m) {
  attractiveness(m)[1] / sum(attractiveness(m))
})
format(models_df[c(
  "alpha", "scale", "active", "diversity", "paris_share", "mean_cost"
)], digits = 2)

## ----idf_grid, fig.width = 7.5, fig.height = 6.5------------------------------
grid_autoplot(models_df,
  paste0("alpha = ", alpha, ", scale = ", scale),
  flows = "destination", with_positions = TRUE,
  background = department_borders
) +
  coord_sf(crs = "epsg:4326") +
  theme(
    axis.text = element_blank(), axis.ticks = element_blank(),
    panel.grid = element_blank()
  )

## -----------------------------------------------------------------------------
radius <- sqrt(cities$area / pi)
inside <- 128 * radius / (45 * pi) / 30 * 60
times_inside <- times
diag(times_inside) <- inside
summary(inside)

## -----------------------------------------------------------------------------
inside_calibration <- 1 / calibrate_beta(times_inside, trips,
  local_share = c(0.75, 0.5)
)
inside_calibration

## -----------------------------------------------------------------------------
local_share <- function(model) sum(diag(flows(model))) / sum(trips)
inside_scales <- c(
  4,
  1 / calibrate_beta(times_inside, trips,
    local_share = local_share(static_blvim(times, trips, 1.2, 1 / 4,
      Z = rep(1, nrow(cities)), bipartite = FALSE
    ))
  )
)
inside_models <- lapply(inside_scales, function(scale) {
  set.seed(10)
  blvim(times_inside, trips, 1.2, 1 / scale,
    Z = blvim_initialise(with_production, n = 49),
    bipartite = FALSE,
    origin_data = locations, destination_data = locations
  )
})
compared <- c(list(model), inside_models)
comparison <- data.frame(
  diagonal = c("zero", "inside", "inside"),
  scale = c(4, inside_scales),
  active = sapply(compared, function(m) sum(sim_active(m))),
  paris_share = sapply(compared, function(m) {
    attractiveness(m)[1] / sum(attractiveness(m))
  }),
  local_share = sapply(compared, local_share),
  mean_cost = sapply(compared, mean_cost)
)
format(comparison, digits = 2)

## -----------------------------------------------------------------------------
kappa <- ifelse(cities$name == "Paris", 2, 1)
set.seed(10)
paris_kappa <- blvim(times, trips, 1.2, 1 / 5,
  Z = blvim_initialise(with_production, n = 49), kappa = kappa,
  bipartite = FALSE,
  origin_data = locations, destination_data = locations
)
set.seed(10)
same_kappa <- blvim(times, trips, 1.2, 1 / 5,
  Z = blvim_initialise(with_production, n = 49),
  bipartite = FALSE,
  origin_data = locations, destination_data = locations
)
sim_conversion(paris_kappa)[1:3]

## -----------------------------------------------------------------------------
compare <- function(model) {
  flow <- destination_flow(model)
  c(
    paris_share = flow[[1]] / sum(flow),
    active = sum(sim_active(model)),
    diversity = diversity(model)
  )
}
round(rbind(
  same_kappa = compare(same_kappa),
  paris_kappa = compare(paris_kappa)
), 2)

## ----idf_kappa, fig.width = 7.5, fig.height = 4-------------------------------
kappa_df <- sim_df(sim_list(list(same_kappa, paris_kappa)))
kappa_df$paris <- factor(
  c("same conversion factor", "conversion factor 2 for Paris"),
  levels = c("same conversion factor", "conversion factor 2 for Paris")
)
grid_autoplot(kappa_df, paris,
  with_positions = TRUE, show_destination = TRUE, cut_off = 1,
  background = department_borders
) +
  coord_sf(crs = "epsg:4326") +
  theme(
    axis.text = element_blank(), axis.ticks = element_blank(),
    panel.grid = element_blank()
  )

## ----idf_kappa_difference, fig.width = 6, fig.height = 5----------------------
location_autoplot(paris_kappa,
  destination_flow(paris_kappa) - destination_flow(same_kappa),
  with_positions = TRUE, with_names = TRUE, cut_off = 1,
  background = department_borders
) +
  coord_sf(crs = "epsg:4326") +
  theme(
    axis.text = element_blank(), axis.ticks = element_blank(),
    legend.position = "bottom"
  ) +
  labs(size = "change in visits")

