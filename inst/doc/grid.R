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

## ----regular_grid_example-----------------------------------------------------
locations <- expand.grid(x = 1:5, y = 1:5)
locations$name <- LETTERS[1:25]
ggplot(locations, aes(x, y, label = name)) +
  geom_text() +
  coord_fixed()

## -----------------------------------------------------------------------------
costs <- as.matrix(dist(locations[c("x", "y")]))

## -----------------------------------------------------------------------------
location_prod <- rep(1, nrow(locations))
location_att <- rep(1, nrow(locations))

## ----cache=TRUE---------------------------------------------------------------
set.seed(0)
models <- grid_blvim(costs,
  location_prod,
  alphas = seq(1.05, 1.75, length.out = 25),
  betas = 1 / seq(0.5, 1.75, length.out = 25),
  location_att,
  bipartite = FALSE,
  iter_max = 5000,
  search = "greedy"
)

## -----------------------------------------------------------------------------
destination_names(models) <- locations$name
destination_positions(models) <- as.matrix(locations[c("x", "y")])

## ----regular_grid_model_1_matrix----------------------------------------------
autoplot(models[[1]]) +
  scale_fill_gradient(low = "white", high = "black") +
  coord_fixed()

## ----regular_grid_model_10_position_flows-------------------------------------
autoplot(models[[10]],
  flows = "full", with_positions = TRUE,
  arrow = arrow(length = unit(0.01, "npc")),
  flow_linewidth = c(0, 1)
) +
  coord_fixed()

## ----regular_grid_variability_flows-------------------------------------------
autoplot(models, with_names = TRUE)

## ----regular_grid_variability_position----------------------------------------
autoplot(models, flows = "destination", with_positions = TRUE) +
  coord_fixed()

## ----regular_grid_coactivation------------------------------------------------
autoplot(models, "coactivation", with_names = TRUE)

## -----------------------------------------------------------------------------
models_df <- sim_df(models)

## -----------------------------------------------------------------------------
knitr::kable(head(models_df))

## -----------------------------------------------------------------------------
summary(models_df)

## ----regular_grid_df_default--------------------------------------------------
autoplot(models_df) +
  scale_fill_viridis_c()

## ----regular_grid_df_converged------------------------------------------------
autoplot(models_df, converged)

## ----regular_grid_df_ND-------------------------------------------------------
autoplot(models_df, diversity(sim, "ND")) +
  scale_fill_viridis_c()

## -----------------------------------------------------------------------------
models_dist <- sim_distance(models, "destination")

## -----------------------------------------------------------------------------
models_hc <- hclust(models_dist, method = "ward.D2")

## ----regular_grid_hc_dendrogram-----------------------------------------------
plot(models_hc, hang = -1, labels = FALSE)

## -----------------------------------------------------------------------------
models_df$cluster <- as.factor(cutree(models_hc, k = 9))

## ----regular_grid_df_clusters-------------------------------------------------
autoplot(models_df, cluster)

## ----regular_grid_cluster_flow_var--------------------------------------------
grid_var_autoplot(models_df, cluster)

## ----regular_grid_cluster_flow_var_position-----------------------------------
grid_var_autoplot(models_df, cluster,
  flows = "destination",
  with_positions = TRUE, disk_size = 6
) +
  coord_fixed()

## -----------------------------------------------------------------------------
models_centre <- sim_list(tapply(models, models_df$cluster,
  median,
  flows = "destination"
))
models_centre_df <- sim_df(models_centre)

## ----regular_grid_model_centres_flows-----------------------------------------
grid_autoplot(models_centre_df) +
  scale_fill_gradient(low = "white", high = "black") +
  coord_fixed()

## ----regular_grid_model_centres_flows_positions-------------------------------
grid_autoplot(models_centre_df,
  flows = "full", with_positions = TRUE,
  arrow = arrow(length = unit(0.015, "npc")), exclusion_radius = 1,
  flow_linewidth = c(0, 0.5)
) +
  coord_fixed()

## ----regular_grid_model_centres_dest_positions--------------------------------
grid_autoplot(models_centre_df, flows = "destination", with_positions = TRUE) +
  coord_fixed()

## ----eval = FALSE-------------------------------------------------------------
# future::plan(future::multisession, workers = 4)
# set.seed(0)
# models <- grid_blvim(costs,
#   location_prod,
#   alphas = seq(1.05, 1.75, length.out = 25),
#   betas = 1 / seq(0.5, 1.75, length.out = 25),
#   location_att,
#   bipartite = FALSE,
#   iter_max = 5000,
#   search = "greedy",
#   progress = TRUE
# )
# future::plan(future::sequential)

