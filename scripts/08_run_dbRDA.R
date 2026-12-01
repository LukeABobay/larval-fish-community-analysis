# Description -------------------------------------------------------------

# Conduct distance-based redundancy analysis (db-RDA) to evaluate support for
# environmental variables as predictors of larval fish assemblage composition


# Load packages -----------------------------------------------------------

library(here)
library(tidyverse)
library(vegan)
library(ggrepel)


# Source code -------------------------------------------------------------

source(here("scripts/02_prepare_community_data.R"))


# Create wide dataframe ---------------------------------------------------

dbRDA_major_taxa_wide <- wide_major_taxa_nets


# Choose db-RDA covariates ------------------------------------------------

spatiotemporal_covariates <- c("year", "solar_dayness_scaled",
                               "start_latitude_dd_scaled",
                               "depth_mean_m_scaled",
                               "log_seafloor_depth")


environmental_covariates <- c("mean_temperature_c_scaled",
                              "mean_salinity_psu_scaled",
                              "dissolved_oxygen_ml_l_scaled",
                              "mean_chl_0_100_m_mgm3_scaled")

dbRDA_covariates <- c(spatiotemporal_covariates, environmental_covariates)

dbRDA_metadata_cols <- AHC_metadata_cols
dbRDA_taxa_cols <- taxa_cols


# Prepare environmental data ---------------------------------------------

dbRDA_env <- dbRDA_major_taxa_wide %>%
  mutate(year = factor(year),
         total_concentration = rowSums(across(all_of(dbRDA_taxa_cols)))) %>%
  filter(total_concentration > 0)

# The log transformation requires positive seafloor depths.
stopifnot(all(is.na(dbRDA_env$seafloor_depth_m) |
                (is.finite(dbRDA_env$seafloor_depth_m) & dbRDA_env$seafloor_depth_m > 0)))
dbRDA_env <- dbRDA_env %>%
  mutate(log_seafloor_depth = log(seafloor_depth_m)) %>%
  # Use the same complete cases in all models.
  drop_na(all_of(dbRDA_covariates))


# Create community matrix -------------------------------------------------

# Use square-root transformation, as in 03 script
dbRDA_comm_matrix <- dbRDA_env %>%
  select(all_of(dbRDA_taxa_cols)) %>%
  mutate(across(everything(), sqrt)) %>%
  as.data.frame()

row.names(dbRDA_comm_matrix) <- dbRDA_env$transect_station_rep_year_net

dbRDA_env_model <- dbRDA_env %>%
  select(transect_station_rep_year_net, transect_station_rep_year,
         all_of(dbRDA_covariates), seafloor_depth_m, shelf_position,
         collection_date, cruise, net) %>%
  mutate(year = factor(year)) %>%
  as.data.frame()

row.names(dbRDA_env_model) <- dbRDA_env_model$transect_station_rep_year_net


# Use NMDS cluster assignments from shared community prep -----------------

dbRDA_clusters <- clusters %>%
  mutate(cluster = factor(as.character(cluster), levels = cluster_levels))


# Fit db-RDA models -------------------------------------------------------

set.seed(123)

# Use the same predictor sets in the fits, partial models, and variation partitioning.
dbRDA_condition_spatiotemporal <- paste0("Condition(", paste(spatiotemporal_covariates, collapse = " + "), ")")
dbRDA_condition_environmental <- paste0("Condition(", paste(environmental_covariates, collapse = " + "), ")")

# Use Bray-Curtis dissimilarity as in the NMDS and cluster analyses.
# The Lingoes correction makes the dissimilarities Euclidean for the ordination.
dbRDA_base_model <- capscale(reformulate(spatiotemporal_covariates, "dbRDA_comm_matrix"),
                            data = dbRDA_env_model, distance = "bray", add = "lingoes")
dbRDA_full_model <- capscale(reformulate(dbRDA_covariates, "dbRDA_comm_matrix"),
                            data = dbRDA_env_model, distance = "bray", add = "lingoes")

# Test environmental variables after conditioning on all base-model predictors.
dbRDA_env_partial_model <- capscale(
  reformulate(c(environmental_covariates, dbRDA_condition_spatiotemporal), "dbRDA_comm_matrix"),
  data = dbRDA_env_model, distance = "bray", add = "lingoes"
)

# Partition variation between the same two predictor sets.
dbRDA_bray_dist <- vegdist(dbRDA_comm_matrix, method = "bray")
dbRDA_varpart <- varpart(dbRDA_bray_dist,
                        reformulate(spatiotemporal_covariates),
                        reformulate(environmental_covariates),
                        data = dbRDA_env_model, add = "lingoes")

# Summary allocates shared fractions equally to each covariate set.
dbRDA_varpart_summary <- summary(dbRDA_varpart)

# Test the unique fractions by conditioning each set on the other.
dbRDA_spatiotemporal_unique_model <- dbrda(
  reformulate(c(spatiotemporal_covariates, dbRDA_condition_environmental), "dbRDA_bray_dist"),
  data = dbRDA_env_model, add = "lingoes"
)
dbRDA_environmental_unique_model <- dbrda(
  reformulate(c(environmental_covariates, dbRDA_condition_spatiotemporal), "dbRDA_bray_dist"),
  data = dbRDA_env_model, add = "lingoes"
)


# Evaluate model support --------------------------------------------------

# Can increase number of permutations once the model structure is final
dbRDA_base_overall_test <- anova(dbRDA_base_model, permutations = 999)
dbRDA_full_overall_test <- anova(dbRDA_full_model, permutations = 999)

# Evaluate whether adding environmental variables improves model support
# over spatiotemporal variables alone
dbRDA_base_vs_full_test <- anova(dbRDA_base_model, dbRDA_full_model,
                                 permutations = 999)
dbRDA_base_r2 <- RsquareAdj(dbRDA_base_model)
dbRDA_full_r2 <- RsquareAdj(dbRDA_full_model)

# Tests for individual terms in the full model
dbRDA_full_term_tests <- anova(dbRDA_full_model, by = "margin",
                               permutations = 999)

# Tests for individual environmental variables while conditioning on the base
# spatiotemporal model
dbRDA_env_partial_tests <- anova(dbRDA_env_partial_model, by = "margin",
                                 permutations = 999)

# Check whether any model terms are strongly collinear
dbRDA_full_vif <- vif.cca(dbRDA_full_model)

# Permutation tests for the unique fractions in the variation partitioning
dbRDA_spatiotemporal_unique_test <- anova(dbRDA_spatiotemporal_unique_model,
                                          permutations = 999)
dbRDA_environmental_unique_test <- anova(dbRDA_environmental_unique_model,
                                         permutations = 999)


# Diagnose residual structure in the full db-RDA -------------------------

# Use the Euclidean coordinates behind capscale. The norm of each residual
# row measures the magnitude of the error across all working coordinates.
dbRDA_residual_coordinates <- residuals(dbRDA_full_model, type = "working")
dbRDA_fitted_coordinates <- fitted(dbRDA_full_model, type = "working")
stopifnot(identical(rownames(dbRDA_residual_coordinates), rownames(dbRDA_fitted_coordinates)))

# Project the residuals onto their first two principal axes for signed scores.
# Use the same axes for both the deployment means and the net deviations.
dbRDA_residual_pca <- prcomp(dbRDA_residual_coordinates, rank. = 2)
dbRDA_residual_axes <- dbRDA_residual_pca$x
dbRDA_residual_data <- tibble(
  transect_station_rep_year_net = rownames(dbRDA_residual_coordinates),
  residual_magnitude = sqrt(rowSums(dbRDA_residual_coordinates^2)),
  fitted_distance = sqrt(rowSums(dbRDA_fitted_coordinates^2)),
  `Residual axis 1` = dbRDA_residual_axes[, 1],
  `Residual axis 2` = dbRDA_residual_axes[, 2]
) %>%
  left_join(dbRDA_env %>%
              select(transect_station_rep_year_net, transect_station_rep_year,
                     cruise, start_longitude_dd, start_latitude_dd, depth_mean_m,
                     volume_best_m3_both_sides, solar_dayness, seafloor_depth_m,
                     mean_chl_0_100_m_mgm3, mean_temperature_c, mean_salinity_psu,
                     dissolved_oxygen_ml_l),
            by = "transect_station_rep_year_net", relationship = "one-to-one")

# Check whether residual magnitude varies with depth, the distance of the fitted
# tow from the fitted centroid, or the total volume filtered by the two sides.
dbRDA_residual_magnitude_data <- dbRDA_residual_data %>%
  transmute(residual_magnitude,
            `Mean tow depth (m)` = depth_mean_m,
            `Fitted distance from centroid` = fitted_distance,
            `Filtered volume (cubic meters)` = volume_best_m3_both_sides) %>%
  pivot_longer(-residual_magnitude, names_to = "predictor", values_to = "value",
               cols_vary = "slowest") %>%
  mutate(predictor = factor(predictor, levels = unique(predictor)))

dbRDA_residual_magnitude_plot <- ggplot(dbRDA_residual_magnitude_data,
                                        aes(x = value, y = residual_magnitude)) +
  geom_point(alpha = 0.45, size = 1.4) +
  geom_smooth(method = "loess", formula = y ~ x, se = FALSE, color = "#0072B2") +
  facet_wrap(~ predictor, scales = "free_x", nrow = 1) +
  labs(title = "Full db-RDA residual magnitude", x = NULL, y = "Residual magnitude") +
  theme_classic()

# Average the scores and coordinates of the sampled nets in each deployment.
# Draw the coastline from the bathymetry already loaded by the data wrangling script.
dbRDA_residual_scores <- dbRDA_residual_data %>%
  pivot_longer(starts_with("Residual axis"), names_to = "axis", values_to = "score")

dbRDA_deployment_residuals <- dbRDA_residual_scores %>%
  group_by(cruise, transect_station_rep_year, axis) %>%
  summarize(longitude = mean(start_longitude_dd, na.rm = TRUE),
            latitude = mean(start_latitude_dd, na.rm = TRUE),
            mean_score = mean(score), .groups = "drop")

dbRDA_coastline <- marmap::fortify.bathy(bathy)
dbRDA_map_xlim <- range(dbRDA_deployment_residuals$longitude, na.rm = TRUE) + c(-0.2, 0.6)
dbRDA_map_ylim <- range(dbRDA_deployment_residuals$latitude, na.rm = TRUE) + c(-0.2, 0.2)
dbRDA_map_color_limit <- max(abs(dbRDA_deployment_residuals$mean_score))

dbRDA_deployment_residual_plot <- ggplot(dbRDA_deployment_residuals,
                                         aes(x = longitude, y = latitude)) +
  geom_contour(data = dbRDA_coastline, aes(x = x, y = y, z = z), inherit.aes = FALSE,
               breaks = 0, color = "grey55", linewidth = 0.35) +
  geom_point(aes(fill = mean_score), shape = 21, color = "grey25", size = 2, stroke = 0.25) +
  scale_fill_gradient2(low = "#0072B2", mid = "white", high = "#D55E00",
                       limits = c(-dbRDA_map_color_limit, dbRDA_map_color_limit)) +
  scale_x_continuous(breaks = scales::breaks_width(1.5)) +
  facet_grid(axis ~ cruise) +
  coord_quickmap(xlim = dbRDA_map_xlim, ylim = dbRDA_map_ylim, expand = FALSE) +
  labs(title = "Full db-RDA residuals by deployment", x = "Longitude", y = "Latitude",
       fill = "Mean residual\nscore") +
  theme_classic() +
  theme(axis.text.x = element_text(size = 8))

# Center each axis within deployment to show systematic departures with depth.
# Single-net deployments have no within-deployment depth contrast.
dbRDA_within_deployment_residuals <- dbRDA_residual_scores %>%
  group_by(cruise, transect_station_rep_year, axis) %>%
  filter(n() > 1) %>%
  mutate(score_deviation = score - mean(score)) %>%
  ungroup()

dbRDA_within_deployment_residual_plot <- ggplot(dbRDA_within_deployment_residuals,
                                                aes(x = depth_mean_m, y = score_deviation)) +
  geom_hline(yintercept = 0, color = "grey55", linetype = "dashed") +
  geom_point(aes(color = cruise), alpha = 0.6, size = 1.5) +
  geom_smooth(method = "loess", formula = y ~ x, se = FALSE, color = "black") +
  facet_wrap(~ axis, nrow = 1) +
  labs(title = "Full db-RDA residuals within deployments", x = "Mean tow depth (m)",
       y = "Residual score minus deployment mean", color = "Cruise") +
  theme_classic()

ggsave(here("output/dbRDA_residual_magnitude.png"), dbRDA_residual_magnitude_plot,
       width = 10, height = 4, units = "in", dpi = 300)
ggsave(here("output/dbRDA_deployment_residual_map.png"), dbRDA_deployment_residual_plot,
       width = 6.5, height = 6.5, units = "in", dpi = 300)
ggsave(here("output/dbRDA_within_deployment_residuals.png"), dbRDA_within_deployment_residual_plot,
       width = 9, height = 4, units = "in", dpi = 300)


# Screen covariates for residual structure --------------------------------

# Plot covariates in their original units. Tow depth is already plotted above.
dbRDA_net_covariate_labels <- c(mean_temperature_c = "Temperature (deg C)",
                                mean_salinity_psu = "Salinity (PSU)",
                                dissolved_oxygen_ml_l = "Dissolved oxygen (mL/L)")
dbRDA_deployment_covariate_labels <- c(solar_dayness = "Solar dayness",
                                       start_latitude_dd = "Latitude (deg N)",
                                       seafloor_depth_m = "Seafloor depth (m)",
                                       mean_chl_0_100_m_mgm3 = "Chlorophyll a (mg/m^3)",
                                       dbRDA_net_covariate_labels)

# Use the deployment-centered residual scores from the depth plot. Center the
# net-level covariates within the same deployments to remove among-deployment shifts.
dbRDA_within_covariate_residuals <- dbRDA_within_deployment_residuals %>%
  pivot_longer(all_of(names(dbRDA_net_covariate_labels)),
               names_to = "covariate", values_to = "value") %>%
  group_by(cruise, transect_station_rep_year, axis, covariate) %>%
  mutate(value_deviation = value - mean(value)) %>%
  ungroup() %>%
  mutate(covariate = factor(covariate, levels = names(dbRDA_net_covariate_labels),
                            labels = unname(dbRDA_net_covariate_labels)))

dbRDA_within_covariate_plot <- ggplot(dbRDA_within_covariate_residuals,
                                      aes(x = value_deviation, y = score_deviation)) +
  geom_hline(yintercept = 0, color = "grey60", linetype = "dashed") +
  geom_vline(xintercept = 0, color = "grey80", linetype = "dashed") +
  geom_point(aes(color = cruise), alpha = 0.65, size = 1.5) +
  geom_smooth(method = "loess", formula = y ~ x, span = 0.9, se = FALSE, color = "black") +
  facet_grid(axis ~ covariate, scales = "free_x") +
  labs(title = "Full db-RDA residuals within deployments",
       x = "Covariate deviation from deployment mean",
       y = "Residual score minus deployment mean", color = "Cruise") +
  theme_classic() +
  theme(legend.position = "bottom")

# Average each predictor and residual score over the sampled nets. Each
# deployment contributes one point per panel regardless of the number of nets.
dbRDA_among_covariate_residuals <- dbRDA_residual_scores %>%
  group_by(cruise, transect_station_rep_year, axis) %>%
  summarize(mean_score = mean(score),
            across(all_of(names(dbRDA_deployment_covariate_labels)), mean),
            .groups = "drop") %>%
  pivot_longer(all_of(names(dbRDA_deployment_covariate_labels)),
               names_to = "covariate", values_to = "mean_value") %>%
  mutate(covariate = factor(covariate, levels = names(dbRDA_deployment_covariate_labels),
                            labels = unname(dbRDA_deployment_covariate_labels)))

dbRDA_among_covariate_plot <- ggplot(dbRDA_among_covariate_residuals,
                                     aes(x = mean_value, y = mean_score)) +
  geom_hline(yintercept = 0, color = "grey60", linetype = "dashed") +
  geom_point(aes(color = cruise), alpha = 0.75, size = 1.5) +
  geom_smooth(method = "loess", formula = y ~ x, span = 0.9, se = FALSE, color = "black") +
  facet_grid(axis ~ covariate, scales = "free_x") +
  labs(title = "Full db-RDA residuals among deployments",
       x = "Deployment mean of covariate", y = "Mean residual score", color = "Cruise") +
  theme_classic() +
  theme(legend.position = "bottom")

ggsave(here("output/dbRDA_within_deployment_covariate_residuals.png"), dbRDA_within_covariate_plot,
       width = 10, height = 6, units = "in", dpi = 300)
ggsave(here("output/dbRDA_among_deployment_covariate_residuals.png"), dbRDA_among_covariate_plot,
       width = 16, height = 6, units = "in", dpi = 300)


# Save a simple variation partitioning diagram
png(filename = here("output/dbRDA_variance_partitioning.png"),
    width = 8,
    height = 8,
    units = "in",
    res = 300)
plot(dbRDA_varpart, bg = c("#A6CEE3", "#B2DF8A"), cutoff = 0,
     Xnames = c("Spatiotemporal", "Environmental"), id.size = 0.75)
dev.off()


# Plot constrained ordination --------------------------------------------
dbRDA_site_scores <- scores(dbRDA_full_model, display = "sites", choices = 1:2) %>%
  as.data.frame() %>%
  rownames_to_column("transect_station_rep_year_net") %>%
  # Match the axis orientation of the earlier ordination after refitting.
  mutate(CAP1 = -CAP1) %>%
  left_join(dbRDA_env_model, by = "transect_station_rep_year_net") %>%
  left_join(dbRDA_clusters, by = "transect_station_rep_year_net")

dbRDA_hulls <- dbRDA_site_scores %>%
  group_by(cluster) %>%
  slice(chull(CAP1, CAP2)) %>%
  ungroup()

windows()
dbRDA_plot <- ggplot(dbRDA_site_scores, aes(x = CAP1, y = CAP2, color = cluster)) +
  geom_polygon(data = dbRDA_hulls,
               aes(x = CAP1, y = CAP2, fill = cluster, group = cluster),
               alpha = 0.25,
               color = NA,
               inherit.aes = FALSE) +
  geom_point(size = 1, alpha = 0.9) +
  scale_fill_manual(values = cluster_colors,
                    limits = cluster_levels,
                    breaks = cluster_levels,
                    drop = FALSE) +
  scale_color_manual(values = cluster_colors,
                     limits = cluster_levels,
                     breaks = cluster_levels,
                     drop = FALSE) +
  theme_classic() +
  labs(title = "db-RDA of larval fish assemblage composition",
       x = "CAP1", y = "CAP2", color = "Assemblage", fill = "Assemblage")
print(dbRDA_plot)
ggsave("dbRDA_cluster_ordination_no_overlays.png", plot = dbRDA_plot, path = here("output"),
       width = 7, height = 5, units = "in", dpi = 300)


dbRDA_vector_scores <- scores(dbRDA_full_model, display = "bp", choices = 1:2) %>%
  as.data.frame() %>%
  rownames_to_column("variable") %>%
  mutate(
    CAP1 = -CAP1,
    plot_label = recode(
      variable,
      "mean_temperature_c_scaled" = "'Temperature'",
      "mean_salinity_psu_scaled" = "'Salinity'",
      "dissolved_oxygen_ml_l_scaled" = "'DO'",
      "mean_chl_0_100_m_mgm3_scaled" = "'Chl-'*italic('a')",
      "depth_mean_m_scaled" = "'Net tow depth'",
      "log_seafloor_depth" = "'Log seafloor depth'",
      "start_latitude_dd_scaled" = "'Latitude'",
      "solar_dayness_scaled" = "'Time of day'",
      "year2022" = "'2022'",
      "year2019" = "'2019'",
      "year2023" = "'2023'",
      .default = paste0("'", variable, "'")
    ),
    base_label_x = CAP1 + if_else(CAP1 >= 0, 0.14, -0.14),
    base_label_y = CAP2 + if_else(CAP2 >= 0, 0.10, -0.10),
    label_x = case_when(
      variable == "mean_temperature_c_scaled" ~ 0.38,
      variable == "mean_salinity_psu_scaled" ~ 0.45,
      variable == "year2019" ~ 0.12,
      variable == "year2022" ~ 0.15,
      variable == "solar_dayness_scaled" ~ 0.05,
      variable == "dissolved_oxygen_ml_l_scaled" ~ 0.24,
      variable == "year2023" ~ -0.55,
      variable == "mean_chl_0_100_m_mgm3_scaled" ~ -0.28,
      variable == "depth_mean_m_scaled" ~ 0.35,
      variable == "log_seafloor_depth" ~ 0.65,
      variable == "start_latitude_dd_scaled" ~ -0.49,
      TRUE ~ base_label_x
    ),
    label_y = case_when(
      variable == "mean_temperature_c_scaled" ~ -0.78,
      variable == "mean_salinity_psu_scaled" ~ -0.11,
      variable == "year2019" ~ -0.67,
      variable == "year2022" ~ 0.81,
      variable == "solar_dayness_scaled" ~ 0.54,
      variable == "dissolved_oxygen_ml_l_scaled" ~ -0.17,
      variable == "year2023" ~ -0.1,
      variable == "mean_chl_0_100_m_mgm3_scaled" ~ -0.18,
      variable == "depth_mean_m_scaled" ~ 0.22,
      variable == "log_seafloor_depth" ~ 0.05,
      variable == "start_latitude_dd_scaled" ~ 0.68,
      TRUE ~ base_label_y
    ),
    label_hjust = case_when(
      variable %in% c("mean_temperature_c_scaled", "mean_salinity_psu_scaled",
                      "depth_mean_m_scaled", "log_seafloor_depth",
                      "year2019", "year2018", "year2022") ~ 0,
      variable %in% c("dissolved_oxygen_ml_l_scaled", "solar_dayness_scaled",
                      "year2023", "mean_chl_0_100_m_mgm3_scaled",
                      "start_latitude_dd_scaled") ~ 1,
      CAP1 >= 0 ~ 0,
      TRUE ~ 1
    )
  )

windows()
dbRDA_overlays_plot <- ggplot(dbRDA_site_scores, aes(x = CAP1, y = CAP2, color = cluster)) +
  geom_polygon(data = dbRDA_hulls,
               aes(x = CAP1, y = CAP2, fill = cluster, group = cluster),
               alpha = 0.25,
               color = NA,
               inherit.aes = FALSE) +
  geom_point(size = 1, alpha = 0.9) +
  scale_fill_manual(values = cluster_colors,
                    limits = cluster_levels,
                    breaks = cluster_levels,
                    drop = FALSE) +
  scale_color_manual(values = cluster_colors,
                     limits = cluster_levels,
                     breaks = cluster_levels,
                     drop = FALSE) +
  geom_segment(data = dbRDA_vector_scores,
               aes(x = 0, y = 0, xend = CAP1, yend = CAP2),
               inherit.aes = FALSE,
               arrow = arrow(length = unit(0.15, "cm")),
               color = "black", linewidth = 0.5) +
  geom_text(data = dbRDA_vector_scores,
            aes(x = label_x, y = label_y, label = plot_label,
                hjust = label_hjust),
            inherit.aes = FALSE,
            color = "black",
            size = 2,
            parse = TRUE) +
  theme_classic() +
  labs(x = "CAP1", y = "CAP2", color = "Assemblage", fill = "Assemblage")
print(dbRDA_overlays_plot)

ggsave("dbRDA_cluster_ordination_with_overlays.png", plot = dbRDA_overlays_plot, path = here("output"),
       width = 7, height = 5, units = "in", dpi = 300)
