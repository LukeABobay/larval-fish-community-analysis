# Description -------------------------------------------------------------

# Prepare shared community data, dissimilarity matrix, and cluster
# assignments for assemblage analyses.


# Load packages -----------------------------------------------------------

library(here)
library(tidyverse)
library(vegan)


# Source code -------------------------------------------------------------

source(here("scripts/01_data_wrangling.R"))


# Create wide environmental dataframe -------------------------------------

wide_major_taxa_nets <- mocness_major_taxa_nets %>%
  # Removing NAs for now, but there shouldn't be any to begin with
  filter(!is.na(individuals_in_tow)) %>%
  filter(!is.na(individuals_per_m3)) %>%
  select(project, year, cruise, collection_date, start_time_pt, solar_dayness,
         transect, replicate, station, net,
         transect_station_rep_year_net, transect_station_rep_year,
         start_longitude_dd, start_latitude_dd, maximum_depth_m, minimum_depth_m,
         depth_mean_m, depth_diff_m, volume_best_m3_both_sides,
         mean_temperature_c, mean_salinity_psu, mean_density_kgm3, seafloor_depth_m,
         distance_to_shore_km, shelf_position, prey_zooplankton_abundance_ind_m3,
         dissolved_oxygen_ml_l, mean_chl_0_100_m_mgm3,
         taxon, individuals_per_m3) %>%
  # For some reason, MOC 1 and MOC 4 have different values of mean_temperature_c,
  # mean_salinity_psu, and mean_density_kgm3 in 6 cases. To eliminate differences,
  # calculate mean.
  group_by(transect_station_rep_year_net) %>%
  mutate(mean_temperature_c = mean(mean_temperature_c),
         mean_salinity_psu = mean(mean_salinity_psu),
         mean_density_kgm3 = mean(mean_density_kgm3)) %>%
  ungroup() %>%
  pivot_wider(names_from = taxon, values_from = individuals_per_m3, values_fill = 0) %>%
  # Assign net tows unique sample IDs chronologically
  arrange(start_time_pt) %>%
  mutate(chrono_sample_ID = row_number(),
         across(c(solar_dayness, start_latitude_dd, depth_mean_m,
                  seafloor_depth_m, mean_temperature_c, mean_salinity_psu,
                  dissolved_oxygen_ml_l, mean_chl_0_100_m_mgm3),
                ~ as.numeric(scale(.x)),
                .names = "{.col}_scaled"))

env_wide <- wide_major_taxa_nets

spatiotemporal_covariates <- c("year", "solar_dayness_scaled",
                               "start_latitude_dd_scaled",
                               "depth_mean_m_scaled",
                               "seafloor_depth_m_scaled")

environmental_covariates <- c("mean_temperature_c_scaled",
                              "mean_salinity_psu_scaled",
                              "dissolved_oxygen_ml_l_scaled",
                              "mean_chl_0_100_m_mgm3_scaled")

dbRDA_covariates <- c(spatiotemporal_covariates, environmental_covariates)


# Create community matrix -------------------------------------------------

AHC_metadata_cols <- c(
  "project", "year", "cruise", "collection_date", "start_time_pt", "solar_dayness",
  "transect", "replicate", "station", "net",
  "transect_station_rep_year_net", "transect_station_rep_year",
  "start_longitude_dd", "start_latitude_dd",
  "maximum_depth_m", "minimum_depth_m", "depth_mean_m", "depth_diff_m",
  "volume_best_m3_both_sides",
  "mean_temperature_c", "mean_salinity_psu", "mean_density_kgm3",
  "seafloor_depth_m", "distance_to_shore_km", "shelf_position",
  "prey_zooplankton_abundance_ind_m3", "dissolved_oxygen_ml_l",
  "mean_chl_0_100_m_mgm3", "chrono_sample_ID",
  "solar_dayness_scaled", "start_latitude_dd_scaled",
  "depth_mean_m_scaled", "seafloor_depth_m_scaled",
  "mean_temperature_c_scaled", "mean_salinity_psu_scaled",
  "dissolved_oxygen_ml_l_scaled", "mean_chl_0_100_m_mgm3_scaled"
)

taxa_cols <- setdiff(names(wide_major_taxa_nets), AHC_metadata_cols)

AHC_comm_matrix <- wide_major_taxa_nets %>%
  select(transect_station_rep_year_net, chrono_sample_ID, depth_mean_m, all_of(taxa_cols))

transform_taxa_concentrations <- AHC_comm_matrix[, taxa_cols] %>%
  sqrt()

empty_comm_rows <- rowSums(AHC_comm_matrix[, taxa_cols], na.rm = TRUE) == 0
if (any(empty_comm_rows)) {
  stop(
    "Community matrix has zero-abundance rows after taxon selection: ",
    paste(AHC_comm_matrix$transect_station_rep_year_net[empty_comm_rows], collapse = ", ")
  )
}

row.names(transform_taxa_concentrations) <- AHC_comm_matrix$transect_station_rep_year_net

AHC_comm_matrix_transformed <- AHC_comm_matrix[1:2] %>%
  bind_cols(., transform_taxa_concentrations)


# Count matrix for Dexter et al. (2018) NMDS stress null model ------------

# The quasiswap_count null model preserves row totals, taxon totals, and zeros
wide_major_taxa_counts_nets <- mocness_major_taxa_nets %>%
  filter(!is.na(individuals_in_tow)) %>%
  mutate(individuals_in_tow = as.integer(round(individuals_in_tow))) %>%
  select(transect_station_rep_year_net, taxon, individuals_in_tow) %>%
  pivot_wider(names_from = taxon,
              values_from = individuals_in_tow,
              values_fill = 0,
              values_fn = sum)

AHC_count_abundances <- wide_major_taxa_counts_nets %>%
  select(transect_station_rep_year_net, all_of(taxa_cols))

AHC_count_abundances <- AHC_count_abundances[match(AHC_comm_matrix$transect_station_rep_year_net,
                                                   AHC_count_abundances$transect_station_rep_year_net), ]

stopifnot(all(AHC_count_abundances$transect_station_rep_year_net ==
                AHC_comm_matrix$transect_station_rep_year_net))

AHC_sample_volumes <- wide_major_taxa_nets %>%
  select(transect_station_rep_year_net, volume_best_m3_both_sides) %>%
  distinct()

AHC_sample_volumes <- AHC_sample_volumes[match(AHC_comm_matrix$transect_station_rep_year_net,
                                               AHC_sample_volumes$transect_station_rep_year_net), ]

stopifnot(all(AHC_sample_volumes$transect_station_rep_year_net ==
                AHC_comm_matrix$transect_station_rep_year_net))
stopifnot(all(!is.na(AHC_sample_volumes$volume_best_m3_both_sides)))
stopifnot(all(AHC_sample_volumes$volume_best_m3_both_sides > 0))

AHC_sample_volumes <- AHC_sample_volumes$volume_best_m3_both_sides

AHC_count_abundances <- AHC_count_abundances %>%
  select(all_of(taxa_cols)) %>%
  as.matrix()

rownames(AHC_count_abundances) <- AHC_comm_matrix$transect_station_rep_year_net
storage.mode(AHC_count_abundances) <- "integer"


# Calculate dissimilarity matrix ------------------------------------------

dissim_matrix <- vegdist(transform_taxa_concentrations, method = "bray")


# Perform agglomerative hierarchical clustering ---------------------------

AHC_result <- hclust(dissim_matrix, method = "average")

cluster_colors <- c("1" = "#e6ab02", "2" = "#1b9e77", "3" = "#e7298a",
                    "4" = "#d95f02", "5" = "#66a61e", "6" = "#a6761d",
                    "7" = "#7570b3")
cluster_levels <- as.character(seq_len(7))

# Keep the original memberships and colors while changing the display order.
original_dendrogram_clusters <- cutree(AHC_result, k = 7)

# Mirror the whole dendrogram by swapping the two children of every node
# and reversing the leaf order. This keeps original assemblages 6 and 2
# together on the left of original assemblage 5.
AHC_result$merge <- AHC_result$merge[, 2:1, drop = FALSE]
AHC_result$order <- rev(AHC_result$order)

# Rotate the split shared by each pair of chronological sample IDs.
# At each requested split, swap its two complete branches while retaining
# the order within each branch, apart from the other requested rotations.
rotation_sample_pairs <- tibble(sample_a = c(102, 35, 182),
                                 sample_b = c(112, 9, 9)) %>%
  mutate(sample_a_row = match(sample_a, AHC_comm_matrix$chrono_sample_ID),
         sample_b_row = match(sample_b, AHC_comm_matrix$chrono_sample_ID))

stopifnot(!anyNA(rotation_sample_pairs))
rotation_nodes <- integer(nrow(rotation_sample_pairs))
node_sample_indices <- vector("list", nrow(AHC_result$merge))

# Work upward from the tips, keeping each branch's current sample order.
# A pair identifies exactly one node where its samples are on opposite sides.
for (node in seq_len(nrow(AHC_result$merge))) {
  left_child <- AHC_result$merge[node, 1]
  right_child <- AHC_result$merge[node, 2]
  left_samples <- if (left_child < 0) -left_child else node_sample_indices[[left_child]]
  right_samples <- if (right_child < 0) -right_child else node_sample_indices[[right_child]]
  requested_splits <- which(
    (rotation_sample_pairs$sample_a_row %in% left_samples &
       rotation_sample_pairs$sample_b_row %in% right_samples) |
      (rotation_sample_pairs$sample_a_row %in% right_samples &
         rotation_sample_pairs$sample_b_row %in% left_samples)
  )

  if (length(requested_splits) > 0) {
    AHC_result$merge[node, ] <- AHC_result$merge[node, 2:1]
    node_sample_indices[[node]] <- c(right_samples, left_samples)
    rotation_nodes[requested_splits] <- node
  } else {
    node_sample_indices[[node]] <- c(left_samples, right_samples)
  }
}

stopifnot(all(rotation_nodes > 0), n_distinct(rotation_nodes) == nrow(rotation_sample_pairs))
AHC_result$order <- node_sample_indices[[nrow(AHC_result$merge)]]

# Put the requested sample pairs next to one another at branch boundaries.
# Keep the split's existing left/right order, then rotate only the paths
# needed to place one sample at the right edge and the other at the left edge.
adjacent_sample_pairs <- tibble(sample_a = c(159, 158),
                                 sample_b = c(174, 102)) %>%
  mutate(sample_a_row = match(sample_a, AHC_comm_matrix$chrono_sample_ID),
         sample_b_row = match(sample_b, AHC_comm_matrix$chrono_sample_ID))

stopifnot(!anyNA(adjacent_sample_pairs))

for (pair in seq_len(nrow(adjacent_sample_pairs))) {
  pair_rows <- c(adjacent_sample_pairs$sample_a_row[pair],
                 adjacent_sample_pairs$sample_b_row[pair])
  # The first node containing both samples is their shared split.
  split_node <- which(vapply(node_sample_indices,
                             function(samples) all(pair_rows %in% samples),
                             logical(1)))[1]
  branch_nodes <- AHC_result$merge[split_node, ]

  for (side in 1:2) {
    branch_node <- branch_nodes[side]
    branch_samples <- if (branch_node < 0) -branch_node else node_sample_indices[[branch_node]]
    boundary_sample <- pair_rows[pair_rows %in% branch_samples]
    stopifnot(length(boundary_sample) == 1)
    edge_column <- if (side == 1) 2 else 1

    # Follow this sample toward the tip, keeping it on the requested edge.
    while (branch_node > 0) {
      children <- AHC_result$merge[branch_node, ]
      left_samples <- if (children[1] < 0) -children[1] else node_sample_indices[[children[1]]]
      sample_column <- if (boundary_sample %in% left_samples) 1 else 2
      if (sample_column != edge_column) {
        AHC_result$merge[branch_node, ] <- children[2:1]
      }
      branch_node <- children[sample_column]
    }
  }
}

# Rebuild the leaf order after these path rotations.
for (node in seq_len(nrow(AHC_result$merge))) {
  left_child <- AHC_result$merge[node, 1]
  right_child <- AHC_result$merge[node, 2]
  left_samples <- if (left_child < 0) -left_child else node_sample_indices[[left_child]]
  right_samples <- if (right_child < 0) -right_child else node_sample_indices[[right_child]]
  node_sample_indices[[node]] <- c(left_samples, right_samples)
}
AHC_result$order <- node_sample_indices[[nrow(AHC_result$merge)]]

# Confirm that the final leaf order has both requested pairs side by side.
stopifnot(all(abs(match(adjacent_sample_pairs$sample_a_row, AHC_result$order) -
                   match(adjacent_sample_pairs$sample_b_row, AHC_result$order)) == 1))

# Number assemblages from left to right in the rotated dendrogram.
# Keep each assemblage's existing color when assigning its new number.
original_cluster_order <- unique(original_dendrogram_clusters[AHC_result$order])
cluster_number_lookup <- setNames(seq_along(original_cluster_order),
                                  as.character(original_cluster_order))
dendrogram_clusters <- original_dendrogram_clusters
dendrogram_clusters[] <- unname(cluster_number_lookup[as.character(original_dendrogram_clusters)])
cluster_colors <- setNames(unname(cluster_colors[as.character(original_cluster_order)]),
                            cluster_levels)

dendrogram_cluster_order <- unique(dendrogram_clusters[AHC_result$order])
dendrogram_cluster_colors <- cluster_colors[as.character(dendrogram_cluster_order)]

clusters <- data.frame(
  transect_station_rep_year_net = names(dendrogram_clusters),
  cluster = dendrogram_clusters
)

main_clusters <- clusters %>%
  count(cluster, name = "n_net_tows") %>%
  arrange(desc(n_net_tows), cluster) %>%
  slice_head(n = 4) %>%
  pull(cluster)
