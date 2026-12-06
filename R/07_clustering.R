
# PROJECT: Beijing Air Quality Analytics
# SCRIPT: 07_clustering.R
# PURPOSE: Group monitoring stations using K-means clustering

library(tidyverse)
library(cluster)

# 1. Load the engineered dataset

features <- read_csv(
  "data/processed/air_quality_features.csv",
  show_col_types = FALSE
)

# 2. Calculate average profiles for each station

profile_variables <- c(
  "pm2_5",
  "pm10",
  "so2",
  "no2",
  "co",
  "o3",
  "temp",
  "dewp",
  "pres",
  "wspm"
)

station_profiles <- features |>
  group_by(station) |>
  summarise(
    across(
      all_of(profile_variables),
      ~ mean(.x, na.rm = TRUE)
    ),
    .groups = "drop"
  )

# Check for any variables that could not be averaged

if (any(!is.finite(as.matrix(
  station_profiles[, profile_variables]
)))) {
  stop("Some station profile values are not finite. Check missing data.")
}

cat("\nSTATION PROFILE DATASET:\n")
print(station_profiles)

# 3. Standardise the station profile variables

clustering_data <- station_profiles |>
  select(all_of(profile_variables))

scaled_data <- scale(clustering_data)

# 4. Compare different numbers of clusters
# using average silhouette width

set.seed(123)

candidate_k <- 2:min(6, nrow(station_profiles) - 1)

silhouette_results <- map_dfr(
  candidate_k,
  function(k) {
    
    model <- kmeans(
      scaled_data,
      centers = k,
      nstart = 50
    )
    
    silhouette_values <- silhouette(
      model$cluster,
      dist(scaled_data)
    )
    
    tibble(
      clusters = k,
      average_silhouette = mean(
        silhouette_values[, "sil_width"]
      )
    )
  }
)

cat("\nSILHOUETTE COMPARISON:\n")
print(silhouette_results)

# 5. Select the best number of clusters

best_k <- silhouette_results |>
  arrange(desc(average_silhouette)) |>
  slice(1) |>
  pull(clusters)

cat("\nSelected number of clusters:", best_k, "\n")

# 6. Train the final K-means model

set.seed(123)

kmeans_model <- kmeans(
  scaled_data,
  centers = best_k,
  nstart = 100
)

# 7. Attach cluster assignments to station profiles

station_clusters <- station_profiles |>
  mutate(
    cluster = factor(kmeans_model$cluster)
  ) |>
  arrange(cluster, station)

cat("\nSTATION CLUSTER ASSIGNMENTS:\n")
print(station_clusters)

# 8. Calculate average characteristics of each cluster

cluster_summary <- station_clusters |>
  group_by(cluster) |>
  summarise(
    station_count = n(),
    across(
      all_of(profile_variables),
      ~ mean(.x, na.rm = TRUE)
    ),
    .groups = "drop"
  )

cat("\nCLUSTER PROFILE SUMMARY:\n")
print(cluster_summary)

# 9. Calculate silhouette values for final model

final_silhouette <- silhouette(
  kmeans_model$cluster,
  dist(scaled_data)
)

silhouette_data <- tibble(
  station = station_profiles$station,
  cluster = factor(kmeans_model$cluster),
  silhouette_width = final_silhouette[, "sil_width"]
)

cat("\nAVERAGE FINAL SILHOUETTE WIDTH:\n")
print(mean(final_silhouette[, "sil_width"]))

# 10. Perform PCA for two-dimensional visualisation

pca_result <- prcomp(
  scaled_data,
  center = FALSE,
  scale. = FALSE
)

pca_data <- as_tibble(
  pca_result$x[, 1:2]
) |>
  mutate(
    station = station_profiles$station,
    cluster = factor(kmeans_model$cluster)
  )

# 11. Create output directories

dir.create(
  "outputs/figures",
  recursive = TRUE,
  showWarnings = FALSE
)

dir.create(
  "outputs/tables",
  recursive = TRUE,
  showWarnings = FALSE
)

dir.create(
  "outputs/models",
  recursive = TRUE,
  showWarnings = FALSE
)

# 12. Visualisation 1: Silhouette comparison

silhouette_plot <- ggplot(
  silhouette_results,
  aes(
    x = clusters,
    y = average_silhouette
  )
) +
  geom_line() +
  geom_point(size = 3) +
  scale_x_continuous(
    breaks = candidate_k
  ) +
  labs(
    title = "Selecting the Number of Clusters",
    subtitle = "Average silhouette width for candidate K-means solutions",
    x = "Number of clusters (k)",
    y = "Average silhouette width"
  ) +
  theme_minimal()

ggsave(
  "outputs/figures/09_silhouette_comparison.png",
  silhouette_plot,
  width = 9,
  height = 6,
  dpi = 300
)

# 13. Visualisation 2: Station clusters using PCA

cluster_plot <- ggplot(
  pca_data,
  aes(
    x = PC1,
    y = PC2,
    colour = cluster,
    label = station
  )
) +
  geom_point(size = 4) +
  geom_text(
    nudge_y = 0.15,
    size = 3,
    check_overlap = TRUE
  ) +
  labs(
    title = "Beijing Monitoring Station Clusters",
    subtitle = "K-means clusters visualised using Principal Component Analysis",
    x = "Principal Component 1",
    y = "Principal Component 2",
    colour = "Cluster"
  ) +
  theme_minimal()

ggsave(
  "outputs/figures/10_station_clusters_pca.png",
  cluster_plot,
  width = 10,
  height = 7,
  dpi = 300
)

# 14. Visualisation 3: Silhouette width by station

silhouette_plot_final <- ggplot(
  silhouette_data,
  aes(
    x = reorder(station, silhouette_width),
    y = silhouette_width,
    fill = cluster
  )
) +
  geom_col() +
  coord_flip() +
  labs(
    title = "Station Silhouette Widths",
    x = "Monitoring station",
    y = "Silhouette width",
    fill = "Cluster"
  ) +
  theme_minimal()

ggsave(
  "outputs/figures/11_station_silhouette_widths.png",
  silhouette_plot_final,
  width = 9,
  height = 6,
  dpi = 300
)

# 15. Save tables

write_csv(
  station_clusters,
  "outputs/tables/station_cluster_assignments.csv"
)

write_csv(
  cluster_summary,
  "outputs/tables/cluster_profile_summary.csv"
)

write_csv(
  silhouette_results,
  "outputs/tables/clustering_silhouette_comparison.csv"
)

write_csv(
  silhouette_data,
  "outputs/tables/station_silhouette_widths.csv"
)

# 16. Save the clustering model and supporting objects

saveRDS(
  list(
    model = kmeans_model,
    station_profiles = station_profiles,
    scaled_data = scaled_data,
    silhouette_results = silhouette_results,
    selected_k = best_k,
    pca = pca_result
  ),
  "outputs/models/kmeans_clustering_model.rds"
)

# 17. Display completion summary

cat("CLUSTERING ANALYSIS COMPLETED\n")

cat("Number of monitoring stations:", nrow(station_profiles), "\n")
cat("Number of variables used:", length(profile_variables), "\n")
cat("Selected number of clusters:", best_k, "\n")

cat(
  "Average silhouette width:",
  round(mean(final_silhouette[, "sil_width"]), 4),
  "\n"
)

cat("\nCLUSTER SIZES:\n")
print(count(station_clusters, cluster))

cat("\nCLUSTERING OUTPUTS SAVED SUCCESSFULLY\n")
