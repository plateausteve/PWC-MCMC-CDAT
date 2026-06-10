library(here)

# Model each judges' 1dDP model posterior distributions of theta
# Assign each judge the cluster median from 2dDP model
# then use ICC to examine correlations based on clusters
install.packages("corrplot")
library(corrplot)
library(tidyverse)
library(BradleyTerry2)
library(tibble)
library(psych)

load(here::here("Data", "pairDataCDAT.1.rda"))

clusterData <- pairDataCDAT
clusterData$itemj1 <- factor(clusterData$itemj1)
clusterData$itemj2 <- factor(clusterData$itemj2)
clusterData$choice <- factor(clusterData$choice)

# Create the binary response variable
# 1 if itemj2 was chosen, 0 if itemj1 was chosen
clusterData$win_j1 <- as.numeric(clusterData$choice == clusterData$itemj1)


bt_model <- BTm(
  outcome = win_j1,
  player1 = itemj1,
  player2 = itemj2,
  id = "script",
  data = clusterData
)

abilities <- BTabilities(bt_model)

by_rater <- split(clusterData, clusterData$rater)
fits <- lapply(by_rater, function(clusterData) BTm(outcome = win_j1, player1 = itemj1, player2 = itemj2, id = "script", data = clusterData))


# Get full set of item names across all raters
all_items <- unique(unlist(lapply(fits, function(fit) names(fit$coefficients))))

# Extract and align coefficients
coef_list <- lapply(fits, function(fit) {
  coefs <- fit$coefficients
  coefs_full <- setNames(rep(NA, length(all_items)), all_items)
  coefs_full[names(coefs)] <- coefs
  coefs_full[sort(names(coefs_full))]  # consistent order
})

# Convert to matrix and name rows by rater
coef_mat <- do.call(rbind, coef_list)

# Correlation matrix using pearson's R
cor_mat_rater <- cor(t(coef_mat), method = "spearman")

cor_mat.upper <- round(cor_mat_rater,2)
cor_mat.upper[!lower.tri(cor_mat.upper)] <- NA

raterCor <- as.data.frame(cor_mat.upper)
raterCor[is.na(raterCor)] <- "-"
rownames(raterCor) <- colnames(raterCor)
raterCor
corrplot(cor_mat_rater, graphType = "heatmap", addCoef.col = TRUE)

install.packages("Hmisc")
library(Hmisc)

# Hmisc::rcorr handles both correlations and p-values
spearman_result <- rcorr(as.matrix(t(coef_mat)), type = "spearman")
r_vals <- spearman_result$r     # correlation coefficients
p_vals <- spearman_result$P     # p-values

# Function to format with significance
format_with_stars <- function(r, p) {
  stars <- ifelse(p < 0.001, "***",
                  ifelse(p < 0.01,  "**",
                         ifelse(p < 0.05,  "*",
                                ifelse(p < 0.10,  "†", ""))))
  formatted <- ifelse(is.na(r), "—", sprintf("%.2f%s", r, stars))
  return(formatted)
}



# Apply element-wise
formatted_mat <- matrix(mapply(format_with_stars, r_vals, p_vals),
                        nrow = nrow(r_vals), dimnames = dimnames(r_vals))

formatted_lower <- formatted_mat  # copy the matrix

# Replace upper triangle and diagonal with empty string or em dash
formatted_lower[upper.tri(formatted_lower, diag = TRUE)] <- "—"

# Convert to data.frame with rownames
formatted_df <- as.data.frame(formatted_lower, stringsAsFactors = FALSE)
formatted_df <- cbind(Rater = rownames(formatted_df), formatted_df)
rownames(formatted_df) <- NULL
formatted_df


# Compute Euclidean distances between rows (raters)
dist_mat <- dist(coef_mat, method = "euclidean")

# Perform hierarchical clustering
hc <- hclust(dist_mat)

# Plot dendrogram
plot(hc, main = "Cluster Dendrogram of Raters by Item Abilities", xlab = "", sub = "", cex = 0.8)

# Standardize coefficients before creating a matrix of Euclidian distances
coef_mat_z <- scale(coef_mat)
dist_z <- dist(coef_mat_z)


rater_clusters <- cutree(hc, k = 4)
rater_clusters


mds_coords <- cmdscale(dist_z, k = 2)  # 2D solution

rownames(mds_coords) <- labels(dist_z)  # keep original rater numbers as row names

# Convert MDS coordinates to a data frame
mds_df <- as_tibble(mds_coords, rownames = "Rater")
colnames(mds_df)[2:3] <- c("Dim1", "Dim2")

# Add cluster assignment
mds_df$Cluster <- as.factor(rater_clusters[mds_df$Rater])

# Plot
ggplot(mds_df, aes(x = Dim1, y = Dim2, color = Cluster, label = Rater)) +
  geom_point(size = 3) +
  geom_text(vjust = -0.7, size = 3) +
  labs(
    title = "MDS of Raters by Item Abilities (Colored by Cluster)",
    x = "Dimension 1",
    y = "Dimension 2"
  ) +
  theme_minimal() +
  scale_color_brewer(palette = "Set1")

# K-means clustering using the standardized coefficients
set.seed(123)
kmeans_result <- kmeans(coef_mat_z, centers = 4, nstart = 25)
rater_clusters_kmeans <- as.factor(kmeans_result$cluster)
rater_clusters_kmeans

# Make sure rater IDs match between coef_mat_z and clusterData
rater_cluster_df <- data.frame(
  rater = rownames(coef_mat_z),  # e.g., c("25", "26", ...)
  cluster = rater_clusters_kmeans
)
clusterData$rater <- as.character(clusterData$rater)

# Join cluster assignment to each row by rater
pairData_with_cluster <- left_join(clusterData, rater_cluster_df, by = "rater")

# Split into a list of dataframes, one per cluster
cluster_split <- split(pairData_with_cluster, pairData_with_cluster$cluster)


btm_by_cluster <- lapply(cluster_split, function(df) {
  BTm(outcome = win_j1, player1 = itemj1, player2 = itemj2, id = "script", data = df)
})

btm_by_cluster

table(pairData_with_cluster$cluster, pairData_with_cluster$rater)


###




####################
#
# abandoned below--ICC
####################
# Step 1: Fit BT model for each rater and collect into named list
raters <- sort(unique(clusterData$rater))

byRaterBT <- function(data, rater_id) {
  comparisons <- data %>% filter(rater == rater_id)
  
  scripts <- factor(c(comparisons$itemj1, comparisons$itemj2))
  comparisons$itemj1 <- factor(comparisons$itemj1, levels = levels(scripts))
  comparisons$itemj2 <- factor(comparisons$itemj2, levels = levels(scripts))
  comparisons$win_j <- as.numeric(comparisons$choice == comparisons$itemj2)
  
  bt_model <- BTm(outcome = win_j, player1 = itemj1, player2 = itemj2, id = "script", data = comparisons)
  
  BTabilities(bt_model) %>%
    as.data.frame() %>%
    rownames_to_column(var = "script") %>%
    select(script, ability)
}

# Step 2: Create list of ability vectors and convert to wide format
ability_list <- map(raters, ~byRaterBT(clusterData, .x))
names(ability_list) <- paste0("Rater", raters)

# Step 3: Merge by script, then transpose
models_df <- reduce(ability_list, full_join, by = "script")

# Now transpose to get rater × script matrix (ready for ICC)
ability_matrix <- models_df %>%
  column_to_rownames("script") %>%
  t()

# Get cluster assignments
cluster_row <- summary2dDP %>%
  rownames_to_column("parameter") %>%
  filter(str_detect(parameter, "^cluster\\.\\d+$")) %>%
  mutate(
    rater = paste0("Rater", str_extract(parameter, "\\d+")),
    cluster = `50%`
  )

cluster_assignments <- setNames(cluster_row$cluster, cluster_row$rater)

# Step 5: Add cluster info and prep for ICC
ability_df <- as.data.frame(ability_matrix) %>%
  mutate(
    rater = rownames(.)
  ) %>%
  mutate(
    cluster = cluster_assignments[rater]  # use the 'rater' column, not rownames(.) directly
  )


cluster_iccs <- ability_df %>%
  group_by(cluster) %>%
  group_split(.keep = TRUE) %>%
  lapply(function(df) {
    dat <- select(df, -rater, -cluster)
    if (nrow(dat) > 1) {
      ICC(dat)
    } else {
      list(note = "Only one rater in this cluster; ICC not defined")
    }
  })

# Name clusters
cluster_ids <- ability_df %>% pull(cluster) %>% unique() %>% sort()
names(cluster_iccs) <- paste0("Cluster_", cluster_ids)

cluster_iccs
