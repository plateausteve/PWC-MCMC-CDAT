install.packages("plotly")
library(plotly)
library(dplyr)
library(tidyr)



load("out-2dDP-CDAT.Rda")

############
#
# Create a satisfying plot animating the random walk
# 
###########

# Convert MCMC output to a DataFrame
theta_df <- as.data.frame(as.matrix(out.2dDP))  # Convert to data frame

# Keep only theta parameters (Theta1, Theta2) and iteration index
theta_df <- theta_df %>% dplyr::select(starts_with("theta"))  # Keep all theta values and Iteration

# Ensure theta_df is numeric
theta_df[] <- lapply(theta_df, as.numeric)

# Add iteration numbers before reshaping
theta_df$Iteration <- 1:nrow(theta_df)

# Pivot into long format, ensuring Theta1 and Theta2 are separate
theta_long <- theta_df %>%
  pivot_longer(cols = -Iteration, names_to = "Parameter", values_to = "Theta") %>%
  mutate(
    Item = gsub("theta[12]\\.", "", Parameter),  # Extract item ID
    Dimension = ifelse(grepl("theta1", Parameter), "Theta1", "Theta2")
  ) %>%
  dplyr::select(-Parameter)  # Drop the original parameter column

theta_wide <- theta_long %>%
  pivot_wider(names_from = Dimension, values_from = Theta)

# Extract first recorded iteration to use as interpolation target
theta_first <- theta_wide %>%
  filter(Iteration == min(Iteration)) %>%  # Select the first recorded row
  dplyr::select(-Iteration)  # Remove iteration column for interpolation

# Create initial positions based on theta.start values
item_ids <- unique(theta_first$Item)

theta_start_df <- tibble(
  Iteration = 0,  # Explicitly set iteration 0 for animation
  Item = item_ids
) %>%
  mutate(
    Theta1 = ifelse(Item == "5074", 1, ifelse(Item == "5495", -1, 0)),  # Set initial X position
    Theta2 = ifelse(Item == "5074", -1, ifelse(Item == "5495", 1, 0))   # Set initial Y position
  )

# Number of interpolation steps
N <- 2  

# Generate smooth transition steps from theta.start to first recorded iteration
theta_transition <- bind_rows(lapply(1:N, function(i) {
  theta_start_df %>%
    mutate(
      Iteration = i,  # Assign step number
      Theta1 = Theta1 + (theta_first$Theta1 - Theta1) * (i / N),  # Linear interpolation
      Theta2 = Theta2 + (theta_first$Theta2 - Theta2) * (i / N)
    )
})) %>%
  arrange(Item, Iteration)

# Ensure Iteration 0 is included
theta_transition <- bind_rows(theta_start_df, theta_transition)

# Combine interpolated steps with original data
theta_full <- bind_rows(theta_transition, theta_wide) %>%
  arrange(Item, Iteration)

# Function to compute step size based on iteration number
get_step_size <- function(iteration, a = 2, b = 0.03) {
  if (iteration <= 50) {
    return(1)  # Keep every iteration up to 50
  } else {
    return(max(1, floor(a * exp(b * (iteration - 50)))))  # Exponential step growth
  }
}

# Generate a vector of unique iterations from theta_full
iterations <- unique(theta_full$Iteration)

# Apply the step size function to determine which iterations to keep
selected_iterations <- iterations[sapply(iterations, function(i) i %% get_step_size(i) == 0)]

# Filter the dataset to keep only selected iterations
theta_sampled <- theta_full %>%
  filter(Iteration %in% selected_iterations)


# Ensure data is sorted properly for animation
theta_lagged <- theta_sampled %>%
  arrange(Item, Iteration) %>%
  group_by(Item) %>%
  mutate(
    Theta1_prev = lag(Theta1),  # Previous position
    Theta2_prev = lag(Theta2),  # Previous position
    Iteration_prev = lag(Iteration)  # Previous iteration
  ) %>%
  filter(!is.na(Theta1_prev)) %>%  # Remove first row per item where lag is NA
  ungroup()

# Create animated plot
anim <- ggplot(theta_lagged, aes(x = Theta1, y = Theta2, color = Item, group = Item)) +
  geom_path(alpha = 0.5, linewidth = 0.7) +  # Traces paths
  geom_point(size = 2) +  # Shows current position
  transition_reveal(Iteration) +  # Function from gganimate package ensures smooth stepwise transition
  labs(title = "Item Trajectories in Latent Space", 
       subtitle = "Iteration: {round(frame_along, 0)}",
       x = "Theta1 (Creative Elaboration)", 
       y = "Theta2 (Conventional Representation)") +
  theme_minimal()

# Render animation
animate(anim, nframes = 100, fps = 5, width = 800, height = 600)

# Save the optimized animation
anim_save("theta_convergence.gif", anim)


##################
#
# Now try adding a 3rd dimension
#


# Normalize the iteration variable to create a Z-axis effect
theta_lagged <- theta_lagged %>%
  mutate(Height = Iteration)  # Use raw iteration as Z-axis

# Create a 3D scatter plot with connected paths
p <- plot_ly(
      data = theta_lagged,
      x = ~Theta1, 
      y = ~Theta2, 
      z = ~Height,  # Height represents upward movement
      color = ~Item,  # Different colors for different Items
      type = 'scatter3d',
      mode = 'lines+markers',  # Keep paths between points visible
      marker = list(size = 4),
      frame = ~Iteration) %>%  
    layout(
      title = "3D Trajectories of Items in Latent Space",
      scene = list(
        xaxis = list(title = "Theta1 (Creative Elaboration)"),
        yaxis = list(title = "Theta2 (Conventional Representation)"),
        zaxis = list(title = "Iteration (Time)")  # Higher iterations go upward
      )
    )

# Show the plot
p



# Create a new dataframe with Height (Z-axis)
theta_lagged_3d <- theta_lagged %>%
  mutate(
    Height = Iteration,            
    Height_prev = Iteration_prev   
  )

# Reshape data to explicitly store start and end points for lines
theta_lines_3d <- theta_lagged_3d %>%
  select(Item, Theta1, Theta2, Height, Theta1_prev, Theta2_prev, Height_prev) %>%
  pivot_longer(cols = c(Theta1, Theta2, Height, Theta1_prev, Theta2_prev, Height_prev),
               names_to = c(".value", "Position"),
               names_pattern = "(.*)_(prev)?")  # Ensures previous values are linked

# Ensure points are ordered for proper line connections
theta_lines_3d <- theta_lines_3d %>%
  arrange(Item, Height)  # Order by Item and iteration (Height)

# Create the 3D scatter plot with proper line connections
p <- plot_ly() %>%
  # Add trajectory lines
  add_trace(
    data = theta_lines_3d,
    x = ~Theta1, 
    y = ~Theta2, 
    z = ~Height,  
    color = ~Item, 
    type = 'scatter3d',
    mode = 'lines',
    line = list(width = 2, opacity = 0.6)
  ) %>%
  # Add points at each step
  add_trace(
    data = theta_lagged_3d,
    x = ~Theta1, 
    y = ~Theta2, 
    z = ~Height,  
    color = ~Item, 
    type = 'scatter3d',
    mode = 'markers',
    marker = list(size = 4)
  ) %>%
  # Layout for 3D visualization
  layout(
    title = "3D Trajectories of Items in Latent Space",
    scene = list(
      xaxis = list(title = "Theta1 (Creative Elaboration)"),
      yaxis = list(title = "Theta2 (Conventional Representation)"),
      zaxis = list(title = "Iteration (Time)")
    )
  )

# Show the plot
p



################
# Next try rounding the corners to look more root-like

# Function to explicitly ensure each Item has exactly 3 or 4 points for Bezier curves
generate_bezier_data <- function(data) {
  data <- data %>%
    arrange(Item, Iteration) %>%
    group_by(Item) %>%
    mutate(
      Theta1_ctrl1 = (lag(Theta1, default = first(Theta1)) + Theta1) / 2,  # First midpoint
      Theta2_ctrl1 = (lag(Theta2, default = first(Theta2)) + Theta2) / 2,
      Theta1_ctrl2 = (Theta1 + lead(Theta1, default = last(Theta1))) / 2,  # Second midpoint
      Theta2_ctrl2 = (Theta2 + lead(Theta2, default = last(Theta2))) / 2
    ) %>%
    pivot_longer(cols = c(Theta1, Theta1_ctrl1, Theta1_ctrl2), names_to = "PointType", values_to = "Theta1") %>%
    pivot_longer(cols = c(Theta2, Theta2_ctrl1, Theta2_ctrl2), names_to = "PointType2", values_to = "Theta2") %>%
    select(-PointType, -PointType2) %>%
    arrange(Item, Iteration) %>%
    ungroup()
  
  # ✅ Ensure exactly 3 or 4 points per Item
  data <- data %>%
    group_by(Item) %>%
    mutate(row_count = n()) %>%
    # 🔹 If fewer than 3 points, duplicate the last point
    mutate(
      Theta1 = ifelse(row_count == 2, c(Theta1, last(Theta1)), Theta1),
      Theta2 = ifelse(row_count == 2, c(Theta2, last(Theta2)), Theta2)
    ) %>%
    # 🔹 If more than 4 points, keep only the first 4
    slice_head(n = 4) %>%
    ungroup()
  
  # 🔥 Ensure `Iteration` is continuous, integer, and starts from 1
  data <- data %>%
    mutate(
      Iteration = as.integer(Iteration),  # Ensure integer
      Iteration = Iteration - min(Iteration) + 1  # Normalize so it starts at 1
    ) %>%
    arrange(Item, Iteration)
  
  return(data)
}

# Apply transformation to generate Bezier-compatible data
theta_bezier <- generate_bezier_data(theta_lagged)

# ✅ Ensure the dataset is not empty before running ggplot
if (nrow(theta_bezier) == 0) {
  stop("Error: No data available for animation after Bezier processing.")
}

# ✅ Fix iteration format before animation
theta_bezier <- theta_bezier %>%
  mutate(Iteration = as.integer(Iteration))  # Force Iteration to be integer

# ✅ Create Bezier-based Animation
anim <- ggplot(theta_bezier, aes(x = Theta1, y = Theta2, color = Item, group = Item)) +
  geom_bezier(aes(x = Theta1, y = Theta2), alpha = 0.6, linewidth = 0.7) +  # Bezier curves
  geom_point(size = 2) +  
  transition_reveal(Iteration) +  # ✅ Use Iteration directly (no rounding)
  labs(title = "Item Trajectories in Latent Space", 
       subtitle = "Iteration: {as.integer(frame_along)}",  # ✅ Ensure integer format
       x = "Theta1 (Latent Dimension 1)", 
       y = "Theta2 (Latent Dimension 2)") +
  theme_minimal()

# Render animation
animate(anim, nframes = 100, fps = 5, width = 800, height = 600)

# Save the optimized animation
anim_save("theta_convergence_bezier.gif", anim)