###################################################
#
# Network structure under homogeneous social capacity
#
# Control run for reviewer comments R2.15 and R2.5. In the main model every
# individual draws a social capacity from a lognormal, so the high-density
# "elite" could simply be that pre-set heterogeneity being realized. Here every
# individual gets the same capacity (k_cap_sd = 0), which rules an elite out by
# construction, and we ask whether the structural crossover in population
# density survives and whether it sits in the same place.
#
###################################################

require(dplyr)
require(tidyr)
require(ggplot2)
require(scales)
require(viridisLite)
require(patchwork)
source("_plot_themes/theme_ctokita.R")


##########################
# Define plot features
##########################
heat_map_pal <- rocket(9)
plot_pal <- heat_map_pal[5]

# Baseline keeps the main-sweep colour, the control gets the contrast colour
# already used for the off-baseline lines in the interaction radius figure
capacity_pal <- c("Lognormal" = plot_pal, "Homogeneous" = "#F6AA1C")
capacity_levels <- c("Lognormal", "Homogeneous")

# Densities where full networks were saved, so degree distributions can be checked
degree_densities <- c("0.0001", "10000.0")
degree_replicates <- 50

network_dirs <- c(
  "Homogeneous" = "data_derived/sensitivity_analysis/homogeneous_capacity_networks",
  "Lognormal"   = "data_derived/full_social_networks"
)


##########################
# Load simulation sweeps
##########################
# Baseline is the mu_c = 50 slice of the main sweep, i.e. the Fig. 2 parameters
lognormal_capacity <-
  read.csv('data_derived/full_parameter_sweep_results.csv') %>%
  filter(k_cap_mean == 50)

homogeneous_capacity <-
  read.csv('data_derived/sensitivity_analysis/select_density_results_homogeneous_capacity.csv')

capacity_runs <-
  lognormal_capacity %>%
  rbind(homogeneous_capacity) %>%
  mutate(capacity = factor(
    ifelse(k_cap_sd == 0, "Homogeneous", "Lognormal"),
    levels = capacity_levels
  ))

capacity_sweep <-
  capacity_runs %>%
  select(capacity, radius, population_density, network_density:network_assortativity, -network_is_connected) %>%
  gather('metric', 'value', -capacity, -radius, -population_density) %>%
  group_by(capacity, radius, population_density, metric) %>%
  summarise(
    mean = mean(value),
    sd = sd(value),
    replicates = n(),
    .groups = "drop"
  ) %>%
  arrange(metric, population_density) %>%
  # Normalize density
  mutate(
    population_density_just_delta = population_density,
    population_density = population_density * radius**2
  )


##########################
# PLOT: Network metrics under homogeneous vs. lognormal social capacity
##########################
# Custom function to plot the metric of choice, one line per capacity condition
plot_density_sweep_capacity <- function(data, metric_name, metric_label, pal) {
  # Grab metric
  data <-
    data %>%
    filter(metric == metric_name) %>%
    mutate(
      lower = mean - sd,
      upper = mean + sd
    )

  # Create plot
  gg_metric_plot <-
    ggplot(data, aes(x=population_density, y=mean, color = capacity, fill = capacity, group = capacity)) +
    geom_ribbon(aes(ymin = lower, ymax = upper), color = NA, alpha = 0.2) +
    geom_line(linewidth = 0.6) +
    geom_point(stroke = 0, size = 2) +
    scale_x_log10(
      breaks = 10**seq(-6, 6, 2),
      expand = c(0, 0),
      labels = trans_format("log10", math_format(10^.x))
    ) +
    scale_y_continuous(
      expand = c(0, 0)
    ) +
    scale_color_manual(
      name = "Social\ncapacity",
      values = pal
    ) +
    scale_fill_manual(
      name = "Social\ncapacity",
      values = pal
    ) +
    coord_cartesian(clip = "off") +
    labs(
      x = expression("Population density, " * delta * italic(r)^2),
      y = metric_label
    ) +
    theme_ctokita() +
    guides(
      fill = guide_legend(),
      color = guide_legend()
    )
  return(gg_metric_plot)
}


# Individual metric plots
gg_density_capacity <- plot_density_sweep_capacity(
  data = capacity_sweep,
  metric_name = 'network_density',
  metric_label = 'Network density',
  pal = capacity_pal
)

gg_diameter_capacity <- plot_density_sweep_capacity(
  data = capacity_sweep,
  metric_name = 'network_diameter',
  metric_label = 'Network diameter',
  pal = capacity_pal
)

gg_shortest_path_capacity <- plot_density_sweep_capacity(
  data = capacity_sweep,
  metric_name = 'network_avg_shortest_path',
  metric_label = 'Avg. shortest path',
  pal = capacity_pal
)

gg_clustering_capacity <- plot_density_sweep_capacity(
  data = capacity_sweep,
  metric_name = 'network_clustering_coef',
  metric_label = 'Clustering coefficient',
  pal = capacity_pal
)

gg_modularity_capacity <- plot_density_sweep_capacity(
  data = capacity_sweep,
  metric_name = 'network_modularity',
  metric_label = 'Modularity',
  pal = capacity_pal
)

gg_assortativity_capacity <- plot_density_sweep_capacity(
  data = capacity_sweep,
  metric_name = 'network_assortativity',
  metric_label = 'Assortativity',
  pal = capacity_pal
)

# Plot full grid
gg_density_capacity_grid <-
  (
    gg_density_capacity + gg_diameter_capacity +
      gg_shortest_path_capacity + gg_clustering_capacity +
      gg_modularity_capacity + gg_assortativity_capacity
  ) +
  plot_layout(ncol = 2, guides = 'collect')

gg_density_capacity_grid
ggsave(
  gg_density_capacity_grid,
  filename = 'output/suppl_network_analysis/homogeneous_capacity_sweep.pdf',
  width    = 115,
  height   = 135,
  units    = 'mm',
  dpi      = 400
)


##########################
# STAT: Run integrity and connectivity
##########################
run_integrity <-
  capacity_runs %>%
  group_by(capacity) %>%
  summarise(
    runs = n(),
    densities = n_distinct(population_density),
    replicates_per_density = n_distinct(replicate),
    k_cap_sd = first(k_cap_sd),
    simulation_rounds = first(simulation_rounds),
    # Written out by pandas, so this arrives as "True"/"False" rather than logical
    share_connected = mean(network_is_connected == "True"),
    max_components = max(network_num_components),
    # Assortativity is undefined when every node holds the same degree
    assortativity_na = sum(is.na(network_assortativity)),
    .groups = "drop"
  )

print(as.data.frame(run_integrity))


##########################
# STAT: Crossover locations
##########################
# Same method as r/supplemental_analysis/plot_population_size_network_metrics.R,
# which carries the general (bootstrapped) version of these helpers. Curves run
# from 1 at the low-density plateau to 0 at the high-density plateau.
normalize_curve <- function(metric_summary) {
  normalized <-
    metric_summary %>%
    group_by(capacity) %>%
    arrange(population_density, .by_group = TRUE) %>%
    mutate(
      plateau_low  = mean(head(mean, 3)),
      plateau_high = mean(tail(mean, 3)),
      span         = plateau_low - plateau_high,
      norm_mean    = (mean - plateau_high) / span
    ) %>%
    ungroup()
  return(normalized)
}

# First crossing walking up in density. Sorting by normalized value instead can
# report an edge from the wrong side of a non-monotonic curve.
first_crossing <- function(density, norm_value, target) {
  crosses <- (head(norm_value, -1) - target) * (tail(norm_value, -1) - target) <= 0 &
    head(norm_value, -1) != tail(norm_value, -1)
  i <- which(crosses)
  if (length(i) == 0) {
    return(NA_real_)
  }
  i <- i[1]
  log_density <- log10(density[i]) +
    (target - norm_value[i]) / (norm_value[i + 1] - norm_value[i]) *
    (log10(density[i + 1]) - log10(density[i]))
  return(log_density)
}

find_edges <- function(data, metric_name, targets = c(0.9, 0.5, 0.1)) {
  edges <-
    data %>%
    filter(metric == metric_name) %>%
    normalize_curve() %>%
    group_by(capacity) %>%
    arrange(population_density, .by_group = TRUE) %>%
    group_modify(~ tibble(
      target = targets,
      log_density = sapply(targets, function(target) {
        first_crossing(.x$population_density, .x$norm_mean, target)
      })
    )) %>%
    ungroup() %>%
    mutate(metric = metric_name, density = 10^log_density)
  return(edges)
}

crossover_metrics <- c('network_clustering_coef', 'network_modularity', 'network_avg_shortest_path')

crossover_edges <-
  lapply(crossover_metrics, function(metric_name) find_edges(capacity_sweep, metric_name)) %>%
  bind_rows() %>%
  select(metric, capacity, target, log_density, density)

# How far the control's crossover sits from the baseline's, in decades
crossover_shift <-
  crossover_edges %>%
  select(metric, capacity, target, log_density) %>%
  spread(capacity, log_density) %>%
  mutate(shift_decades = Homogeneous - Lognormal)

print(as.data.frame(crossover_edges))
print(as.data.frame(crossover_shift))


##########################
# STAT: Degree distributions at the saved densities
##########################
# Degrees come back from the edgelists, with the nodelist supplying every id so
# that isolated nodes are not dropped
load_degrees <- function(network_dir, density_label) {
  replicate_degrees <-
    lapply(0:(degree_replicates - 1), function(replicate) {
      edgelist <- read.csv(sprintf('%s/edgelist-density_%s-replicate_%s.csv',
                                   network_dir, density_label, replicate))
      nodelist <- read.csv(sprintf('%s/nodelist-density_%s-replicate_%s.csv',
                                   network_dir, density_label, replicate))
      degree_count <- table(factor(c(edgelist$source, edgelist$target), levels = nodelist$id))
      tibble(
        replicate = replicate,
        id = nodelist$id,
        degree = as.integer(degree_count),
        k_limit = nodelist$k_limit
      )
    })
  return(bind_rows(replicate_degrees))
}

degree_data <-
  expand.grid(
    capacity = names(network_dirs),
    density_label = degree_densities,
    stringsAsFactors = FALSE
  ) %>%
  rowwise() %>%
  group_map(~ load_degrees(network_dirs[[.x$capacity]], .x$density_label) %>%
              mutate(capacity = .x$capacity, density_label = .x$density_label)) %>%
  bind_rows() %>%
  mutate(capacity = factor(capacity, levels = capacity_levels))

# A tie forms while degree < k_limit, so the effective cap is floor(k_limit) + 1
degree_summary <-
  degree_data %>%
  group_by(capacity, density_label, replicate) %>%
  summarise(
    mean_degree = mean(degree),
    sd_degree = sd(degree),
    min_degree = min(degree),
    max_degree = max(degree),
    share_at_own_cap = mean(degree >= floor(k_limit) + 1),
    # Share of the ties held by the top decile: 0.1 is perfect equality
    top_decile_share = sum(sort(degree, decreasing = TRUE)[1:100]) / sum(degree),
    degree_capacity_cor = ifelse(sd(k_limit) > 0, cor(degree, k_limit), NA_real_),
    .groups = "drop"
  ) %>%
  group_by(capacity, density_label) %>%
  summarise(across(mean_degree:degree_capacity_cor, ~ mean(.x, na.rm = TRUE)), .groups = "drop")

print(as.data.frame(degree_summary))
