###################################################
#
# Network structure under different simulation lengths
#
# Control run for reviewer comment R2.5. The main results run T = 2 N mu_c tie formation
# rounds; here we compare T = N mu_c and T = 4 N mu_c. Shorter runs leave networks less
# full, so capacity fill is tracked alongside the network metrics.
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

# Run lengths in rounds, for N = 1000 and mu_c = 50. Baseline keeps the main-sweep colour,
# the off-baseline runs take the two contrast colours used in the gamma sweep figure
length_levels <- c("50000", "100000", "200000")
length_pal <- c("50000" = "#F6AA1C", "100000" = plot_pal, "200000" = "#220901")

# Plotmath, because the default PDF device drops a Greek letter typed as a plain string
length_legend <- expression("Simulation length, " * italic(T))
length_labels <- c(
  "50000"  = expression(italic(N) * mu[c]),
  "100000" = expression(2 * italic(N) * mu[c]),
  "200000" = expression(4 * italic(N) * mu[c])
)

# Densities averaged at each end of the sweep to define a plateau
plateau_densities <- 3

metric_labels <- c(
  network_density           = 'Network density',
  network_diameter          = 'Network diameter',
  network_avg_shortest_path = 'Avg. shortest path',
  network_clustering_coef   = 'Clustering coefficient',
  network_modularity        = 'Modularity',
  network_assortativity     = 'Assortativity'
)

fill_metrics <- c('frac_capacity_filled', 'frac_at_capacity')

crossover_metrics <- c('network_clustering_coef', 'network_modularity', 'network_avg_shortest_path')


##########################
# Load simulation sweeps
##########################
# Baseline is the T = 2 N mu_c rerun rather than the published Fig. 2 runs, so that every
# run length carries the capacity fill columns. The rerun matches the published runs to
# within 0.67 s.d. on every metric at every density
half_length     <- read.csv('data_derived/sensitivity_analysis/select_density_results_T_half.csv')
baseline_length <- read.csv('data_derived/sensitivity_analysis/select_density_results_baseline_fill.csv')
double_length   <- read.csv('data_derived/sensitivity_analysis/select_density_results_T_double.csv')

length_runs <-
  half_length %>%
  rbind(baseline_length) %>%
  rbind(double_length) %>%
  mutate(simulation_rounds = factor(simulation_rounds, levels = length_levels))

length_sweep <-
  length_runs %>%
  select(simulation_rounds, radius, population_density, network_density:frac_at_capacity, -network_is_connected) %>%
  gather('metric', 'value', -simulation_rounds, -radius, -population_density) %>%
  group_by(simulation_rounds, radius, population_density, metric) %>%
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
# Crossover helpers
##########################
# Same method as r/supplemental_analysis/plot_triadic_closure_sweep.R. Curves run from 1
# at the low-density plateau to 0 at the high-density plateau.
normalize_curve <- function(metric_summary) {
  normalized <-
    metric_summary %>%
    group_by(simulation_rounds) %>%
    arrange(population_density, .by_group = TRUE) %>%
    mutate(
      plateau_low  = base::mean(head(mean, plateau_densities)),
      plateau_high = base::mean(tail(mean, plateau_densities)),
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
    group_by(simulation_rounds) %>%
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


##########################
# STAT: Run integrity and connectivity
##########################
length_integrity <-
  length_runs %>%
  group_by(simulation_rounds) %>%
  summarise(
    runs = n(),
    densities = n_distinct(population_density),
    replicates_per_density = n_distinct(replicate),
    # Written out by pandas, so this arrives as "True"/"False" rather than logical
    share_connected = mean(network_is_connected == "True"),
    max_components = max(network_num_components),
    .groups = "drop"
  )

cat("\n-- run integrity --\n")
print(as.data.frame(length_integrity))


##########################
# STAT: Each metric at each density, mean (s.d.)
##########################
cat("\n-- network metrics and capacity fill by density, mean (s.d.) --\n")
for (metric_name in c(names(metric_labels), fill_metrics)) {
  cat("\n", metric_name, "\n")
  print(as.data.frame(
    length_sweep %>%
      filter(metric == metric_name) %>%
      mutate(value = sprintf("%.4g (%.2g)", mean, sd)) %>%
      select(population_density, simulation_rounds, value) %>%
      spread(simulation_rounds, value)
  ))
}


##########################
# STAT: Capacity fill at the ends of the density range
##########################
cat("\n-- capacity fill at the lowest and highest density --\n")
print(as.data.frame(
  length_sweep %>%
    filter(
      metric %in% fill_metrics,
      population_density %in% range(population_density)
    ) %>%
    select(metric, population_density, simulation_rounds, mean, sd) %>%
    mutate(across(c(mean, sd), ~ round(.x, 3))) %>%
    arrange(metric, population_density, simulation_rounds)
))


##########################
# STAT: Plateau levels and the size of the change
##########################
# `mean` is a column here, so the averaging function is qualified
plateau_levels <-
  length_sweep %>%
  filter(metric %in% names(metric_labels)) %>%
  group_by(simulation_rounds, metric) %>%
  arrange(population_density, .by_group = TRUE) %>%
  summarise(
    low_plateau  = base::mean(head(mean, plateau_densities)),
    high_plateau = base::mean(tail(mean, plateau_densities)),
    change       = low_plateau - high_plateau,
    .groups = "drop"
  ) %>%
  arrange(metric, simulation_rounds)

cat("\n-- plateau levels and change --\n")
print(as.data.frame(plateau_levels %>% mutate(across(where(is.numeric), ~ round(.x, 4)))))

cat("\n-- change relative to the T = 2 N mu_c baseline --\n")
print(as.data.frame(
  plateau_levels %>%
    select(metric, simulation_rounds, change) %>%
    spread(simulation_rounds, change) %>%
    mutate(across(all_of(c("50000", "200000")), ~ round(.x / `100000`, 3)))
))


##########################
# STAT: Crossover location and width
##########################
crossover_edges <-
  lapply(crossover_metrics, function(metric_name) find_edges(length_sweep, metric_name)) %>%
  bind_rows()

cat("\n-- crossover edges (log10 density) and width, in decades --\n")
print(as.data.frame(
  crossover_edges %>%
    select(metric, simulation_rounds, target, log_density) %>%
    spread(target, log_density) %>%
    mutate(width_decades = `0.1` - `0.9`) %>%
    select(metric, simulation_rounds, edge_0.9 = `0.9`, midpoint_0.5 = `0.5`, edge_0.1 = `0.1`, width_decades) %>%
    mutate(across(where(is.numeric), ~ round(.x, 3)))
))


##########################
# PLOT: Network metrics under different simulation lengths
##########################
# Custom function to plot the metric of choice, one line per simulation length
plot_density_sweep_length <- function(data, metric_name, metric_label, pal) {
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
    ggplot(data, aes(x=population_density, y=mean, color = simulation_rounds, fill = simulation_rounds, group = simulation_rounds)) +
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
      name = length_legend,
      values = pal,
      labels = length_labels
    ) +
    scale_fill_manual(
      name = length_legend,
      values = pal,
      labels = length_labels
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

# Individual metric plots, in the panel order of the gamma figure
length_metric_plots <- lapply(names(metric_labels), function(metric_name) {
  plot_density_sweep_length(
    data = length_sweep,
    metric_name = metric_name,
    metric_label = metric_labels[[metric_name]],
    pal = length_pal
  )
})

# Plot full grid
gg_density_length_grid <-
  wrap_plots(length_metric_plots) +
  plot_layout(ncol = 2, guides = 'collect')

gg_density_length_grid
ggsave(
  gg_density_length_grid,
  filename = 'output/suppl_network_analysis/simulation_length_sweep.pdf',
  width    = 115,
  height   = 135,
  units    = 'mm',
  dpi      = 400
)


##########################
# PLOT: Rescaled path length and network density, as insets
##########################
# Each curve runs from 1 at the low-density plateau to 0 at the high-density plateau. That takes
# out any shift in level between simulation lengths, so only the shape and position of the change with
# density are compared. Only metrics whose raw curves don't already overlap get an inset
length_normalized <-
  length_sweep %>%
  filter(metric %in% c('network_avg_shortest_path', 'network_density')) %>%
  group_by(metric) %>%
  group_modify(~ normalize_curve(.x)) %>%
  ungroup() %>%
  # A metric that rises with density is flipped to run 0 to 1, so the inset slopes the same way
  # as its parent panel
  mutate(norm_mean = ifelse(span < 0, 1 - norm_mean, norm_mean))


# Custom function to plot one rescaled metric, styled to match the gamma sweep insets
# so it can sit inside its parent panel
plot_normalized_inset_length <- function(data, metric_name, pal) {
  gg_inset <-
    data %>%
    filter(metric == metric_name) %>%
    ggplot(., aes(x=population_density, y=norm_mean, color=simulation_rounds)) +
    geom_line(linewidth = 0.4) +
    geom_point(stroke = 0, size = 1.5) +
    scale_x_log10(
      breaks = 10**seq(-4, 4, 8),
      expand = c(0, 0),
      labels = trans_format("log10", math_format(10^.x))
    ) +
    scale_y_continuous(
      expand = c(0, 0),
      breaks = seq(0, 1, 1),
    ) +
    scale_color_manual(
      name = length_legend,
      values = pal,
      labels = length_labels
    ) +
    coord_cartesian(clip = "off") +
    labs(
      x = expression(delta * italic(r)^2)
    ) +
    theme_ctokita() +
    # The theme defaults to a colourbar guide, which a discrete scale warns about
    guides(color = guide_legend()) +
    theme(
      axis.title.y = element_blank(),
      legend.position = 'None'
    )
  return(gg_inset)
}


gg_shortest_path_inset <- plot_normalized_inset_length(
  data = length_normalized,
  metric_name = 'network_avg_shortest_path',
  pal = length_pal
)

gg_shortest_path_inset
ggsave(
  gg_shortest_path_inset,
  filename = 'output/suppl_network_analysis/simulation_length_sweep_shortest_path_inset.pdf',
  width    = 22,
  height   = 22,
  units    = 'mm',
  dpi      = 400
)


gg_density_inset <- plot_normalized_inset_length(
  data = length_normalized,
  metric_name = 'network_density',
  pal = length_pal
)

gg_density_inset
ggsave(
  gg_density_inset,
  filename = 'output/suppl_network_analysis/simulation_length_sweep_density_inset.pdf',
  width    = 22,
  height   = 22,
  units    = 'mm',
  dpi      = 400
)
