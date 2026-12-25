###################################################
#
# Network structure under different popularity offsets
#
# Control run for reviewer comment R2.5. The main results fix epsilon = 0.1 in the
# partner choice weight, (k + epsilon) * (d + r)^-gamma; here we compare epsilon = 0.01
# and epsilon = 1.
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

# Baseline keeps the main-sweep colour, the off-baseline runs take the two contrast
# colours used in the gamma sweep figure
epsilon_levels <- c("0.01", "0.1", "1")
epsilon_pal <- c("0.01" = "#F6AA1C", "0.1" = plot_pal, "1" = "#220901")

# Plotmath, because the default PDF device drops a Greek letter typed as a plain string
epsilon_legend <- expression("Popularity offset, " * epsilon)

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

crossover_metrics <- c('network_clustering_coef', 'network_modularity', 'network_avg_shortest_path')


##########################
# Load simulation sweeps
##########################
# Baseline is the mu_c = 50 slice of the main sweep, i.e. the Fig. 2 parameters. It was
# run before epsilon was passed through, so it carries no epsilon column of its own, and
# it predates the capacity fill columns
baseline_epsilon <-
  read.csv('data_derived/full_parameter_sweep_results.csv') %>%
  filter(k_cap_mean == 50) %>%
  mutate(epsilon = 0.1)

low_epsilon  <- read.csv('data_derived/sensitivity_analysis/select_density_results_epsilon0.01.csv')
high_epsilon <- read.csv('data_derived/sensitivity_analysis/select_density_results_epsilon1.csv')

# bind_rows rather than rbind: the new runs carry gamma and the fill columns, which the
# baseline has no counterpart for
epsilon_runs <-
  baseline_epsilon %>%
  bind_rows(low_epsilon) %>%
  bind_rows(high_epsilon) %>%
  mutate(epsilon = factor(epsilon, levels = epsilon_levels))

epsilon_sweep <-
  epsilon_runs %>%
  select(epsilon, radius, population_density, network_density:network_assortativity, -network_is_connected) %>%
  gather('metric', 'value', -epsilon, -radius, -population_density) %>%
  group_by(epsilon, radius, population_density, metric) %>%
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

# Fill at epsilon = 0.1 comes from the baseline rerun in the simulation length sweep,
# since the published baseline predates the fill columns
epsilon_fill <-
  read.csv('data_derived/sensitivity_analysis/select_density_results_baseline_fill.csv') %>%
  bind_rows(low_epsilon) %>%
  bind_rows(high_epsilon) %>%
  mutate(epsilon = factor(epsilon, levels = epsilon_levels)) %>%
  select(epsilon, population_density, frac_capacity_filled, frac_at_capacity) %>%
  gather('metric', 'value', -epsilon, -population_density) %>%
  group_by(epsilon, population_density, metric) %>%
  summarise(
    mean = mean(value),
    sd = sd(value),
    .groups = "drop"
  )


##########################
# Crossover helpers
##########################
# Same method as r/supplemental_analysis/plot_triadic_closure_sweep.R. Curves run from 1
# at the low-density plateau to 0 at the high-density plateau.
normalize_curve <- function(metric_summary) {
  normalized <-
    metric_summary %>%
    group_by(epsilon) %>%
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
    group_by(epsilon) %>%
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
epsilon_integrity <-
  epsilon_runs %>%
  group_by(epsilon) %>%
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
print(as.data.frame(epsilon_integrity))


##########################
# STAT: Each metric at each density, mean (s.d.)
##########################
cat("\n-- network metrics by density, mean (s.d.) --\n")
for (metric_name in names(metric_labels)) {
  cat("\n", metric_labels[[metric_name]], "\n")
  print(as.data.frame(
    epsilon_sweep %>%
      filter(metric == metric_name) %>%
      mutate(value = sprintf("%.4g (%.2g)", mean, sd)) %>%
      select(population_density, epsilon, value) %>%
      spread(epsilon, value)
  ))
}

cat("\n-- capacity fill by density, mean (s.d.) --\n")
for (metric_name in c('frac_capacity_filled', 'frac_at_capacity')) {
  cat("\n", metric_name, "\n")
  print(as.data.frame(
    epsilon_fill %>%
      filter(metric == metric_name) %>%
      mutate(value = sprintf("%.3f (%.3f)", mean, sd)) %>%
      select(population_density, epsilon, value) %>%
      spread(epsilon, value)
  ))
}


##########################
# STAT: Plateau levels and the size of the change
##########################
# `mean` is a column here, so the averaging function is qualified
plateau_levels <-
  epsilon_sweep %>%
  filter(metric %in% names(metric_labels)) %>%
  group_by(epsilon, metric) %>%
  arrange(population_density, .by_group = TRUE) %>%
  summarise(
    low_plateau  = base::mean(head(mean, plateau_densities)),
    high_plateau = base::mean(tail(mean, plateau_densities)),
    change       = low_plateau - high_plateau,
    .groups = "drop"
  ) %>%
  arrange(metric, epsilon)

cat("\n-- plateau levels and change --\n")
print(as.data.frame(plateau_levels %>% mutate(across(where(is.numeric), ~ round(.x, 4)))))

cat("\n-- change relative to the epsilon = 0.1 baseline --\n")
print(as.data.frame(
  plateau_levels %>%
    select(metric, epsilon, change) %>%
    spread(epsilon, change) %>%
    mutate(across(all_of(c("0.01", "1")), ~ round(.x / `0.1`, 3)))
))


##########################
# STAT: Crossover location and width
##########################
crossover_edges <-
  lapply(crossover_metrics, function(metric_name) find_edges(epsilon_sweep, metric_name)) %>%
  bind_rows()

cat("\n-- crossover edges (log10 density) and width, in decades --\n")
print(as.data.frame(
  crossover_edges %>%
    select(metric, epsilon, target, log_density) %>%
    spread(target, log_density) %>%
    mutate(width_decades = `0.1` - `0.9`) %>%
    select(metric, epsilon, edge_0.9 = `0.9`, midpoint_0.5 = `0.5`, edge_0.1 = `0.1`, width_decades) %>%
    mutate(across(where(is.numeric), ~ round(.x, 3)))
))


##########################
# PLOT: Network metrics under different popularity offsets
##########################
# Custom function to plot the metric of choice, one line per epsilon
plot_density_sweep_epsilon <- function(data, metric_name, metric_label, pal) {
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
    ggplot(data, aes(x=population_density, y=mean, color = epsilon, fill = epsilon, group = epsilon)) +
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
      name = epsilon_legend,
      values = pal
    ) +
    scale_fill_manual(
      name = epsilon_legend,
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

# Individual metric plots, in the panel order of the gamma figure
epsilon_metric_plots <- lapply(names(metric_labels), function(metric_name) {
  plot_density_sweep_epsilon(
    data = epsilon_sweep,
    metric_name = metric_name,
    metric_label = metric_labels[[metric_name]],
    pal = epsilon_pal
  )
})

# Plot full grid
gg_density_epsilon_grid <-
  wrap_plots(epsilon_metric_plots) +
  plot_layout(ncol = 2, guides = 'collect')

gg_density_epsilon_grid
ggsave(
  gg_density_epsilon_grid,
  filename = 'output/suppl_network_analysis/epsilon_sweep.pdf',
  width    = 115,
  height   = 135,
  units    = 'mm',
  dpi      = 400
)


##########################
# PLOT: Rescaled assortativity, as an inset
##########################
# Each curve runs from 1 at the low-density plateau to 0 at the high-density plateau. That takes
# out any shift in level between epsilon values, so only the shape and position of the change with
# density are compared. Only metrics whose raw curves don't already overlap get an inset
epsilon_normalized <-
  epsilon_sweep %>%
  filter(metric == 'network_assortativity') %>%
  group_by(metric) %>%
  group_modify(~ normalize_curve(.x)) %>%
  ungroup() %>%
  # A metric that rises with density is flipped to run 0 to 1, so the inset slopes the same way
  # as its parent panel
  mutate(norm_mean = ifelse(span < 0, 1 - norm_mean, norm_mean))


# Custom function to plot one rescaled metric, styled to match the gamma sweep insets
# so it can sit inside its parent panel
plot_normalized_inset_epsilon <- function(data, metric_name, pal) {
  gg_inset <-
    data %>%
    filter(metric == metric_name) %>%
    ggplot(., aes(x=population_density, y=norm_mean, color=epsilon)) +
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
      name = epsilon_legend,
      values = pal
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


gg_assortativity_inset <- plot_normalized_inset_epsilon(
  data = epsilon_normalized,
  metric_name = 'network_assortativity',
  pal = epsilon_pal
)

gg_assortativity_inset
ggsave(
  gg_assortativity_inset,
  filename = 'output/suppl_network_analysis/epsilon_sweep_assortativity_inset.pdf',
  width    = 18,
  height   = 18,
  units    = 'mm',
  dpi      = 400
)
