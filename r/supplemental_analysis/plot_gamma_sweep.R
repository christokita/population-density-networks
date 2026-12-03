###################################################
#
# Network structure under different distance decay exponents
#
# Control run for reviewer comment R2.5. The main results fix gamma = 2 in the
# partner choice weight, (k + epsilon) * (d + r)^-gamma; here we compare gamma = 1.5
# and gamma = 3.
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
# colours already used in the interaction radius figure
gamma_pal <- c("1.5" = "#F6AA1C", "2" = plot_pal, "3" = "#220901")
gamma_levels <- c("1.5", "2", "3")

# Plotmath, because the default PDF device drops a Greek letter typed as a plain string
gamma_legend <- expression("Distance decay, " * gamma)

# Densities averaged at each end of the sweep to define a plateau
plateau_densities <- 3


##########################
# Load simulation sweeps
##########################
# Baseline is the mu_c = 50 slice of the main sweep, i.e. the Fig. 2 parameters. It was
# run before gamma was a model parameter, so it carries no gamma column of its own
baseline_gamma <-
  read.csv('data_derived/full_parameter_sweep_results.csv') %>%
  filter(k_cap_mean == 50) %>%
  mutate(gamma = 2)

shallow_gamma <- read.csv('data_derived/sensitivity_analysis/select_density_results_gamma1.5.csv')
steep_gamma   <- read.csv('data_derived/sensitivity_analysis/select_density_results_gamma3.csv')

gamma_runs <-
  baseline_gamma %>%
  rbind(shallow_gamma) %>%
  rbind(steep_gamma) %>%
  mutate(gamma = factor(gamma, levels = gamma_levels))

gamma_sweep <-
  gamma_runs %>%
  select(gamma, radius, population_density, network_density:network_assortativity, -network_is_connected) %>%
  gather('metric', 'value', -gamma, -radius, -population_density) %>%
  group_by(gamma, radius, population_density, metric) %>%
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
# PLOT: Network metrics under different distance decay exponents
##########################
# Custom function to plot the metric of choice, one line per gamma
plot_density_sweep_gamma <- function(data, metric_name, metric_label, pal) {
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
    ggplot(data, aes(x=population_density, y=mean, color = gamma, fill = gamma, group = gamma)) +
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
      name = gamma_legend,
      values = pal
    ) +
    scale_fill_manual(
      name = gamma_legend,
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
gg_density_gamma <- plot_density_sweep_gamma(
  data = gamma_sweep,
  metric_name = 'network_density',
  metric_label = 'Network density',
  pal = gamma_pal
)

gg_diameter_gamma <- plot_density_sweep_gamma(
  data = gamma_sweep,
  metric_name = 'network_diameter',
  metric_label = 'Network diameter',
  pal = gamma_pal
)

gg_shortest_path_gamma <- plot_density_sweep_gamma(
  data = gamma_sweep,
  metric_name = 'network_avg_shortest_path',
  metric_label = 'Avg. shortest path',
  pal = gamma_pal
)

gg_clustering_gamma <- plot_density_sweep_gamma(
  data = gamma_sweep,
  metric_name = 'network_clustering_coef',
  metric_label = 'Clustering coefficient',
  pal = gamma_pal
)

gg_modularity_gamma <- plot_density_sweep_gamma(
  data = gamma_sweep,
  metric_name = 'network_modularity',
  metric_label = 'Modularity',
  pal = gamma_pal
)

gg_assortativity_gamma <- plot_density_sweep_gamma(
  data = gamma_sweep,
  metric_name = 'network_assortativity',
  metric_label = 'Assortativity',
  pal = gamma_pal
)

# Plot full grid
gg_density_gamma_grid <-
  (
    gg_density_gamma + gg_diameter_gamma +
      gg_shortest_path_gamma + gg_clustering_gamma +
      gg_modularity_gamma + gg_assortativity_gamma
  ) +
  plot_layout(ncol = 2, guides = 'collect')

gg_density_gamma_grid
ggsave(
  gg_density_gamma_grid,
  filename = 'output/suppl_network_analysis/gamma_sweep.pdf',
  width    = 115,
  height   = 135,
  units    = 'mm',
  dpi      = 400
)


##########################
# PLOT: Rescaled clustering and modularity, as insets
##########################
# Each curve runs from 1 at the low-density plateau to 0 at the high-density plateau,
# so the position and width of the crossover can be compared across gamma
gamma_normalized <-
  gamma_sweep %>%
  filter(metric %in% c('network_clustering_coef', 'network_modularity')) %>%
  group_by(gamma, metric) %>%
  arrange(population_density, .by_group = TRUE) %>%
  # `mean` is a column here, so the averaging function is qualified
  mutate(
    low_plateau  = base::mean(head(mean, plateau_densities)),
    high_plateau = base::mean(tail(mean, plateau_densities)),
    normalized = (mean - high_plateau) / (low_plateau - high_plateau)
  ) %>%
  ungroup()


# Custom function to plot one rescaled metric, styled to match the interaction radius
# inset in plot_supplemental_network_analysis.R so it can sit inside its parent panel
plot_normalized_inset_gamma <- function(data, metric_name, pal) {
  gg_inset <-
    data %>%
    filter(metric == metric_name) %>%
    ggplot(., aes(x=population_density, y=normalized, color=gamma)) +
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
      name = gamma_legend,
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


gg_clustering_inset <- plot_normalized_inset_gamma(
  data = gamma_normalized,
  metric_name = 'network_clustering_coef',
  pal = gamma_pal
)

gg_clustering_inset
ggsave(
  gg_clustering_inset,
  filename = 'output/suppl_network_analysis/gamma_sweep_clustering_inset.pdf',
  width    = 22,
  height   = 22,
  units    = 'mm',
  dpi      = 400
)


gg_modularity_inset <- plot_normalized_inset_gamma(
  data = gamma_normalized,
  metric_name = 'network_modularity',
  pal = gamma_pal
)

gg_modularity_inset
ggsave(
  gg_modularity_inset,
  filename = 'output/suppl_network_analysis/gamma_sweep_modularity_inset.pdf',
  width    = 22,
  height   = 22,
  units    = 'mm',
  dpi      = 400
)

