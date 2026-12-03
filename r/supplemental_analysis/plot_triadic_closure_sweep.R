###################################################
#
# Network structure under triadic closure
#
# Control run for reviewer comment R2.4. The main model has no friend-of-friend
# mechanism, so clustering can only come from spatial proximity, and the concern
# is that the decline in clustering and modularity with density is therefore
# partly built in. Here each round is, with probability p, a closure attempt:
# the partner is drawn uniformly from the friends of the focal individual's
# friends, which builds triangles regardless of distance. We ask whether the
# decline survives, how much of it is left, and whether it still sits near
# delta r^2 = 1.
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
closure_levels <- c("0", "0.1", "0.3", "0.5")

# One sequential ramp, light to dark as closure strengthens, dropping the palest and
# darkest ends of rocket so that every line stays legible against white. Same
# construction as the population size sweep in plot_population_size_network_metrics.R,
# which spells it out as rev(rocket(6)[2:5]) for its four levels. The baseline sits at
# the light end rather than taking the main-sweep colour, because here it is the smallest
# value of an ordered parameter and not the middle one
closure_pal <- setNames(
  rev(rocket(length(closure_levels) + 2)[1 + seq_along(closure_levels)]),
  closure_levels
)

# Plotmath, because the default PDF device drops a Greek letter typed as a plain string
closure_legend <- expression("Triadic closure, " * italic(p))

# Densities averaged at each end of the sweep to define a plateau
plateau_densities <- 3


##########################
# Load simulation sweeps
##########################
# Baseline is the mu_c = 50 slice of the main sweep, i.e. the Fig. 2 parameters. It was
# run before closure existed, so it carries none of the closure bookkeeping columns
baseline_closure <-
  read.csv('data_derived/full_parameter_sweep_results.csv') %>%
  filter(k_cap_mean == 50) %>%
  mutate(
    p_closure = 0,
    share_ties_from_closure = 0
  )

closure_weak   <- read.csv('data_derived/sensitivity_analysis/select_density_results_pclosure0.1.csv')
closure_medium <- read.csv('data_derived/sensitivity_analysis/select_density_results_pclosure0.3.csv')
closure_strong <- read.csv('data_derived/sensitivity_analysis/select_density_results_pclosure0.5.csv')

# bind_rows rather than rbind: the closure runs carry extra bookkeeping columns
# (closure attempts, fallbacks, ties by source) that the baseline has no counterpart for
closure_runs <-
  baseline_closure %>%
  bind_rows(closure_weak) %>%
  bind_rows(closure_medium) %>%
  bind_rows(closure_strong) %>%
  mutate(p_closure = factor(p_closure, levels = closure_levels))

closure_sweep <-
  closure_runs %>%
  select(p_closure, radius, population_density, network_density:network_assortativity, -network_is_connected) %>%
  gather('metric', 'value', -p_closure, -radius, -population_density) %>%
  group_by(p_closure, radius, population_density, metric) %>%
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
# STAT: Run integrity and connectivity
##########################
run_integrity <-
  closure_runs %>%
  group_by(p_closure) %>%
  summarise(
    runs = n(),
    densities = n_distinct(population_density),
    replicates_per_density = n_distinct(replicate),
    simulation_rounds = first(simulation_rounds),
    # Written out by pandas, so this arrives as "True"/"False" rather than logical
    share_connected = mean(network_is_connected == "True"),
    max_components = max(network_num_components),
    assortativity_na = sum(is.na(network_assortativity)),
    .groups = "drop"
  )

print(as.data.frame(run_integrity))


##########################
# STAT: How much of each network the closure mechanism built
##########################
# p is the share of eligible rounds, not of ties, so the realized share is what
# says how hard the mechanism actually worked at each density
closure_share <-
  closure_runs %>%
  group_by(p_closure, population_density) %>%
  summarise(
    share_ties_from_closure = mean(share_ties_from_closure),
    .groups = "drop"
  ) %>%
  spread(p_closure, share_ties_from_closure)

print(as.data.frame(closure_share))


##########################
# STAT: Plateau levels and the size of the decline
##########################
# `mean` is a column here, so the averaging function is qualified
plateau_levels <-
  closure_sweep %>%
  group_by(p_closure, metric) %>%
  arrange(population_density, .by_group = TRUE) %>%
  summarise(
    low_plateau  = base::mean(head(mean, plateau_densities)),
    high_plateau = base::mean(tail(mean, plateau_densities)),
    change       = low_plateau - high_plateau,
    .groups = "drop"
  ) %>%
  arrange(metric, p_closure)

print(as.data.frame(plateau_levels))

# How much of the baseline decline each closure level leaves standing
change_vs_baseline <-
  plateau_levels %>%
  select(metric, p_closure, change) %>%
  spread(p_closure, change) %>%
  mutate(
    share_left_p0.1 = `0.1` / `0`,
    share_left_p0.3 = `0.3` / `0`,
    share_left_p0.5 = `0.5` / `0`
  )

print(as.data.frame(change_vs_baseline))


##########################
# STAT: Crossover locations and widths
##########################
# Same method as r/supplemental_analysis/plot_population_size_network_metrics.R,
# which carries the general (bootstrapped) version of these helpers. Curves run
# from 1 at the low-density plateau to 0 at the high-density plateau.
normalize_curve <- function(metric_summary) {
  normalized <-
    metric_summary %>%
    group_by(p_closure) %>%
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
    group_by(p_closure) %>%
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
  lapply(crossover_metrics, function(metric_name) find_edges(closure_sweep, metric_name)) %>%
  bind_rows() %>%
  select(metric, p_closure, target, log_density, density)

print(as.data.frame(crossover_edges))

# Width of the crossover, onset to completion, and where its midpoint sits
crossover_width <-
  crossover_edges %>%
  select(metric, p_closure, target, log_density) %>%
  spread(target, log_density) %>%
  mutate(
    midpoint_log_density = `0.5`,
    width_decades = `0.1` - `0.9`
  ) %>%
  select(metric, p_closure, midpoint_log_density, width_decades)

print(as.data.frame(crossover_width))


##########################
# STAT: The clustering floor
##########################
# How far closure lifts the high-density end above the baseline, and how much of
# the baseline's decline is left once that floor is in place
clustering_floor <-
  plateau_levels %>%
  filter(metric == 'network_clustering_coef') %>%
  select(p_closure, low_plateau, high_plateau, change) %>%
  mutate(
    floor_above_baseline = high_plateau - high_plateau[p_closure == "0"],
    low_below_baseline   = low_plateau - low_plateau[p_closure == "0"],
    share_of_baseline_change = change / change[p_closure == "0"]
  )

print(as.data.frame(clustering_floor))


##########################
# PLOT: Network metrics under different closure probabilities
##########################
# Custom function to plot the metric of choice, one line per closure probability
plot_density_sweep_closure <- function(data, metric_name, metric_label, pal) {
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
    ggplot(data, aes(x=population_density, y=mean, color = p_closure, fill = p_closure, group = p_closure)) +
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
      name = closure_legend,
      values = pal
    ) +
    scale_fill_manual(
      name = closure_legend,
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
gg_density_closure <- plot_density_sweep_closure(
  data = closure_sweep,
  metric_name = 'network_density',
  metric_label = 'Network density',
  pal = closure_pal
)

gg_diameter_closure <- plot_density_sweep_closure(
  data = closure_sweep,
  metric_name = 'network_diameter',
  metric_label = 'Network diameter',
  pal = closure_pal
)

gg_shortest_path_closure <- plot_density_sweep_closure(
  data = closure_sweep,
  metric_name = 'network_avg_shortest_path',
  metric_label = 'Avg. shortest path',
  pal = closure_pal
)

gg_clustering_closure <- plot_density_sweep_closure(
  data = closure_sweep,
  metric_name = 'network_clustering_coef',
  metric_label = 'Clustering coefficient',
  pal = closure_pal
)

gg_modularity_closure <- plot_density_sweep_closure(
  data = closure_sweep,
  metric_name = 'network_modularity',
  metric_label = 'Modularity',
  pal = closure_pal
)

gg_assortativity_closure <- plot_density_sweep_closure(
  data = closure_sweep,
  metric_name = 'network_assortativity',
  metric_label = 'Assortativity',
  pal = closure_pal
)

# Plot full grid
gg_density_closure_grid <-
  (
    gg_density_closure + gg_diameter_closure +
      gg_shortest_path_closure + gg_clustering_closure +
      gg_modularity_closure + gg_assortativity_closure
  ) +
  plot_layout(ncol = 2, guides = 'collect')

ggsave(
  gg_density_closure_grid,
  filename = 'output/suppl_network_analysis/triadic_closure_sweep.pdf',
  width    = 115,
  height   = 135,
  units    = 'mm',
  dpi      = 400
)


##########################
# PLOT: Rescaled clustering and modularity, as insets
##########################
# Each curve runs from 1 at the low-density plateau to 0 at the high-density plateau,
# so the position and width of the crossover can be compared across closure levels
closure_normalized <-
  closure_sweep %>%
  filter(metric %in% c('network_clustering_coef', 'network_modularity')) %>%
  group_by(metric) %>%
  group_modify(~ normalize_curve(.x)) %>%
  ungroup()


# Custom function to plot one rescaled metric, styled to match the interaction radius
# inset in plot_supplemental_network_analysis.R so it can sit inside its parent panel
plot_normalized_inset_closure <- function(data, metric_name, pal) {
  gg_inset <-
    data %>%
    filter(metric == metric_name) %>%
    ggplot(., aes(x=population_density, y=norm_mean, color=p_closure)) +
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
      name = closure_legend,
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


gg_clustering_inset <- plot_normalized_inset_closure(
  data = closure_normalized,
  metric_name = 'network_clustering_coef',
  pal = closure_pal
)

ggsave(
  gg_clustering_inset,
  filename = 'output/suppl_network_analysis/triadic_closure_sweep_clustering_inset.pdf',
  width    = 22,
  height   = 22,
  units    = 'mm',
  dpi      = 400
)


gg_modularity_inset <- plot_normalized_inset_closure(
  data = closure_normalized,
  metric_name = 'network_modularity',
  pal = closure_pal
)

ggsave(
  gg_modularity_inset,
  filename = 'output/suppl_network_analysis/triadic_closure_sweep_modularity_inset.pdf',
  width    = 22,
  height   = 22,
  units    = 'mm',
  dpi      = 400
)
