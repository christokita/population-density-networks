###################################################
#
# Network structure under triadic closure
#
# Control run for reviewer comment R2.4. The main model has no friend-of-friend
# mechanism, so clustering can only come from spatial proximity, and the concern
# is that the decline in clustering and modularity with density is therefore
# partly built in. Here each round is, with probability p, a closure attempt,
# which builds triangles regardless of distance.
#
# Two closure rules are run. "shared" is the standard formulation and the headline
# control: it picks a random friend and then a random friend of theirs, so
# individuals sharing many friends with the focal individual come up more often.
# "uniform" is the variant, drawing the partner evenly from every friend of a
# friend. Each rule gets its own figure; the shared one keeps the unsuffixed file
# names, and every uniform output is labelled _uniform.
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

# Closure rules to process, headline first
closure_rules <- c("shared", "uniform")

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
# The standard rule is what the SI figure shows, so it takes the plain file names and the
# uniform variant is named explicitly wherever it appears
rule_suffix <- function(closure_rule) {
  ifelse(closure_rule == "shared", "", paste0("_", closure_rule))
}

# Baseline is the mu_c = 50 slice of the main sweep, i.e. the Fig. 2 parameters. It was run
# before closure existed, so it carries none of the closure bookkeeping columns and serves
# as the p = 0 line under either rule
baseline_closure <-
  read.csv('data_derived/full_parameter_sweep_results.csv') %>%
  filter(k_cap_mean == 50) %>%
  mutate(p_closure = 0, share_ties_from_closure = 0)

# bind_rows rather than rbind: the closure runs carry extra bookkeeping columns
# (closure attempts, fallbacks, ties by source) that the baseline has no counterpart for
load_closure_runs <- function(closure_rule) {
  closure_runs <- baseline_closure
  for (p_closure in setdiff(closure_levels, "0")) {
    path <- sprintf(
      'data_derived/sensitivity_analysis/select_density_results_pclosure%s%s.csv',
      p_closure, rule_suffix(closure_rule)
    )
    closure_runs <- bind_rows(closure_runs, read.csv(path))
  }
  closure_runs <- closure_runs %>% mutate(p_closure = factor(p_closure, levels = closure_levels))
  return(closure_runs)
}

summarise_closure_sweep <- function(closure_runs) {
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
  return(closure_sweep)
}


##########################
# Crossover helpers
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


##########################
# Plot helpers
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


##########################
# Stats and figures, one rule at a time
##########################
build_closure_outputs <- function(closure_rule) {
  cat("\n\n==================== closure rule:", closure_rule, "====================\n")
  closure_runs <- load_closure_runs(closure_rule)
  closure_sweep <- summarise_closure_sweep(closure_runs)

  # STAT: Run integrity and connectivity
  cat("\n-- run integrity --\n")
  print(as.data.frame(
    closure_runs %>%
      group_by(p_closure) %>%
      summarise(
        runs = n(),
        densities = n_distinct(population_density),
        replicates_per_density = n_distinct(replicate),
        # Written out by pandas, so this arrives as "True"/"False" rather than logical
        share_connected = mean(network_is_connected == "True"),
        max_components = max(network_num_components),
        .groups = "drop"
      )
  ))

  # STAT: How much of each network the closure mechanism built. p is the share of eligible
  # rounds, not of ties, so the realized share is what says how hard the mechanism worked
  cat("\n-- share of ties formed by closure --\n")
  print(as.data.frame(
    closure_runs %>%
      group_by(p_closure, population_density) %>%
      summarise(share = round(mean(share_ties_from_closure), 3), .groups = "drop") %>%
      spread(p_closure, share)
  ))

  # STAT: Plateau levels and the size of the decline. `mean` is a column here, so the
  # averaging function is qualified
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
    filter(metric %in% names(metric_labels)) %>%
    arrange(metric, p_closure)

  cat("\n-- plateau levels and change --\n")
  print(as.data.frame(plateau_levels %>% mutate(across(where(is.numeric), ~ round(.x, 4)))))

  cat("\n-- share of the baseline decline left standing --\n")
  print(as.data.frame(
    plateau_levels %>%
      select(metric, p_closure, change) %>%
      spread(p_closure, change) %>%
      mutate(across(all_of(setdiff(closure_levels, "0")), ~ round(.x / `0`, 3)))
  ))

  # STAT: Crossover locations and widths
  crossover_edges <-
    lapply(crossover_metrics, function(metric_name) find_edges(closure_sweep, metric_name)) %>%
    bind_rows()

  cat("\n-- crossover midpoint and width, in decades --\n")
  print(as.data.frame(
    crossover_edges %>%
      select(metric, p_closure, target, log_density) %>%
      spread(target, log_density) %>%
      mutate(
        midpoint_log_density = round(`0.5`, 3),
        width_decades = round(`0.1` - `0.9`, 3)
      ) %>%
      select(metric, p_closure, midpoint_log_density, width_decades)
  ))

  # PLOT: six panels, one line per closure probability
  metric_plots <- lapply(names(metric_labels), function(metric_name) {
    plot_density_sweep_closure(
      data = closure_sweep,
      metric_name = metric_name,
      metric_label = metric_labels[[metric_name]],
      pal = closure_pal
    )
  })

  gg_density_closure_grid <-
    wrap_plots(metric_plots) +
    plot_layout(ncol = 2, guides = 'collect')

  ggsave(
    gg_density_closure_grid,
    filename = sprintf(
      'output/suppl_network_analysis/triadic_closure%s_sweep.pdf',
      rule_suffix(closure_rule)
    ),
    width    = 115,
    height   = 135,
    units    = 'mm',
    dpi      = 400
  )

  # PLOT: rescaled clustering and modularity, as insets. Each curve runs from 1 at the
  # low-density plateau to 0 at the high-density plateau, so the position and width of
  # the crossover can be compared across closure levels
  closure_normalized <-
    closure_sweep %>%
    filter(metric %in% c('network_clustering_coef', 'network_modularity')) %>%
    group_by(metric) %>%
    group_modify(~ normalize_curve(.x)) %>%
    ungroup()

  for (metric_name in c('network_clustering_coef', 'network_modularity')) {
    inset_label <- ifelse(metric_name == 'network_clustering_coef', 'clustering', 'modularity')
    ggsave(
      plot_normalized_inset_closure(closure_normalized, metric_name, closure_pal),
      filename = sprintf(
        'output/suppl_network_analysis/triadic_closure%s_sweep_%s_inset.pdf',
        rule_suffix(closure_rule), inset_label
      ),
      width    = 22,
      height   = 22,
      units    = 'mm',
      dpi      = 400
    )
  }

  return(plateau_levels %>% mutate(closure_rule = closure_rule))
}


all_plateaus <- bind_rows(lapply(closure_rules, build_closure_outputs))


##########################
# STAT: The two rules side by side
##########################
# The question the second rule answers: does the decline survive the closure rule that
# builds triangles most efficiently, not just the conservative one
cat("\n\n==================== uniform vs shared ====================\n")
print(as.data.frame(
  all_plateaus %>%
    filter(metric %in% c('network_clustering_coef', 'network_modularity')) %>%
    select(metric, closure_rule, p_closure, low_plateau, high_plateau, change) %>%
    mutate(across(where(is.numeric), ~ round(.x, 4))) %>%
    arrange(metric, p_closure, closure_rule)
))
