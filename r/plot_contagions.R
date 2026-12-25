###################################################
#
# Plotting results of contagions on simulated networks
#
###################################################

require(dplyr)
require(tidyr)
require(ggplot2)
require(scales)
require(viridisLite)
require(patchwork)
require(brms)
source("_plot_themes/theme_ctokita.R")


##########################
# Define plot features
##########################
heat_map_pal <-  rocket(9)
plot_pal <- heat_map_pal[5]

plot_pal <- "#96939B"

qual_pal <- mako(9)
low_pal <- qual_pal[7]
high_pal <- qual_pal[4]


##########################
# Load contagion simulation data
##########################
# Contagion summary data
complex_contagion_data <- read.csv('data_derived/contagion_complex_results.csv') %>% 
  mutate(reached_majority_spread = as.logical(reached_majority_spread))
simple_contagion_data <- read.csv('data_derived/contagion_simple_results.csv') %>% 
  mutate(reached_majority_spread = as.logical(reached_majority_spread))

# Example contagion timeseries data
simple_contagion_timeseries <- read.csv('data_derived/contagion_timeseries_simple.csv') %>% 
  mutate(
    simulation_id = paste(population_density, network_replicate, contagion_replicate, sep = "_"),
    network_id = paste(population_density, network_replicate, sep = "_")
  ) %>% 
  mutate(
    population_density = gsub("1e-04", "0.0001", population_density),
    population_density = gsub("10000", "10,000", population_density),
  )

complex_contagion_timeseries <- read.csv('data_derived/contagion_timeseries_complex.csv') %>% 
  mutate(
    simulation_id = paste(population_density, network_replicate, contagion_replicate, sep = "_"),
    network_id = paste(population_density, network_replicate, sep = "_")
  ) %>% 
  mutate(
    population_density = gsub("1e-04", "0.0001", population_density),
    population_density = gsub("10000", "10,000", population_density),
  )

##########################
# Assess within vs between network variation
# (Helpful for determining if we need more replicates of networks/contagions)
##########################
# Simple contagion
simple_variance_decomp <- 
  simple_contagion_data %>%
  # Format data
  select(-contagion_type, -k_cap_mean, -k_cap_sd, -contagion_replicate) %>% 
  select(-reached_majority_spread, -final_infected_fraction) %>% 
  gather("metric", "value", -population_density, -network_replicate) %>% 
  # Within network variation
  group_by(population_density, metric, network_replicate) %>%
  summarise(
    mean_outcome = mean(value, na.rm = TRUE),
    var_within = var(value, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  # Between network variation
  group_by(population_density, metric) %>%
  summarise(
    within_network_var = mean(var_within, na.rm = TRUE),
    between_network_var = var(mean_outcome, na.rm = TRUE),
    total_var = within_network_var + between_network_var,
    frac_between = between_network_var / (within_network_var + between_network_var),
    frac_within = within_network_var / (within_network_var + between_network_var),
    .groups = "drop"
  ) %>% 
  arrange(metric, population_density)

# Complex contagion
complex_variance_decomp <- 
  complex_contagion_data %>%
  # Format data
  select(-contagion_type, -k_cap_mean, -k_cap_sd, -contagion_replicate) %>% 
  gather("metric", "value", -population_density, -network_replicate) %>% 
  # Within network variation
  group_by(population_density, metric, network_replicate) %>%
  summarise(
    mean_outcome = mean(value, na.rm = TRUE),
    var_within = var(value, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  # Between network variation
  group_by(population_density, metric) %>%
  summarise(
    within_network_var = mean(var_within, na.rm = TRUE),
    between_network_var = var(mean_outcome, na.rm = TRUE),
    total_var = within_network_var + between_network_var,
    frac_between = between_network_var / (within_network_var + between_network_var),
    frac_within = within_network_var / (within_network_var + between_network_var),
    .groups = "drop"
  ) %>% 
  arrange(metric, population_density)


##########################
# PLOT: Percent of network "infected"
##########################
# Complex Contagion
complex_final_fraction <- 
  complex_contagion_data %>% 
  group_by(population_density) %>% 
  summarise(
    mean = mean(final_infected_fraction),
    sd = sd(final_infected_fraction)
  ) %>% 
  mutate(
    lower = mean - sd/sqrt(nrow(.)),
    upper = mean + sd/sqrt(nrow(.))
  )

gg_percent_complex <- ggplot(complex_final_fraction, aes(x = population_density, y = mean)) +
  geom_ribbon(aes(ymin = lower, ymax = upper), color = NA, alpha = 0.25, fill = plot_pal) +
  geom_line(linewidth = 0.6, color = plot_pal) +
  geom_point(stroke = 0, size = 2, color = plot_pal) +
  scale_x_log10(
    breaks = 10**seq(-4, 4, 2),
    expand = c(0, 0),
    labels = trans_format("log10", math_format(10^.x))
  ) +
  scale_y_continuous(
    expand = c(0, 0),
    labels = scales::percent,
  ) +
  coord_cartesian(clip = "off") +
  labs(
    x = expression("Population density, " * delta * italic(r)^2),
    y = "% of network infected"
  ) +
  theme_ctokita()

gg_percent_complex
ggsave(
  gg_percent_complex,
  filename = 'output/contagion_complex_percent_infected.pdf',
  width = 45,
  height = 45,
  units = 'mm',
  dpi = 400
)


##########################
# PLOT: Time to majority infection
##########################
# Simple Contagion
simple_time_majority <- 
  simple_contagion_data %>% 
  # Average within network to control for contagion replicates
  group_by(population_density, network_replicate) %>% 
  summarise(
    time_to_majority = mean(time_to_majority, na.rm = TRUE),
    .groups = "drop"
  ) %>% 
  # Now calculate across networks
  group_by(population_density) %>% 
  summarise(
    mean = mean(time_to_majority, na.rm = TRUE),
    sd = sd(time_to_majority, na.rm = TRUE)
  ) %>% 
  mutate(
    lower = mean - sd,
    upper = mean + sd
  )

gg_time_simple <- ggplot(simple_time_majority, aes(x = population_density, y = mean)) +
  geom_ribbon(aes(ymin = lower, ymax = upper), color = NA, alpha = 0.25, fill = plot_pal) +
  geom_line(linewidth = 0.6, color = plot_pal) +
  geom_point(stroke = 0, size = 2, color = plot_pal) +
  scale_x_log10(
    breaks = 10**seq(-4, 4, 2),
    expand = c(0, 0),
    labels = trans_format("log10", math_format(10^.x))
  ) +
  scale_y_continuous(
    expand = c(0, 0),
  ) +
  coord_cartesian(clip = "off") +
  labs(
    x = expression("Population density, " * delta * italic(r)^2),
    y = "Time to reach majority"
  ) +
  theme_ctokita()

gg_time_simple
ggsave(
  gg_time_simple,
  filename = 'output/contagion_simple_majority_time.pdf',
  width = 45,
  height = 45,
  units = 'mm',
  dpi = 400
)


# Complex Contagion
complex_time_majority <- 
  complex_contagion_data %>% 
  # Average within network to control for contagion replicates
  group_by(population_density, network_replicate) %>% 
  summarise(
    time_to_majority = mean(time_to_majority, na.rm = TRUE),
    .groups = "drop"
  ) %>% 
  # Now calculate across networks
  group_by(population_density) %>% 
  summarise(
    mean = mean(time_to_majority, na.rm = TRUE),
    sd = sd(time_to_majority, na.rm = TRUE)
  ) %>% 
  mutate(
    lower = mean - sd,
    upper = mean + sd
  )

gg_time_complex <- ggplot(complex_time_majority, aes(x = population_density, y = mean)) +
  geom_ribbon(aes(ymin = lower, ymax = upper), color = NA, alpha = 0.25, fill = plot_pal) +
  geom_line(linewidth = 0.6, color = plot_pal) +
  geom_point(stroke = 0, size = 2, color = plot_pal) +
  scale_x_log10(
    breaks = 10**seq(-4, 4, 2),
    expand = c(0, 0),
    labels = trans_format("log10", math_format(10^.x))
  ) +
  scale_y_continuous(
    expand = c(0, 0)
  ) +
  coord_cartesian(clip = "off") +
  labs(
    x = expression("Population density, " * delta * italic(r)^2),
    y = "Time to reach majority"
  ) +
  theme_ctokita()

gg_time_complex
ggsave(
  gg_time_complex,
  filename = 'output/contagion_complex_majority_time.pdf',
  width = 45,
  height = 45,
  units = 'mm',
  dpi = 400
)


##########################
# PLOT: Probability of majority spread
##########################
# Simple Contagion
simple_reached_majority <- 
  simple_contagion_data %>% 
  # Average within network to control for contagion replicates
  group_by(population_density, network_replicate) %>% 
  summarise(
    reached_majority_spread = mean(reached_majority_spread),
    .groups = "drop"
  ) %>% 
  # Now calculate across networks
  group_by(population_density) %>% 
  summarise(
    mean = mean(reached_majority_spread, na.rm = TRUE),
    sd = sd(reached_majority_spread, na.rm = TRUE)
  ) %>% 
  mutate(
    lower = mean - sd,
    upper = mean + sd
  )

gg_majority_simple <- ggplot(simple_reached_majority, aes(x = population_density, y = mean)) +
  geom_ribbon(aes(ymin = lower, ymax = upper), color = NA, alpha = 0.25, fill = plot_pal) +
  geom_line(linewidth = 0.6, color = plot_pal) +
  geom_point(stroke = 0, size = 2, color = plot_pal) +
  scale_x_log10(
    breaks = 10**seq(-4, 4, 2),
    expand = c(0, 0),
    labels = trans_format("log10", math_format(10^.x))
  ) +
  scale_y_continuous(
    expand = c(0, 0),
    limits = c(0, 1),
    labels = scales::percent
  ) +
  coord_cartesian(clip = "off") +
  labs(
    x = expression("Population density, " * delta * italic(r)^2),
    y = "Reached majority of individuals"
  ) +
  theme_ctokita()

gg_majority_simple
ggsave(
  gg_majority_simple,
  filename = 'output/contagion_simple_majority_spread.pdf',
  width = 45,
  height = 45,
  units = 'mm',
  dpi = 400
)


# Complex Contagion
complex_reached_majority <- 
  complex_contagion_data %>% 
  # Average within network to control for contagion replicates
  group_by(population_density, network_replicate) %>% 
  summarise(
    reached_majority_spread = mean(reached_majority_spread),
    .groups = "drop"
  ) %>% 
  # Now calculate across networks
  group_by(population_density) %>% 
  summarise(
    mean = mean(reached_majority_spread, na.rm = TRUE),
    sd = sd(reached_majority_spread, na.rm = TRUE)
  ) %>% 
  mutate(
    lower = mean - sd,
    upper = mean + sd
  )

gg_majority_complex <- ggplot(complex_reached_majority, aes(x = population_density, y = mean)) +
  geom_ribbon(aes(ymin = lower, ymax = upper), color = NA, alpha = 0.25, fill = plot_pal) +
  geom_line(linewidth = 0.6, color = plot_pal) +
  geom_point(stroke = 0, size = 2, color = plot_pal) +
  scale_x_log10(
    breaks = 10**seq(-4, 4, 2),
    expand = c(0, 0),
    labels = trans_format("log10", math_format(10^.x))
  ) +
  scale_y_continuous(
    expand = c(0, 0),
    labels = scales::percent,,
  ) +
  coord_cartesian(clip = "off") +
  labs(
    x = expression("Population density, " * delta * italic(r)^2),
    y = "Reached majority of individuals"
  ) +
  theme_ctokita()

gg_majority_complex
ggsave(
  gg_majority_complex,
  filename = 'output/contagion_complex_majority_spread.pdf',
  width = 45,
  height = 45,
  units = 'mm',
  dpi = 400
)


##########################
# PLOT: Example timeseries of contagion spread
##########################
# Simple contagion
averaged_network_simple_timeseries <- simple_contagion_timeseries %>% 
  group_by(network_id, population_density, network_replicate, time) %>% 
  summarise(pct_infected = mean(pct_infected))

overall_average_simple <- simple_contagion_timeseries %>% 
  group_by(population_density, time) %>% 
  summarise(pct_infected = mean(pct_infected))

gg_timeseries_simple <- ggplot() +
  geom_line(
    data = averaged_network_simple_timeseries, 
    aes(x = time, y = pct_infected, group = network_id, color = population_density),
    linewidth = 0.15,
    alpha = 0.15
    ) +
  geom_line(
    data = overall_average_simple,
    aes(x = time, y = pct_infected, color = population_density),
    linewidth = 0.6
  ) +
  scale_x_continuous(
    limits = c(0, 50),
    expand = c(0, 0)
  ) +
  scale_y_continuous(
    limits = c(0, 1),
    expand = c(0, 0),
    labels = scales::percent
  ) +
  scale_color_manual(
    name = "Population\ndensity",
    values = c(low_pal, high_pal)
  ) +
  labs(
    x = "Time step",
    y = "Population infected (%)"
  ) +
  theme_ctokita(color_bar = FALSE) +
  theme(
    legend.position = c(0.8, 0.25),
    aspect.ratio = 0.5
  )

gg_timeseries_simple
ggsave(
  gg_timeseries_simple,
  filename = 'output/contagion_simple_timeseries.pdf',
  width = 90,
  height = 45,
  units = 'mm',
  dpi = 400
)

# Complex contagion
averaged_network_complex_timeseries <- complex_contagion_timeseries %>% 
  group_by(network_id, population_density, network_replicate, time) %>% 
  summarise(pct_infected = mean(pct_infected))

overall_average_complex <- complex_contagion_timeseries %>% 
  group_by(population_density, time) %>% 
  summarise(pct_infected = mean(pct_infected))

gg_timeseries_complex <- ggplot() +
  geom_line(
    data = averaged_network_complex_timeseries, 
    aes(x = time, y = pct_infected, group = network_id, color = population_density),
    linewidth = 0.15,
    alpha = 0.15
  ) +
  geom_line(
    data = overall_average_complex,
    aes(x = time, y = pct_infected, color = population_density),
    linewidth = 0.6
  ) +
  scale_x_continuous(
    limits = c(0, 50),
    expand = c(0, 0)
  ) +
  scale_y_continuous(
    limits = c(0, 0.701),
    breaks = seq(0, 1, 0.1),
    expand = c(0, 0),
    labels = scales::percent
  ) +
  scale_color_manual(
    name = "Population\ndensity",
    values = c(low_pal, high_pal)
  ) +
  labs(
    x = "Time step",
    y = "Population infected (%)"
  ) +
  theme_ctokita(color_bar = FALSE) +
  theme(
    legend.position = c(0.8, 0.25),
    aspect.ratio = 0.5,
  )

gg_timeseries_complex
ggsave(
  gg_timeseries_complex,
  filename = 'output/contagion_complex_timeseries.pdf',
  width = 90,
  height = 45,
  units = 'mm',
  dpi = 400
)


##########################
# ANALYSIS: Effect sizes at exemplar densities
##########################
# Set analysis parameteres
exemplar_densities <- c(low = 1e-4, high = 1e4)
fit_dir <- 'data_derived/contagion_effect_size_fits'

rel_threshold <- 0.05 # Thresholds for a meaningful effect: 5% relative change
pp_threshold <- 0.05 #  Thresholds for a meaningful effect: 5 percentage points for share of runs reaching majority

# Run-level data at the exemplar densities
exemplar_runs <-
  bind_rows(simple_contagion_data, complex_contagion_data) %>%
  filter(population_density %in% exemplar_densities) %>%
  mutate(
    density = factor(names(exemplar_densities)[match(population_density, exemplar_densities)], levels = c("low", "high")),
    network_id = paste(density, network_replicate, sep = "_"),
    reached_majority_spread = as.integer(reached_majority_spread)
  )

# Model specifications: one per claim, with a random intercept per network
effect_models <- list(
  simple_time_to_majority = list(
    data = exemplar_runs %>% filter(contagion_type == "simple"),
    formula = bf(time_to_majority ~ density + (1 | gr(network_id, by = density)), sigma ~ density),
    family = lognormal(),
    threshold = rel_threshold,
    threshold_scale = "pct"
  ),
  complex_time_to_majority = list(
    data = exemplar_runs %>% filter(contagion_type == "complex", !is.na(time_to_majority)), # runs that reached majority
    formula = bf(time_to_majority ~ density + (1 | gr(network_id, by = density)), sigma ~ density),
    family = lognormal(),
    threshold = rel_threshold,
    threshold_scale = "pct"
  ),
  complex_max_slope = list(
    data = exemplar_runs %>% filter(contagion_type == "complex"),
    formula = bf(max_slope ~ density + (1 | gr(network_id, by = density)), sigma ~ density),
    family = lognormal(),
    threshold = rel_threshold,
    threshold_scale = "pct"
  ),
  complex_final_infected_fraction = list(
    data = exemplar_runs %>% filter(contagion_type == "complex"),
    formula = bf(final_infected_fraction ~ density + (1 | gr(network_id, by = density)), phi ~ density),
    family = Beta(),
    threshold = rel_threshold,
    threshold_scale = "pct"
  ),
  complex_reached_majority_spread = list(
    data = exemplar_runs %>% filter(contagion_type == "complex"),
    formula = bf(reached_majority_spread ~ density + (1 | gr(network_id, by = density))),
    family = bernoulli(),
    threshold = pp_threshold,
    threshold_scale = "diff"
  )
)

# Fit (cached to disk; refits only when the data or model change)
effect_fits <- lapply(names(effect_models), function(name) {
  spec <- effect_models[[name]]
  brm(
    spec$formula,
    data = spec$data,
    family = spec$family,
    prior = prior(normal(0, 1), class = "b"),
    chains = 4,
    cores = 4,
    iter = 2000,
    seed = 323,
    file = file.path(fit_dir, name),
    file_refit = "on_change"
  )
})
names(effect_fits) <- names(effect_models)

# Population-average mean at each density, per posterior draw (averaging over networks)
marginal_means <- function(fit) {
  draws <- as_draws_df(fit)
  sd_low <- draws[["sd_network_id__Intercept:densitylow"]]
  sd_high <- draws[["sd_network_id__Intercept:densityhigh"]]
  eta_low <- draws$b_Intercept
  eta_high <- draws$b_Intercept + draws$b_densityhigh
  if (family(fit)$family == "lognormal") {
    sigma_low <- exp(draws$b_sigma_Intercept)
    sigma_high <- exp(draws$b_sigma_Intercept + draws$b_sigma_densityhigh)
    list(
      low = exp(eta_low + sd_low^2 / 2 + sigma_low^2 / 2),
      high = exp(eta_high + sd_high^2 / 2 + sigma_high^2 / 2)
    )
  } else {
    # Logit link: integrate the network intercept over a fixed normal grid
    z <- qnorm(ppoints(200))
    list(
      low = rowMeans(plogis(eta_low + outer(sd_low, z))),
      high = rowMeans(plogis(eta_high + outer(sd_high, z)))
    )
  }
}

# Summarise the effect (high vs low) and the probabilities that it is in a direction, beyond the threshold, or negligible
summarise_effect <- function(fit, threshold, threshold_scale) {
  means <- marginal_means(fit)
  diff <- means$high - means$low
  pct <- diff / means$low
  effect <- if (threshold_scale == "pct") pct else diff
  direction <- sign(median(effect))
  data.frame(
    n_runs = nobs(fit),
    mean_low = median(means$low),
    mean_high = median(means$high),
    diff = median(diff),
    diff_lower = quantile(diff, 0.025, names = FALSE),
    diff_upper = quantile(diff, 0.975, names = FALSE),
    pct_change = median(pct),
    pct_lower = quantile(pct, 0.025, names = FALSE),
    pct_upper = quantile(pct, 0.975, names = FALSE),
    threshold = threshold,
    threshold_scale = threshold_scale,
    p_direction = mean(sign(effect) == direction),
    p_beyond_threshold = mean(direction * effect > threshold),
    p_negligible = mean(abs(effect) < threshold),
    max_rhat = max(rhat(fit), na.rm = TRUE),
    min_ess_bulk = min(posterior::summarise_draws(as_draws_df(fit), "ess_bulk")$ess_bulk, na.rm = TRUE),
    divergences = sum(nuts_params(fit) %>% filter(Parameter == "divergent__") %>% pull(Value))
  )
}

contagion_effect_sizes <-
  lapply(names(effect_fits), function(name) {
    spec <- effect_models[[name]]
    cbind(model = name, summarise_effect(effect_fits[[name]], spec$threshold, spec$threshold_scale))
  }) %>%
  bind_rows()

print(contagion_effect_sizes, digits = 3)
write.csv(contagion_effect_sizes, 'output/contagion_effect_sizes.csv', row.names = FALSE)
