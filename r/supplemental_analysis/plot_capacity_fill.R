###################################################
#
# Network structure at equal capacity fill
#
# Control run for reviewer comment R2.16. Networks fill up more at high population density,
# so here we compare low and high density when networks are equally full, to see whether
# density affects assortativity and the rich club beyond how full it lets networks get.
#
###################################################

require(dplyr)
require(tidyr)
require(ggplot2)
require(igraph)
require(scales)
require(viridisLite)
require(patchwork)
require(parallel)
require(brms)
source("_plot_themes/theme_ctokita.R")


##########################
# Define plot features
##########################
qual_pal <- mako(9)
low_pal <- qual_pal[7]
high_pal <- qual_pal[4]

density_colors <- c("low" = low_pal, "high" = high_pal)

metric_labels <- c(
  assortativity = 'Assortativity',
  rich_club     = 'Normalized rich-club coeff.'
)


##########################
# Set analysis parameters
##########################
exemplar_densities <- c(low = 1e-4, high = 1e4)

# Snapshots of each run to compare
n_individuals <- 1000
base_rounds <- n_individuals * 50 #N * mu_c
fill_levels <- c(0.5, 0.6, 0.7, 0.75, 0.8, 0.85, 0.9, 0.945) #0.945 is the high-density fill in the main results
run_lengths <- c(1, 2, 4) #in units of N * mu_c. Main results use 2

# Rich-club settings, same as the main rich-club analysis
n_null <- 25 #number of rewired null networks per observed network
swaps_per_edge <- 10 #rewiring attempts = swaps_per_edge * number of edges
min_club_size <- 10 #drop thresholds where the club is too small to be meaningful
elite_frac <- 0.1 #club size used for the summary stat (top 10% by degree)

# Differences smaller than this count as overlap: a quarter of the published rise from low to high density
overlap_thresholds <- c(assortativity = 0.015, rich_club = 0.02)

n_cores <- max(1, detectCores() - 2)


##########################
# Load simulated runs
##########################
data_dir <- 'data_derived/sensitivity_analysis/'
snapshot_file <- paste0(data_dir, 'capacity_fill_snapshots.csv')
tenths_file <- paste0(data_dir, 'capacity_fill_run_tenths.csv')

# Every tie in the order it formed, and every individual's capacity
tie_log <- read.csv(paste0(data_dir, 'capacity_fill_tie_log.csv.gz')) %>% 
  mutate(run_id = paste(population_density, replicate, sep = "_"))
individuals <- read.csv(paste0(data_dir, 'capacity_fill_individuals.csv.gz')) %>% 
  mutate(run_id = paste(population_density, replicate, sep = "_")) %>% 
  arrange(run_id, id)

# Split by run
ties_by_run <- split(tie_log, tie_log$run_id)
individuals_by_run <- split(individuals, individuals$run_id)
run_ids <- names(ties_by_run)
rm(tie_log, individuals)


##########################
# Functions to measure networks
##########################
# Function to compute the (unnormalized) rich-club coefficient across degree thresholds.
# Same function as r/supplemental_analysis/plot_supplemental_network_analysis.R
rich_club_coef <- function(g, k_values) {
  deg <- degree(g)
  edge_ends <- ends(g, E(g), names = FALSE)
  edge_min_degree <- pmin(deg[edge_ends[, 1]], deg[edge_ends[, 2]]) #edge is in club at k if both ends have degree > k
  # Counts with degree >= d (index d + 1), padded with 0 so k = max degree works
  max_d <- max(deg)
  n_ge <- c(rev(cumsum(rev(tabulate(deg + 1, nbins = max_d + 1)))), 0)
  e_ge <- c(rev(cumsum(rev(tabulate(edge_min_degree + 1, nbins = max_d + 1)))), 0)
  n_rich <- n_ge[k_values + 2] #degree > k is degree >= k + 1
  e_rich <- e_ge[k_values + 2]
  phi <- ifelse(n_rich > 1, 2 * e_rich / (n_rich * (n_rich - 1)), NA)
  return(phi)
}

# Rich-club coefficient of the top 10% by degree, relative to degree-preserving null networks (same steps as Fig. S4)
elite_rich_club <- function(g) {
  k_values <- 0:max(degree(g))
  n_rich <- sapply(k_values, function(k) sum(degree(g) > k))
  phi_null <- replicate(n_null, {
    g_null <- rewire(g, with = keeping_degseq(loops = FALSE, niter = swaps_per_edge * ecount(g)))
    rich_club_coef(g_null, k_values)
  })
  rho <- rich_club_coef(g, k_values) / rowMeans(phi_null)
  keep <- n_rich >= min_club_size & !is.na(rho)
  approx(x = log10(n_rich[keep] / vcount(g)), y = rho[keep], xout = log10(elite_frac), ties = mean)$y
}

# Rebuild a run's network from its first n_ties ties and measure it
measure_snapshot <- function(run_id, snapshot_type, snapshot) {
  ties <- ties_by_run[[run_id]]
  capacity <- individuals_by_run[[run_id]]$capacity
  
  # Number of ties formed by the requested fill level or run length
  if (snapshot_type == "fill") {
    n_ties <- ceiling(snapshot * sum(capacity) / 2)
  } else {
    n_ties <- sum(ties$step <= snapshot * base_rounds)
  }
  if (n_ties > nrow(ties)) return(NULL) #run never got this full
  formed <- ties[seq_len(n_ties), ]
  g <- make_graph(rbind(formed$i, formed$j) + 1, n = n_individuals, directed = FALSE)
  stopifnot(is_simple(g))
  
  data.frame(
    population_density = ties$population_density[1],
    replicate = ties$replicate[1],
    snapshot_type = snapshot_type,
    snapshot = snapshot,
    rounds = max(formed$step),
    fill = 2 * n_ties / sum(capacity),
    frac_at_capacity = mean(degree(g) >= capacity),
    assortativity = assortativity_degree(g, directed = FALSE),
    rich_club = elite_rich_club(g)
  )
}

# Describe the ties formed in each tenth of a run of 4 * base_rounds
measure_tenths <- function(run_id) {
  ties <- ties_by_run[[run_id]]
  capacity <- individuals_by_run[[run_id]]$capacity
  top_capacity <- rank(-individuals_by_run[[run_id]]$k_limit) <= elite_frac * n_individuals
  tenth_rounds <- max(run_lengths) * base_rounds / 10
  
  lapply(1:10, function(tenth) {
    # Individuals with free slots as the tenth begins
    before <- ties[ties$step <= (tenth - 1) * tenth_rounds, ]
    has_free_slots <- tabulate(c(before$i, before$j) + 1, nbins = n_individuals) < capacity
    
    # Ties formed during the tenth
    during <- ties[ties$step > (tenth - 1) * tenth_rounds & ties$step <= tenth * tenth_rounds, ]
    i <- during$i + 1
    j <- during$j + 1
    data.frame(
      population_density = ties$population_density[1],
      replicate = ties$replicate[1],
      tenth = tenth,
      n_ties = nrow(during),
      capacity_correlation = cor(c(capacity[i], capacity[j]), c(capacity[j], capacity[i])), #each tie in both directions
      frac_both_top_capacity = mean(top_capacity[i] & top_capacity[j]),
      frac_free_slots = mean(has_free_slots),
      mean_capacity_free_slots = mean(capacity[has_free_slots])
    )
  }) %>% 
    bind_rows()
}


##########################
# Measure networks along each run
# (Slow, so results are saved. Delete the saved files to remeasure)
##########################
# Networks at each fill level and run length
if (!file.exists(snapshot_file)) {
  snapshot_grid <- expand.grid(
    snapshot = c(paste0("fill_", fill_levels), paste0("rounds_", run_lengths)),
    run_id = run_ids,
    stringsAsFactors = FALSE
  ) %>% 
    separate(snapshot, into = c("snapshot_type", "snapshot"), sep = "_", convert = TRUE)
  
  snapshots <- mclapply(seq_len(nrow(snapshot_grid)), function(row) {
    set.seed(323 + row) #null networks do not depend on the number of cores
    with(snapshot_grid[row, ], measure_snapshot(run_id, snapshot_type, snapshot))
  }, mc.cores = n_cores) %>% 
    bind_rows()
  write.csv(snapshots, snapshot_file, row.names = FALSE)
}
snapshots <- read.csv(snapshot_file) %>% 
  mutate(density = factor(population_density, levels = exemplar_densities, labels = names(exemplar_densities)))

# Ties formed in each tenth of the run
if (!file.exists(tenths_file)) {
  tenths <- mclapply(run_ids, measure_tenths, mc.cores = n_cores) %>% 
    bind_rows()
  write.csv(tenths, tenths_file, row.names = FALSE)
}
tenths <- read.csv(tenths_file) %>% 
  mutate(density = factor(population_density, levels = exemplar_densities, labels = names(exemplar_densities)))


##########################
# STAT: Ties formed in each tenth of a run
##########################
tenths_summary <- 
  tenths %>% 
  group_by(density, tenth) %>% 
  summarise(across(n_ties:mean_capacity_free_slots, mean), .groups = "drop")

cat("\n-- ties formed in each tenth of a T = 4 N mu_c run --\n")
print(as.data.frame(tenths_summary), digits = 3)


##########################
# STAT: Run time and share at capacity in each snapshot
##########################
snapshot_summary <- 
  snapshots %>% 
  group_by(snapshot_type, snapshot, density) %>% 
  summarise(
    runs = n(),
    rounds = mean(rounds),
    fill = mean(fill),
    frac_at_capacity = mean(frac_at_capacity),
    .groups = "drop"
  )

cat("\n-- snapshots --\n")
print(as.data.frame(snapshot_summary), digits = 3)


##########################
# ANALYSIS: Density difference at equal fill and at equal run length
##########################
# One value per network. Only compare snapshots that every run reaches
comparison_data <- 
  snapshots %>% 
  group_by(snapshot_type, snapshot) %>% 
  filter(n() == length(run_ids)) %>% 
  ungroup() %>% 
  gather('metric', 'value', assortativity, rich_club)

comparisons <- 
  comparison_data %>% 
  distinct(metric, snapshot_type, snapshot) %>% 
  arrange(metric, snapshot_type, snapshot)

# Compile once, then refit to each comparison
get_comparison <- function(row) {
  comparison_data %>% semi_join(comparisons[row, ], by = c("metric", "snapshot_type", "snapshot"))
}
base_fit <- brm(
  bf(value ~ density, sigma ~ density),
  data = get_comparison(1),
  prior = prior(normal(0, 1), class = "b"),
  chains = 4,
  iter = 2000,
  seed = 323,
  refresh = 0
)

# High minus low density, with the probabilities that it has a direction and that it counts as overlap
summarise_comparison <- function(row) {
  fit <- update(base_fit, newdata = get_comparison(row), recompile = FALSE, seed = 323, refresh = 0)
  draws <- as_draws_df(fit)
  difference <- draws$b_densityhigh
  threshold <- overlap_thresholds[[comparisons$metric[row]]]
  data.frame(
    comparisons[row, ],
    mean_low = median(draws$b_Intercept),
    mean_high = median(draws$b_Intercept + difference),
    diff = median(difference),
    diff_lower = quantile(difference, 0.025, names = FALSE),
    diff_upper = quantile(difference, 0.975, names = FALSE),
    p_high_greater = mean(difference > 0),
    overlap_threshold = threshold,
    p_overlap = mean(abs(difference) < threshold),
    max_rhat = max(rhat(fit)),
    min_ess_bulk = min(posterior::summarise_draws(draws, "ess_bulk")$ess_bulk),
    divergences = sum(subset(nuts_params(fit), Parameter == "divergent__")$Value)
  )
}

density_comparisons <- 
  mclapply(seq_len(nrow(comparisons)), summarise_comparison, mc.cores = n_cores) %>% 
  bind_rows()

cat("\n-- high minus low density --\n")
print(density_comparisons, digits = 3)
write.csv(density_comparisons, 'output/capacity_fill_density_comparisons.csv', row.names = FALSE)
