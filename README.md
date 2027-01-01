# Population density and emergent social network structure

This repository has the model, simulated data, and analysis code for a project asking how population density shapes the structure of social networks.

## Project overview
People in cities and people in rural areas choose friends from very different pools of nearby candidates. This project uses an agent-based model to ask what that difference alone does to a social network, when everyone follows the same rules for forming ties and has the same average capacity for friendships. It then simulates how contagions spread over the resulting networks.

In the baseline simulations (1,000 individuals with an average capacity of 50 ties), moving from the lowest to the highest population density gives networks that are:
* **Less clustered and less modular**: average clustering falls from about 0.17 to 0.06, and modularity from about 0.45 to 0.14.
* **Slightly more compact**: the average shortest path falls from about 2.3 to 2.1 steps.
* **More assortative by degree**: well-connected individuals are more often tied to each other, with assortativity rising from about 0.06 to 0.12.

Simple contagions also reach a majority of the population about 12% sooner in the high-density example networks than in the low-density ones (density 10<sup>4</sup> vs. 10<sup>-4</sup>).

## How the model works
1. **Placement**: `N` individuals are placed at random on a square plane, whose size is set by the population density.
2. **Social capacity**: each individual draws a maximum number of ties from a lognormal distribution.
3. **Tie formation**: each round, one random individual with spare capacity picks a potential partner. The chance of picking individual *j* is proportional to

   $$(k_j + \epsilon)(d_{ij} + r)^{-\gamma}$$

   where $k_j$ is the number of ties *j* already has and $d_{ij}$ is the distance between the two. Popular and nearby individuals are therefore more likely to be picked. The tie forms if *j* also has spare capacity and the two are not already tied.

| Parameter | Name in code | Baseline value |
|---|---|---|
| Number of individuals, $N$ | `n` | 1,000 |
| Population density, $\delta$ | `density` | 21 values from 10<sup>-5</sup> to 10<sup>5</sup> |
| Mean social capacity | `k_cap_mean` | 50 (5 to 100 in the full sweep) |
| Standard deviation of social capacity | `k_cap_sd` | Half the mean |
| Interaction radius, $r$ | `radius` | 1 |
| Distance decay, $\gamma$ | `gamma` | 2 |
| Popularity offset, $\epsilon$ | `epsilon` | 0.1 |
| Tie formation rounds, $T$ | `simulation_rounds` | 2 × `N` × mean capacity |

The interaction radius is not a hard cutoff. It sets the distance scale over which proximity matters.

Two types of contagion are run on the finished networks:
* **Simple**: each tie to an infected individual gives an independent chance of infection (0.01 per time step), starting from one infected individual.
* **Complex**: an individual is activated once the active share of their ties exceeds their personal threshold, drawn uniformly from 0 to 1. Each individual starts out active with probability 0.05.

## Repository structure
Python is used to build and run the model. R is used for plotting and statistical analysis.

* `src/population_density_networks/`: the model code.
  * `model.py`: the network formation model and network metrics.
  * `model_variants.py`: versions of the model used as controls (triadic closure and tie logging).
  * `contagion.py`: the simple and complex contagion models.
* `notebooks/`: Jupyter notebooks that run the simulations. Sensitivity analyses are in `notebooks/supplemental_simulations/`.
* `scripts/run_simulation.py`: a minimal example that runs the model once.
* `r/`: R scripts for the main plots. Supplemental plots and analyses are in `r/supplemental_analysis/`.
* `data_derived/`: simulation results. Sensitivity analysis results are in `data_derived/sensitivity_analysis/`.
* `output/`: plots and summary tables.
* `_plot_themes/`: my custom ggplot2 theme.

## Getting started

### Installing necessary packages
I ran this project with Python 3.14.2 and R 4.5.2. The repository includes several hundred megabytes of simulated data, so cloning may take a while.

**Python**: from the top level of the repository, run:

```bash
python3 -m venv .venv
source .venv/bin/activate
pip install -r requirements.txt
```

You will also need Jupyter, or an editor that can run notebooks, which is not listed in `requirements.txt`. Package versions are not pinned. I used networkx 3.5, numpy 2.3.4, pandas 2.3.3, and scipy 1.16.3.

**R**: install the packages from within R:

```r
install.packages(c("dplyr", "tidyr", "ggplot2", "igraph", "scales", "viridisLite", "patchwork", "brms", "posterior"))
```

`brms` fits models with Stan, so it also needs a working C++ compiler.

### Running the model once
From the top level of the repository, this runs one simulation in a few seconds. It does not save anything:

```bash
python -m scripts.run_simulation
```

To get network metrics back from your own run, start Python at the top level of the repository:

```python
from src.population_density_networks import model

results = model.run_single_simulation(
    density=1.0,
    replicate=0,
    n=1000,
    k_cap_mean=50,
    k_cap_sd=25,
    radius=1.0,
    simulation_rounds=100000
)
print(results['network_clustering_coef'])
```

## Reproducing the results
The simulated data is already in the repository, so you can remake most plots without rerunning any simulations. The one exception is `plot_capacity_fill.R`, covered under sensitivity analyses.

Run notebooks from the folder they are in, and run R scripts from the top level of the repository (or open `population-density-networks.Rproj`), e.g., `Rscript r/plot_network_metrics.R`. Both overwrite existing files in `data_derived/` and `output/`.

### Main analysis

| Step | Simulation notebook | Data in `data_derived/` | R script in `r/` |
|---|---|---|---|
| Sweep of population density and social capacity | `run_simulations.ipynb` | `full_parameter_sweep_results.csv` | `plot_network_metrics.R` |
| Sweep of population density at a mean capacity of 50, with full networks | `run_simulations_single_parameter_sweep.ipynb` | `select_density_results.csv`, `full_social_networks/` | `plot_example_network_metrics.R` |
| Contagions | `run_contagion_simulations.ipynb` | `contagion_*.csv` | `plot_contagions.R` |
| Single networks for visualization | `generate_example_social_network.ipynb` | `network_adjacency_matrix_*.csv`, `network_nodelist_*.csv` | None (drawn in Gephi, see `output/networks/`) |

To save the full networks in the second step, set `RETURN_NETWORK = True` in the notebook.

### Sensitivity analyses
Notebooks are in `notebooks/supplemental_simulations/` and R scripts are in `r/supplemental_analysis/`, unless noted.

| What is tested | Simulation notebook | R script |
|---|---|---|
| Distance decay, $\gamma$ | `run_simulations_gamma_sweep.ipynb` | `plot_gamma_sweep.R` |
| Popularity offset, $\epsilon$ | `run_simulations_epsilon_sweep.ipynb` | `plot_epsilon_sweep.R` |
| Simulation length, $T$ | `run_simulations_T_sweep.ipynb` | `plot_simulation_length_sweep.R` |
| Same social capacity for everyone | `run_simulations_homogeneous_capacity.ipynb` | `plot_homogeneous_capacity.R` |
| Ties formed through friends of friends | `run_simulations_triadic_closure.ipynb`, `run_simulations_triadic_closure_uniform.ipynb` | `plot_triadic_closure_sweep.R` |
| Low and high density compared when networks are equally full | `run_simulations_capacity_fill.ipynb` | `plot_capacity_fill.R` |
| Distribution of complex contagion thresholds | `run_contagion_threshold_sensitivity.ipynb` | `plot_supplemental_contagions.R` |
| Population size, $N$ | See note below | `plot_population_size_network_metrics.R` |
| Interaction radius, $r$ | See note below | `plot_supplemental_network_analysis.R` |

A few things to know:
* **Population size and interaction radius** have no notebook of their own. To rerun them, change `N` or `RADIUS`, along with `SAVE_PATH`, in `notebooks/run_simulations_single_parameter_sweep.ipynb`.
* **Capacity fill** needs a tie-by-tie log that is not stored in the repository. Run `run_simulations_capacity_fill.ipynb` before `plot_capacity_fill.R` to create it.
* **Other supplemental plots** come from existing data: `plot_relative_network_metrics.R` shows metrics relative to their value at the lowest population density, and `plot_supplemental_network_analysis.R` also covers the rich-club coefficient and who becomes highly connected.

### Run times
The sweeps run in parallel on all but one CPU core. These are times recorded on my machine with 13 parallel jobs:

| Notebook | Simulations | Time |
|---|---|---|
| `run_simulations.ipynb` | 21,000 networks | About 16 hours |
| `run_simulations_single_parameter_sweep.ipynb` | 1,050 networks | About 50 minutes |
| `run_contagion_simulations.ipynb` | 1,050 networks, each with 50 contagions of both types | About 90 minutes |

I have since sped up the network formation code, so new runs should be faster.

### Randomness
Most sweeps do not set a random seed. Rerunning them will give slightly different numbers from the saved data, but averages across replicates should closely match. The capacity fill simulations are seeded.

## Data format
* **Summary results** (`full_parameter_sweep_results.csv` and `select_density_results*.csv`): one row per simulated network, with the parameters used and the resulting `network_*` metrics. Path length and diameter are measured on the largest connected component if a network is not fully connected.
* **Full networks** (`full_social_networks/`): two files per simulated network, labeled by population density and replicate.
  * `edgelist-*.csv`: one row per tie (`source`, `target`). Ties have no direction.
  * `nodelist-*.csv`: one row per individual, with position (`x`, `y`), social capacity (`k_limit`), and detected community (`community`).
* **Contagion results** (`contagion_simple_results.csv` and `contagion_complex_results.csv`): one row per contagion, with the final share infected and the time taken to reach a majority. The `contagion_timeseries_*.csv` files have the share infected at every time step for the low- and high-density example networks.

## Citation
I will add a citation for the accompanying paper here once it is available. Until then, please link to this repository if you use the code or data.

## License
This project is available under the [MIT License](LICENSE).

## Contact
Questions are welcome through [GitHub issues](https://github.com/christokita/population-density-networks/issues).
