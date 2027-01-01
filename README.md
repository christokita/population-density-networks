# Networks of agglomeration: how population density rewires social networks and reshapes contagion dynamics

This is the code and simulated data for the paper:

> Tokita CK. (In revision). Networks of agglomeration: how population density rewires social networks and reshapes contagion dynamics. _Network Science_. Preprint: [arXiv:2606.19488](https://arxiv.org/abs/2606.19488)

Bibtex Citation:
```
@unpublished{tokita2026networks,
  title={Networks of agglomeration: how population density rewires social networks and reshapes contagion dynamics},
  author={Tokita, Christopher K},
  year={2026},
  note={In revision at Network Science. Preprint: arXiv:2606.19488}
}
```
This is the living version of the code. The archived code for the revised version of the paper can be found under [releases](https://github.com/christokita/population-density-networks/releases), labeled "Revision archive." I'll update the citation once the paper is published.

## Project abstract
In this project, I use an agent-based model to explore how population density alone can reshape social networks, and how that in turn affects the way information, disease, and behaviors spread through a society.

The abstract from the paper:

> From ancient Mesopotamia to modern cities, dense human settlements coincide with bursts of economic productivity, cultural innovation, and social change. But how does packing people more tightly together alter social organization in ways that reshape collective outcomes? Here, I use a minimal agent-based model to isolate the effect of population density, holding population size and individual behavior fixed while varying only how closely individuals are placed in space. In the model, individuals form social ties gradually, favoring those nearby and those already well-connected. Under these simple rules, varying population density alone is sufficient to reorganize social network structure: sparse populations develop locally clustered communities, while denser ones form globally integrated networks with shorter social distances and a tightly interconnected core of popular individuals. This structural shift occurs as density rises relative to the scale of everyday interaction and tie formation moves from being decided by physical proximity to being decided by social popularity. Simulating contagions on these networks reveals that the consequences of this shift depend on what is spreading. Simple contagions (e.g., information or disease) reach a majority of individuals more quickly in denser populations. Complex contagions (e.g., social norms or collective behaviors) spread at about the same speed, but achieve broader and more reliable adoption as density increases. Together, these results show that population density alone can reorganize social networks and reshape what spreads on them, even in a model with none of the economic mechanisms or changes in individual behavior typically invoked to explain why cities are engines of change.

## How the model works
Here is a quick rundown of the model. The full details are in the paper.

1. **Placement**: I place `N` individuals at random on a square plane. The population density sets how big that plane is.
2. **Social capacity**: each individual gets a maximum number of ties they can maintain, drawn from a lognormal distribution.
3. **Tie formation**: in each round, one random individual with room for another tie picks a potential partner. The chance of picking individual *j* is proportional to

   $$(k_j + \epsilon)(d_{ij} + r)^{-\gamma}$$

   where $k_j$ is the number of ties *j* already has and $d_{ij}$ is the distance between the two. In other words, individuals favor those who are nearby and those who are already popular. The tie forms if *j* also has room for another tie and the two aren't already connected.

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

Note that the interaction radius isn't a hard cutoff. It sets the scale of everyday interaction, i.e., the distance within which people are about equally easy to reach.

Once the networks are formed, I simulate two types of contagion on them:
* **Simple** (e.g., disease or information): each tie to an infected individual carries its own chance of infection (0.01 per time step). These start from one infected individual.
* **Complex** (e.g., social norms or behaviors): an individual adopts once the share of their ties who have adopted exceeds their personal threshold, which is drawn uniformly from 0 to 1. Each individual starts out as an adopter with probability 0.05.

## Structure of the repository
The model is written in Python, and Python notebooks are used to run all of the simulations. R is used for plotting and statistical analysis.

* `src/population_density_networks/`: the model code.
  * `model.py`: the network formation model and network metrics.
  * `model_variants.py`: versions of the model used as controls (triadic closure and tie logging).
  * `contagion.py`: the simple and complex contagion models.
* `notebooks/`: Jupyter notebooks that run the simulations. Sensitivity analyses are in `notebooks/supplemental_simulations/`.
* `scripts/run_simulation.py`: a minimal example that runs the model once.
* `r/`: R scripts for the main plots. Supplemental plots and analyses are in `r/supplemental_analysis/`.
* `data_derived/`: the simulated data. Results from the sensitivity analyses are in `data_derived/sensitivity_analysis/`.
* `output/`: plots and summary tables generated by the R scripts.
* `_plot_themes/`: my custom ggplot2 theme.

## Getting started

### Installing necessary packages
I ran this project with Python 3.14.2 and R 4.5.2. Heads up that the repository includes several hundred megabytes of simulated data, so it may take a while to clone.

**Python**: all Python packages for this project can be found in `requirements.txt`. From the top level of the repository, run:

```bash
python3 -m venv .venv
source .venv/bin/activate
pip install -r requirements.txt
```

You'll also need Jupyter or an editor that can run notebooks, which isn't listed in `requirements.txt`. I didn't pin package versions, but I used networkx 3.5, numpy 2.3.4, pandas 2.3.3, and scipy 1.16.3.

**R**: install these packages from within R:

```r
install.packages(c("dplyr", "tidyr", "ggplot2", "igraph", "scales", "viridisLite", "patchwork", "brms", "posterior"))
```

`brms` uses Stan to fit models, so you'll also need a working C++ compiler.

### Running the model once
If you just want to see the model run, this runs one simulation in a few seconds from the top level of the repository. It doesn't save anything:

```bash
python -m scripts.run_simulation
```

If you want to get the network metrics from your own run, start Python at the top level of the repository:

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
All of the simulated data is already here, so you can remake the plots without rerunning any simulations. The one exception is `plot_capacity_fill.R`, which I explain below.

Run notebooks from the folder they are in, and run R scripts from the top level of the repository (or open `population-density-networks.Rproj`), e.g., `Rscript r/plot_network_metrics.R`. Be careful, since both will overwrite the existing files in `data_derived/` and `output/`.

### Main analysis

| Simulation notebook in `notebooks/` | Data in `data_derived/` | R script in `r/` | Figures |
|---|---|---|---|
| `run_simulations.ipynb` | `full_parameter_sweep_results.csv` | `plot_network_metrics.R` | 2, 3, S6 |
| `run_simulations_single_parameter_sweep.ipynb` | `select_density_results.csv`, `full_social_networks/` | `plot_example_network_metrics.R` | 1B |
| `run_contagion_simulations.ipynb` | `contagion_*.csv` | `plot_contagions.R` | 5, 6 |
| `generate_example_social_network.ipynb` | `network_adjacency_matrix_*.csv`, `network_nodelist_*.csv` | None (drawn in Gephi, see `output/networks/`) | 1A |

To save the full networks in the second row, set `RETURN_NETWORK = True` in the notebook.

### Supplemental and sensitivity analyses
Notebooks are in `notebooks/supplemental_simulations/` and R scripts are in `r/supplemental_analysis/`.

| What is tested | Simulation notebook | R script | Figures |
|---|---|---|---|
| Population size, $N$, and social capacity | See note below | `plot_population_size_network_metrics.R` | 4, S7 |
| Interaction radius, $r$ | See note below | `plot_supplemental_network_analysis.R` | S2 |
| Who connects with whom, and the "elite" core | None (uses `full_social_networks/`) | `plot_supplemental_network_analysis.R` | S1, S3, S4 |
| Same social capacity for everyone | `run_simulations_homogeneous_capacity.ipynb` | `plot_homogeneous_capacity.R` | S5 |
| Distance decay, $\gamma$ | `run_simulations_gamma_sweep.ipynb` | `plot_gamma_sweep.R` | S8 |
| Popularity offset, $\epsilon$ | `run_simulations_epsilon_sweep.ipynb` | `plot_epsilon_sweep.R` | S9 |
| Simulation length, $T$ | `run_simulations_T_sweep.ipynb` | `plot_simulation_length_sweep.R` | S10 |
| Ties formed through friends of friends | `run_simulations_triadic_closure.ipynb`, `run_simulations_triadic_closure_uniform.ipynb` | `plot_triadic_closure_sweep.R` | S11 |
| Distribution of complex contagion thresholds | `run_contagion_threshold_sensitivity.ipynb` | `plot_supplemental_contagions.R` | S12 |
| Low and high density compared when networks are equally full | `run_simulations_capacity_fill.ipynb` | `plot_capacity_fill.R` | None (reported in the supplemental text) |

A few things to know:
* **Population size and interaction radius** don't have their own notebook. To rerun them, change `N` or `RADIUS`, along with `SAVE_PATH`, in `notebooks/run_simulations_single_parameter_sweep.ipynb`.
* **Capacity fill** needs a log of every tie formed, which I didn't store in the repository. To create it, run `run_simulations_capacity_fill.ipynb` before `plot_capacity_fill.R`.
* `plot_relative_network_metrics.R` makes an extra plot that isn't in the paper: each metric relative to its value at the lowest population density.

<details>
<summary><b>Run times and randomness</b></summary>

The sweeps run in parallel on all but one CPU core. Here is how long they took on my machine with 13 parallel jobs:

| Notebook | Simulations | Time |
|---|---|---|
| `run_simulations.ipynb` | 21,000 networks | About 16 hours |
| `run_simulations_single_parameter_sweep.ipynb` | 1,050 networks | About 50 minutes |
| `run_contagion_simulations.ipynb` | 1,050 networks, each with 50 contagions of both types | About 90 minutes |

Most of the sweeps don't set a random seed, so rerunning them will give you slightly different numbers than the saved data. The averages across replicates should closely match, though. The capacity fill simulations are the exception and do set a seed.

</details>

<details>
<summary><b>Data format</b></summary>

* **Summary results** (`full_parameter_sweep_results.csv` and `select_density_results*.csv`): one row per simulated network, with the parameters used and the resulting `network_*` metrics. Path length and diameter are measured on the largest connected component if a network is not fully connected.
* **Full networks** (`full_social_networks/`): two files per simulated network, labeled by population density and replicate.
  * `edgelist-*.csv`: one row per tie (`source`, `target`). Ties have no direction.
  * `nodelist-*.csv`: one row per individual, with position (`x`, `y`), social capacity (`k_limit`), and detected community (`community`).
* **Contagion results** (`contagion_simple_results.csv` and `contagion_complex_results.csv`): one row per contagion, with the final share infected and the time taken to reach a majority. The `contagion_timeseries_*.csv` files have the share infected at every time step for the low- and high-density example networks.

</details>

## License
This project is available under the [MIT License](LICENSE).

## Contact
Have a question or spot a problem? Feel free to open a [GitHub issue](https://github.com/christokita/population-density-networks/issues).
