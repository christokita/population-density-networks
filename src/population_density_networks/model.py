import math
import networkx as nx
import numpy as np
import pandas as pd
from scipy import spatial
from tqdm import trange
from typing import Dict, Any


# Louvain is stochastic, so the partition (and the modularity it yields) is pinned to a fixed seed
COMMUNITY_SEED = 323


class NetworkFormationModel:
    
    def __init__(
        self,
        n: int,
        k_cap_mean: float,
        k_cap_sd: float,
        epsilon: float = 0.1,
        radius: float = 1.0,
        gamma: float = 2.0,
    ) -> None:
        """
        Initiate network formation model with specific parameters.
        
        
        Parameters
        ----------
        n :             number of individuals.
        k_cap_mean :    average maximum degree limit.
        k_cap_sd :      standard deviation of maximum degree limit.
        epsilon :       constant added to degree during network formation process.
        radius :        meximum distance for social connection formation
        gamma :         distance decay exponent in the partner choice weighting.
        """
        # Hyperparameters
        self.n = n
        self.k_cap_mean = k_cap_mean
        self.k_cap_sd = k_cap_sd
        self.epsilon = epsilon
        self.r = radius
        self.gamma = gamma
        
        # Set individuals variables
        self.individuals = pd.DataFrame({'id': np.arange(n)})
        self.social_network = pd.DataFrame(0, index=range(n), columns=range(n))
        
        # Calculate and set degree caps
        k_sigma2 = np.log(1.0 + (k_cap_sd**2) / (k_cap_mean**2))
        k_sigma = np.sqrt(k_sigma2)
        k_mu = np.log(k_cap_mean) - 0.5 * k_sigma2
        self.k_limit = np.random.lognormal(mean=k_mu, sigma=k_sigma, size=self.n)
        self.k_limit = np.maximum(1, self.k_limit) #make sure minimum degree limit is 1


    def set_up_world(self, density: float) -> None:
        """
        Given desired density, place individuals on grid.
        
        Parameters
        ----------
        density :   desired population density.
        """
        # Calculate grid size
        D = math.sqrt(self.n / density)
        
        
        # Place individuals on open plane
        self.individuals['x'] = np.random.uniform(low=0, high=D, size=self.n)
        self.individuals['y'] = np.random.uniform(low=0, high=D, size=self.n)
        
        
    def create_social_network(
        self,
        rounds: int,
        show_progress: bool = True
    ) -> None:
        """
        Form social ties among the placed individuals, filling in `self.social_network`.
        
        Each round draws one individual at random and, if that individual still has spare capacity,
        draws a candidate partner with probability proportional to
        `(degree + epsilon) * (distance + r)^-gamma`. The tie is formed only if the candidate also
        has spare capacity.
        
        Parameters
        ----------
        rounds :            number of tie formation attempts to run.
        show_progress :     whether to display a progress bar.
        """
        # Ties are tracked in a numpy array with a running degree count, which keeps the per-round
        # work off the pandas adjacency matrix. `self.social_network` is rebuilt at the end
        adjacency = np.zeros((self.n, self.n), dtype=np.int64)
        degree = np.zeros(self.n, dtype=np.int64)
        node_ids = np.arange(self.n)

        # Calculate distances between all individuals
        distance_matrix = spatial.distance_matrix(
            self.individuals[['x', 'y']].values,
            self.individuals[['x', 'y']].values,
        )

        # Positions are fixed once the world is set up, so the distance term of the weighting
        # function is the same every round and is calculated once here
        distance_decay = (distance_matrix + self.r) ** -self.gamma

        # Loop through individuals, creating edges
        for _ in trange(rounds, disable=not show_progress, desc="Forming social network"):

            # Pick focal individual
            i = np.random.choice(node_ids)

            # Only consider connection formation if agent has capacity
            if degree[i] < self.k_limit[i]:

                # Weighting function, over the degree of all individuals and the pre-calculated
                # distance decay from the focal individual
                w = (degree + self.epsilon) * distance_decay[i]
                w[i] = 0.0  # Zero out self

                # Skip if no eligible candidates
                if w.sum() <= 0:
                    continue

                # Normalize probabilities
                p = w / w.sum()

                # Draw partner
                j = np.random.choice(node_ids, p=p)

                # Add social tie if possible
                if adjacency[i, j] == 0 and degree[j] < self.k_limit[j]:
                    adjacency[i, j] = 1
                    adjacency[j, i] = 1
                    degree[i] += 1
                    degree[j] += 1

        # Hand the finished network back in the DataFrame form the rest of the pipeline expects
        self.social_network = pd.DataFrame(
            adjacency,
            index=range(self.n),
            columns=range(self.n)
        )


def run_single_simulation(
    density: float, 
    replicate: int, 
    n: int, 
    k_cap_mean: float, 
    k_cap_sd: float,
    radius: float,
    simulation_rounds: int,
    return_network: bool = False,
    gamma: float = 2.0,
    epsilon: float = 0.1
) -> Dict[str, Any]:
    """
    Run a single simulation of a model and return results as a dictionary.

    Parameters
    ----------
    density :               desired population density.
    replicate :             replicate number.
    n :                     number of individuals.
    k_cap_mean :            average maximum degree limit.
    k_cap_sd :              standard deviation of maximum degree limit.
    radius :                maximum distance for social connection formation
    simulation_rounds :     number of rounds to run the simulation.
    return_network :        whether to return the social network as a pandas DataFrame. Default is False.
    gamma :                 distance decay exponent in the partner choice weighting.
    epsilon :               popularity offset added to degree in the partner choice weighting.

    Returns
    -------
    Dictionary containing the results of the simulation.
    """
    # Initialize model
    model_run = NetworkFormationModel(
        n=n,
        k_cap_mean=k_cap_mean,
        k_cap_sd=k_cap_sd,
        epsilon=epsilon,
        radius=radius,
        gamma=gamma,
    )
    model_run.set_up_world(density=density)
    
    # Run simulation
    model_run.create_social_network(rounds=simulation_rounds, show_progress=False)
    
    # Analyze network structure, and how full it got relative to everyone's capacity
    network_structure, community_membership = analyze_network_structure(model_run.social_network)
    capacity_fill = analyze_capacity_fill(model_run.social_network, model_run.k_limit)
    
    # Create result dictionary
    result_dict = {
        'n': n,
        'k_cap_mean': k_cap_mean,
        'k_cap_sd': k_cap_sd,
        'radius': radius,
        'gamma': gamma,
        'epsilon': epsilon,
        'simulation_rounds': simulation_rounds,
        'population_density': density,
        'replicate': replicate,
    }
    result_dict.update(network_structure.to_dict())
    result_dict.update(capacity_fill)
    if return_network:
        result_dict['social_network'] = model_run.social_network
        node_attrs = model_run.individuals.copy()  # id, x, y
        node_attrs['k_limit'] = model_run.k_limit
        node_attrs['community'] = node_attrs['id'].map(community_membership)
        result_dict['node_attributes'] = node_attrs
    return result_dict


def analyze_network_structure(network: pd.DataFrame) -> tuple[pd.Series, dict[int, int]]:
    """
    Analyze the structure of the final social network.

    Returns
    -------
    Series containing key network metrics, and a mapping of node id to community membership.

    """
    # Convert to netwokx graph
    g = nx.from_pandas_adjacency(network)
    
    # Check connectivity
    is_connected = nx.is_connected(g)
    num_components = nx.number_connected_components(g)
    
    # For disconnected graphs, calculate path metrics on largest component
    if is_connected:
        avg_shortest_path = nx.average_shortest_path_length(g)
        diameter = nx.diameter(g)
        largest_component_size = len(g)
    else:
        largest_cc = max(nx.connected_components(g), key=len)
        g_largest = g.subgraph(largest_cc)
        avg_shortest_path = nx.average_shortest_path_length(g_largest)
        diameter = nx.diameter(g_largest)
        largest_component_size = len(largest_cc)
    
    # Detect communities with Louvain (the algorithm behind Gephi's modularity class), keeping the
    # partition so it can be reported alongside the modularity it yields
    communities = nx.community.louvain_communities(g, weight=None, seed=COMMUNITY_SEED)
    membership = {node: i for i, community in enumerate(communities) for node in community}

    metrics = pd.Series({
        'network_density': nx.density(g),
        'network_is_connected': is_connected,
        'network_num_components': num_components,
        'network_largest_component_size': largest_component_size,
        'network_avg_shortest_path': avg_shortest_path,  # On largest component if disconnected
        'network_diameter': diameter,  # On largest component if disconnected
        'network_clustering_coef': nx.average_clustering(g),
        'network_modularity': nx.community.modularity(g, communities=communities, weight=None),
        'network_assortativity': nx.degree_assortativity_coefficient(g)
    })
    return metrics, membership


def analyze_capacity_fill(
    network: pd.DataFrame,
    k_limit: np.ndarray
) -> dict[str, float]:
    """
    Measure how full the final social network is relative to each individual's social capacity.

    Parameters
    ----------
    network :   adjacency matrix of the final social network.
    k_limit :   each individual's social capacity, in the same order as the network.

    Returns
    -------
    Share of total capacity filled, and share of individuals at capacity.
    """
    # A tie can form while degree < k_limit, so a capacity of 3.2 lets degree reach 4: the
    # capacity an individual can actually fill is k_limit rounded up
    effective_capacity = np.ceil(k_limit)
    degree = network.values.sum(axis=1)
    return {
        'frac_capacity_filled': degree.sum() / effective_capacity.sum(),
        'frac_at_capacity': np.mean(degree >= effective_capacity),
    }
