"""
Alternative network formation processes, run as controls for the main model.

Each variant subclasses `NetworkFormationModel` and overrides only the formation loop, so the
published model in `model.py` stays as it is. Every variant reduces to the base model at its
default settings, which is checked by comparing seeded runs tie for tie.
"""

import numpy as np
import pandas as pd
from scipy import spatial
from tqdm import trange
from typing import Dict, Any

from . import model


class TriadicClosureModel(model.NetworkFormationModel):
    
    def __init__(
        self,
        n: int,
        k_cap_mean: float,
        k_cap_sd: float,
        epsilon: float = 0.1,
        radius: float = 1.0,
        gamma: float = 2.0,
        p_closure: float = 0.0
    ) -> None:
        """
        Initiate network formation model with an additional triadic closure mechanism.
        
        Parameters
        ----------
        n :             number of individuals.
        k_cap_mean :    average maximum degree limit.
        k_cap_sd :      standard deviation of maximum degree limit.
        epsilon :       constant added to degree during network formation process.
        radius :        meximum distance for social connection formation
        gamma :         distance decay exponent in the partner choice weighting.
        p_closure :     probability that a round draws its partner by triadic closure.
        """
        super().__init__(
            n=n,
            k_cap_mean=k_cap_mean,
            k_cap_sd=k_cap_sd,
            epsilon=epsilon,
            radius=radius,
            gamma=gamma
        )
        self.p_closure = p_closure
        
        # Tie formation tallies, filled in by create_social_network
        self.closure_attempts = 0
        self.closure_fallbacks = 0
        self.ties_from_closure = 0
        self.ties_from_proximity = 0
    
    
    @property
    def share_ties_from_closure(self) -> float:
        """
        Share of the ties in the finished network that were formed by triadic closure.
        """
        ties_formed = self.ties_from_closure + self.ties_from_proximity
        if ties_formed == 0:
            return 0.0
        return self.ties_from_closure / ties_formed
    
    
    def _friends_of_friends(
        self,
        adjacency: np.ndarray,
        i: int
    ) -> np.ndarray:
        """
        Find the individuals two steps from `i` in the network as it currently stands.
        
        Parameters
        ----------
        adjacency :     current adjacency matrix of the social network.
        i :             index of the focal individual.
        
        Returns
        -------
        Indices of the friends of `i`'s friends, excluding `i` and `i`'s existing ties.
        """
        friends = np.flatnonzero(adjacency[i])
        if friends.size == 0:
            return np.empty(0, dtype=np.int64)
        
        # A candidate is anyone at least one of i's friends is tied to
        reachable = adjacency[friends].any(axis=0)
        reachable[i] = False
        reachable &= adjacency[i] == 0
        return np.flatnonzero(reachable)
    
    
    def create_social_network(
        self,
        rounds: int,
        show_progress: bool = True
    ) -> None:
        """
        Form social ties among the placed individuals, filling in `self.social_network`.
        
        Identical to the base model except that each round is, with probability `p_closure`, a
        closure attempt: the partner is drawn uniformly from the friends of `i`'s friends rather
        than by proximity and popularity. A closure attempt with no friends of friends to draw on
        falls back to the normal draw, so the number of tie formation attempts does not depend on
        `p_closure`. Either way the tie is formed only if the partner has spare capacity.
        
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
        
        # Reset tie formation tallies
        self.closure_attempts = 0
        self.closure_fallbacks = 0
        self.ties_from_closure = 0
        self.ties_from_proximity = 0
        
        # Loop through individuals, creating edges
        for _ in trange(rounds, disable=not show_progress, desc="Forming social network"):
            
            # Pick focal individual
            i = np.random.choice(node_ids)
            
            # Only consider connection formation if agent has capacity
            if degree[i] < self.k_limit[i]:
                
                # Decide whether this round closes a triangle instead. The coin is only flipped
                # when closure is switched on, so p_closure = 0 draws the same random numbers in
                # the same order as the base model and reproduces it exactly
                by_closure = False
                if self.p_closure > 0 and np.random.random() < self.p_closure:
                    self.closure_attempts += 1
                    candidates = self._friends_of_friends(adjacency, i)
                    
                    # With no friends of friends to draw on there is nothing to close, so the
                    # round falls back to the normal draw rather than being spent
                    if candidates.size > 0:
                        by_closure = True
                        j = np.random.choice(candidates)
                    else:
                        self.closure_fallbacks += 1
                
                if not by_closure:
                    
                    # Weighting function, over the degree of all individuals and the
                    # pre-calculated distance decay from the focal individual
                    w = (degree + self.epsilon) * distance_decay[i]
                    w[i] = 0.0  # Zero out self
                    
                    # Skip if no eligible candidates
                    if w.sum() <= 0:
                        continue
                    
                    # Normalize probabilities
                    p = w / w.sum()
                    
                    # Draw partner
                    j = np.random.choice(node_ids, p=p)
                
                # Add social tie if possible. The existing tie check is redundant after a closure
                # draw, which already excludes i's current ties, but keeps one path for both draws
                if adjacency[i, j] == 0 and degree[j] < self.k_limit[j]:
                    adjacency[i, j] = 1
                    adjacency[j, i] = 1
                    degree[i] += 1
                    degree[j] += 1
                    if by_closure:
                        self.ties_from_closure += 1
                    else:
                        self.ties_from_proximity += 1
        
        # Hand the finished network back in the DataFrame form the rest of the pipeline expects
        self.social_network = pd.DataFrame(
            adjacency,
            index=range(self.n),
            columns=range(self.n)
        )


def run_single_closure_simulation(
    density: float,
    replicate: int,
    n: int,
    k_cap_mean: float,
    k_cap_sd: float,
    radius: float,
    simulation_rounds: int,
    return_network: bool = False,
    gamma: float = 2.0,
    p_closure: float = 0.0
) -> Dict[str, Any]:
    """
    Run a single simulation of the triadic closure model and return results as a dictionary.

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
    p_closure :             probability that a round draws its partner by triadic closure.

    Returns
    -------
    Dictionary containing the results of the simulation.
    """
    # Initialize model
    model_run = TriadicClosureModel(
        n=n,
        k_cap_mean=k_cap_mean,
        k_cap_sd=k_cap_sd,
        radius=radius,
        gamma=gamma,
        p_closure=p_closure
    )
    model_run.set_up_world(density=density)
    
    # Run simulation
    model_run.create_social_network(rounds=simulation_rounds, show_progress=False)
    
    # Analyze network structure
    network_structure, community_membership = model.analyze_network_structure(model_run.social_network)
    
    # Create result dictionary
    result_dict = {
        'n': n,
        'k_cap_mean': k_cap_mean,
        'k_cap_sd': k_cap_sd,
        'radius': radius,
        'gamma': gamma,
        'p_closure': p_closure,
        'simulation_rounds': simulation_rounds,
        'population_density': density,
        'replicate': replicate,
        'closure_attempts': model_run.closure_attempts,
        'closure_fallbacks': model_run.closure_fallbacks,
        'ties_from_closure': model_run.ties_from_closure,
        'ties_from_proximity': model_run.ties_from_proximity,
        'share_ties_from_closure': model_run.share_ties_from_closure,
    }
    result_dict.update(network_structure.to_dict())
    if return_network:
        result_dict['social_network'] = model_run.social_network
        node_attrs = model_run.individuals.copy()  # id, x, y
        node_attrs['k_limit'] = model_run.k_limit
        node_attrs['community'] = node_attrs['id'].map(community_membership)
        result_dict['node_attributes'] = node_attrs
    return result_dict
