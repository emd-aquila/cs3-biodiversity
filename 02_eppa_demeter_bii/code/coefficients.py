"""Select and apply relative land-use responses without compounding flows."""

from dataclasses import dataclass
from pathlib import Path

import numpy as np
import pandas as pd

from .crosswalk import CLASSES, UNASSIGNED, ZONES
from .inputs import REPO

MODELING = REPO / "01_predicts_modeling"
PREDICTS_OUTPUT = MODELING / "output" / "15_balanced_bray_curtis"
FOLLOWUP = PREDICTS_OUTPUT / "06_meeting_followup"
POOLED_RELATIVE_PATH = Path("13_aez_pooled_coefficients/aez_pooled.csv")
MODES = ("aez-pooled", "aez-taxon", "global-pooled", "global-taxon")
TAXA = ("Amphibians", "Birds", "Invertebrates", "Mammals", "Plants", "Reptiles")
COMPONENTS = ("abundance", "composition")
POOLED = "Pooled"
ALL_TAXA = "All six taxa"
RESPONSE_KEYS = ["aez", "taxon_group", "pressure_class", "component"]


def _global_responses(pooled: bool, followup: Path) -> pd.DataFrame:
    source = pd.read_csv(followup / "global_response_coefficients.csv")
    data = source.loc[source["scope"] == ("pooled" if pooled else "global")].copy()
    data["aez"] = "Global"
    data["taxon_group"] = POOLED if pooled else data["taxon_group"]
    return data


def read_coefficients(mode: str, pooled_file: Path, followup: Path | None = None) -> pd.DataFrame:
    if mode not in MODES:
        raise ValueError(f"Unknown coefficient mode {mode}")
    taxon_pooled = mode.endswith("-pooled")
    global_mode = mode.startswith("global-")
    followup = FOLLOWUP if followup is None else followup
    if mode == "aez-pooled":
        if not pooled_file.exists():
            raise ValueError(f"Missing {pooled_file}. Prepare the pooled fits with the fit-pooled command.")
        data = pd.read_csv(pooled_file)
        data = data.loc[data["threshold"] == 8].copy()
        data["inference_ratio"] = data["ratio"]
    elif mode == "aez-taxon":
        source = pd.read_csv(followup / "selected_coefficients_5_vs_8.csv")
        data = source.loc[source["threshold"] == 8].copy()
    else:
        data = _global_responses(taxon_pooled, followup)

    if not global_mode:
        unmatched = _global_responses(taxon_pooled, followup)
        unmatched["aez"] = UNASSIGNED
        unmatched["scope"] = "global_unassigned"
        data = pd.concat([data, unmatched], ignore_index=True)

    flags = data["composition_capped"].eq(True) if "composition_capped" in data else False
    similarity = data["component"] == "composition"
    ratio = data["inference_ratio"].where(data["estimable"])
    data["composition_capped"] = similarity & ((ratio > 1) | flags)
    data["response"] = ratio.where(~similarity, ratio.clip(upper=1))
    if (data["response"].dropna() < 0).any() or np.isinf(data["response"]).any():
        raise ValueError(f"Invalid relative response for {mode}")

    zones = ("Global",) if global_mode else (*ZONES, UNASSIGNED)
    taxa = (POOLED,) if taxon_pooled else TAXA
    expected = pd.MultiIndex.from_product([zones, taxa, CLASSES, COMPONENTS], names=RESPONSE_KEYS)
    indexed = data.set_index(RESPONSE_KEYS)
    if indexed.index.has_duplicates or set(indexed.index) != set(expected):
        raise ValueError(f"Coefficient keys do not match the expected grid for {mode}")
    data = indexed.reindex(expected).reset_index()
    reference = data["pressure_class"] == "primary_minimal"
    if not data.loc[reference, "response"].eq(1).all():
        raise ValueError(f"Baseline response is not exactly one for {mode}")
    fields = [*RESPONSE_KEYS, "scope", "response", "estimable", "composition_capped"]
    for optional in ("local_studies", "climate_studies", "global_studies", "taxon_local_studies"):
        if optional in data:
            fields.append(optional)
    return data[fields]


def transition_effects(coefficients: pd.DataFrame) -> pd.DataFrame:
    """Component response change for a full conversion between two pressure classes."""
    by_class = coefficients.pivot(index=["aez", "taxon_group", "pressure_class"],
                                  columns="component", values="response").reset_index()
    by_class.columns.name = None
    effects = by_class.merge(by_class, on=["aez", "taxon_group"], suffixes=("_from", "_to"))
    effects["delta_abundance"] = effects["abundance_to"] - effects["abundance_from"]
    effects["delta_composition"] = effects["composition_to"] - effects["composition_from"]
    return effects.rename(columns={"pressure_class_from": "from_class", "pressure_class_to": "to_class"})


@dataclass(frozen=True)
class Scores:
    # Component and BII arrays are indexed by cell, then output taxon.
    abundance: np.ndarray
    composition: np.ndarray
    bii: np.ndarray
    scored_area: np.ndarray


class Scorer:
    def __init__(self, coefficients: pd.DataFrame, zones: np.ndarray):
        groups = set(coefficients["taxon_group"])
        model_taxa = (POOLED,) if groups == {POOLED} else TAXA
        self.taxa = model_taxa if model_taxa == (POOLED,) else (*model_taxa, ALL_TAXA)
        geography = coefficients["aez"].unique()
        self.groups = []
        for aez in geography:
            cells = np.arange(zones.size) if aez == "Global" else np.flatnonzero(zones == aez)
            if cells.size:
                values = coefficients.loc[coefficients["aez"] == aez, "response"].to_numpy()
                # Coefficients are ordered by taxon, class, then component.
                table = values.reshape(len(model_taxa), len(CLASSES), len(COMPONENTS))
                self.groups.append((cells, table.transpose(1, 0, 2).reshape(len(CLASSES), -1)))
        if sum(cells.size for cells, _ in self.groups) != zones.size:
            raise ValueError("Some modeled cells have no coefficient geography")

    def score(self, fractions: np.ndarray, cell_area: np.ndarray) -> Scores:
        included = fractions.sum(axis=1)
        normalized = np.divide(fractions, included[:, None], out=np.zeros_like(fractions),
                               where=included[:, None] > 0)
        components = np.full((included.size, len(self.taxa), len(COMPONENTS)), np.nan)
        pooled = self.taxa == (POOLED,)
        n_model_taxa = len(self.taxa) if pooled else len(self.taxa) - 1
        for cells, coefficients in self.groups:
            weights = normalized[cells]
            missing = ~np.isfinite(coefficients)
            fitted = weights @ np.where(missing, 0, coefficients)
            if missing.any():
                unsupported = (weights > 0) @ missing
                fitted[unsupported] = np.nan
            components[cells, :n_model_taxa] = fitted.reshape(cells.size, n_model_taxa, len(COMPONENTS))
        components[included == 0] = np.nan
        abundance = components[:, :, 0]
        # Remove any floating point overshoot after mixing coefficients <= 1.
        composition = np.minimum(components[:, :, 1], 1)
        bii = abundance * composition
        if not pooled:
            abundance[:, -1] = abundance[:, :-1].mean(axis=1)
            composition[:, -1] = composition[:, :-1].mean(axis=1)
            bii[:, -1] = bii[:, :-1].mean(axis=1)
        scored_area = np.where(np.isfinite(bii), (included * cell_area)[:, None], 0)
        return Scores(abundance, composition, bii, scored_area)
