"""Account for recorded turnover and the minimum additional change implied by stocks."""

import numpy as np

from ...code.crosswalk import CLASS_INDEX, CLASSES
from ...code.inputs import decode_transitions
from .inputs import GROUPS

PRIMARY, SECONDARY = CLASS_INDEX["primary_minimal"], CLASS_INDEX["secondary"]
UNSCORED = len(CLASSES)
PRESSURES = (*CLASSES, "unscored")
# Entering either natural class always starts with secondary status.
ENTRY = (
    SECONDARY,
    SECONDARY,
    CLASS_INDEX["plantation"],
    CLASS_INDEX["pasture"],
    CLASS_INDEX["cropland"],
    UNSCORED,
    UNSCORED,
)


def group_stock(stock, ids, class_groups):
    totals = np.zeros((len(GROUPS), len(ids)))
    for name in stock.classes:
        totals[class_groups[name]] += stock.fraction(name)[ids]
    totals[-1] = stock.water[ids]
    return totals


def reported_flows(product, year, stock, ids, class_groups, area, scale):
    shape = (len(GROUPS), len(GROUPS), len(ids))
    if year not in product.transitions:
        return np.zeros(shape)
    rows = decode_transitions(product.transitions[year], product.scenario, year, product.classes)
    cells = rows["cell_id"].to_numpy()
    if not (
        np.array_equal(stock.region[cells], rows.region_id)
        and np.array_equal(stock.basin[cells], rows.metric_id)
    ):
        raise ValueError(f"Transition region/basin disagrees with the {year} map")
    local = np.searchsorted(ids, cells)
    source = rows.from_class.map(class_groups).to_numpy(dtype=int)
    target = rows.to_class.map(class_groups).to_numpy(dtype=int)
    key = np.ravel_multi_index((source, target, local), shape)
    totals = np.bincount(key, weights=rows.area_km2.to_numpy(), minlength=np.prod(shape))
    return totals.reshape(shape) / (area * scale)


def reconcile(opening, closing, recorded):
    # Stocks are independently rounded to float32. Use water as the balancing
    # account for that closure error only; all Demeter land stocks remain exact.
    residual = closing - opening - (recorded.sum(axis=0) - recorded.sum(axis=1))
    residual[-1] = -residual[:-1].sum(axis=0)
    losses = np.maximum(-residual, 0)
    gains = np.maximum(residual, 0)
    total = gains.sum(axis=0)
    destinations = np.divide(gains, total, out=np.zeros_like(gains), where=total > 0)
    return losses[:, None, :] * destinations[None, :, :], residual


def advance(opening, primary, closing, outflow, policy):
    """Allocate gross external removals within forest and within grassland."""
    opening_share = np.divide(primary, opening, out=np.zeros_like(primary), where=opening > 0)
    if policy == "proportional":
        loss = np.minimum(opening, outflow) * opening_share
    elif policy == "secondary-first":
        loss = np.minimum(primary, np.maximum(outflow - (opening - primary), 0))
    else:
        raise ValueError(f"Unknown clearing order {policy}")
    surviving = primary - loss
    if np.any(surviving > closing + 1e-12) or np.any(surviving < -1e-12):
        raise ValueError("Closing natural stocks cannot accommodate surviving primary vegetation")
    surviving = np.clip(surviving, 0, closing)
    removed_share = np.divide(primary - surviving, outflow, out=np.zeros_like(primary), where=outflow > 0)
    return surviving, np.clip(removed_share, 0, 1), opening_share


def pressure_stock(totals, primary):
    result = np.zeros((totals.shape[1], len(CLASSES)))
    result[:, PRIMARY] = primary.sum(axis=0)
    result[:, SECONDARY] = (totals[:2] - primary).sum(axis=0)
    for group in range(2, 5):
        result[:, ENTRY[group]] = totals[group]
    return result


def tagged_flows(flows, removed_share, opening_share):
    """Yield physical and pressure endpoints with vectorized, distinct cell indices."""
    for source, by_target in enumerate(flows):
        for target, amounts in enumerate(by_target):
            cells = np.flatnonzero(amounts)
            if not cells.size:
                continue
            amount = amounts[cells]
            target_pressure = ENTRY[target]
            if source >= 2:
                yield source, target, ENTRY[source], target_pressure, cells, amount
                continue
            # An alias-to-alias movement inside one natural class retains its tag.
            share = opening_share if source == target else removed_share
            primary = amount * share[source, cells]
            for start, end, portion in (
                (PRIMARY, PRIMARY if source == target else target_pressure, primary),
                (SECONDARY, target_pressure, amount - primary),
            ):
                take = portion > 0
                if take.any():
                    yield source, target, start, end, cells[take], portion[take]


def weighted_change(net, scorer):
    """Sum flow fraction times (destination - source response), by taxon and component.

    By linearity, the signed net fraction for each pressure can be multiplied by
    its response once. Missing responses propagate when that pressure contributes.
    """
    pooled = len(scorer.taxa) == 1
    n_model = len(scorer.taxa) if pooled else len(scorer.taxa) - 1
    change = np.empty((len(net), n_model, 2))
    for cells, coeff in scorer.groups:
        weights = net[cells]
        valid = np.isfinite(coeff)
        value = weights @ np.where(valid, coeff, 0)
        value[(weights != 0) @ ~valid] = np.nan
        change[cells] = value.reshape(len(cells), n_model, 2)
    if not pooled:
        change = np.concatenate((change, change.mean(axis=1, keepdims=True)), axis=1)
    return change
