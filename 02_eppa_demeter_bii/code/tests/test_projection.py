import numpy as np
import pandas as pd
import pytest
from eppa_demeter_bii.coefficients import (
    COMPONENTS,
    POOLED,
    RESPONSE_KEYS,
    TAXA,
    Scorer,
    read_coefficients,
    transition_effects,
)
from eppa_demeter_bii.crosswalk import (
    CLASS_INDEX,
    CLASSES,
    FOREST_HISTORY_PROFILE,
    SPLIT_CLASSES_PROFILE,
    UNASSIGNED,
    ZONES,
    Context,
    Mixture,
    mixture,
)
from eppa_demeter_bii.forest import advance_forest, forest_seed
from eppa_demeter_bii.inputs import (
    CELL_COUNT,
    LAT,
    LON,
    PFT_INDEX,
    PFTS,
    TRANSITION_DTYPE,
    UPDATED_PFTS,
    Stock,
    decode_transitions,
    pivot_transitions,
    transition_net,
)
from eppa_demeter_bii.products import Aggregator, with_baseline_change


def response_table(taxa):
    index = pd.MultiIndex.from_product(
        [["Global"], taxa, CLASSES, COMPONENTS], names=RESPONSE_KEYS,
    )
    table = index.to_frame(index=False)
    table["response"] = 1.0
    return table


def test_converter_decodes_full_scenario_and_pivots(tmp_path):
    name = "lnd_area_proj_13_high_meat_inc_elas"
    path = tmp_path / "transitions.dat"
    raw = np.array(
        [
            (LAT[1], LON[2], 8, 100, 1.5, name.encode()[:32], 2020, b"fors", b"wht"),
            (LAT[1], LON[2], 8, 100, 2.5, name.encode()[:32], 2020, b"fors", b"wht"),
            (LAT[1], LON[2], 8, 100, 3.0, name.encode()[:32], 2020, b"grass", b"fors"),
        ],
        dtype=TRANSITION_DTYPE,
    )
    raw.tofile(path)
    table = decode_transitions(path, name, 2020)
    assert table["scenario"].unique().tolist() == [name]
    assert table["cell_id"].unique().tolist() == [722]
    assert table["area_km2"].sum() == 7.0
    pivot = pivot_transitions(table)
    assert pivot.loc[0, "fors to wht"] == 4.0
    assert pivot.loc[0, "grass to fors"] == 3.0
    stock = Stock(np.empty(0), np.empty(0), np.full(CELL_COUNT, 8), np.full(CELL_COUNT, 100), 0)
    delta = transition_net(table, stock)
    assert delta[PFT_INDEX["wht"], 722] == 4.0
    assert delta[PFT_INDEX["fors"], 722] == -1.0
    assert delta[PFT_INDEX["grass"], 722] == -3.0
    assert delta.sum() == 0.0
    with pytest.raises(ValueError, match="scenario or year"):
        decode_transitions(path, name, 2015)
    with path.open("ab") as handle:
        handle.write(b"\x00")
    with pytest.raises(ValueError, match="Partial"):
        decode_transitions(path, name, 2020)


def test_mixture_fallback_and_wrap():
    areas = np.zeros((2, 3, 9))
    areas[:, 0, 0] = [3, 1]
    cells = np.array([0, 8, 5, 14])
    aez = np.array(["AEZ1", "AEZ1", "AEZ1", "AEZ2"])
    result = mixture(areas, cells, aez)
    assert list(result.source) == ["cell", "neighborhood", "aez", "domain"]
    np.testing.assert_allclose(result.shares, [[0.75, 0.25]] * 4)


def test_crosswalk_conserves_area_and_sensitivity():
    stock_fractions = np.zeros((len(PFTS), 2))
    for pft, fraction in {"wht": 0.1, "fors": 0.3, "grass": 0.2, "other": 0.25}.items():
        stock_fractions[PFT_INDEX[pft], 0] = fraction
    stock_fractions[PFT_INDEX["other"], 1] = 1.0
    stock = Stock(stock_fractions, np.array([0.15, 0]), np.ones(2), np.full(2, 100), 0)
    context = Context(
        pd.DataFrame({"cell_id": [0, 1]}),
        Mixture(np.tile([0.5, 0.5], (2, 1)), np.tile("cell", 2)),
        Mixture(np.tile([0.5, 0.2, 0.3], (2, 1)), np.tile("cell", 2)),
    )
    result = context.pressure_fractions(stock, "baseline_luh2")
    np.testing.assert_allclose(result[0], [0.25, 0, 0.19, 0, 0.1, 0.06, 0])
    for profile in ("baseline_luh2", "forest_as_secondary", "grass_as_pasture"):
        np.testing.assert_allclose(context.pressure_fractions(stock, profile).sum(axis=1), [0.6, 0])
    assert context.pressure_fractions(stock, "forest_as_secondary")[0, CLASS_INDEX["secondary"]] == pytest.approx(0.34)
    assert context.pressure_fractions(stock, "grass_as_pasture")[0, CLASS_INDEX["pasture"]] == pytest.approx(0.2)
    tracked = context.pressure_fractions(stock, FOREST_HISTORY_PROFILE, np.array([0.2, 0]))
    np.testing.assert_allclose(tracked[0], [0.2, 0, 0.1, 0, 0.1, 0.2, 0])


def test_scoring_keeps_components_and_weights_mixed_cells():
    table = response_table([POOLED])
    is_crop = table["pressure_class"] == "cropland"
    table.loc[is_crop, "response"] = [0.5, 0.4]
    scorer = Scorer(table, np.array(["AEZ1", "AEZ2", "AEZ1"]))
    fractions = np.zeros((3, len(CLASSES)))
    fractions[:, CLASS_INDEX["primary_minimal"]] = [0.125, 1, 0]
    fractions[:, CLASS_INDEX["cropland"]] = [0.375, 0, 0]
    scores = scorer.score(fractions, np.array([100, 200, 50]))
    assert scores.abundance[0, 0] == pytest.approx(0.625)
    assert scores.composition[0, 0] == pytest.approx(0.55)
    assert scores.bii[0, 0] == pytest.approx(0.34375)
    np.testing.assert_array_equal(scores.scored_area[:, 0], [50, 200, 0])
    assert np.isnan(scores.bii[2, 0])
    aggregator = Aggregator(pd.DataFrame({"aez": ["AEZ1", "AEZ2", "AEZ1"]}), ("global", "aez"))
    result = aggregator.summarize(scores, np.array([80, 200, 50]), np.array([50, 200, 0]), (POOLED,), "test", 2010)
    result = with_baseline_change(result)
    assert result.iloc[0]["bii"] == pytest.approx((50 * 0.34375 + 200) / 250)
    assert result.iloc[0]["scored_share"] == pytest.approx(250 / 330)
    assert result["bii_change_pp_from_2010"].eq(0).all()
    effects = transition_effects(table)
    change = effects.query("from_class == 'primary_minimal' and to_class == 'cropland'").iloc[0]
    assert change["delta_abundance"] == pytest.approx(-0.5)
    assert change["delta_composition"] == pytest.approx(-0.6)


def test_taxon_headline_averages_bii_and_requires_common_coverage():
    table = response_table(TAXA)
    is_crop = table["pressure_class"] == "cropland"
    table.loc[is_crop, "response"] = [0.3, 1, 1.5, 0.2] * 3
    scorer = Scorer(table, np.array(["AEZ1", "AEZ1"]))
    fractions = np.zeros((2, len(CLASSES)))
    fractions[0, CLASS_INDEX["cropland"]] = 1
    fractions[1, CLASS_INDEX["primary_minimal"]] = 1
    scores = scorer.score(fractions, np.array([1.0, 1.0]))
    assert scores.bii[0, -1] == pytest.approx(0.3)
    assert scores.abundance[0, -1] * scores.composition[0, -1] == pytest.approx(0.54)

    table.loc[is_crop & (table["taxon_group"] == TAXA[0]) & (table["component"] == "composition"), "response"] = np.nan
    scores = Scorer(table, np.array(["AEZ1", "AEZ1"])).score(fractions, np.array([1.0, 1.0]))
    assert scores.abundance[0, 0] == pytest.approx(0.3)
    assert np.isnan(scores.bii[0, 0]) and np.isnan(scores.bii[0, -1])
    assert scores.scored_area[0, -1] == 0
    np.testing.assert_array_equal(scores.bii[1], np.ones(7))


def test_coefficient_loader_caps_similarity_but_keeps_abundance(tmp_path, monkeypatch):
    monkeypatch.setattr("eppa_demeter_bii.coefficients.FOLLOWUP", tmp_path)
    table = response_table(TAXA)
    table["scope"] = "global"
    table["estimable"] = True
    table["ratio"] = table["response"]
    table["inference_ratio"] = table["response"]
    table.loc[table["pressure_class"] == "cropland", ["ratio", "inference_ratio"]] = 1.2
    table.to_csv(tmp_path / "global_response_coefficients.csv", index=False)
    result = read_coefficients("global-taxon", tmp_path / "unused.csv")
    crop = result[result["pressure_class"] == "cropland"]
    np.testing.assert_allclose(crop["response"], [1.2, 1] * 6)
    np.testing.assert_array_equal(crop["composition_capped"], [False, True] * 6)


def test_aez_loader_uses_eight_study_table_and_global_fallback(tmp_path, monkeypatch):
    monkeypatch.setattr("eppa_demeter_bii.coefficients.FOLLOWUP", tmp_path)
    table = response_table(TAXA)
    table["scope"] = "global"
    table["estimable"] = True
    abundance = (table["component"] == "abundance") & (table["pressure_class"] == "cropland")
    table["inference_ratio"] = np.where(abundance, 0.4, 1.0)
    table.to_csv(tmp_path / "global_response_coefficients.csv", index=False)

    selection = table.drop(columns="aez").merge(pd.DataFrame({"aez": ZONES, "threshold": 8}), how="cross")
    is_crop = (selection["component"] == "abundance") & (selection["pressure_class"] == "cropland")
    selection.loc[is_crop, "scope"] = "aez_group"
    selection.loc[is_crop, "inference_ratio"] = 0.7
    distractor = selection.assign(threshold=5)
    distractor.loc[is_crop, "inference_ratio"] = 0.9
    pd.concat([selection, distractor]).to_csv(tmp_path / "selected_coefficients_5_vs_8.csv", index=False)

    responses = read_coefficients("aez-taxon", tmp_path / "unused.csv")
    scorer = Scorer(responses, np.array(["AEZ1", UNASSIGNED]))
    fractions = np.zeros((2, len(CLASSES)))
    fractions[:, CLASS_INDEX["cropland"]] = 1.0
    scores = scorer.score(fractions, np.ones(2))
    np.testing.assert_allclose(scores.bii[:, -1], [0.7, 0.4])


def test_global_pooled_is_its_own_model(tmp_path, monkeypatch):
    monkeypatch.setattr("eppa_demeter_bii.coefficients.FOLLOWUP", tmp_path)
    pooled = response_table(["Pooled_all_taxa"]).assign(scope="pooled", estimable=True, inference_ratio=1.0)
    taxon = response_table(TAXA).assign(scope="global", estimable=True, inference_ratio=1.0)
    pooled.loc[pooled["pressure_class"] == "cropland", "inference_ratio"] = [0.8, 1.2]
    taxon.loc[taxon["pressure_class"] == "cropland", "inference_ratio"] = 0.4
    pd.concat([pooled, taxon]).to_csv(tmp_path / "global_response_coefficients.csv", index=False)
    rows = read_coefficients("global-pooled", tmp_path / "unused.csv")
    scorer = Scorer(rows, np.array(["AEZ1", "AEZ2"]))
    fractions = np.zeros((2, len(CLASSES)))
    fractions[:, CLASS_INDEX["cropland"]] = 1
    assert scorer.taxa == (POOLED,)
    np.testing.assert_allclose(scorer.score(fractions, np.ones(2)).bii, [[0.8], [0.8]])


def test_forest_stock_reconciles_gross_flows_and_keeps_regrowth_secondary():
    clearing = np.array([[15.0, 5.0], [10.0, 30.0], [0.0, 0.0], [0.0, 0.0]])
    closing, losses = advance_forest(
        np.array([100.0, 30.0, 0.0, 25.0]), np.array([40.0, 15.0, 0.0, 25.0]),
        clearing, np.array([30.0, 20.0, 6.0, 5.0]), np.array([110.0, 10.0, 6.0, 30.0]),
    )
    np.testing.assert_allclose(closing, [32.0, 0.0, 0.0, 25.0])
    np.testing.assert_allclose(losses, [[6.0, 2.0], [3.75, 11.25], [0, 0], [0, 0]])
    with pytest.raises(ValueError, match="does not reconcile"):
        advance_forest(np.array([100.0]), np.array([40.0]), clearing[:1], np.array([30.0]), np.array([100.0]))


def test_observed_seed_overrides_only_covered_cells(tmp_path, monkeypatch):
    monkeypatch.setattr("eppa_demeter_bii.forest.luh2_primary_seed", lambda cells: (
        np.array([0.4, 0.5, 0.6]), np.full(3, "luh", dtype=object),
    ))
    path = tmp_path / "forest.csv"
    pd.DataFrame({"cell_id": [2, 4], "primary_share": [0, 0.9]}).to_csv(path, index=False)
    shares, sources = forest_seed(np.array([2, 3, 4]), path)
    np.testing.assert_array_equal(shares, [0, 0.5, 0.9])
    assert list(sources) == ["external:forest.csv", "luh", "external:forest.csv"]


def test_updated_crosswalk_keeps_explicit_classes_separate():
    parts = {"pdr": 0.1, "bio": 0.02, "fors": 0.14, "grass": 0.15,
             "managed_forest": 0.18, "grazed_pasture": 0.11, "other": 0.25}
    stock = Stock(np.array([[parts.get(name, 0)] for name in UPDATED_PFTS]),
                  np.array([0.05]), np.array([1]), np.array([100]), 0, UPDATED_PFTS)
    context = Context(pd.DataFrame({"cell_id": [0]}),
                      Mixture(np.array([[0.75, 0.25]]), np.array(["cell"])),
                      Mixture(np.array([[0.2, 0.8]]), np.array(["cell"])))
    mapped = context.pressure_fractions(stock, SPLIT_CLASSES_PROFILE)
    np.testing.assert_allclose(mapped[0], [0.135, 0, 0.155, 0.18, 0.12, 0.11, 0])
    with pytest.raises(ValueError, match="does not match"):
        context.pressure_fractions(stock, "baseline_luh2")


def test_updated_transitions_keep_separate_endpoints(tmp_path):
    path = tmp_path / "split.dat"
    scenario = "lnd_area_proj_00_BAU"
    np.array([(LAT[0], LON[0], 8, 100, 2.5, scenario.encode(), 2015,
               b"grazed_pasture", b"managed_forest")], dtype=TRANSITION_DTYPE).tofile(path)
    with pytest.raises(ValueError, match="Unexpected transition endpoints"):
        decode_transitions(path, scenario, 2015)
    table = decode_transitions(path, scenario, 2015, UPDATED_PFTS)
    stock = Stock(np.empty(0), np.empty(0), np.full(CELL_COUNT, 8),
                  np.full(CELL_COUNT, 100), 0, UPDATED_PFTS)
    delta = transition_net(table, stock)
    assert delta[UPDATED_PFTS.index("managed_forest"), 0] == 2.5
    assert delta[UPDATED_PFTS.index("grazed_pasture"), 0] == -2.5
    assert np.count_nonzero(delta) == 2
