"""Geography and fixed 2010 land-use mixtures on the Demeter grid."""

from dataclasses import dataclass

import geopandas as gpd
import netCDF4
import numpy as np
import pandas as pd
import shapely
from scipy.ndimage import convolve1d

from .inputs import CELL_AREA_BY_ROW, LAT, LON, REPO, SHAPE, Stock

SPATIAL = REPO / "00_spatial_data"
AEZ_SHAPEFILE = SPATIAL / "aez" / "AEZ_shp_file.shp"
COUNTRY_SHAPEFILE = SPATIAL / "naturalearth_10m_countries" / "ne_10m_admin_0_countries.shp"
LUH2 = REPO / "archive" / "bii_hansen" / "input" / "luh2" / "raw" / "luh2_v2h_states_850-2015.nc"
ZONES = tuple(f"AEZ{i}" for i in range(1, 19))
UNASSIGNED = "Unassigned"
CLASSES = ("primary_minimal", "primary_other", "secondary", "plantation", "cropland", "pasture", "urban")
CLASS_INDEX = {name: index for index, name in enumerate(CLASSES)}
CROPS = ("pdr", "wht", "gro", "v_f", "osd", "c_b", "pfb", "ocr", "bio")
PROFILES = ("baseline_luh2", "forest_as_secondary", "grass_as_pasture")
FOREST_HISTORY_PROFILE = "forest_history20_grass_as_pasture"
SPLIT_CLASSES_PROFILE = "split_classes"
RUN_PROFILES = (*PROFILES, FOREST_HISTORY_PROFILE, SPLIT_CLASSES_PROFILE)


def delivery_profiles(delivery: str) -> tuple[str, ...]:
    return (SPLIT_CLASSES_PROFILE,) if delivery == "updated" else (*PROFILES, FOREST_HISTORY_PROFILE)

PROFILE_LABELS = {
    "baseline_luh2": "LUH2 forest and grass mixtures",
    SPLIT_CLASSES_PROFILE: "Natural and managed land uses from updated Demeter",
    "forest_as_secondary": "All forest treated as secondary",
    "grass_as_pasture": "All grass treated as pasture",
    FOREST_HISTORY_PROFILE: "20-year forest history proxy · all grass treated as pasture",
}


@dataclass(frozen=True)
class Mixture:
    shares: np.ndarray
    source: np.ndarray


@dataclass(frozen=True)
class Context:
    cells: pd.DataFrame
    forest: Mixture
    grass: Mixture

    @property
    def ids(self) -> np.ndarray:
        return self.cells["cell_id"].to_numpy()

    @property
    def cell_area(self) -> np.ndarray:
        return self.cells["cell_area_km2"].to_numpy()

    def validate_domain(self, stock: Stock, label: str) -> None:
        if not np.array_equal(stock.land_cells, self.ids):
            raise ValueError(f"Positive-land grid changed for {label}")
        if not np.array_equal(stock.region[self.ids], self.cells["eppa_region_id"]):
            raise ValueError(f"EPPA-region grid changed for {label}")

    def pressure_fractions(self, stock: Stock, profile: str,
                           primary_forest_fraction: np.ndarray | None = None) -> np.ndarray:
        """Return whole-cell shares, indexed by cell and PREDICTS class."""
        if profile not in RUN_PROFILES:
            raise ValueError(f"Unknown crosswalk profile {profile}")
        split = "managed_forest" in stock.classes
        if split != (profile == SPLIT_CLASSES_PROFILE):
            raise ValueError(f"Crosswalk {profile} does not match the Demeter classes")

        def share(name):
            return stock.fraction(name)[self.ids]

        fractions = np.zeros((self.ids.size, len(CLASSES)))
        fractions[:, CLASS_INDEX["cropland"]] = np.stack([share(name) for name in CROPS]).sum(axis=0)
        forest = share("fors")
        grass = share("grass")
        if profile == FOREST_HISTORY_PROFILE:
            if primary_forest_fraction is None or primary_forest_fraction.shape != forest.shape:
                raise ValueError("Forest-history scoring requires one tracked primary fraction per cell")
            if not np.all((0 <= primary_forest_fraction) & (primary_forest_fraction <= forest + 1e-12)):
                raise ValueError("Primary forest must be contained within the Demeter forest stock")
            primary = np.minimum(primary_forest_fraction, forest)
            fractions[:, CLASS_INDEX["primary_minimal"]] += primary
            fractions[:, CLASS_INDEX["secondary"]] += forest - primary
        elif profile == "forest_as_secondary":
            fractions[:, CLASS_INDEX["secondary"]] += forest
        else:
            fractions[:, CLASS_INDEX["primary_minimal"]] += forest * self.forest.shares[:, 0]
            fractions[:, CLASS_INDEX["secondary"]] += forest * self.forest.shares[:, 1]
        if split:
            fractions[:, CLASS_INDEX["plantation"]] += share("managed_forest")
            fractions[:, CLASS_INDEX["pasture"]] += share("grazed_pasture")
            fractions[:, CLASS_INDEX["primary_minimal"]] += grass * self.grass.shares[:, 0]
            fractions[:, CLASS_INDEX["secondary"]] += grass * self.grass.shares[:, 1]
        elif profile in ("grass_as_pasture", FOREST_HISTORY_PROFILE):
            fractions[:, CLASS_INDEX["pasture"]] += grass
        else:
            fractions[:, CLASS_INDEX["primary_minimal"]] += grass * self.grass.shares[:, 0]
            fractions[:, CLASS_INDEX["secondary"]] += grass * self.grass.shares[:, 1]
            fractions[:, CLASS_INDEX["pasture"]] += grass * self.grass.shares[:, 2]
        expected = stock.land_fraction[self.ids] - share("other")
        if not np.allclose(fractions.sum(axis=1), expected, rtol=0, atol=1e-12):
            raise ValueError("Crosswalk did not conserve classified land area")
        return fractions


def geography_polygons() -> tuple[gpd.GeoDataFrame, gpd.GeoDataFrame]:
    aez = gpd.read_file(AEZ_SHAPEFILE, columns=["AEZ"]).to_crs(4326).rename(columns={"AEZ": "aez"})
    countries = gpd.read_file(
        COUNTRY_SHAPEFILE, columns=["ADM0_A3", "ADMIN", "CONTINENT"],
    ).to_crs(4326).rename(columns={
        "ADM0_A3": "country", "ADMIN": "country_name", "CONTINENT": "continent",
    })
    for layer in (aez, countries):
        layer.geometry = layer.geometry.make_valid()
    if set(aez["aez"]) != set(ZONES) or countries["country"].duplicated().any():
        raise ValueError("Unexpected AEZ or country boundary identifiers")
    return aez, countries


def unit_geography(points: gpd.GeoDataFrame, polygons: gpd.GeoDataFrame, key: str) -> tuple[np.ndarray, np.ndarray]:
    """Assign by center, breaking ambiguous or missing matches by area."""
    dissolved = polygons[[key, "geometry"]].dissolve(by=key, as_index=False)
    centers = points.sjoin(dissolved, predicate="intersects")
    distinct_matches = centers.groupby(level=0)[key].nunique()
    unique_points = distinct_matches.index[distinct_matches == 1]
    unique = centers.loc[unique_points, key].groupby(level=0).first()
    assigned = unique.reindex(points.index)
    sources = pd.Series(np.where(assigned.notna(), "center", "unassigned"), index=points.index)

    unresolved = points.loc[assigned.isna()]
    x = unresolved.geometry.x.to_numpy()
    y = unresolved.geometry.y.to_numpy()
    boxes = gpd.GeoDataFrame(
        geometry=shapely.box(x - 0.25, y - 0.25, x + 0.25, y + 0.25),
        index=unresolved.index, crs=4326,
    )
    candidates = boxes.sjoin(dissolved, predicate="intersects")
    if not candidates.empty:
        projected_boxes = boxes.to_crs(6933).geometry
        projected_polygons = dissolved.to_crs(6933).geometry
        area = shapely.area(shapely.intersection(
            projected_boxes.loc[candidates.index].array,
            projected_polygons.loc[candidates["index_right"]].array,
        ))
        best = candidates.assign(overlap=area).query("overlap > 0").sort_values(
            ["overlap", key], ascending=[False, True],
        )
        best = best.loc[~best.index.duplicated()]
        assigned.loc[best.index] = best[key]
        sources.loc[best.index] = "greatest_overlap"
    return assigned.fillna(UNASSIGNED).to_numpy(), sources.to_numpy()


def _luh2_areas() -> tuple[np.ndarray, np.ndarray]:
    with netCDF4.Dataset(LUH2) as ds:
        latitude, longitude = ds["lat"][:], ds["lon"][:]
        expected_lat = (LAT[:, None] + np.array([0.125, -0.125])).reshape(-1)
        expected_lon = (LON[:, None] + np.array([-0.125, 0.125])).reshape(-1)
        if not (np.array_equal(latitude, expected_lat) and np.array_equal(longitude, expected_lon)):
            raise ValueError("LUH2 coordinates do not nest inside the Demeter grid")
        if not ds["time"].units.startswith("years since 850-01-01"):
            raise ValueError("Unexpected LUH2 time origin")
        index = int(np.flatnonzero(ds["time"][:] == 2010 - 850).item())
        subcell_area = np.sin(np.deg2rad(latitude + 0.125)) - np.sin(np.deg2rad(latitude - 0.125))

        def area(name):
            fraction = ds[name][index].astype(np.float64).filled(0)
            if not np.all(np.isfinite(fraction) & (fraction >= 0) & (fraction <= 1.000001)):
                raise ValueError(f"Invalid 2010 LUH2 fractions for {name}")
            return (fraction * subcell_area[:, None]).reshape(LAT.size, 2, LON.size, 2).sum(axis=(1, 3))

        forest = np.stack([area("primf"), area("secdf")])
        grass = np.stack([area("primn"), area("secdn"), area("pastr") + area("range")])
    return forest, grass


def mixture(areas: np.ndarray, cells: np.ndarray, aez: np.ndarray) -> Mixture:
    nclasses = areas.shape[0]
    by_cell = areas.reshape(nclasses, -1)[:, cells].T
    totals = by_cell.sum(axis=1)
    shares = np.zeros_like(by_cell)
    direct = totals > 1e-15
    shares[direct] = by_cell[direct] / totals[direct, None]
    sources = np.full(cells.size, "cell", dtype=object)

    # Longitude wraps at the antimeridian. Latitude stops at the poles.
    nearby = convolve1d(areas, np.ones(3), axis=2, mode="wrap")
    nearby = convolve1d(nearby, np.ones(3), axis=1, mode="constant")
    nearby = nearby.reshape(nclasses, -1)[:, cells].T
    local = (~direct) & (nearby.sum(axis=1) > 1e-15)
    shares[local] = nearby[local] / nearby[local].sum(axis=1, keepdims=True)
    sources[local] = "neighborhood"
    missing = ~(direct | local)
    for zone in ZONES:
        members = aez == zone
        pool = by_cell[members].sum(axis=0)
        if pool.sum() > 1e-15:
            take = missing & members
            shares[take] = pool / pool.sum()
            sources[take] = "aez"
            missing[take] = False
    domain = by_cell.sum(axis=0)
    if domain.sum() <= 1e-15:
        raise ValueError("No matching LUH2 land-use mixture for the modeled domain")
    shares[missing] = domain / domain.sum()
    sources[missing] = "domain"
    return Mixture(shares, sources)


def build_context(stock: Stock) -> Context:
    ids = stock.land_cells
    row, col = np.divmod(ids, SHAPE[1])
    points = gpd.GeoDataFrame(geometry=gpd.points_from_xy(LON[col], LAT[row]), crs=4326)
    aez, countries = geography_polygons()
    zones, zone_sources = unit_geography(points, aez, "aez")
    country, country_sources = unit_geography(points, countries, "country")
    names = countries.set_index("country")
    forest_areas, grass_areas = _luh2_areas()
    if "grazed_pasture" in stock.classes:
        grass_areas = grass_areas[:2]
    forest_mix = mixture(forest_areas, ids, zones)
    grass_mix = mixture(grass_areas, ids, zones)
    cells = pd.DataFrame({
        "cell_id": ids, "latitude": LAT[row], "longitude": LON[col],
        "cell_area_km2": CELL_AREA_BY_ROW[row], "eppa_region_id": stock.region[ids].astype(int),
        "aez": zones, "aez_assignment": zone_sources,
        "country": country, "country_assignment": country_sources,
        "country_name": names["country_name"].reindex(country).fillna(UNASSIGNED).to_numpy(),
        "continent": names["continent"].reindex(country).fillna(UNASSIGNED).to_numpy(),
        "forest_mixture_source": forest_mix.source, "grass_mixture_source": grass_mix.source,
        "forest_primary_share": forest_mix.shares[:, 0], "forest_secondary_share": forest_mix.shares[:, 1],
        "grass_primary_share": grass_mix.shares[:, 0], "grass_secondary_share": grass_mix.shares[:, 1],
        "grass_pasture_share": grass_mix.shares[:, 2] if grass_mix.shares.shape[1] == 3 else 0.0,
    })
    return Context(cells, forest_mix, grass_mix)
