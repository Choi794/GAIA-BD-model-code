import os
import sys
import numpy as np
import pandas as pd

BASE_DIR = r"E:\GAIA_BD\The Biodiversity Knowledge Paradox\Revision\Python_code\example_data"
OUTPUT_DIR = os.path.join(BASE_DIR, "results_direct_final")
NUM_PERMUTATIONS = 100
SEED = 88779


def terminal_slope_direct(counts, num_permutations=100, seed=88779):
    # One integer species ID per observation; no observation-by-species matrix.
    counts = np.asarray(counts, dtype=np.int64)
    n = int(counts.sum())
    m = (9 * n) // 10  
    if n < 1:
        raise ValueError("At least one observation is required.")
    if num_permutations < 1:
        raise ValueError("num_permutations must be positive.")

    species_ids = np.repeat(np.arange(len(counts), dtype=np.int32), counts)
    s100 = int(np.count_nonzero(counts))
    rng = np.random.default_rng(seed)
    slopes = np.empty(num_permutations, dtype=np.float64)
    for i in range(num_permutations):
        rng.shuffle(species_ids)
        s90 = np.unique(species_ids[:m]).size
        slopes[i] = (s100 - s90) / (n - m)

    mean_slope = float(slopes.mean())
    return mean_slope, 1.0 - mean_slope, n, s100


def process(fn):
    total = pd.read_csv(fn)

    required = {"hexID", "species", "NumObs"}
    missing = required.difference(total.columns)
    if missing:
        raise ValueError(f"Missing columns: {sorted(missing)}")
    if total["hexID"].isna().any():
        raise ValueError("hexID contains missing values.")
    hex_ids = total["hexID"].unique()
    # Original implementation processes one hexagon per CSV.
    # Fail explicitly instead of silently ignoring additional hexagons.
    if len(hex_ids) != 1:
        raise ValueError(f"Expected one hexID per CSV; found {len(hex_ids)}: {fn}")
    cell = total[total["hexID"] == hex_ids[0]].dropna(subset=["species"]).copy()
    if cell.empty:
        return
    values = pd.to_numeric(cell["NumObs"], errors="raise")
    if (not np.isfinite(values.to_numpy()).all()
            or (values < 0).any() or (values != np.floor(values)).any()):
        raise ValueError("NumObs must contain finite, non-negative integers.")
    cell["NumObs"] = values.astype(np.int64)
    species_counts = cell.groupby("species")["NumObs"].sum()
    species_counts = species_counts[species_counts > 0]
    counts = species_counts.to_numpy(dtype=np.int64)
    if counts.sum() < 10:
        return
    print("number of species:", len(counts))
    print("number of observations:", int(counts.sum()))

    slope, completeness, n, s100 = terminal_slope_direct(
        counts, num_permutations=NUM_PERMUTATIONS, seed=SEED
    )
    print(hex_ids[0], "slope:", slope, "completeness:", completeness)
    result = pd.DataFrame([{
        "hexID": hex_ids[0], "slope": slope, "NumObs": n,
        "NumSpecies": s100, "completeness": completeness,
    }])
    os.makedirs(OUTPUT_DIR, exist_ok=True)
    fid = os.path.splitext(os.path.basename(fn))[0]
    output_file = os.path.join(OUTPUT_DIR, f"{fid}_inventory_completeness.csv")
    result.to_csv(output_file, index=False)
    print(f"Saved: {output_file}")


if __name__ == "__main__":
    if len(sys.argv) != 3:
        raise SystemExit("Usage: python Inventory_completeness_direct.py START STOP")
    start, stop = int(sys.argv[1]), int(sys.argv[2])
    if start < 0 or stop <= start:
        raise SystemExit("Require 0 <= START < STOP.")
    file_list_path = os.path.join(BASE_DIR, "file_list.txt")
    with open(file_list_path, "r", encoding="utf-8-sig") as f:
        files = [line.strip() for line in f if line.strip()]
    for entry in files[start:stop]:
        fid = os.path.basename(entry)
        fn = os.path.join(BASE_DIR, fid)
        print(f"Start processing {fn}")
        process(fn)
