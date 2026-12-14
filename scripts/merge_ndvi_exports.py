import pandas as pd
import os
import glob

# ─────────────────────────────────────────────
# MERGE GEE EXPORT CSVs
# Run this after downloading all CSVs from
# Google Drive folder 'GEE_exports' to
# data/raw/gee_exports/
# ─────────────────────────────────────────────

EXPORT_DIR = 'data/raw/gee_exports'


# ─────────────────────────────────────────────
# LANDSAT — merge all years
# ─────────────────────────────────────────────

print("Merging Landsat NDVI exports...")

landsat_files = glob.glob(os.path.join(EXPORT_DIR, 'ndvi_landsat_*.csv'))
landsat_files.sort()

if not landsat_files:
    print(f"No Landsat files found in {EXPORT_DIR}")
    print("Make sure you downloaded the CSVs from Google Drive")
else:
    landsat_dfs = []
    for f in landsat_files:
        df = pd.read_csv(f)
        landsat_dfs.append(df)
        print(f"  {os.path.basename(f)}: {len(df)} rows")

    df_landsat = pd.concat(landsat_dfs, ignore_index=True)
    df_landsat = df_landsat[['district_code', 'district_name',
                              'ndvi', 'year', 'sensor']].copy()
    df_landsat = df_landsat.sort_values(
        ['district_code', 'year']).reset_index(drop=True)

    print(f"\nLandsat merged: {len(df_landsat)} rows")
    print(f"Years: {sorted(df_landsat['year'].unique())}")
    print(f"Districts: {df_landsat['district_code'].nunique()}")
    print(f"Missing NDVI: {df_landsat['ndvi'].isna().sum()}")
    print(f"\nPreview:")
    print(df_landsat.head(10))

    grønland_2008 = df_landsat[
        (df_landsat['district_code'] == 102) &
        (df_landsat['year'] == 2008)]['ndvi'].values
    if len(grønland_2008) > 0:
        print(f"\nValidation - Grønland 2008 NDVI: {grønland_2008[0]:.4f}")

    df_landsat.to_csv('data/processed/ndvi_subdistrict.csv', index=False)
    print("\nSaved to data/processed/ndvi_subdistrict.csv")


# ─────────────────────────────────────────────
# PIXEL-LEVEL TREND — Landsat
# ─────────────────────────────────────────────

print("\nProcessing pixel-level trend export...")

landsat_trend_file = os.path.join(EXPORT_DIR, 'ndvi_pixel_trend.csv')
if not os.path.exists(landsat_trend_file):
    print("No Landsat pixel trend file found — run pixel_trend_gee.py first")
else:
    df_pixel_landsat = pd.read_csv(landsat_trend_file)
    df_pixel_landsat = df_pixel_landsat[['district_code', 'district_name',
                                          'ndvi_slope', 'ndvi_mean_pixel',
                                          'ndvi_median_pixel', 'sensor',
                                          'years', 'method']].copy()
    df_pixel_landsat = df_pixel_landsat.sort_values(
        'district_code').reset_index(drop=True)

    print(f"\nLandsat pixel trend: {len(df_pixel_landsat)} districts")
    print(f"Missing slopes: {df_pixel_landsat['ndvi_slope'].isna().sum()}")
    print(f"\nPreview:")
    print(df_pixel_landsat.head(10))

    grønland = df_pixel_landsat[
        df_pixel_landsat['district_code'] == 102]['ndvi_slope'].values
    if len(grønland) > 0:
        print(f"\nValidation - Grønland Landsat pixel slope: {grønland[0]:.6f}")

    df_pixel_landsat.to_csv(
        'data/processed/ndvi_pixel_trend.csv', index=False)
    print("\nSaved to data/processed/ndvi_pixel_trend.csv")


print("\nDone. Run analysis.R to regenerate maps and trends.")