import pandas as pd
import os
import glob

# ─────────────────────────────────────────────
# MERGE GREEN AREA GEE EXPORT CSVs
# Run this after downloading all CSVs from
# Google Drive folder 'GEE_exports' to
# data/raw/gee_exports/
#
# Pixel counts exported from GEE are converted
# to hectares here: green_area_ha = count * 0.09
# (each 30m pixel = 900m² = 0.09 ha)
# ─────────────────────────────────────────────

EXPORT_DIR = 'data/raw/gee_exports'
THRESHOLDS = ['0_2', '0_3', '0_4', '0_5', '0_6']
PIXEL_AREA_HA = 0.09


for threshold_str in THRESHOLDS:
    print(f"\nMerging green area exports — threshold {threshold_str.replace('_', '.')}...")

    files = glob.glob(os.path.join(EXPORT_DIR, f'green_area_{threshold_str}_*.csv'))
    files.sort()

    if not files:
        print(f"  No files found for threshold {threshold_str}")
        print(f"  Expected files like: green_area_{threshold_str}_2008.csv")
        continue

    dfs = []
    for f in files:
        df = pd.read_csv(f)
        dfs.append(df)
        print(f"  {os.path.basename(f)}: {len(df)} rows")

    df_merged = pd.concat(dfs, ignore_index=True)

    # Convert pixel count to hectares
    df_merged['green_area_ha'] = df_merged['green_pixel_count'] * PIXEL_AREA_HA

    df_merged = df_merged[['district_code', 'district_name',
                             'green_pixel_count', 'green_area_ha',
                             'year', 'threshold']].copy()
    df_merged = df_merged.sort_values(
        ['district_code', 'year']).reset_index(drop=True)

    print(f"\n  Merged: {len(df_merged)} rows")
    print(f"  Years: {sorted(df_merged['year'].unique())}")
    print(f"  Districts: {df_merged['district_code'].nunique()}")
    print(f"  Missing pixel count: {df_merged['green_pixel_count'].isna().sum()}")

    print(f"\n  Preview:")
    print(df_merged.head(5))

    # Validate — 0.2 should always be >= 0.3 >= 0.4 > 0.5 >= 0.6 for every district and year
    grønland = df_merged[
        (df_merged['district_code'] == 102) &
        (df_merged['year'] == 2008)]['green_area_ha'].values
    if len(grønland) > 0:
        print(f"\n  Validation - Grønland 2008 green area: {grønland[0]:.2f} ha")
        print(f"  Validation - Grønland 2008 pixel count: "
              f"{df_merged[(df_merged['district_code'] == 102) & (df_merged['year'] == 2008)]['green_pixel_count'].values[0]}")

    outfile = f'data/processed/green_area_{threshold_str}.csv'
    df_merged.to_csv(outfile, index=False)
    print(f"\n  Saved to {outfile}")


# ─────────────────────────────────────────────
# CROSS-THRESHOLD VALIDATION
# 0.2 area must always be >= 0.3 area >= 0.4 area > 0.5 area >= 0.6 area
# for every district and every year
# ─────────────────────────────────────────────

print("\nRunning cross-threshold validation...")

try:
    df_02 = pd.read_csv('data/processed/green_area_0_2.csv')
    df_03 = pd.read_csv('data/processed/green_area_0_3.csv')
    df_04 = pd.read_csv('data/processed/green_area_0_4.csv')
    df_05 = pd.read_csv('data/processed/green_area_0_5.csv')
    df_06 = pd.read_csv('data/processed/green_area_0_6.csv')

    merged = df_02[['district_code', 'district_name', 'year', 'green_area_ha']].copy()
    merged = merged.rename(columns={'green_area_ha': 'area_0_2'})
    merged['area_0_3'] = df_03['green_area_ha'].values
    merged['area_0_4'] = df_04['green_area_ha'].values
    merged['area_0_5'] = df_05['green_area_ha'].values
    merged['area_0_6'] = df_06['green_area_ha'].values

    violations_02_03 = merged[merged['area_0_2'] < merged['area_0_3']]
    violations_03_04 = merged[merged['area_0_3'] < merged['area_0_4']]
    violations_04_05 = merged[merged['area_0_4'] < merged['area_0_5']]
    violations_05_06 = merged[merged['area_0_5'] < merged['area_0_6']]

    if len(violations_02_03) == 0 and len(violations_03_04) == 0 and len(violations_04_05) == 0 and len(violations_05_06) == 0:
        print("  Validation passed — 0.2 >= 0.3 >= 0.4 > 0.5 >= 0.6 for all districts and years")
    else:
        if len(violations_02_03) > 0:
            print(f"  WARNING: {len(violations_02_03)} cases where area_0.2 < area_0.3")
            print(violations_02_03.head(10))
        if len(violations_03_04) > 0:
            print(f"  WARNING: {len(violations_03_04)} cases where area_0.3 < area_0.4")
            print(violations_03_04.head(10))
        if len(violations_04_05) > 0:
            print(f"  WARNING: {len(violations_04_05)} cases where area_0.4 < area_0.5")
            print(violations_04_05.head(10))
        if len(violations_05_06) > 0:
            print(f"  WARNING: {len(violations_05_06)} cases where area_0.5 < area_0.6")
            print(violations_05_06.head(10))

except FileNotFoundError:
    print("  Could not run validation — one or more files missing")

print("\nDone. Run analysis.R to analyse green area trends.")