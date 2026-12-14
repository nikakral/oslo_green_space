import ee
import pandas as pd
import matplotlib.pyplot as plt

# Google Cloud project registered for Earth Engine. Replace with your own
# project, and upload data/raw/oslo_delbydeler and data/raw/population_grid250
# as assets in it.
GEE_PROJECT = 'master-thesis-505409'
ee.Initialize(project=GEE_PROJECT)

subdistricts = ee.FeatureCollection(f'projects/{GEE_PROJECT}/assets/oslo_delbydeler')

print("Checking available Landsat scenes per year (June-August, cloud < 30%)...\n")

results = []
for year in range(2008, 2025):  # 1. removed 2025
    date_start = f'{year}-06-01'
    date_end = f'{year}-08-31'
    cloud_filter = ee.Filter.lt('CLOUD_COVER', 30)

    l5 = (ee.ImageCollection('LANDSAT/LT05/C02/T1_L2')
          .filterBounds(subdistricts)
          .filterDate(date_start, date_end)
          .filter(cloud_filter))

    l7 = (ee.ImageCollection('LANDSAT/LE07/C02/T1_L2')
          .filterBounds(subdistricts)
          .filterDate(date_start, date_end)
          .filter(cloud_filter))

    l8 = (ee.ImageCollection('LANDSAT/LC08/C02/T1_L2')
          .filterBounds(subdistricts)
          .filterDate(date_start, date_end)
          .filter(cloud_filter))

    l9 = (ee.ImageCollection('LANDSAT/LC09/C02/T1_L2')
          .filterBounds(subdistricts)
          .filterDate(date_start, date_end)
          .filter(cloud_filter))

    n_l5 = l5.size().getInfo()
    n_l7 = l7.size().getInfo()
    n_l8 = l8.size().getInfo()
    n_l9 = l9.size().getInfo()
    n_total = n_l5 + n_l7 + n_l8 + n_l9

    results.append({
        'year': year,
        'landsat5': n_l5,
        'landsat7': n_l7,
        'landsat8': n_l8,
        'landsat9': n_l9,
        'total': n_total
    })
    print(f"{year}: L5={n_l5}, L7={n_l7}, L8={n_l8}, L9={n_l9}, total={n_total}")

df = pd.DataFrame(results)
df.to_csv('data/processed/image_counts.csv', index=False)
print("\nSaved to data/processed/image_counts.csv")
print(df)


# ─────────────────────────────────────────────
# PLOT
# ─────────────────────────────────────────────

fig, ax = plt.subplots(figsize=(12, 5))

ax.bar(df['year'], df['landsat5'], label='Landsat 5', color='#fee090')
ax.bar(df['year'], df['landsat7'], bottom=df['landsat5'],
       label='Landsat 7', color='#2166ac')
ax.bar(df['year'], df['landsat8'],
       bottom=df['landsat5'] + df['landsat7'],
       label='Landsat 8', color='#4dac26')
ax.bar(df['year'], df['landsat9'],
       bottom=df['landsat5'] + df['landsat7'] + df['landsat8'],
       label='Landsat 9', color='#d01c8b')

# 4. removed threshold line

# 2. increased y-axis limit to avoid clipping
ax.set_ylim(0, df['total'].max() + 3)

ax.set_xlabel('Year')
ax.set_ylabel('Number of scenes')  # 3. changed label
ax.legend()
ax.set_xticks(df['year'])
ax.set_xticklabels(df['year'], rotation=45)

import matplotlib.ticker as ticker

ax.yaxis.set_major_locator(ticker.MaxNLocator(integer=True))

plt.tight_layout()
plt.savefig('outputs/diagnostics/image_counts.png', dpi=300, bbox_inches='tight')
print("Saved to outputs/diagnostics/image_counts.png")