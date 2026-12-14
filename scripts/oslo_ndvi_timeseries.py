import ee
import pandas as pd
import time

# Initialize
# Google Cloud project registered for Earth Engine. Replace with your own
# project, and upload data/raw/oslo_delbydeler and data/raw/population_grid250
# as assets in it.
GEE_PROJECT = 'master-thesis-505409'
ee.Initialize(project=GEE_PROJECT)

# Load sub-district boundaries from GEE asset
subdistricts = ee.FeatureCollection(f'projects/{GEE_PROJECT}/assets/oslo_delbydeler')

# Buffer sub-districts by 1000m for green space accessibility analysis
# Following Venter et al. (2023)
subdistricts_buffered = subdistricts.map(
    lambda f: f.buffer(1000).set(f.toDictionary())
)

# ─────────────────────────────────────────────
# POPULATION MASK (Venter et al. 2023)
# ─────────────────────────────────────────────

pop_grid = ee.FeatureCollection(f'projects/{GEE_PROJECT}/assets/population_grid250')
pop_mask = (ee.Image(0)
            .paint(pop_grid.filter(ee.Filter.gt('poptot', 0)), 1)
            .focal_max(1000, 'circle', 'meters')
            .selfMask())


# ─────────────────────────────────────────────
# WATER MASK
# JRC Global Surface Water — mask permanent and seasonal water bodies
# ─────────────────────────────────────────────

jrc_water = ee.Image('JRC/GSW1_4/GlobalSurfaceWater')
water_mask = jrc_water.select('occurrence').lt(50).unmask(1)


# ─────────────────────────────────────────────
# CLOUD MASKING
# ─────────────────────────────────────────────

def mask_landsat_clouds(image):
    """Mask clouds, cloud shadows and saturated pixels.
    Uses QA_PIXEL for cloud/shadow and QA_RADSAT for saturation.
    Following Venter et al. approach.
    """
    qa = image.select('QA_PIXEL')
    sat = image.select('QA_RADSAT')
    cloud_bit = 1 << 3
    shadow_bit = 1 << 4
    cloud_mask = (qa.bitwiseAnd(cloud_bit).eq(0)
                    .And(qa.bitwiseAnd(shadow_bit).eq(0)))
    sat_mask = sat.eq(0)
    return image.updateMask(cloud_mask).updateMask(sat_mask)


# ─────────────────────────────────────────────
# SCALE FACTORS
# Converts Landsat C2 L2 DN to surface reflectance
# reflectance = DN * 0.0000275 + (-0.2)
# Must be applied before harmonization
# ─────────────────────────────────────────────

def apply_scale_factors(image):
    optical = (image.select('SR_B.')
               .multiply(0.0000275)
               .add(-0.2))
    return image.addBands(optical, None, True)


# ─────────────────────────────────────────────
# HARMONIZATION FUNCTION (Roy et al. 2016)
# Transforms L5/L7 to L8/L9 OLI-equivalent
# Coefficients derived for reflectance scale (0-1)
# Scale factors must be applied first
# ─────────────────────────────────────────────

ROY_SLOPES = {'red': 0.9047, 'nir': 0.8462}
ROY_INTERCEPTS = {'red': 0.0061, 'nir': 0.0412}

def harmonize_to_oli(image):
    image = apply_scale_factors(image)
    red = image.select('SR_B3').rename('red')
    nir = image.select('SR_B4').rename('nir')
    red_harmonized = (red.multiply(ROY_SLOPES['red'])
                         .add(ROY_INTERCEPTS['red'])
                         .rename('red'))
    nir_harmonized = (nir.multiply(ROY_SLOPES['nir'])
                         .add(ROY_INTERCEPTS['nir'])
                         .rename('nir'))
    ndvi = (red_harmonized.addBands(nir_harmonized)
                          .normalizedDifference(['nir', 'red'])
                          .rename('NDVI')
                          .copyProperties(image, ['system:time_start']))
    return ndvi


def calculate_ndvi_l89(image):
    """Calculate NDVI from Landsat 8 or 9 — scale factors applied first."""
    image = apply_scale_factors(image)
    return (image
            .normalizedDifference(['SR_B5', 'SR_B4'])
            .rename('NDVI')
            .copyProperties(image, ['system:time_start']))


# ─────────────────────────────────────────────
# EXPORT FUNCTION — LANDSAT NDVI PER YEAR
# Merges Landsat 5+7 (harmonized) + 8 + 9
# Cloud cover < 30%, QA_PIXEL + QA_RADSAT masking
# Bicubic resampling, population mask, water mask
# Median NDVI within 1000m buffer per sub-district
# ─────────────────────────────────────────────

def export_ndvi_landsat(year):
    date_start = f'{year}-06-01'
    date_end = f'{year}-08-31'
    cloud_filter = ee.Filter.lt('CLOUD_COVER', 30)

    l5_ndvi = (ee.ImageCollection('LANDSAT/LT05/C02/T1_L2')
               .filterBounds(subdistricts)
               .filterDate(date_start, date_end)
               .filter(cloud_filter)
               .map(mask_landsat_clouds)
               .map(lambda img: img.resample('bicubic'))
               .map(harmonize_to_oli))

    l7_ndvi = (ee.ImageCollection('LANDSAT/LE07/C02/T1_L2')
               .filterBounds(subdistricts)
               .filterDate(date_start, date_end)
               .filter(cloud_filter)
               .map(mask_landsat_clouds)
               .map(lambda img: img.resample('bicubic'))
               .map(harmonize_to_oli))

    l8_ndvi = (ee.ImageCollection('LANDSAT/LC08/C02/T1_L2')
               .filterBounds(subdistricts)
               .filterDate(date_start, date_end)
               .filter(cloud_filter)
               .map(mask_landsat_clouds)
               .map(lambda img: img.resample('bicubic'))
               .map(calculate_ndvi_l89))

    l9_ndvi = (ee.ImageCollection('LANDSAT/LC09/C02/T1_L2')
               .filterBounds(subdistricts)
               .filterDate(date_start, date_end)
               .filter(cloud_filter)
               .map(mask_landsat_clouds)
               .map(lambda img: img.resample('bicubic'))
               .map(calculate_ndvi_l89))

    merged = l5_ndvi.merge(l7_ndvi).merge(l8_ndvi).merge(l9_ndvi)
    ndvi = merged.median()

    ndvi = ndvi.updateMask(pop_mask).updateMask(water_mask)

    results = ndvi.reduceRegions(
        collection=subdistricts_buffered,
        reducer=ee.Reducer.median(),
        scale=30
    )

    results = results.map(lambda f: f.set({
        'year': year,
        'sensor': 'landsat',
        'district_code': f.get('dlbydl_'),
        'district_name': f.get('delbydl'),
        'ndvi': f.get('median')
    }))

    task = ee.batch.Export.table.toDrive(
        collection=results,
        description=f'ndvi_landsat_{year}',
        folder='GEE_exports',
        fileNamePrefix=f'ndvi_landsat_{year}',
        fileFormat='CSV',
        selectors=['district_code', 'district_name', 'ndvi', 'year', 'sensor']
    )
    task.start()
    return task


# ─────────────────────────────────────────────
# SUBMIT LANDSAT EXPORT TASKS 2008-2024
# ─────────────────────────────────────────────

print("Submitting Landsat NDVI export tasks 2008-2024...")
print("Sensors: Landsat 5+7 (harmonized, Roy et al. 2016) + Landsat 8 + Landsat 9")
print("Population mask + water mask (JRC GSW, occurrence > 50%) applied")
print("Median NDVI within 1000m buffer of each sub-district")
print("Results will appear in Google Drive folder: GEE_exports\n")

tasks = {}
for year in range(2008, 2025):
    try:
        task = export_ndvi_landsat(year)
        tasks[year] = task
        print(f"{year}: task submitted")
    except Exception as e:
        print(f"{year}: failed to submit — {e}")


# ─────────────────────────────────────────────
# MONITOR TASK STATUS
# ─────────────────────────────────────────────

print(f"\n{len(tasks)} tasks submitted")
print("Monitoring progress every 60 seconds (Ctrl+C to stop)...\n")

try:
    while True:
        states = {year: task.status()['state']
                  for year, task in tasks.items()}

        completed = sum(1 for s in states.values() if s == 'COMPLETED')
        failed = sum(1 for s in states.values() if s == 'FAILED')
        running = sum(1 for s in states.values() if s == 'RUNNING')
        ready = sum(1 for s in states.values() if s in ['READY', 'UNSUBMITTED'])

        print(f"Completed: {completed} | Running: {running} | "
              f"Queued: {ready} | Failed: {failed}", end='\r')

        if completed + failed == len(tasks):
            break

        time.sleep(60)

except KeyboardInterrupt:
    print("\nStopped monitoring — tasks still running in GEE background")

print("\n\nFinal status:")
for year, task in tasks.items():
    print(f"{year}: {task.status()['state']}")

print("\nWhen complete, download CSVs from Google Drive folder 'GEE_exports'")
print("Then run: python3 scripts/merge_ndvi_exports.py")