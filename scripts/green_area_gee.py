import ee
import time

# Initialize
# Google Cloud project registered for Earth Engine. Replace with your own
# project, and upload data/raw/oslo_delbydeler and data/raw/population_grid250
# as assets in it.
GEE_PROJECT = 'master-thesis-505409'
ee.Initialize(project=GEE_PROJECT)

subdistricts = ee.FeatureCollection(f'projects/{GEE_PROJECT}/assets/oslo_delbydeler')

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
# ─────────────────────────────────────────────

jrc_water = ee.Image('JRC/GSW1_4/GlobalSurfaceWater')
water_mask = jrc_water.select('occurrence').lt(50).unmask(1)


# ─────────────────────────────────────────────
# CLOUD MASKING
# ─────────────────────────────────────────────

def mask_landsat_clouds(image):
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
# Roy et al. coefficients are for reflectance scale
# ─────────────────────────────────────────────

def apply_scale_factors(image):
    optical = (image.select('SR_B.')
               .multiply(0.0000275)
               .add(-0.2))
    return image.addBands(optical, None, True)


# ─────────────────────────────────────────────
# HARMONIZATION FUNCTION (Roy et al. 2016)
# OLS ETM+/TM to OLI coefficients, Table 2
# Red:  slope=0.9047, intercept=0.0061
# NIR:  slope=0.8462, intercept=0.0412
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
    image = apply_scale_factors(image)
    return (image
            .normalizedDifference(['SR_B5', 'SR_B4'])
            .rename('NDVI')
            .copyProperties(image, ['system:time_start']))


# ─────────────────────────────────────────────
# ANNUAL NDVI COMPOSITE
# ─────────────────────────────────────────────

def get_annual_ndvi(year):
    date_start = f'{year}-06-01'
    date_end = f'{year}-08-31'
    cloud_filter = ee.Filter.lt('CLOUD_COVER', 30)

    l5 = (ee.ImageCollection('LANDSAT/LT05/C02/T1_L2')
          .filterBounds(subdistricts)
          .filterDate(date_start, date_end)
          .filter(cloud_filter)
          .map(mask_landsat_clouds)
          .map(lambda img: img.resample('bicubic'))
          .map(harmonize_to_oli))

    l7 = (ee.ImageCollection('LANDSAT/LE07/C02/T1_L2')
          .filterBounds(subdistricts)
          .filterDate(date_start, date_end)
          .filter(cloud_filter)
          .map(mask_landsat_clouds)
          .map(lambda img: img.resample('bicubic'))
          .map(harmonize_to_oli))

    l8 = (ee.ImageCollection('LANDSAT/LC08/C02/T1_L2')
          .filterBounds(subdistricts)
          .filterDate(date_start, date_end)
          .filter(cloud_filter)
          .map(mask_landsat_clouds)
          .map(lambda img: img.resample('bicubic'))
          .map(calculate_ndvi_l89))

    l9 = (ee.ImageCollection('LANDSAT/LC09/C02/T1_L2')
          .filterBounds(subdistricts)
          .filterDate(date_start, date_end)
          .filter(cloud_filter)
          .map(mask_landsat_clouds)
          .map(lambda img: img.resample('bicubic'))
          .map(calculate_ndvi_l89))

    ndvi = l5.merge(l7).merge(l8).merge(l9).median()
    ndvi = ndvi.updateMask(pop_mask).updateMask(water_mask)
    return ndvi


# ─────────────────────────────────────────────
# EXPORT GREEN AREA PER DISTRICT PER YEAR
# Fix: count green pixels first using sum reducer
# then multiply pixel count by pixel area in Python
# after export — avoids float multiplication issue
# in GEE before reduceRegions
#
# Each 30m pixel = 900m² = 0.09 ha
# green_area_ha = pixel_count * 0.09
# ─────────────────────────────────────────────

THRESHOLDS = [0.2, 0.3, 0.4, 0.5, 0.6]
PIXEL_AREA_HA = 0.09


def export_green_area(year, threshold):
    ndvi = get_annual_ndvi(year)

    # Binary mask: 1 where NDVI >= threshold, 0 elsewhere
    # Use integer (not float) to avoid precision issues
    green = ndvi.gte(threshold).toInt().rename('green')

    # Sum the binary mask to count green pixels
    # Multiply by pixel area happens in merge script after export
    results = green.reduceRegions(
        collection=subdistricts_buffered,
        reducer=ee.Reducer.sum(),
        scale=30
    )

    threshold_str = str(threshold).replace('.', '_')

    results = results.map(lambda f: f.set({
        'year': year,
        'threshold': threshold,
        'district_code': f.get('dlbydl_'),
        'district_name': f.get('delbydl'),
        'green_pixel_count': f.get('sum')
    }))

    task = ee.batch.Export.table.toDrive(
        collection=results,
        description=f'green_area_{threshold_str}_{year}',
        folder='GEE_exports',
        fileNamePrefix=f'green_area_{threshold_str}_{year}',
        fileFormat='CSV',
        selectors=['district_code', 'district_name',
                   'green_pixel_count', 'year', 'threshold']
    )
    task.start()
    return task


# ─────────────────────────────────────────────
# SUBMIT ALL TASKS
# 17 years x 5 thresholds = 85 tasks
# ─────────────────────────────────────────────

print("Submitting green area export tasks...")
print("Years: 2008-2024 | Thresholds: 0.2, 0.3, 0.4, 0.5, 0.6")
print("Exporting pixel counts — area calculated in merge script")
print("85 tasks total\n")

tasks = {}
for threshold in THRESHOLDS:
    for year in range(2008, 2025):
        threshold_str = str(threshold).replace('.', '_')
        key = f'green_{threshold_str}_{year}'
        try:
            task = export_green_area(year, threshold)
            tasks[key] = task
            print(f"  {year} threshold={threshold}: submitted")
        except Exception as e:
            print(f"  {year} threshold={threshold}: failed — {e}")

print(f"\n{len(tasks)} tasks submitted")
print("Monitoring every 60 seconds (Ctrl+C to stop)...\n")

try:
    while True:
        states = {k: t.status()['state'] for k, t in tasks.items()}
        completed = sum(1 for s in states.values() if s == 'COMPLETED')
        failed = sum(1 for s in states.values() if s == 'FAILED')
        running = sum(1 for s in states.values() if s == 'RUNNING')
        ready = sum(1 for s in states.values()
                    if s in ['READY', 'UNSUBMITTED'])

        print(f"Completed: {completed} | Running: {running} | "
              f"Queued: {ready} | Failed: {failed}", end='\r')

        if completed + failed == len(tasks):
            break

        time.sleep(60)

except KeyboardInterrupt:
    print("\nStopped monitoring — tasks still running in GEE background")

print("\n\nFinal status:")
failed_tasks = {k: t.status()['state'] for k, t in tasks.items()
                if t.status()['state'] == 'FAILED'}
if failed_tasks:
    print("Failed tasks:")
    for k in failed_tasks:
        print(f"  {k}")
else:
    print("All tasks completed successfully")

print("\nWhen complete download CSVs from Google Drive GEE_exports folder")
print("Then run: python3 scripts/merge_green_area.py")