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
# Roy et al. coefficients are for reflectance scale
# ─────────────────────────────────────────────

def apply_scale_factors(image):
    optical = (image.select('SR_B.')
               .multiply(0.0000275)
               .add(-0.2))
    return image.addBands(optical, None, True)


# ─────────────────────────────────────────────
# HARMONIZATION FUNCTION (Roy et al. 2016)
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
# ANNUAL COMPOSITE FUNCTION
# Returns NDVI image with time band for Sen's slope
# ─────────────────────────────────────────────

def get_annual_ndvi_image_landsat(year):
    """Build annual median NDVI composite image for Landsat.
    Merges Landsat 5+7 (harmonized) + 8 + 9.
    Returns image with NDVI band and time band (year - 2008).
    """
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

    time_band = ee.Image.constant(year - 2008).rename('time').toFloat()
    return ndvi.addBands(time_band).set('year', year)


# ─────────────────────────────────────────────
# EXPORT PIXEL-LEVEL SEN'S SLOPE — LANDSAT
# 1. Build annual NDVI composites 2008-2024
# 2. Apply ee.Reducer.sensSlope() pixel-by-pixel
# 3. Calculate pixel-level mean and median NDVI
# 4. Aggregate median per buffered sub-district
# ─────────────────────────────────────────────

def export_pixel_trend_landsat():
    years = list(range(2008, 2025))

    print("Building annual Landsat NDVI composites for pixel trend...")
    images = [get_annual_ndvi_image_landsat(y) for y in years]
    collection = ee.ImageCollection(images)

    # Pixel-level Sen's slope
    trend = collection.select(['time', 'NDVI']).reduce(
        ee.Reducer.sensSlope()
    )
    slope_image = trend.select('slope').rename('ndvi_slope')

    # Pixel-level mean and median NDVI across all years
    mean_image = collection.select('NDVI').mean().rename('ndvi_mean_pixel')
    median_image = collection.select('NDVI').median().rename('ndvi_median_pixel')

    combined = slope_image.addBands(mean_image).addBands(median_image)

    results = combined.reduceRegions(
        collection=subdistricts_buffered,
        reducer=ee.Reducer.median(),
        scale=30
    )

    results = results.map(lambda f: f.set({
        'sensor': 'landsat',
        'years': '2008-2024',
        'method': 'pixel_sens_slope',
        'district_code': f.get('dlbydl_'),
        'district_name': f.get('delbydl'),
        'ndvi_slope': f.get('ndvi_slope'),
        'ndvi_mean_pixel': f.get('ndvi_mean_pixel'),
        'ndvi_median_pixel': f.get('ndvi_median_pixel')
    }))

    task = ee.batch.Export.table.toDrive(
        collection=results,
        description='ndvi_pixel_trend',
        folder='GEE_exports',
        fileNamePrefix='ndvi_pixel_trend',
        fileFormat='CSV',
        selectors=['district_code', 'district_name',
                   'ndvi_slope', 'ndvi_mean_pixel', 'ndvi_median_pixel',
                   'sensor', 'years', 'method']
    )
    task.start()
    print("Landsat pixel trend task submitted")
    return task


# ─────────────────────────────────────────────
# SUBMIT TASK
# ─────────────────────────────────────────────

print("Submitting pixel-level Sen's slope trend task...")
print("Landsat: 2008-2024")
print("Exports: slope, mean NDVI, median NDVI per sub-district")
print("Results will appear in Google Drive folder: GEE_exports\n")

task = export_pixel_trend_landsat()

print("Task submitted — monitoring every 60 seconds (Ctrl+C to stop)...\n")

try:
    while True:
        state = task.status()['state']
        print(f"Status: {state}", end='\r')
        if state in ['COMPLETED', 'FAILED']:
            break
        time.sleep(60)

except KeyboardInterrupt:
    print("\nStopped monitoring — task still running in GEE background")

print(f"\n\nFinal status: {task.status()['state']}")
print("\nWhen complete download from Google Drive GEE_exports folder:")
print("  ndvi_pixel_trend.csv")
print("Then run: python3 scripts/merge_ndvi_exports.py")