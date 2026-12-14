import ee
import time

# Google Cloud project registered for Earth Engine. Replace with your own
# project, and upload data/raw/oslo_delbydeler and data/raw/population_grid250
# as assets in it.
GEE_PROJECT = 'master-thesis-505409'
ee.Initialize(project=GEE_PROJECT)

THRESHOLDS    = [0.2, 0.3, 0.4, 0.5, 0.6]
LANDSAT_YEARS = list(range(2008, 2025))
DRIVE_FOLDER  = "GEE_exports"
SCALE         = 30
BUFFER_M      = 1000

ZONE_MAP = {
    "Indre by øst":  ["GAMLE OSLO", "GRUNERLØKKA", "SAGENE"],
    "Indre by vest": ["ST.HANSHAUGEN", "FROGNER"],
    "Ytre by vest":  ["ULLERN", "VESTRE AKER", "NORDRE AKER"],
    "Ytre by øst":   ["BJERKE", "GRORUD", "STOVNER", "ALNA"],
    "Ytre by sør":   ["NORDSTRAND", "SØNDRE NORDSTRAND", "ØSTENSJØ"],
}

boundaries = ee.FeatureCollection(f'projects/{GEE_PROJECT}/assets/oslo_delbydeler')

# ── Masks ────────────────────────────────────────────────────────────────────
pop_grid = ee.FeatureCollection(f'projects/{GEE_PROJECT}/assets/population_grid250')
pop_mask = (ee.Image(0)
            .paint(pop_grid.filter(ee.Filter.gt('poptot', 0)), 1)
            .focal_max(1000, 'circle', 'meters')
            .selfMask())

water_mask = ee.Image('JRC/GSW1_4/GlobalSurfaceWater').select('occurrence').lt(50).unmask(1)

# ── Cloud masking ─────────────────────────────────────────────────────────────
def mask_landsat_clouds(image):
    qa  = image.select('QA_PIXEL')
    sat = image.select('QA_RADSAT')
    cloud_mask = (qa.bitwiseAnd(1 << 3).eq(0)
                    .And(qa.bitwiseAnd(1 << 4).eq(0)))
    return image.updateMask(cloud_mask).updateMask(sat.eq(0))

def apply_scale_factors(image):
    optical = image.select('SR_B.').multiply(0.0000275).add(-0.2)
    return image.addBands(optical, None, True)

# ── NDVI functions ────────────────────────────────────────────────────────────
ROY_SLOPES     = {'red': 0.9047, 'nir': 0.8462}
ROY_INTERCEPTS = {'red': 0.0061, 'nir': 0.0412}

def harmonize_to_oli(image):
    image = apply_scale_factors(image)
    red = image.select('SR_B3').rename('red')
    nir = image.select('SR_B4').rename('nir')
    red_h = red.multiply(ROY_SLOPES['red']).add(ROY_INTERCEPTS['red'])
    nir_h = nir.multiply(ROY_SLOPES['nir']).add(ROY_INTERCEPTS['nir'])
    return (red_h.rename('red').addBands(nir_h.rename('nir'))
                .normalizedDifference(['nir', 'red'])
                .rename('NDVI')
                .copyProperties(image, ['system:time_start']))

def calculate_ndvi_l89(image):
    image = apply_scale_factors(image)
    return (image.normalizedDifference(['SR_B5', 'SR_B4'])
                 .rename('NDVI')
                 .copyProperties(image, ['system:time_start']))

def landsat_ndvi_image(year, bounds):
    start = f'{year}-06-01'
    end   = f'{year}-08-31'
    cf    = ee.Filter.lt('CLOUD_COVER', 30)

    def col(cid, ndvi_fn):
        return (ee.ImageCollection(cid)
                  .filterBounds(bounds).filterDate(start, end).filter(cf)
                  .map(mask_landsat_clouds)
                  .map(lambda img: img.resample('bicubic'))
                  .map(ndvi_fn))

    merged = (col('LANDSAT/LT05/C02/T1_L2', harmonize_to_oli)
              .merge(col('LANDSAT/LE07/C02/T1_L2', harmonize_to_oli))
              .merge(col('LANDSAT/LC08/C02/T1_L2', calculate_ndvi_l89))
              .merge(col('LANDSAT/LC09/C02/T1_L2', calculate_ndvi_l89)))

    return (merged.median()
                  .updateMask(pop_mask)
                  .updateMask(water_mask)
                  .set('year', year))

# ── Zone geometries ───────────────────────────────────────────────────────────
def make_zone_feature(bydel_list, zone_name):
    dissolved = boundaries.filter(ee.Filter.inList('bydel', bydel_list)).union(maxError=1)
    buffered  = dissolved.geometry().buffer(BUFFER_M, maxError=1)
    return ee.Feature(buffered, {'zone': zone_name})

zone_features = ee.FeatureCollection([
    make_zone_feature(bydels, name) for name, bydels in ZONE_MAP.items()
])

# ── Green area reduction ──────────────────────────────────────────────────────
PIXEL_AREA_HA = (SCALE * SCALE) / 10000.0

def green_area_per_zone(ndvi_img, threshold):
    year  = ndvi_img.get('year')
    green = ndvi_img.gte(threshold).rename('green')

    def reduce_zone(feat):
        count   = green.reduceRegion(
            reducer=ee.Reducer.sum(), geometry=feat.geometry(),
            scale=SCALE, maxPixels=1e9, bestEffort=True
        ).get('green')
        return feat.set({
            'year':          year,
            'green_area_ha': ee.Number(count).multiply(PIXEL_AREA_HA),
            'threshold':     threshold,
        })

    return zone_features.map(reduce_zone)

# ── Export ────────────────────────────────────────────────────────────────────
def export_zones(sensor_label, years, ndvi_fn, threshold):
    thr_str   = str(threshold).replace('.', '_')
    file_name = f'{sensor_label}_green_area_zones_{thr_str}'

    annual = [green_area_per_zone(ndvi_fn(yr, zone_features), threshold) for yr in years]
    combined = ee.FeatureCollection(annual).flatten()

    task = ee.batch.Export.table.toDrive(
        collection=combined,
        description=file_name,
        folder=DRIVE_FOLDER,
        fileNamePrefix=file_name,
        fileFormat='CSV',
        selectors=['zone', 'year', 'green_area_ha'],
    )
    task.start()
    print(f"  Started: {file_name}")
    return task

# ── Run ───────────────────────────────────────────────────────────────────────
if __name__ == '__main__':
    tasks = []
    for thr in THRESHOLDS:
        print(f"\nThreshold {thr}:")
        tasks.append(export_zones('landsat', LANDSAT_YEARS, landsat_ndvi_image, thr))

    print(f"\n{len(tasks)} tasks submitted.")
    print("Monitor: https://code.earthengine.google.com/tasks")