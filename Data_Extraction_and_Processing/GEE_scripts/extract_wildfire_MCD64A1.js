// =============================================================================
// Wildfire exposure per admin2 unit, monthly - Mali, Mozambique, Solomon Islands
// Source  : MODIS MCD64A1 v6.1 Burned Area (500 m, monthly), Nov 2000 - Dec 2025
// Units   : FAO GAUL 2015 level 2 (same units as the other files in Data Collected/GEE)
// Output  : one CSV per country in Google Drive, long format identical to
//           chirps_precipitation.csv / era5_temperature.csv / modis_ndvi.csv:
//           unit_id, admin_level, country_iso3, indicator, date, frequency, value, source
// Indicators:
//   MODIS_BURNED_AREA_KM2 : area burned during the month (km2)
//   MODIS_BURNED_AREA_PCT : area burned during the month (% of the unit's area)
// Note: MCD64A1 starts in November 2000, so January-October 2000 are not available.
// =============================================================================

// ---- settings ---------------------------------------------------------------
var START   = '2000-01-01';          // collection starts 2000-11-01 anyway
var END     = '2026-01-01';          // exclusive: last month = December 2025
var FOLDER  = 'GEE_exports';         // Google Drive folder for the CSVs
var SOURCE  = 'MODIS MCD64A1.061 Burned Area (500m, monthly), via Google Earth Engine';
var SCALE   = 463.3127165279165;     // native MCD64A1 pixel size (m)
var COUNTRIES = {'Mali': 'MLI', 'Mozambique': 'MOZ', 'Solomon Islands': 'SLB'};

// ---- admin2 units (FAO GAUL 2015 level 2) -----------------------------------
var isoDict = ee.Dictionary(COUNTRIES);
var units = ee.FeatureCollection('FAO/GAUL/2015/level2')
  .filter(ee.Filter.inList('ADM0_NAME', Object.keys(COUNTRIES)))
  .map(function (f) {
    var iso = ee.String(isoDict.get(f.get('ADM0_NAME')));
    return ee.Feature(f.geometry(), {
      unit_id: iso.cat('_').cat(ee.String(f.get('ADM2_NAME'))),
      country_iso3: iso,
      area_km2: f.geometry().area(100).divide(1e6)
    });
  });
print('Admin2 units per country', units.aggregate_histogram('country_iso3'));

// ---- burned area images -----------------------------------------------------
// BurnDate: day of year of the burn (1-366); 0 = unburned; -1 = unmapped; -2 = water
var ba = ee.ImageCollection('MODIS/061/MCD64A1')
  .filterDate(START, END)
  .select('BurnDate');
print('Number of monthly images', ba.size());
print('First / last month', ba.first().date(), ee.Image(ba.sort('system:time_start', false).first()).date());

// burned area (km2) of each pixel burned during the month
var toBurnedKm2 = function (img) {
  // copyProperties() returns a generic element: cast back to ee.Image
  return ee.Image(img.gt(0).multiply(ee.Image.pixelArea()).divide(1e6)
    .rename('burned_km2')
    .copyProperties(img, ['system:time_start']));
};

// one long-format table for a set of units
var extract = function (unitSet) {
  return ee.FeatureCollection(ba.map(function (img) {
    var date = ee.Date(img.get('system:time_start')).format('YYYY-MM-01');
    var stats = ee.Image(toBurnedKm2(ee.Image(img))).reduceRegions({
      collection: unitSet,
      reducer: ee.Reducer.sum(),
      scale: SCALE,
      tileScale: 4
    });
    return stats.map(function (f) {
      var km2 = ee.Number(ee.Algorithms.If(f.get('sum'), f.get('sum'), 0));
      var base = {
        unit_id: f.get('unit_id'), admin_level: 'admin2', country_iso3: f.get('country_iso3'),
        date: date, frequency: 'monthly', source: SOURCE
      };
      return ee.FeatureCollection([
        ee.Feature(null, base).set({indicator: 'MODIS_BURNED_AREA_KM2', value: km2}),
        ee.Feature(null, base).set({indicator: 'MODIS_BURNED_AREA_PCT',
                                    value: km2.divide(f.get('area_km2')).multiply(100)})
      ]);
    }).flatten();
  })).flatten();
};

// ---- quick check: one month in Mozambique -----------------------------------
var check = ee.Image(toBurnedKm2(ee.Image(ba.filterDate('2020-09-01', '2020-10-01').first())));
Map.centerObject(units.filter(ee.Filter.eq('country_iso3', 'MOZ')), 5);
Map.addLayer(ee.Image(check).selfMask(), {palette: ['ff4500']}, 'Burned area Sep 2020');
Map.addLayer(units.style({color: '444444', fillColor: '00000000', width: 1}), {}, 'Admin2 units');

// ---- exports: one task per country (run them from the Tasks tab) ------------
var selectors = ['unit_id', 'admin_level', 'country_iso3', 'indicator', 'date', 'frequency', 'value', 'source'];
Object.keys(COUNTRIES).forEach(function (name) {
  var iso = COUNTRIES[name];
  Export.table.toDrive({
    collection: extract(units.filter(ee.Filter.eq('country_iso3', iso))),
    description: 'modis_burned_area_' + iso,
    folder: FOLDER,
    fileNamePrefix: 'modis_burned_area_' + iso,
    fileFormat: 'CSV',
    selectors: selectors
  });
});s