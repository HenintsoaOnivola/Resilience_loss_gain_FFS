// =====================================================================
// CHIRPS monthly precipitation per GAUL admin2 — extension 2024-12 to 2025-12
// Countries: Mali (MLI), Mozambique (MOZ), Solomon Islands (SLB)
// Output format matches chirps_precipitation.csv:
//   unit_id, admin_level, country_iso3, indicator, date, frequency, value, source
// The existing file ends at 2024-11-01, so extraction starts at 2024-12.
// Export: one CSV (all three countries) to Google Drive folder "GEE_exports"
// Run in the Earth Engine Code Editor (code.earthengine.google.com)
// =====================================================================
 
var START = '2024-12-01';   // first month to extract
var END   = '2026-01-01';   // exclusive end (covers all of 2025)
 
var countries = ee.Dictionary({
  'Mali':            'MLI',
  'Mozambique':      'MOZ',
  'Solomon Islands': 'SLB'
});
 
var units = ee.FeatureCollection('FAO/GAUL/2015/level2')
  .filter(ee.Filter.inList('ADM0_NAME', countries.keys()));
 
var chirps = ee.ImageCollection('UCSB-CHG/CHIRPS/DAILY').select('precipitation');
 
// ---- Monthly totals (mm/month) -------------------------------------
var start   = ee.Date(START);
var nMonths = ee.Date(END).difference(start, 'month').round();
 
var monthly = ee.ImageCollection.fromImages(
  ee.List.sequence(0, nMonths.subtract(1)).map(function (i) {
    var d0    = start.advance(ee.Number(i), 'month');
    var d1    = d0.advance(1, 'month');
    var daily = chirps.filterDate(d0, d1);
    return ee.Image(daily.sum())
      .rename('precip')
      .set({
        date:          d0.format('YYYY-MM-dd'),
        n_days:        daily.size(),
        days_in_month: d1.difference(d0, 'day').round()
      });
  })
);
 
// Completeness check: each month should have all its days
print('CHIRPS days found per month', monthly.aggregate_array('n_days'));
print('Days in month',               monthly.aggregate_array('days_in_month'));
 
// ---- Zonal mean per admin2, in the same long format ------------------
var table = monthly.map(function (img) {
  img = ee.Image(img);
  return img.reduceRegions({
      collection: units,
      reducer:    ee.Reducer.mean(),
      scale:      5566,          // CHIRPS native resolution (~0.05 deg)
      tileScale:  4
    })
    .map(function (f) {
      var iso3 = ee.String(countries.get(f.get('ADM0_NAME')));
      return ee.Feature(null, {
        unit_id:      iso3.cat('_').cat(ee.String(f.get('ADM2_NAME'))),
        admin_level:  'admin2',
        country_iso3: iso3,
        indicator:    'CHIRPS_PRECIP_MM',
        date:         img.get('date'),
        frequency:    'monthly',
        value:        f.get('mean'),
        source:       'CHIRPS Daily (UCSB-CHG), via Google Earth Engine'
      });
    });
}).flatten();
 
print('Rows to export (expect 195 units x 13 months = 2535)', table.size());
print('Example rows', table.limit(5));
 
Export.table.toDrive({
  collection:     table,
  description:    'chirps_precipitation_2024-12_2025-12',
  folder:         'GEE_exports',
  fileNamePrefix: 'chirps_precipitation_2024-12_2025-12',
  fileFormat:     'CSV',
  selectors: ['unit_id', 'admin_level', 'country_iso3', 'indicator',
              'date', 'frequency', 'value', 'source']
});
 
// ---- Visual check: 2025 annual total ----------------------------------
var total2025 = chirps.filterDate('2025-01-01', '2026-01-01').sum();
Map.addLayer(total2025,
  {min: 0, max: 2500, palette: ['white', 'lightblue', 'blue', 'darkblue']},
  'CHIRPS 2025 total (mm)');
Map.setCenter(15, -5, 3);
 