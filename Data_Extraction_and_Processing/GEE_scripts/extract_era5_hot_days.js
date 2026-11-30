// =====================================================================
// Hot days per month per GAUL admin2, from ERA5-Land daily maximum 2 m
// temperature, 2000-01 to 2025-12
// Countries: Mali (MLI), Mozambique (MOZ), Solomon Islands (SLB)
//
// Definition
//   Hot day (per pixel): daily Tmax > that pixel's 90th percentile of daily
//   Tmax for the same calendar month over the reference period 1981-2010.
//   Monthly value per admin2: area-mean over pixels of the number of hot
//   days in the month (fractional: "on average, how many hot days places in
//   this district had"). Under the reference climate ~10% of days (~3/month).
//
// Output format matches the other GEE files:
//   unit_id, admin_level, country_iso3, indicator, date, frequency, value, source
//
// HOW TO RUN (two steps, to stay within Earth Engine memory limits)
//   1. Set ASSET_ID below to a path in your own asset folder (see the
//      Assets tab, top left; e.g. 'projects/<your-cloud-project>/assets/...'
//      or 'users/<your-username>/...').
//   2. STEP = 1 -> Run -> Tasks tab -> start the image export.
//      Wait until it finishes (about 15-60 min).
//   3. STEP = 2 -> Run -> Tasks tab -> start the table export
//      (CSV in Google Drive folder "GEE_exports").
//   If step 2 fails on time or memory, run it in two parts, e.g.
//   START/END = '2000-01-01'/'2013-01-01' then '2013-01-01'/'2026-01-01'.
// =====================================================================

var STEP     = 1;   // 1 = build thresholds asset, 2 = export hot-day counts
var ASSET_ID = 'projects/YOUR-PROJECT/assets/era5land_tmax_p90_1981_2010';

var START = '2000-01-01';   // first month to extract (step 2)
var END   = '2026-01-01';   // exclusive end (covers all of 2025)

var REF_START = '1981-01-01';   // reference period for the threshold
var REF_END   = '2011-01-01';   // exclusive end (1981-2010)
var PCTL      = 90;

var countries = ee.Dictionary({
  'Mali':            'MLI',
  'Mozambique':      'MOZ',
  'Solomon Islands': 'SLB'
});

var units = ee.FeatureCollection('FAO/GAUL/2015/level2')
  .filter(ee.Filter.inList('ADM0_NAME', countries.keys()));

var tmax = ee.ImageCollection('ECMWF/ERA5_LAND/DAILY_AGGR')
  .select('temperature_2m_max');          // Kelvin (threshold is in K too)

var proj = tmax.first().projection();     // ERA5-Land native 0.1 deg grid

// Area for the thresholds: the three countries plus 30 km (covers coasts
// and the gap filling for small island units)
var aoi = units.map(function (f) { return f.buffer(30000); });

// =====================================================================
// STEP 1 — thresholds: one 12-band image (thr_01 ... thr_12), Kelvin
// =====================================================================
if (STEP === 1) {
  var bands = ee.List.sequence(1, 12).map(function (m) {
    var ref = tmax.filterDate(REF_START, REF_END)
                  .filter(ee.Filter.calendarRange(m, m, 'month'));
    return ref.reduce(ee.Reducer.percentile([PCTL]))
              .rename(ee.String('thr_').cat(ee.Number(m).format('%02d')));
  });
  var thrImage = ee.ImageCollection.fromImages(bands).toBands()
    .rename(ee.List.sequence(1, 12).map(function (m) {
      return ee.String('thr_').cat(ee.Number(m).format('%02d'));
    }))
    .clipToCollection(aoi)
    .set({reference: '1981-2010', percentile: PCTL,
          variable: 'ERA5-Land daily temperature_2m_max (K)'});

  Export.image.toAsset({
    image:       thrImage,
    description: 'era5land_tmax_p90_1981_2010',
    assetId:     ASSET_ID,
    region:      aoi.geometry().bounds(),
    crs:         proj.crs().getInfo(),
    scale:       11132,
    maxPixels:   1e10
  });
  print('Step 1: start the image export in the Tasks tab, then set STEP = 2.');
}

// =====================================================================
// STEP 2 — monthly hot-day counts per admin2, using the saved thresholds
// =====================================================================
if (STEP === 2) {
  var thrImage = ee.Image(ASSET_ID);

  var start   = ee.Date(START);
  var nMonths = ee.Date(END).difference(start, 'month').round();

  var monthly = ee.ImageCollection.fromImages(
    ee.List.sequence(0, nMonths.subtract(1)).map(function (i) {
      var d0    = start.advance(ee.Number(i), 'month');
      var d1    = d0.advance(1, 'month');
      var band  = ee.String('thr_').cat(ee.Number(d0.get('month')).format('%02d'));
      var thr   = thrImage.select(band);
      var daily = tmax.filterDate(d0, d1);

      var hot = daily.map(function (img) {
          return img.gt(thr).rename('hot');
        }).sum().rename('hot_days');

      // Units with no ERA5-Land land pixel (e.g. the island district Ibo)
      // get the mean of land pixels within 25 km; all others use 'hot_days'
      var filled = hot.unmask(
          hot.focalMean({radius: 25000, kernelType: 'circle', units: 'meters'}))
        .rename('hot_days_filled');

      return hot.addBands(filled).set({
        date:   d0.format('YYYY-MM-dd'),
        n_days: daily.size()
      });
    })
  );

  // Light check only (no heavy prints): days found per month
  print('ERA5-Land days found per month', monthly.aggregate_array('n_days'));

  var table = monthly.map(function (img) {
    img = ee.Image(img);
    return img.reduceRegions({
        collection: units,
        reducer:    ee.Reducer.mean(),
        scale:      11132,
        crs:        proj,
        tileScale:  8
      })
      .map(function (f) {
        var iso3 = ee.String(countries.get(f.get('ADM0_NAME')));
        return ee.Feature(null, {
          unit_id:      iso3.cat('_').cat(ee.String(f.get('ADM2_NAME'))),
          admin_level:  'admin2',
          country_iso3: iso3,
          indicator:    'ERA5_HOT_DAYS_TMAX_P90',
          date:         img.get('date'),
          frequency:    'monthly',
          value:        ee.Algorithms.If(f.get('hot_days'),
                                         f.get('hot_days'),
                                         f.get('hot_days_filled')),
          source:       'ERA5-Land Daily Aggregated (ECMWF), via Google Earth Engine; ' +
                        'days with Tmax > 90th pct of 1981-2010 (same calendar month, per pixel)'
        });
      });
  }).flatten();

  var tag = START.slice(0, 7) + '_' +
            ee.Date(END).advance(-1, 'month').format('YYYY-MM').getInfo();

  Export.table.toDrive({
    collection:     table,
    description:    'era5_hot_days_' + tag,
    folder:         'GEE_exports',
    fileNamePrefix: 'era5_hot_days_' + tag,
    fileFormat:     'CSV',
    selectors: ['unit_id', 'admin_level', 'country_iso3', 'indicator',
                'date', 'frequency', 'value', 'source']
  });

  // Visual checks (computed only for the map view)
  Map.addLayer(thrImage.select('thr_04').subtract(273.15),
               {min: 20, max: 45, palette: ['blue', 'white', 'red']},
               'April Tmax threshold (C)');
  Map.setCenter(15, -5, 3);
}
