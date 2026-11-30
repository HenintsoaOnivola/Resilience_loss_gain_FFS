var lulc = ee.ImageCollection("projects/sat-io/open-datasets/landcover/ESRI_Global-LULC_10m_TS");

// Check that both years are in the collection
print('Years:', lulc.aggregate_array('system:time_start')
                    .map(function (t) { return ee.Date(t).get('year'); }).distinct());

// Countries (FIPS codes) and the export resolution for each, in metres
var countries = ee.FeatureCollection('USDOS/LSIB_SIMPLE/2017')
  .filter(ee.Filter.inList('country_co', ['BP', 'ML', 'MZ']));
var codes  = ['BP', 'ML', 'MZ'];
var iso3   = {BP: 'SLB', ML: 'MLI', MZ: 'MOZ'};
var scales = {BP: 30, ML: 100, MZ: 100};     // 10 m for any of these is very large (see notes)
var years  = [2023, 2024, 2025];

var palette = ['1a5bab', '358221', 'ffffff', '87d19e', 'ffdb5c', '000000',
               'ed022a', 'ede9e4', 'f2faff', 'c8c8c8', 'c6ad8d'];   // classes 1..11

codes.forEach(function (code) {
  var geom = countries.filter(ee.Filter.eq('country_co', code)).first().geometry();

  years.forEach(function (y) {
    var img = lulc.filter(ee.Filter.calendarRange(y, y, 'year'))
                  .mosaic().select([0]).rename('lulc')
                  .clip(geom).toByte();

    // Quick visual check of the first country and year only
    if (code === 'BP' && y === years[0]) {
      Map.centerObject(geom, 6);
      Map.addLayer(img, {min: 1, max: 11, palette: palette}, 'LULC ' + y);
    }

    Export.image.toDrive({
      image: img,
      description: 'esri_lulc_' + iso3[code] + '_' + y + '_' + scales[code] + 'm',
      folder: 'esri_lulc',
      region: geom.bounds(),
      crs: 'EPSG:4326',
      scale: scales[code],
      maxPixels: 1e13,
      fileFormat: 'GeoTIFF'
    });
  });
});