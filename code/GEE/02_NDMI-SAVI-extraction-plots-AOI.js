// ============================================================
// Link to GEE Script: https://code.earthengine.google.com/d5fd61db69823904b33937947d10e277?hl=de
// Sentinel-2 Time Series | Tile 32SNF
// TOI: 01/05/2017 - 30/04/2026
// Three Cloud-Flags (no masking of indices):
//   cloud_flag_csplus  → Cloud Score+  (cs_cdf < 0.60)
//   cloud_flag_s2cp    → S2 Cloud Probability (probability > 55)(assign probability to pixels but doesn't recognise cloud shadows)
//   cloud_flag_scl     → SCL-Klassen 3,8,9,10 (Note: allegedly, SCL tends to overestimate clouds. Here it identifies 34% as cloudy)
// + raw values cloud_mean_* for manuel threshold in R
// ============================================================


var AOI2 = ee.FeatureCollection("projects/tunesien/assets/AOI_V2"),
    LULC = ee.FeatureCollection("projects/tunesien/assets/LULC_V6");

var L = 0.5;
var startDate        = '2017-05-01';
var endDate          = '2026-04-30';

// Threshold für binary flags
var CLOUD_THRESHOLD  = 0.15;  // Anteil wolkiger Pixel pro Plot → Plot-Flag
var CLEAR_SCORE      = 0.60;  // cs_cdf-Grenze (Cloud Score+)
var CP_THRESHOLD     = 55;    // Cloud Probability in % (S2CP)

// --- 0. Negativer Buffer ---
var bufferDistance = -10;
var LULC_eroded = LULC.map(function(feature) {
  return feature.buffer(bufferDistance)
                .set('LULC1', feature.get('LULC1'))
                .set('LULC2', feature.get('LULC2'))
                .set('id',    feature.get('id'));
});

var pixelCount = ee.Image(1).reduceRegions({
  collection: LULC_eroded,
  reducer:    ee.Reducer.count(),
  scale:      10
});
print('Pixel nach Erosion pro Plot:', pixelCount);

// --- 1. Collections laden und verknüpfen ---
var csPlus = ee.ImageCollection('GOOGLE/CLOUD_SCORE_PLUS/V1/S2_HARMONIZED');
var s2cp   = ee.ImageCollection('COPERNICUS/S2_CLOUD_PROBABILITY');

var s2All = ee.ImageCollection('COPERNICUS/S2_SR_HARMONIZED')
  .filterBounds(AOI2)
  .filterDate(startDate, endDate)
  .filter(ee.Filter.eq('MGRS_TILE', '32SNF'))
  .linkCollection(csPlus, ['cs_cdf'])       // Cloud Score+
  .linkCollection(s2cp,   ['probability']); // S2 Cloud Probability

print('Gesamtanzahl Szenen:', s2All.size());

// --- 2. Zeitreihe berechnen ---
var timeSeries = s2All.map(function(img) {
  var date = img.date().format('YYYY-MM-dd');

  // --- Indizes (ungemaskiert) ---
  var ndmi = img.normalizedDifference(['B8', 'B11']).rename('NDMI');
  var savi = img.expression(
    '((NIR - RED) / (NIR + RED + L)) * (1.0 + L)', {
      'NIR': img.select('B8').toFloat(),
      'RED': img.select('B4').toFloat(),
      'L':   L
    }
  ).rename('SAVI');
  var B4 = img.select('B4');
  var B8 = img.select('B8');
  var B11 = img.select('B11');
  
  // --- Cloud-Bänder (binär: 1 = wolkig) ---

  // 1) Cloud Score+: cs_cdf < Schwellenwert → wolkig
  var cloud_csplus = img.select('cs_cdf')
    .lt(CLEAR_SCORE)
    .rename('cloud_csplus');

  // 2) S2 Cloud Probability: probability > Schwellenwert → wolkig
  var cloud_s2cp = img.select('probability')
    .gt(CP_THRESHOLD)
    .rename('cloud_s2cp');

  // 3) SCL: Klassen 3 (Wolkenschatten), 8 (mittlere Wolken),
  //         9 (hohe Wolken), 10 (dünner Zirrus) → wolkig
  //    SCL ist 20m nativ, wird beim reduceRegions auf scale:10 resampelt
  var scl = img.select('SCL');
  var cloud_scl = scl.eq(3)
    .or(scl.eq(8))
    .or(scl.eq(9))
    .or(scl.eq(10))
    .rename('cloud_scl');

  var allBands = ndmi //alles kombiniert in "allBands"
    .addBands(savi)
    .addBands(cloud_csplus)
    .addBands(cloud_s2cp)
    .addBands(cloud_scl)
    .addBands(img.select('B4').rename('B4').toFloat().divide(10000))
    .addBands(img.select('B8').rename('B8').toFloat().divide(10000))
    .addBands(img.select('B11').rename('B11').toFloat().divide(10000))

  // Nur mean + count – median/sd der Cloud-Bänder nicht nötig
  var reducer = ee.Reducer.median()
    .combine(ee.Reducer.mean(),   null, true)
    .combine(ee.Reducer.stdDev(), null, true)
    .combine(ee.Reducer.count(),  null, true);  // dieser reducer kommt als 'Werkezuig' in den folgenden Reduce.Regions-Block

  var stats = allBands.reduceRegions({ // dieser
    collection: LULC_eroded,
    reducer:    reducer,
    scale:      10,
    crs:        'EPSG:32632'
  });



  return stats.map(function(f) {

    // Rohwerte (Anteil wolkiger Pixel, 0–1)
    var cm_csplus = f.get('cloud_csplus_mean');
    var cm_s2cp   = f.get('cloud_s2cp_mean');
    var cm_scl    = f.get('cloud_scl_mean');

    // Binäre Flags: > CLOUD_THRESHOLD → wolkig
    // null (kein Matching-Bild) → 0 (als wolkenfrei behandeln)
    var flag_csplus = ee.Algorithms.If(
      cm_csplus, ee.Number(cm_csplus).gt(CLOUD_THRESHOLD), 0);
    var flag_s2cp = ee.Algorithms.If(
      cm_s2cp,   ee.Number(cm_s2cp).gt(CLOUD_THRESHOLD),   0);
    var flag_scl = ee.Algorithms.If(
      cm_scl,    ee.Number(cm_scl).gt(CLOUD_THRESHOLD),    0);

    // Kombinierter Flag: wolkig wenn MINDESTENS ZWEI Methoden zustimmen
    // → konservativer als OR, weniger Datenverlust als AND
    var vote = ee.Number(flag_csplus)
      .add(ee.Number(flag_s2cp))
      .add(ee.Number(flag_scl));
    var flag_majority = vote.gte(2);

    return ee.Feature(f.geometry(), {
      'date':             date,
      'LULC1':            f.get('LULC1'),
      'LULC2':            f.get('LULC2'),
      'plot_id':          f.get('id'),

      // Indexwerte (immer befüllt, Flag-Filterung in R)
      'mean_SAVI':        f.get('SAVI_mean'),
      'median_SAVI':      f.get('SAVI_median'),
      'sd_SAVI':          f.get('SAVI_stdDev'),
      'mean_NDMI':        f.get('NDMI_mean'),
      'median_NDMI':      f.get('NDMI_median'),
      'sd_NDMI':          f.get('NDMI_stdDev'),
      'B4':               f.get('B4_median'),
      'B8':               f.get('B8_median'),
      'B11':              f.get('B11_median'),
      'n_pixel':          f.get('NDMI_count'),

      // Rohwerte (für Schwellenwert-Anpassung in R)
      'cloud_mean_csplus': cm_csplus,
      'cloud_mean_s2cp':   cm_s2cp,
      'cloud_mean_scl':    cm_scl,

      // Binäre Flags
      'cloud_flag_csplus': flag_csplus,
      'cloud_flag_s2cp':   flag_s2cp,
      'cloud_flag_scl':    flag_scl,

      // Majority-Vote (≥2 von 3 stimmen zu)
      'cloud_flag_majority': flag_majority
    });
  });
});

// --- 3. Flatten + Export ---
var flat = ee.FeatureCollection(timeSeries).flatten();
print('Vorschau:', flat.limit(10));

Export.table.toDrive({
  collection:     flat,
  description:    'MultiCloud_V3',
  folder:         'GEE_Exports',
  fileNamePrefix: 'MultiCloud_V3',
  fileFormat:     'CSV',
  selectors: [
    'date', 'LULC1', 'LULC2', 'plot_id',
    'mean_SAVI', 'median_SAVI', 'sd_SAVI',
    'mean_NDMI', 'median_NDMI', 'sd_NDMI',
    'n_pixel', 'B4', 'B8', 'B11',
    'cloud_mean_csplus', 'cloud_mean_s2cp', 'cloud_mean_scl',
    'cloud_flag_csplus', 'cloud_flag_s2cp', 'cloud_flag_scl',
    'cloud_flag_majority'
  ]
});
