print('Verfügbare Bänder:', ee.ImageCollection('ECMWF/ERA5_LAND/MONTHLY_AGGR').first().bandNames());

// ============================================================
// Link to GEE Script: https://code.earthengine.google.com/4810f58c4361dba833a19237652612f6?hl=de
// Penman-Monteith PET in Google Earth Engine
// Punkt: 36.2°N, 9.2°O – Siliana, Tunesien
// Zeitraum: Januar 1980 – April 2026
// Referenz: FAO-56 (Allen et al. 1998)
// ============================================================

// --- Punkt definieren ---
var punkt = ee.Geometry.Point([9.17, 36.22]);

// --- ERA5-Land Monatsdaten laden ---
var era5 = ee.ImageCollection('ECMWF/ERA5_LAND/MONTHLY_AGGR')
  .filterDate('1980-01-01', '2026-05-01')
  .filterBounds(punkt);

// --- Hilfsfunktion: PET nach FAO-56 PM pro Monatsbild ---
var berechne_PET = function(image) {

  var datum = image.date();
  var monat = datum.get('month');
  var jahr  = datum.get('year');

  // Tage im Monat (approximiert, ohne Schaltjahre)
  var tage_pro_monat = ee.List([31,28,31,30,31,30,31,31,30,31,30,31]);
  var tage = ee.Number(tage_pro_monat.get(ee.Number(monat).subtract(1)));

  // --- Variablen auslesen ---
  var T  = image.select('temperature_2m').subtract(273.15);
  var Td = image.select('dewpoint_temperature_2m').subtract(273.15);

  // Wind 10m → Betrag → Korrektur auf 2m
  var u10 = image.select('u_component_of_wind_10m').pow(2)
    .add(image.select('v_component_of_wind_10m').pow(2))
    .sqrt();
  var u2 = u10.multiply(0.7477);

  // Strahlung: J/m² → MJ/m²/Tag
  var Rn = image.select('surface_net_solar_radiation_sum')
    .add(image.select('surface_net_thermal_radiation_sum'))
    .divide(1e6)
    .divide(tage);

  // --- FAO-56 Penman-Monteith ---
  var es    = T.multiply(17.27).divide(T.add(237.3)).exp().multiply(0.6108);
  var ea    = Td.multiply(17.27).divide(Td.add(237.3)).exp().multiply(0.6108);
  var delta = es.multiply(4098).divide(T.add(237.3).pow(2));
  var gamma = ee.Image(0.000665 * 95.4);  // 500m Höhe
  var G     = ee.Image(0);

  var zaehler = delta.multiply(Rn.subtract(G)).multiply(0.408)
    .add(gamma.multiply(ee.Image(900).divide(T.add(273))).multiply(u2).multiply(es.subtract(ea)));

  var nenner = delta.add(gamma.multiply(u2.multiply(0.34).add(1)));

  var ET0_monat = zaehler.divide(nenner).max(0).multiply(tage);

  // --- Wert am Punkt extrahieren ---
  var wert = ET0_monat.reduceRegion({
    reducer:   ee.Reducer.first(),
    geometry:  punkt,
    scale:     11132,
    maxPixels: 1e9
  });

  return ee.Feature(null, {
    'datum':   datum.format('YYYY-MM'),
    'jahr':    jahr,
    'monat':   monat,
    'PET_mm':  wert.get('surface_net_solar_radiation_sum')  // wird unten überschrieben
  }).set('PET_mm', wert.values().get(0));
};

// --- Sauberer Ansatz: Punkt-Extraktion direkt ---
var extrahiere_punkt = function(image) {

  var datum = image.date();
  var monat = datum.get('month');
  var tage_pro_monat = ee.List([31,28,31,30,31,30,31,31,30,31,30,31]);
  var tage = ee.Number(tage_pro_monat.get(ee.Number(monat).subtract(1)));

  var T  = image.select('temperature_2m').subtract(273.15);
  var Td = image.select('dewpoint_temperature_2m').subtract(273.15);

  var u10 = image.select('u_component_of_wind_10m').pow(2)
    .add(image.select('v_component_of_wind_10m').pow(2))
    .sqrt();
  var u2 = u10.multiply(0.7477);

  var Rn = image.select('surface_net_solar_radiation_sum')
    .add(image.select('surface_net_thermal_radiation_sum'))
    .divide(1e6)
    .divide(tage);

  var es    = T.multiply(17.27).divide(T.add(237.3)).exp().multiply(0.6108);
  var ea    = Td.multiply(17.27).divide(Td.add(237.3)).exp().multiply(0.6108);
  var delta = es.multiply(4098).divide(T.add(237.3).pow(2));
  var gamma = ee.Image(0.000665 * 95.4);
  var G     = ee.Image(0);

  var zaehler = delta.multiply(Rn.subtract(G)).multiply(0.408)
    .add(gamma.multiply(ee.Image(900).divide(T.add(273))).multiply(u2).multiply(es.subtract(ea)));

  var nenner  = delta.add(gamma.multiply(u2.multiply(0.34).add(1)));
  var ET0_mm  = zaehler.divide(nenner).max(0).multiply(tage).rename('PET_mm');

  // Punktwert extrahieren
  var stats = ET0_mm.reduceRegion({
    reducer:   ee.Reducer.first(),
    geometry:  punkt,
    scale:     11132,
    maxPixels: 1e9
  });

  return ee.Feature(null, {
    'datum':  datum.format('YYYY-MM'),
    'PET_mm': stats.get('PET_mm')
  });
};

// --- Auf alle Bilder anwenden ---
var PET_tabelle = ee.FeatureCollection(era5.map(extrahiere_punkt));

// --- Zur Kontrolle in der Console ausgeben ---
print('Anzahl Monate:', PET_tabelle.size());
print('Erste 12 Monate:', PET_tabelle.limit(12));

// --- Als CSV nach Google Drive exportieren ---
Export.table.toDrive({
  collection:  PET_tabelle,
  description: 'PET_PM_Siliana_1980_2026',
  folder:      'GEE_Exports',
  fileNamePrefix:    'PET_PM_Siliana_1980_2026',
  fileFormat:  'CSV',
  selectors:   ['datum', 'PET_mm']
});


// fileNamePrefix: 'MultiCloud_V3',
//  fileFormat:     'CSV',
