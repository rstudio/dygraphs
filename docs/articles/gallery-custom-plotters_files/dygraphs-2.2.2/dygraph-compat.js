/**
 * Compatibility shim for dygraphs 2.x.
 *
 * dygraphs 2.x no longer exposes a number of the globals that the 1.x
 * "combined" build did. The R package's widget code, plotters and plugins
 * (and possibly user-supplied JS) rely on some of them, so restore them here.
 * Must be loaded after dygraph.min.js.
 */
(function() {
  'use strict';
  if (typeof Dygraph === 'undefined') return;

  var req = function(path) {
    try {
      return Dygraph._require(path);
    } catch (e) {
      return null;
    }
  };
  var utils = req('dygraphs/src/dygraph-utils.js') || {};
  var tickers = req('dygraphs/src/dygraph-tickers.js') || {};
  var interaction = req('dygraphs/src/dygraph-interaction-model.js');
  if (interaction && interaction['default']) interaction = interaction['default'];

  var setIfMissing = function(name, value) {
    if (Dygraph[name] === undefined && value !== undefined)
      Dygraph[name] = value;
  };

  // DygraphLayout and DygraphCanvasRenderer were globals in 1.x
  var defaultExport = function(path) {
    var m = req(path);
    return (m && m['default']) ? m['default'] : m;
  };
  if (typeof window.DygraphLayout === 'undefined') {
    var layout = defaultExport('dygraphs/src/dygraph-layout.js');
    if (layout) window.DygraphLayout = layout;
  }
  if (typeof window.DygraphCanvasRenderer === 'undefined') {
    var renderer = defaultExport('dygraphs/src/dygraph-canvas.js');
    if (renderer) window.DygraphCanvasRenderer = renderer;
  }

  // interaction models (Dygraph.Interaction.defaultModel etc.)
  setIfMissing('Interaction', interaction);

  // utilities used by the plotters
  setIfMissing('createIterator', utils.createIterator);
  setIfMissing('isOK', utils.isOK);
  setIfMissing('toRGB_', utils.toRGB_);
  setIfMissing('DateAccessorsLocal', utils.DateAccessorsLocal);
  setIfMissing('DateAccessorsUTC', utils.DateAccessorsUTC);

  // date tick granularities (Dygraph.DAILY, Dygraph.MONTHLY, ...)
  var Granularity = Dygraph.Granularity || tickers.Granularity || {};
  for (var g in Granularity) {
    if (Granularity.hasOwnProperty(g)) setIfMissing(g, Granularity[g]);
  }

  // date fields and tick placement (not exported by dygraphs 2.x; mirrors
  // the definitions in src/dygraph-tickers.js)
  var DateField = {
    DATEFIELD_Y: 0,
    DATEFIELD_M: 1,
    DATEFIELD_D: 2,
    DATEFIELD_HH: 3,
    DATEFIELD_MM: 4,
    DATEFIELD_SS: 5,
    DATEFIELD_MS: 6,
    NUM_DATEFIELDS: 7
  };
  for (var f in DateField) {
    if (DateField.hasOwnProperty(f)) setIfMissing(f, DateField[f]);
  }

  if (Dygraph.TICK_PLACEMENT === undefined && Granularity.MILLISECONDLY !== undefined) {
    var G = Granularity, D = DateField, YEAR = 1000 * 86400 * 365.2425;
    var tp = [];
    tp[G.MILLISECONDLY]              = {datefield: D.DATEFIELD_MS, step:   1, spacing: 1};
    tp[G.TWO_MILLISECONDLY]          = {datefield: D.DATEFIELD_MS, step:   2, spacing: 2};
    tp[G.FIVE_MILLISECONDLY]         = {datefield: D.DATEFIELD_MS, step:   5, spacing: 5};
    tp[G.TEN_MILLISECONDLY]          = {datefield: D.DATEFIELD_MS, step:  10, spacing: 10};
    tp[G.FIFTY_MILLISECONDLY]        = {datefield: D.DATEFIELD_MS, step:  50, spacing: 50};
    tp[G.HUNDRED_MILLISECONDLY]      = {datefield: D.DATEFIELD_MS, step: 100, spacing: 100};
    tp[G.FIVE_HUNDRED_MILLISECONDLY] = {datefield: D.DATEFIELD_MS, step: 500, spacing: 500};
    tp[G.SECONDLY]        = {datefield: D.DATEFIELD_SS, step:   1, spacing: 1000 * 1};
    tp[G.TWO_SECONDLY]    = {datefield: D.DATEFIELD_SS, step:   2, spacing: 1000 * 2};
    tp[G.FIVE_SECONDLY]   = {datefield: D.DATEFIELD_SS, step:   5, spacing: 1000 * 5};
    tp[G.TEN_SECONDLY]    = {datefield: D.DATEFIELD_SS, step:  10, spacing: 1000 * 10};
    tp[G.THIRTY_SECONDLY] = {datefield: D.DATEFIELD_SS, step:  30, spacing: 1000 * 30};
    tp[G.MINUTELY]        = {datefield: D.DATEFIELD_MM, step:   1, spacing: 1000 * 60};
    tp[G.TWO_MINUTELY]    = {datefield: D.DATEFIELD_MM, step:   2, spacing: 1000 * 60 * 2};
    tp[G.FIVE_MINUTELY]   = {datefield: D.DATEFIELD_MM, step:   5, spacing: 1000 * 60 * 5};
    tp[G.TEN_MINUTELY]    = {datefield: D.DATEFIELD_MM, step:  10, spacing: 1000 * 60 * 10};
    tp[G.THIRTY_MINUTELY] = {datefield: D.DATEFIELD_MM, step:  30, spacing: 1000 * 60 * 30};
    tp[G.HOURLY]          = {datefield: D.DATEFIELD_HH, step:   1, spacing: 1000 * 3600};
    tp[G.TWO_HOURLY]      = {datefield: D.DATEFIELD_HH, step:   2, spacing: 1000 * 3600 * 2};
    tp[G.SIX_HOURLY]      = {datefield: D.DATEFIELD_HH, step:   6, spacing: 1000 * 3600 * 6};
    tp[G.DAILY]           = {datefield: D.DATEFIELD_D,  step:   1, spacing: 1000 * 86400};
    tp[G.TWO_DAILY]       = {datefield: D.DATEFIELD_D,  step:   2, spacing: 1000 * 86400 * 2};
    tp[G.WEEKLY]          = {datefield: D.DATEFIELD_D,  step:   7, spacing: 1000 * 604800};
    tp[G.MONTHLY]         = {datefield: D.DATEFIELD_M,  step:   1, spacing: YEAR / 12};
    tp[G.QUARTERLY]       = {datefield: D.DATEFIELD_M,  step:   3, spacing: YEAR / 4};
    tp[G.BIANNUAL]        = {datefield: D.DATEFIELD_M,  step:   6, spacing: YEAR / 2};
    tp[G.ANNUAL]          = {datefield: D.DATEFIELD_Y,  step:   1, spacing: YEAR};
    tp[G.DECADAL]         = {datefield: D.DATEFIELD_Y,  step:  10, spacing: YEAR * 10};
    tp[G.CENTENNIAL]      = {datefield: D.DATEFIELD_Y,  step: 100, spacing: YEAR * 100};
    Dygraph.TICK_PLACEMENT = tp;
  }
})();
