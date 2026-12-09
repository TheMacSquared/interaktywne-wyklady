// Funkcje liczące wykładu 08 „Niezawodność systemu” w przeglądarce, zgodne z R
// (R/risk_math.R). Dawne ryciny s8m_* zastąpiły punkty stop (modules/proto_*.js).
// Funkcje są w window.lcS8Charts (testy: tests/testthat/test-s8-wykresy.R).
(function () {
  "use strict";
  var root = typeof window !== "undefined" ? window : globalThis;

  // risk_series_reliability() i risk_parallel_reliability().
  function series(r) { return r.reduce(function (a, b) { return a * b; }, 1); }
  function parallel(r) { return 1 - r.reduce(function (a, b) { return a * (1 - b); }, 1); }
  // R elementów i systemu mieszanego w chwili t (MTTF 1800, 2000 i 2500 h, przykład 8.6).
  function timeValues(t) {
    var ra = Math.exp(-t / 1800), rb = Math.exp(-t / 2000), rc = Math.exp(-t / 2500);
    return { a: ra, b: rb, c: rc, system: rc * (1 - (1 - ra) * (1 - rb)) };
  }
  root.lcS8Charts = { series: series, parallel: parallel, timeValues: timeValues };
})();
