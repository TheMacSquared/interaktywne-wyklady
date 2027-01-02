// Pole warunków z wykładu „Dane i populacja” (warunki.js): wynik zgodny
// z formułami LOS-stat i podpowiedzi przy błędach zapisu.
const assert = require("node:assert/strict");
const { test } = require("node:test");
require("../../00-dane-i-populacja/modules/warunki.js");
const { evaluate } = globalThis.lcConditions;

const vars = {
  kierunek: { type: "text", values: ["Biologia", "Ekonomia", "Biologia", "Informatyka"] },
  rok: { type: "num", values: [1, 2, 3, 2] },
  dojazd: { type: "num", values: [30, 40, 12, null] }
};
const run = src => evaluate(src, vars);

test("porównania, łączenie i braki danych", () => {
  assert.deepEqual(run("dojazd > 30"), [false, true, false, null]);
  assert.deepEqual(run("dojazd >= 30"), [true, true, false, null]);
  assert.deepEqual(run('kierunek == "Biologia"'), [true, false, true, false]);
  assert.deepEqual(run("kierunek != 'Biologia'"), [false, true, false, true]);
  assert.deepEqual(run("10 < dojazd < 35"), [true, false, true, null]);
  assert.deepEqual(run("rok == 2 and dojazd > 30"), [false, true, false, null]);
  assert.deepEqual(run("rok == 2 or dojazd > 30"), [false, true, false, true]);
  assert.deepEqual(run("not rok == 2"), [true, false, true, false]);
  // and wiąże silniej niż or
  assert.deepEqual(run('rok == 3 or rok == 1 and dojazd > 35'), [false, false, true, false]);
  assert.deepEqual(run('(rok == 3 or rok == 1) and dojazd > 35'), [false, false, false, false]);
  assert.deepEqual(run("`dojazd` / 2 + 1 > 2 * 8"), [false, true, false, null]);
  assert.deepEqual(run("rok == -1 + 2 ^ 2"), [false, false, true, false]);
});

test("podpowiedzi przy błędach", () => {
  const cases = {
    "": /Wpisz warunek/, "rok = 2": /dwa znaki równości/, "dojazd > 12,5": /kropka: 12\.5/,
    "dojazd => 3": /napisz >=/, "dojazd ≥ 3": /napisz >=/, "kierunek == Biologia": /cudzysłowie: "Biologia"/,
    "kierunek == „Biologia”": /prostego cudzysłowu/, 'kierunek == "Biologia': /zamykającego/,
    "Rok == 2": /nazywa się rok/, "wiek > 2": /nie ma zmiennej wiek/, "rok == 1 AND dojazd > 2": /małymi literami: and/,
    "rok == 1 i dojazd > 2": /napisz and/, "dojazd > 20 and < 40": /powtórz nazwę/, "dojazd >": /niedokończony/,
    "> 3": /brakuje nazwy zmiennej/, "dojazd": /nie warunek/, "kierunek > 3": /zawiera tekst/,
    'rok == "2"': /jest liczbowa/, 'kierunek > "A"': /tylko przez/, "(rok == 1": /nawiasu zamykającego/,
    "rok == 1)": /nie ma pary/, 'kierunek == "Biologia" or "Ekonomia"': /Każda część/, "dojazd > 20%": /Jednostek/,
    "VMEAN(dojazd) > 3": /Funkcje/, "rok == 1 & dojazd > 2": /słowa and/, "kierunek + 1 > 2": /na tekście/,
    "dojazd > 30 min": /Przed „min”/
  };
  for (const [src, hint] of Object.entries(cases)) assert.throws(() => run(src), e => hint.test(e.message) || assert.fail(src + " → " + e.message));
});
