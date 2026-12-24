// Uruchamianie: node --test algebra-liniowa/tests/*.test.js
const assert = require("node:assert/strict");
const { test } = require("node:test");
const path = require("node:path");

globalThis.window = globalThis;
globalThis.lcCharts = {};
globalThis.lcSF = { register() {}, fmt: (v, d) => String(Number(v.toFixed(d))) };
require(path.resolve(__dirname, "../R/plane.js"));
require(path.resolve(__dirname, "../07-wyznacznik/modules/figures.js"));
const A = globalThis.alPlane;

test("mnożenie macierzy nie jest przemienne", () => {
  const S = [[1, 1], [0, 1]], R = [[0, -1], [1, 0]];
  assert.deepEqual(A.mul(S, R), [[1, -1], [1, 0]]);
  assert.deepEqual(A.mul(R, S), [[0, -1], [1, 1]]);
  assert.deepEqual(A.apply(S, [1, 2]), [3, 2]);
});

test("wyznacznik zerowy mimo zaokrągleń suwaka 0.1", () => {
  assert.equal(A.det2([[0.1, 0.3], [0.2, 0.6]]), 0);
  assert.equal(A.det2([[0.3, 0.1], [0.9, 0.3]]), 0);
});

test("zakres osi mieści każdą figurę z zakresu suwaków", () => {
  assert.equal(A.domain([[1, 1]]), 4);
  assert.equal(A.domain([[4, 2]]), 6);
  assert.equal(A.domain([[18, 18]]), 24);
});

test("wpisana liczba: przecinek, minus, zapis niepełny i zakres", () => {
  assert.equal(A.parse("0,5", -9, 9), 0.5);
  assert.equal(A.parse("−2.5", -9, 9), -2.5);
  assert.equal(A.parse("-3", -9, 9), -3);
  for (const bad of ["", "-", "abc", "1,2,3", "10", "1e5"]) assert.equal(A.parse(bad, -9, 9), null);
  assert.equal(A.domain([[324, 324]]), 400);
});

test("odcinki siatki przycięte do okna", () => {
  assert.deepEqual(A.clip([-10, 1], [10, 1], 6, 4), { from: [-6, 1], to: [6, 1] });
  assert.equal(A.clip([-10, 5], [10, 5], 6, 4), null);
});

test("reguła Sarrusa zgodna z rozwinięciem Laplace'a", () => {
  const laplace = M => M[0][0] * (M[1][1] * M[2][2] - M[1][2] * M[2][1])
    - M[0][1] * (M[1][0] * M[2][2] - M[1][2] * M[2][0]) + M[0][2] * (M[1][0] * M[2][1] - M[1][1] * M[2][0]);
  const sum = a => a.reduce((x, y) => x + y, 0);
  for (let n = 0; n < 200; n++) {
    const M = [0, 1, 2].map(i => [0, 1, 2].map(j => ((n * 7 + i * 5 + j * 11 + n * i * j) % 7) - 3));
    const t = globalThis.alMacierze.sarrusTerms(M);
    assert.equal(sum(t.plus) - sum(t.minus) + 0, laplace(M) + 0);
  }
});
