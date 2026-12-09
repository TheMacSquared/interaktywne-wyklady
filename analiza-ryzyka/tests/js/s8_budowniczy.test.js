// Piaskownica schematów blokowych wykładu 08 (modules/budowniczy.js) bez przeglądarki.
// Uruchamianie: node --test analiza-ryzyka/tests/js/s8_budowniczy.test.js
const assert = require("node:assert/strict");
const { test } = require("node:test");
const path = require("node:path");

require(path.resolve(__dirname, "../../08-niezawodnosc-systemu/modules/budowniczy.js"));
const B = globalThis.lcS8Builder;

const near = (a, b, tol = 1e-12) => assert.ok(Math.abs(a - b) <= tol, `${a} ≉ ${b}`);
const names = (tree, list) => list.map(s => s.map(id => B.find(tree, id).node.name).sort().join("+")).sort();

test("gotowe układy dają liczby z wykładu", () => {
  const mixed = B.presets.mixed();
  near(B.reliability(mixed), 0.97608);                       // przykład 8.5
  near(B.reliability(B.presets.series()), 0.85652);
  near(B.reliability(B.presets.parallel()), 0.996);          // przykład 8.4
  const [c, a, b] = B.blocks(mixed);
  near(B.birnbaum(mixed, c.id), 0.996);                      // przykład 8.11
  near(B.birnbaum(mixed, a.id), 0.049);
  near(B.birnbaum(mixed, b.id), 0.0784);
  assert.equal(B.formula(mixed), "Sterownik C · (Wentylator A ∥ Wentylator B)");
});

test("drogi sukcesu i przekroje minimalne", () => {
  const mixed = B.presets.mixed();
  assert.deepEqual(names(mixed, B.sets(mixed, "path")), ["Sterownik C+Wentylator A", "Sterownik C+Wentylator B"]);
  assert.deepEqual(names(mixed, B.sets(mixed, "cut")), ["Sterownik C", "Wentylator A+Wentylator B"]);
  const lines = B.presets.lines();
  assert.equal(B.sets(lines, "path").length, 2);
  assert.equal(B.sets(lines, "cut").length, 4);
  near(B.reliability(lines), 1 - (1 - 0.98 * 0.92) ** 2);
});

test("niezawodność systemu to suma po stanach (wzór 8.8)", () => {
  const t = B.presets.lines(), bl = B.blocks(t);
  let sum = 0;
  for (let mask = 0; mask < 2 ** bl.length; mask++) {
    const fix = {};
    let p = 1;
    bl.forEach((b, i) => { const up = (mask >> i) & 1; fix[b.id] = up; p *= up ? b.r : 1 - b.r; });
    sum += p * B.reliability(t, fix);
  }
  near(sum, B.reliability(t));
});

test("wstawianie: strony bloku i grupy", () => {
  let t = B.block("A", 0.9);
  const a = t.id;
  t = B.insert(t, a, "right", B.block("B", 0.8));
  assert.equal(B.formula(t), "A · B");
  near(B.reliability(t), 0.72);
  t = B.insert(t, a, "bottom", B.block("C", 0.5));           // równolegle do samego A
  assert.equal(B.formula(t), "(A ∥ C) · B");
  near(B.reliability(t), 0.95 * 0.8);
  t = B.insert(t, t.id, "top", B.block("D", 0.5));           // równolegle do całego szeregu
  assert.equal(B.formula(t), "D ∥ ((A ∥ C) · B)");
  t = B.insert(t, a, "left", B.block("E", 0.9));             // szeregowo przed A, w gałęzi
  assert.equal(B.formula(t), "D ∥ (((E · A) ∥ C) · B)");
});

test("usuwanie i przenoszenie porządkują drzewo", () => {
  let t = B.presets.mixed();
  const [c, a, b] = B.blocks(t);
  t = B.move(t, a.id, c.id, "left");                         // A przed C: szereg A · C · B
  assert.equal(B.formula(t), "Wentylator A · Sterownik C · Wentylator B");
  t = B.move(t, b.id, a.id, "top");
  assert.equal(B.formula(t), "(Wentylator B ∥ Wentylator A) · Sterownik C");
  t = B.remove(t, b.id);
  assert.equal(B.formula(t), "Wentylator A · Sterownik C");
  assert.equal(B.move(t, a.id, a.id, "left"), t);            // na samego siebie: bez zmian
  t = B.remove(t, a.id);
  assert.equal(t.type, "block");
  assert.equal(B.remove(t, t.id), null);
});

test("układ rysunku i miejsca upuszczenia", () => {
  const t = B.presets.mixed(), L = B.layout(t);
  assert.ok(L.w > 300 && L.h > 100);
  const bl = B.blocks(t);
  bl.forEach(b => assert.ok(b.x >= 0 && b.y >= 0 && b.x + b.w <= L.w && b.y + b.h <= L.h));
  const targets = B.dropTargets(t, null);
  // C: 4 strony; A: 4; B: lewo, prawo, dół (góra = dół A); grupa równoległa: prawo (lewo = prawo C); korzeń: góra i dół
  assert.equal(targets.length, 4 + 4 + 3 + 1 + 2);
  const hit = B.nearest(targets, bl[0].x - 11, bl[0].cy, 40);
  assert.deepEqual([hit.id, hit.side], [bl[0].id, "left"]);
  assert.equal(B.nearest(targets, -500, -500, 40), null);
  assert.ok(!B.dropTargets(t, bl[1].id).some(x => x.id === bl[1].id));
});
