// Prototypy widgetów w planie wykładu: szkic z shared/lc_sketch.R, który reaguje.
// Służą do oceny pomysłu; po akceptacji zastępuje je gotowa rycina (`figure`).
//
//   lcProto.add("Tytuł widgetu", {
//     ui:   { a: sl("nachylenie", -3, 3, 0.1, 1), k: seg("wariant", ["A", "B"]), g: btn("losuj", s => { … }) },
//     s:    { x: 1 },                       // stan bez kontrolki
//     draw: s => [ ax([-3, 3, -1, 5], fn(x => s.a * x), drag(s.x, 0, x => { s.x = x; })) ],
//     msg:  s => "zdanie pod rysunkiem",    // opcjonalnie
//     h:    260                             // wysokość pola 640 × h
//   });
//
// Rysunek to funkcja stanu: po każdej zmianie powstaje od nowa. Elementy mają
// nazwy i kolejność argumentów jak w sk(): fn ln ar pt tx poly circ rc bars area
// par grid sq mx tb card cards flow who ax pn. Dochodzą:
//   drag(x, y, (x, y) => …, col)   punkt do przeciągania (także strzałkami)
//   hit(opis, () => …, …elementy)  elementy do kliknięcia (także Enterem)
//   space(s, o, k)                 rzut przestrzeni obracany przeciąganiem tła
//   kontrolki: sl seg tog btn num steps
(function () {
  "use strict";
  const TOK = { a: "accent", n: "cat-niebo", s: "cat-szalwia", g: "cat-bursztyn", v: "cat-wrzos", i: "ink", m: "ink-subtle", r: "rule", w: "surface" };
  const C = c => c ? `var(--upwr-${TOK[c]})` : "none";
  const R = v => String(Math.round(v * 10) / 10);
  const esc = s => String(s).replace(/&/g, "&amp;").replace(/</g, "&lt;").replace(/>/g, "&gt;");
  const flat = p => !p || p === true ? [] : Array.isArray(p) ? p.flatMap(flat) : [p];
  const paint = (p, t) => flat(p).map(f => f(t)).join("");
  let run = null, clips = 0;   // run: listy uchwytów i klikalnych pól bieżącego rysunku

  // ---- Liczby --------------------------------------------------------------------
  // Zapis polski: przecinek, znak „−”, bez zbędnych zer.
  function f(v, d) {
    if (!Number.isFinite(v)) return v > 0 ? "∞" : v < 0 ? "−∞" : "–";
    const x = Number(v.toFixed(d == null ? 2 : d));
    return String(x === 0 ? 0 : x).replace("-", "−").replace(".", ",");
  }
  const rnd = (v, step) => Number((Math.round(v / step) * step).toFixed(9));
  const clamp = (v, a, b) => Math.max(a, Math.min(b, v));
  const seq = (a, b, by) => { const n = Math.floor((b - a) / (by || 1) + 1e-9); return Array.from({ length: n + 1 }, (_, i) => a + i * (by || 1)); };
  const lin = (a, b, n) => Array.from({ length: n }, (_, i) => a + (b - a) * i / (n - 1));
  const map = (xs, g) => (typeof xs === "number" ? seq(0, xs - 1) : xs).map(g);
  const sum = xs => xs.reduce((a, b) => a + b, 0);

  // ---- Elementy rysunku ------------------------------------------------------------
  const stroke = (col, w, dash) => `stroke="${C(col)}" stroke-width="${w}"${dash ? ' stroke-dasharray="6 5"' : ""}`;
  const shape = (fill, col, op, w) => `fill="${C(fill)}" fill-opacity="${op}" stroke="${C(col)}" stroke-width="${w}"`;
  function path(pts, attrs, close) {
    let d = "", pen = false;
    for (const [x, y] of pts) {
      if (!Number.isFinite(x) || !Number.isFinite(y)) { pen = false; continue; }
      d += (pen ? "L" : "M") + R(x) + " " + R(y); pen = true;
    }
    return d ? `<path d="${d}${close ? "Z" : ""}" ${attrs}/>` : "";
  }
  const ln = (x1, y1, x2, y2, col = "i", w = 2, dash = false) => t =>
    `<line x1="${R(t.x(x1))}" y1="${R(t.y(y1))}" x2="${R(t.x(x2))}" y2="${R(t.y(y2))}" ${stroke(col, w, dash)}/>`;
  const ar = (x1, y1, x2, y2, col = "a", w = 3, dash = false) => t => {
    const a = t.x(x1), b = t.y(y1), c = t.x(x2), d = t.y(y2), len = Math.hypot(c - a, d - b);
    if (!(len >= 1)) return "";
    const ux = (c - a) / len, uy = (d - b) / len, s = Math.min(12, len / 2), bx = c - ux * s, by = d - uy * s, k = s * 0.45;
    return `<line x1="${R(a)}" y1="${R(b)}" x2="${R(bx)}" y2="${R(by)}" ${stroke(col, w, dash)}/>` +
      path([[c, d], [bx - uy * k, by + ux * k], [bx + uy * k, by - ux * k]], `fill="${C(col)}"`, true);
  };
  const pt = (x, y, col = "a", r = 5, open = false) => t => Number.isFinite(x + y) ?
    `<circle cx="${R(t.x(x))}" cy="${R(t.y(y))}" r="${r}" fill="${C(open ? "w" : col)}" stroke="${C(col)}" stroke-width="2"/>` : "";
  // o: size, an (start/middle/end), b (pogrubienie), dx, dy, halo
  const tx = (x, y, s, col = "i", o = {}) => t =>
    `<text x="${R(t.x(x) + (o.dx || 0))}" y="${R(t.y(y) + (o.dy || 0))}" fill="${C(col)}" font-size="${o.size || 15}" text-anchor="${o.an || "middle"}" font-weight="${o.b ? 600 : 400}"${o.halo ? ` stroke="${C("w")}" stroke-width="4" paint-order="stroke"` : ""}>${esc(s)}</text>`;
  const poly = (pts, fill = "a", o = {}) => t => path(pts.map(p => [t.x(p[0]), t.y(p[1])]), shape(fill, o.col === undefined ? fill : o.col, o.op == null ? 0.2 : o.op, o.w == null ? 2 : o.w), true);
  const pl = (pts, col = "a", w = 3, dash = false) => t => path(pts.map(p => [t.x(p[0]), t.y(p[1])]), `fill="none" stroke-linejoin="round" ${stroke(col, w, dash)}`);
  const circ = (x, y, r, col = "i", fill = null, op = 0.2, w = 2, dash = false) => t =>
    `<circle cx="${R(t.x(x))}" cy="${R(t.y(y))}" r="${R(Math.abs(r * t.k))}" fill="${C(fill)}" fill-opacity="${op}" ${stroke(col, w, dash)}/>`;
  // Prostokąt: (x, y) to róg o mniejszych współrzędnych.
  const rc = (x, y, w, h, fill = null, col = "i", op = 0.2, sw = 2, rx = 0) => t => {
    const a = t.x(x), b = t.x(x + w), c = t.y(y), d = t.y(y + h);
    return `<rect x="${R(Math.min(a, b))}" y="${R(Math.min(c, d))}" width="${R(Math.abs(b - a))}" height="${R(Math.abs(d - c))}" rx="${rx}" ${shape(fill, col, op, sw)}/>`;
  };
  // Wykres funkcji; duży skok między sąsiednimi punktami przerywa kreskę.
  const fn = (g, o = {}) => t => {
    const [x0, x1, y0, y1] = t.lim, H = y1 - y0, n = o.n || 400, a = o.a == null ? x0 : o.a, b = o.b == null ? x1 : o.b, out = [];
    let last = NaN;
    for (let i = 0; i <= n; i++) {
      const x = a + (b - a) * i / n;
      let y = g(x);
      if (!(y <= y1 + H && y >= y0 - H)) y = NaN;
      if (Math.abs(y - last) > H * 0.9) out.push([NaN, NaN]);
      out.push([t.x(x), t.y(y)]); last = y;
    }
    return path(out, `fill="none" stroke-linejoin="round" ${stroke(o.col || "a", o.w || 3, o.dash)}`);
  };
  const par = (gx, gy, o = {}) => t => {
    const a = o.a || 0, b = o.b == null ? 2 * Math.PI : o.b;
    return path(lin(a, b, o.n || 241).map(s => [t.x(gx(s)), t.y(gy(s))]),
      `fill="${C(o.fill)}" fill-opacity="${o.op || 0.2}" stroke-linejoin="round" ${stroke(o.col || "a", o.w || 3, o.dash)}`);
  };
  // Pole między g a h (domyślnie osią).
  const area = (g, a, b, col = "a", h = () => 0, op = 0.25) => t => {
    const xs = lin(a, b, 161), big = 1e4, lim = v => clamp(v, -big, big);
    return path(xs.map(x => [t.x(x), lim(t.y(g(x)))]).concat(xs.reverse().map(x => [t.x(x), lim(t.y(h(x)))])), shape(col, null, op, 0), true);
  };
  const bars = (xs, ys, w = 0.8, col = "a", op = 0.35) => xs.map((x, i) => {
    const c = typeof col === "function" ? col(ys[i], i) : col;
    return rc(x, Math.min(0, ys[i]), w, Math.abs(ys[i]), c, c, op, 1.5);
  });

  const pn = (i, n, h = 260, top = 0, gap = 16) => { const w = (640 - gap * (n + 1)) / n; return [gap + (i - 1) * (w + gap), 12 + top, w, h - 24 - top]; };
  // ax([x0, x1, y0, y1], {opcje}, …elementy). Opcje: at [x, y, szer., wys.], eq (równa skala osi),
  // tk (podziałka: krok albo [krok x, krok y]), xl, yl, ti, axes, fx (opis podziałki x).
  function ax(lim, ...parts) {
    const o = parts.length && parts[0] && typeof parts[0] === "object" && !Array.isArray(parts[0]) ? parts.shift() : {};
    return t => {
      let [L, T, W, H] = o.at || [40, 14, 560, 222];
      if (o.ti) { T += 20; H -= 20; }
      let l = lim;
      if (o.eq) {
        const k = Math.min(W / (l[1] - l[0]), H / (l[3] - l[2])), mx = (l[0] + l[1]) / 2, my = (l[2] + l[3]) / 2;
        l = [mx - W / k / 2, mx + W / k / 2, my - H / k / 2, my + H / k / 2];
      }
      const kx = W / (l[1] - l[0]), ky = H / (l[3] - l[2]);
      const p = { x: v => L + (v - l[0]) * kx, y: v => T + H - (v - l[2]) * ky, ix: v => l[0] + (v - L) / kx, iy: v => l[2] + (T + H - v) / ky, k: kx, lim: l, svg: t.svg };
      const id = "lcp" + (++clips), x0 = clamp(0, l[0], l[1]), y0 = clamp(0, l[2], l[3]);
      let s = "";
      if (o.ti) s += tx(L + W / 2, T - 7, o.ti, "m", { size: 14 })(t);
      s += `<clipPath id="${id}"><rect x="${R(L - 9)}" y="${R(T - 5)}" width="${R(W + 18)}" height="${R(H + 19)}"/></clipPath>`;
      if (o.axes !== false) {
        s += ln(l[0], y0, l[1], y0, "m", 1.2)(p) + ln(x0, l[2], x0, l[3], "m", 1.2)(p);
        const tk = o.tk == null ? [] : Array.isArray(o.tk) ? o.tk : [o.tk, o.tk], from = (a, d) => Math.ceil(a / d - 1e-9) * d;
        if (tk[0]) for (const v of seq(from(l[0], tk[0]), l[1], tk[0])) if (Math.abs(v) > 1e-9)
          s += ln(L + (v - l[0]) * kx, p.y(y0) - 3, L + (v - l[0]) * kx, p.y(y0) + 3, "m", 1.2)(t) + tx(p.x(v), p.y(y0) + 16, o.fx ? o.fx(v) : f(v), "m", { size: 12 })(t);
        if (tk[1]) for (const v of seq(from(l[2], tk[1]), l[3], tk[1])) if (Math.abs(v) > 1e-9)
          s += ln(p.x(x0) - 3, p.y(v), p.x(x0) + 3, p.y(v), "m", 1.2)(t) + tx(p.x(x0) - 6, p.y(v) + 4, f(v), "m", { size: 12, an: "end" })(t);
      }
      s += `<g clip-path="url(#${id})">${paint(parts, p)}</g>`;
      if (o.xl) s += tx(L + W, p.y(y0) - 7, o.xl, "m", { size: 13, an: "end" })(t);
      if (o.yl) s += tx(p.x(x0) + 7, T + 10, o.yl, "m", { size: 13, an: "start" })(t);
      return s;
    };
  }

  // Macierz 2×2 zapisana wierszami: [a, b, c, d].
  const im = (M, x, y) => [M[0] * x + M[1] * y, M[2] * x + M[3] * y];
  const mul = (A, B) => [A[0] * B[0] + A[1] * B[2], A[0] * B[1] + A[1] * B[3], A[2] * B[0] + A[3] * B[2], A[2] * B[1] + A[3] * B[3]];
  const grid = (M = [1, 0, 0, 1], col = "r", n = 8, w = 1.2) => map(seq(-n, n), k => [
    ln(...im(M, k, -n), ...im(M, k, n), col, w), ln(...im(M, -n, k), ...im(M, n, k), col, w)]);
  // Kwadrat jednostkowy z literą F, żeby było widać orientację.
  const sq = (M = [1, 0, 0, 1], col = "a", letter = true, s = 1) => {
    const im1 = p => im(M, s * p[0], s * p[1]);
    return [poly([[0, 0], [1, 0], [1, 1], [0, 1]].map(im1), col), letter &&
      poly([[.25, .15], [.4, .15], [.4, .45], [.65, .45], [.65, .58], [.4, .58], [.4, .72], [.75, .72], [.75, .87], [.25, .87]].map(im1), col, { op: 0.9 })];
  };

  // mx(x, y, [[…], …], {col, cw, name, hl: [w, k, ile wierszy, ile kolumn], on: (i, j) => kolor, hit: (i, j) => …})
  function mx(x, y, rows, o = {}) {
    const cw = o.cw || 34, col = o.col || "i", H = rows.length * 26, n = rows[0].length, X = x + (o.name ? 12 + 9 * o.name.length : 0);
    return [
      o.name && tx(x, y + H / 2 + 5, o.name, col, { size: 17, an: "start", b: true }),
      o.hl && rc(X + (o.hl[1] - 1) * cw + 2, y + (o.hl[0] - 1) * 26 + 1, o.hl[3] * cw, o.hl[2] * 26 - 2, "g", "g", 0.25, 1.5),
      pl([[X + 6, y], [X, y], [X, y + H], [X + 6, y + H]], col, 2), pl([[X + n * cw - 2, y], [X + n * cw + 4, y], [X + n * cw + 4, y + H], [X + n * cw - 2, y + H]], col, 2),
      rows.map((r, i) => r.map((v, j) => {
        const c = o.on && o.on(i, j), cell = [
          c && rc(X + 2 + j * cw + 1, y + i * 26 + 1, cw - 2, 24, c, c, 0.25, 1.5),
          tx(X + 2 + (j + 0.5) * cw, y + (i + 0.5) * 26 + 5, typeof v === "number" ? f(v) : v, col, { size: 16 })];
        return o.hit ? hit(`wiersz ${i + 1}, kolumna ${j + 1}`, () => o.hit(i, j), rc(X + 2 + j * cw, y + i * 26, cw, 26, "w", null, 0.01, 0), cell) : cell;
      }))];
  }
  // tb(x, y, wiersze, {cw, rh, hl: [numery wierszy], size, hit: (w, k) => …}); pierwszy wiersz to nagłówek.
  function tb(x, y, rows, o = {}) {
    const n = rows[0].length, cw = Array.isArray(o.cw) ? o.cw : Array(n).fill(o.cw || 80), rh = o.rh || 28, W = sum(cw), left = map(n, j => sum(cw.slice(0, j)));
    return [
      (o.hl || []).map(r => rc(x, y + r * rh, W, rh, "g", null, 0.3, 0)),
      rows.map((r, i) => [ln(x, y + (i + 1) * rh, x + W, y + (i + 1) * rh, "r", 1), r.map((v, j) => {
        const c = tx(x + left[j] + cw[j] / 2, y + (i + 0.5) * rh + 5, typeof v === "number" ? f(v) : v, i ? "i" : "m", { size: o.size || 15 });
        return o.hit && i ? hit(`${rows[0][j]}: ${v}`, () => o.hit(i, j), rc(x + left[j], y + i * rh, cw[j], rh, "w", null, 0.01, 0), c) : c;
      })])];
  }
  // card(x, y, w, h, tytuł, wiersze, {on, col, size})
  function card(x, y, w, h, ti, lines, o = {}) {
    const s = flat2(lines), y0 = ti == null ? y + h / 2 - (s.length - 1) * 10 + 5 : y + 46;
    return [rc(x, y, w, h, o.on ? "g" : "w", o.on ? "g" : "r", o.on ? 0.25 : 1, 1.5, 6),
      ti != null && tx(x + w / 2, y + 23, ti, o.col || "i", { b: true }),
      s.map((v, i) => tx(x + w / 2, y0 + 20 * i, v, ti == null ? o.col || "i" : "m", { size: o.size || 14 }))];
  }
  const flat2 = l => l == null ? [] : Array.isArray(l) ? l : [l];
  // Karty w rzędzie: [["tytuł", "wiersz", …], …]; pick(i) czyni je klikalnymi.
  function cards(d, o = {}) {
    const x = o.x || 12, w = o.w || 616, cw = (w - 12 * (d.length - 1)) / d.length;
    return d.map((c, i) => {
      const k = card(x + i * (cw + 12), o.y || 50, cw, o.h || 160, c[0], c.slice(1), { on: o.on === i, size: o.size });
      return o.pick ? hit(c[0], () => o.pick(i), k) : k;
    });
  }
  function flow(d, o = {}) {
    const x = o.x || 12, y = o.y || 100, w = o.w || 616, h = o.h || 60, cw = (w - 30 * (d.length - 1)) / d.length;
    return d.map((c, i) => [card(x + i * (cw + 30), y, cw, h, null, c, { on: o.on === i, size: o.size }),
      i < d.length - 1 && ar(x + i * (cw + 30) + cw + 4, y + h / 2, x + (i + 1) * (cw + 30) - 4, y + h / 2, "m", 2)]);
  }
  const who = (x, y, col = "n", s = 1, lab) => [circ(x, y - 34 * s, 9 * s, col, col, 0.35),
    poly([[x - 13 * s, y + 8 * s], [x - 10 * s, y - 20 * s], [x + 10 * s, y - 20 * s], [x + 13 * s, y + 8 * s]], col, { op: 0.35 }),
    lab && tx(x, y + 8 * s + 17, lab, "i", { size: 14 })];

  // ---- Ruch na rysunku -------------------------------------------------------------
  const drag = (x, y, cb, col = "a", o = {}) => t => {
    const i = run.drags.push({ t, cb, x, y, o }) - 1;
    return `<g class="lc-proto-drag" data-d="${i}" tabindex="0" role="slider" aria-label="${esc(o.lab || "punkt do przeciągania")}" aria-valuetext="${f(x)}; ${f(y)}" aria-valuenow="${Number.isFinite(x) ? x : 0}"><circle cx="${R(t.x(x))}" cy="${R(t.y(y))}" r="20" fill="transparent"/><circle cx="${R(t.x(x))}" cy="${R(t.y(y))}" r="8" fill="${C("w")}" stroke="${C(col)}" stroke-width="4"/></g>`;
  };
  const hit = (lab, cb, ...parts) => t => {
    const i = run.hits.push(cb) - 1;
    return `<g class="lc-proto-hit" data-h="${i}" tabindex="0" role="button" aria-label="${esc(lab)}">${paint(parts, t)}</g>`;
  };
  // Rzut przestrzeni: o = środek w pikselach, k = piksele na jednostkę; kąty w s.az i s.el.
  // Tło jest uchwytem obrotu. p(v) daje piksele, depth(v) odległość od widza (do kolejności rysowania).
  function space(s, o = [320, 135], k = 40, w = 640, h = 260) {
    if (s.az == null) { s.az = 0.6; s.el = 0.4; }
    const ca = Math.cos(s.az), sa = Math.sin(s.az), ce = Math.cos(s.el), se = Math.sin(s.el);
    const p = v => [o[0] + k * (-sa * v[0] + ca * v[1]), o[1] + k * (se * (ca * v[0] + sa * v[1]) - ce * v[2])];
    const depth = v => ce * (ca * v[0] + sa * v[1]) + se * v[2];
    const X0 = Math.max(0, o[0] - w / 2), id = { x: v => v, y: v => v, k: 1 };
    const S = {
      p, depth,
      orbit: () => () => { const i = run.drags.push({ orbit: s }) - 1; return `<rect class="lc-proto-orbit" data-d="${i}" x="${X0}" y="0" width="${w}" height="${h}" fill="transparent"/>`; },
      ln: (a, b, col, W, dash) => ln(...p(a), ...p(b), col, W, dash), ar: (a, b, col, W, dash) => ar(...p(a), ...p(b), col, W, dash),
      pt: (a, col, r, open) => pt(...p(a), col, r, open), tx: (a, l, col, q) => tx(...p(a), l, col, { dx: 9, dy: -6, b: true, halo: true, ...q }),
      poly: (pts, col, q) => poly(pts.map(p), col, q), pl: (pts, col, W, dash) => pl(pts.map(p), col, W, dash),
      axes: (n = 3) => [["x", [n, 0, 0]], ["y", [0, n, 0]], ["z", [0, 0, n]]].map(([l, v]) => [ln(...p([0, 0, 0]), ...p(v), "m", 1.3), tx(...p(v), l, "m", { size: 14, dx: 6 })]),
      // Ściany [{pts, col, op}] od najdalszej do najbliższej.
      faces: fs => fs.map(q => ({ ...q, d: sum(q.pts.map(depth)) / q.pts.length })).sort((a, b) => a.d - b.d).map(q => S.poly(q.pts, q.col, { op: q.op == null ? 0.25 : q.op, w: q.w })), id
    };
    return S;
  }

  // ---- Kontrolki -------------------------------------------------------------------
  const sl = (lab, min, max, step, val) => ({ type: "sl", lab, min, max, step, val });
  const num = (lab, min, max, step, val) => ({ type: "num", lab, min, max, step, val });
  const seg = (lab, opts, val = 0) => ({ type: "seg", lab, opts, val });
  const tog = (lab, val = false) => ({ type: "tog", lab, val });
  const btn = (lab, go) => ({ type: "btn", lab, go });
  // Kroki 0 … n − 1: przyciski Wstecz i Dalej.
  const steps = (n, val = 0) => ({ type: "steps", n, val });
  let uid = 0;
  function control(key, c, s, change) {
    const el = document.createElement("div"), id = "lcp-c" + (++uid);
    const lab = c.lab ? `<span class="lc-grp-l" id="${id}l">${esc(c.lab)}</span>` : "";
    let sync = () => {};
    if (c.type === "sl") {
      el.className = "lc-grp lc-grow lc-slider";
      el.innerHTML = `<label class="lc-grp-l" for="${id}">${esc(c.lab)}</label><input id="${id}" type="range" min="${c.min}" max="${c.max}" step="${c.step}" value="${s[key]}">`;
      const inp = el.querySelector("input");
      inp.addEventListener("input", () => { s[key] = Number(inp.value); change(); });
      sync = () => { if (Number(inp.value) !== s[key]) { inp.value = s[key]; if (window.lcSliders) window.lcSliders.sync(inp); } };
    } else if (c.type === "num") {
      el.className = "lc-grp";
      el.innerHTML = `<label class="lc-grp-l" for="${id}">${esc(c.lab)}</label><input id="${id}" class="lc-proto-num" type="text" inputmode="decimal" autocomplete="off">`;
      const inp = el.querySelector("input"), show = () => { inp.value = f(s[key], 6); };
      const take = v => { if (inp.value.trim() !== "" && Number.isFinite(v) && v >= c.min && v <= c.max) { s[key] = v; change(); return true; } return false; };
      show(); inp.title = `Od ${f(c.min)} do ${f(c.max)}`;
      inp.addEventListener("input", () => inp.setAttribute("aria-invalid", !take(Number(inp.value.trim().replace(",", ".").replace("−", "-")))));
      inp.addEventListener("focus", () => inp.select());
      inp.addEventListener("blur", () => { show(); inp.removeAttribute("aria-invalid"); });
      inp.addEventListener("keydown", e => {
        if (e.key === "Enter") inp.blur();
        if (e.key !== "ArrowUp" && e.key !== "ArrowDown") return;
        e.preventDefault(); take(clamp(rnd(s[key] + (e.key === "ArrowUp" ? 1 : -1) * c.step, 1e-6), c.min, c.max)); show();
      });
      sync = () => { if (document.activeElement !== inp) show(); };
    } else if (c.type === "seg") {
      el.className = "lc-grp";
      el.innerHTML = lab + `<div class="lc-seg" role="group"${c.lab ? ` aria-labelledby="${id}l"` : ""}>${c.opts.map(o => `<button type="button">${esc(o)}</button>`).join("")}</div>`;
      const bs = [...el.querySelectorAll("button")];
      bs.forEach((b, i) => b.addEventListener("click", () => { s[key] = i; change(); }));
      sync = () => bs.forEach((b, i) => b.setAttribute("aria-pressed", s[key] === i));
    } else if (c.type === "steps") {
      el.className = "lc-grp lc-proto-steps";
      el.innerHTML = '<button type="button" class="lc-action">Wstecz</button><span></span><button type="button" class="lc-action is-solid">Dalej</button>';
      const [b, n] = el.querySelectorAll("button"), out = el.querySelector("span");
      b.addEventListener("click", () => { s[key]--; change(); }); n.addEventListener("click", () => { s[key]++; change(); });
      sync = () => { b.disabled = s[key] <= 0; n.disabled = s[key] >= c.n - 1; out.textContent = `${s[key] + 1} z ${c.n}`; };
    } else {
      el.className = "lc-grp";
      el.innerHTML = `<button type="button" class="lc-action">${esc(c.lab)}</button>`;
      const b = el.firstChild;
      b.addEventListener("click", () => { if (c.type === "tog") s[key] = !s[key]; else c.go(s); change(); });
      if (c.type === "tog") sync = () => b.setAttribute("aria-pressed", !!s[key]);
    }
    return { el, sync };
  }

  // ---- Osadzenie -------------------------------------------------------------------
  const all = {};
  function mount(el, title) {
    const d = all[title];
    if (!d) return false;
    const h = d.h || 260, s = JSON.parse(JSON.stringify(d.s || {}));
    for (const [k, c] of Object.entries(d.ui || {})) if (c.type !== "btn") s[k] = c.val;
    if (d.init) d.init(s);
    const box = document.createElement("div"), bar = document.createElement("div"), pic = document.createElement("div"), msg = document.createElement("div");
    box.className = "lc-proto-box"; bar.className = "lc-toolbar"; pic.className = "lc-proto-pic"; msg.className = "lc-proto-msg"; msg.setAttribute("role", "status");
    pic.innerHTML = `<svg viewBox="0 0 640 ${h}" role="group" aria-label="${esc(title)}"></svg>`;
    const svg = pic.firstChild, cs = Object.entries(d.ui || {}).map(([k, c]) => control(k, c, s, draw));
    let now = null, held = null;
    function draw() {
      const act = document.activeElement, keep = svg.contains(act) ? [act.dataset.d ? "d" : "h", act.dataset.d || act.dataset.h] : null;
      const mine = run = { drags: [], hits: [] };
      const out = paint(d.draw(s), { x: v => v, y: v => v, ix: v => v, iy: v => v, k: 1, lim: [0, 640, 0, h] });
      now = mine; svg.innerHTML = out;
      if (d.msg) msg.innerHTML = d.msg(s) || "";
      cs.forEach(c => c.sync());
      if (keep) { const e = svg.querySelector(`[data-${keep[0]}="${keep[1]}"]`); if (e) e.focus({ preventScroll: true }); }
    }
    draw();   // błąd rysunku zostawia w miejscu statyczny szkic
    cs.forEach(c => bar.append(c.el));
    if (cs.length) box.append(bar);
    box.append(pic); if (d.msg) box.append(msg);
    el.replaceChildren(box);
    if (window.lcSliders) window.lcSliders.init(bar);

    const at = e => { const r = svg.getBoundingClientRect(); return [(e.clientX - r.left) / r.width * 640, (e.clientY - r.top) / r.height * h]; };
    const move = e => {
      const q = now.drags[held.i], [x, y] = at(e);
      if (!q) return;
      if (q.orbit) { q.orbit.az -= (x - held.x) * 0.01; q.orbit.el = clamp(q.orbit.el + (y - held.y) * 0.01, -1.5, 1.5); held.x = x; held.y = y; }
      else q.cb(clamp(q.t.ix(x), q.t.lim[0], q.t.lim[1]), clamp(q.t.iy(y), q.t.lim[2], q.t.lim[3]));
      draw();
    };
    svg.addEventListener("pointerdown", e => {
      const g = e.target.closest("[data-d]");
      if (!g) return;
      const [x, y] = at(e);
      held = { i: Number(g.dataset.d), x, y }; svg.setPointerCapture(e.pointerId); if (g.tabIndex >= 0) g.focus({ preventScroll: true }); e.preventDefault();
    });
    svg.addEventListener("pointermove", e => { if (held) move(e); });
    for (const ev of ["pointerup", "pointercancel"]) svg.addEventListener(ev, () => { held = null; });
    const press = g => { now.hits[Number(g.dataset.h)](s); draw(); };
    svg.addEventListener("click", e => { const g = e.target.closest("[data-h]"); if (g) press(g); });
    box.addEventListener("keydown", e => {
      e.stopPropagation();   // strzałki nie przełączają rozdziału
      const g = e.target.closest("[data-h],[data-d]");
      if (!g) return;
      if (g.dataset.h) { if (e.key === "Enter" || e.key === " ") { e.preventDefault(); press(g); } return; }
      const dir = { ArrowLeft: [-1, 0], ArrowRight: [1, 0], ArrowUp: [0, 1], ArrowDown: [0, -1] }[e.key], q = now.drags[Number(g.dataset.d)];
      if (!dir || q.orbit) return;
      e.preventDefault();
      const l = q.t.lim, flip = q.t.y(1) > q.t.y(0) ? -1 : 1, st = q.o.step || (l[1] - l[0]) / 80, sy = q.o.step || (l[3] - l[2]) / 40;
      q.cb(clamp(q.x + dir[0] * st, l[0], l[1]), clamp(q.y + flip * dir[1] * sy, l[2], l[3])); draw();
    });
    return true;
  }
  function start(root) {
    root.querySelectorAll("[data-lc-proto]").forEach(el => {
      try { mount(el, el.dataset.lcProto); } catch (e) { console.error("Prototyp „" + el.dataset.lcProto + "”:", e); }
    });
  }
  document.addEventListener("DOMContentLoaded", () => start(document));

  window.lcProto = { add: (t, d) => { all[t] = d; }, all, mount, start, f, rnd, clamp, seq, lin, map, sum, ln, ar, pt, tx, poly, pl, circ, rc, fn, par, area, bars, pn, ax,
    im, mul, grid, sq, mx, tb, card, cards, flow, who, drag, hit, space, sl, num, seg, tog, btn, steps };
})();
