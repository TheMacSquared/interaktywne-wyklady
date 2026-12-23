// Piaskownica „Zbuduj własny schemat blokowy” (wykład 08, rozdział 8, P27).
// Student układa dowolny schemat szeregowo-równoległy: przeciąga bloki, nadaje
// im nazwy i niezawodności, a panel liczy R systemu, istotności Birnbauma,
// drogi sukcesu i przekroje minimalne. Wszystko liczy przeglądarka.
//
// Schemat to drzewo: liść { type: "block", name, r } albo grupa
// { type: "series" | "parallel", children }. Funkcje liczące są w
// window.lcS8Builder (testy: tests/js/s8_budowniczy.test.js); część z DOM
// uruchamia się tylko w przeglądarce, na kontenerach [data-s8b].
(function () {
  "use strict";
  var root = typeof window !== "undefined" ? window : globalThis;

  // ==========================================================================
  // DRZEWO I RACHUNEK
  // ==========================================================================

  var seq = 0;
  function uid() { seq += 1; return "n" + seq; }
  function block(name, r) { return { id: uid(), type: "block", name: name, r: r }; }
  function group(type, children) { return { id: uid(), type: type, children: children }; }
  function clone(n) {
    if (n.type === "block") return { id: n.id, type: "block", name: n.name, r: n.r };
    return { id: n.id, type: n.type, children: n.children.map(clone) };
  }

  // Porządek drzewa: grupa tego samego typu co rodzic wtapia się w rodzica,
  // grupa z jednym dzieckiem znika, pusta grupa znika.
  function normalize(n) {
    if (!n) return null;
    if (n.type === "block") return n;
    var kids = [];
    n.children.forEach(function (c) {
      c = normalize(c);
      if (!c) return;
      if (c.type === n.type) kids = kids.concat(c.children); else kids.push(c);
    });
    if (!kids.length) return null;
    if (kids.length === 1) return kids[0];
    n.children = kids;
    return n;
  }

  function walk(n, fn, parent) {
    fn(n, parent || null);
    if (n.children) n.children.forEach(function (c) { walk(c, fn, n); });
  }
  function blocks(n) {
    var out = [];
    walk(n, function (x) { if (x.type === "block") out.push(x); });
    return out;
  }
  function find(n, id) {
    var hit = null;
    walk(n, function (x, p) { if (x.id === id) hit = { node: x, parent: p }; });
    return hit;
  }

  // Niezawodność układu; fix = { id: 0 albo 1 } ustala stan wybranych bloków.
  function reliability(n, fix) {
    if (n.type === "block") return fix && Object.prototype.hasOwnProperty.call(fix, n.id) ? fix[n.id] : n.r;
    var p = 1;
    if (n.type === "series") {
      n.children.forEach(function (c) { p *= reliability(c, fix); });
      return p;
    }
    n.children.forEach(function (c) { p *= 1 - reliability(c, fix); });
    return 1 - p;
  }
  // Istotność Birnbauma: R systemu z działającym blokiem minus z zepsutym (wzór 8.15).
  function birnbaum(tree, id) {
    var up = {}, down = {};
    up[id] = 1; down[id] = 0;
    return reliability(tree, up) - reliability(tree, down);
  }

  // Drogi sukcesu (kind = "path") i przekroje minimalne (kind = "cut") jako listy
  // zbiorów id bloków. W schemacie szeregowo-równoległym każdy blok stoi raz,
  // więc wyniki są od razu minimalne.
  function sets(n, kind) {
    if (n.type === "block") return [[n.id]];
    var parts = n.children.map(function (c) { return sets(c, kind); });
    var product = (n.type === "series") === (kind === "path");
    if (!product) return parts.reduce(function (a, b) { return a.concat(b); }, []);
    return parts.reduce(function (acc, part) {
      var out = [];
      acc.forEach(function (a) { part.forEach(function (b) { out.push(a.concat(b)); }); });
      return out;
    });
  }

  // Wstawienie węzła obok celu: left/right = szeregowo przed/za, top/bottom =
  // równolegle nad/pod. Zwraca nowy korzeń (drzewo wejściowe jest zmieniane).
  function insert(tree, targetId, side, node) {
    var type = side === "left" || side === "right" ? "series" : "parallel";
    var before = side === "left" || side === "top";
    var hit = find(tree, targetId);
    if (!hit) return tree;
    var idx = hit.parent ? hit.parent.children.indexOf(hit.node) : -1;
    if (hit.parent && hit.parent.type === type) {
      hit.parent.children.splice(before ? idx : idx + 1, 0, node);
    } else {
      var g = group(type, before ? [node, hit.node] : [hit.node, node]);
      if (!hit.parent) tree = g; else hit.parent.children[idx] = g;
    }
    return normalize(tree);
  }
  function remove(tree, id) {
    if (tree.id === id) return null;
    var hit = find(tree, id);
    if (!hit) return tree;
    hit.parent.children = hit.parent.children.filter(function (c) { return c.id !== id; });
    return normalize(tree);
  }
  // Przeniesienie bloku; gdy cel znika po wyjęciu bloku, schemat zostaje bez zmian.
  function move(tree, id, targetId, side) {
    if (id === targetId) return tree;
    var copy = clone(tree), hit = find(copy, id);
    if (!hit) return tree;
    copy = remove(copy, id);
    if (!copy || !find(copy, targetId)) return tree;
    return insert(copy, targetId, side, hit.node);
  }

  // Zapis struktury: „·” łączy szeregowo, „∥” równolegle.
  function formula(n, nested) {
    if (n.type === "block") return n.name;
    var s = n.children.map(function (c) { return formula(c, true); }).join(n.type === "series" ? " · " : " ∥ ");
    return nested ? "(" + s + ")" : s;
  }

  // ==========================================================================
  // UKŁAD RYSUNKU
  // ==========================================================================

  var BW = 132, BH = 52, GAP = 36, VGAP = 30, PAD = 28, LEAD = 44, MY = 34;

  function measure(n) {
    if (n.type === "block") { n.w = BW; n.h = BH; return; }
    n.children.forEach(measure);
    if (n.type === "series") {
      n.w = n.children.reduce(function (a, c) { return a + c.w; }, 0) + GAP * (n.children.length - 1);
      n.h = Math.max.apply(null, n.children.map(function (c) { return c.h; }));
    } else {
      n.w = Math.max.apply(null, n.children.map(function (c) { return c.w; })) + 2 * PAD;
      n.h = n.children.reduce(function (a, c) { return a + c.h; }, 0) + VGAP * (n.children.length - 1);
    }
  }
  function place(n, x, cy, wires) {
    n.x = x; n.cy = cy; n.y = cy - n.h / 2;
    if (n.type === "block") return;
    if (n.type === "series") {
      var cx = x;
      n.children.forEach(function (c, i) {
        place(c, cx, cy, wires);
        if (i < n.children.length - 1) wires.push([cx + c.w, cy, cx + c.w + GAP, cy]);
        cx += c.w + GAP;
      });
      return;
    }
    var top = n.y, inner = n.w - 2 * PAD, ys = [];
    n.children.forEach(function (c) {
      var ccy = top + c.h / 2, cx = x + PAD + (inner - c.w) / 2;
      place(c, cx, ccy, wires);
      wires.push([x, ccy, cx, ccy]);
      wires.push([cx + c.w, ccy, x + n.w, ccy]);
      ys.push(ccy);
      top += c.h + VGAP;
    });
    wires.push([x, ys[0], x, ys[ys.length - 1]]);
    wires.push([x + n.w, ys[0], x + n.w, ys[ys.length - 1]]);
  }
  function layout(tree) {
    var wires = [];
    measure(tree);
    place(tree, LEAD, MY + tree.h / 2, wires);
    var cy = tree.cy, end = LEAD + tree.w;
    wires.push([10, cy, LEAD, cy]);
    wires.push([end, cy, end + LEAD - 16, cy]);
    return { wires: wires, w: end + LEAD + 14, h: tree.h + 2 * MY, cy: cy, lampX: end + LEAD - 4 };
  }

  // Miejsca upuszczenia dla schematu po layout(): { id, side, x, y, bar, text }.
  // Blok ma cztery strony; grupa szeregowa tylko górę i dół (równolegle do całej
  // grupy), grupa równoległa tylko lewo i prawo (szeregowo z całą grupą). Miejsca
  // dające to samo co sąsiad (między dwoma blokami szeregu) stoją raz.
  function dropTargets(tree, dragId) {
    var out = [];
    function label(n) { return n.type === "block" ? "„" + n.name + "”" : "całej grupy"; }
    walk(tree, function (n, p) {
      if (n.id === dragId) return;
      var first = !p || p.children[0] === n;
      var sides = n.type === "block" ? ["left", "right", "top", "bottom"] :
        n.type === "series" ? ["top", "bottom"] : ["left", "right"];
      var d = n.type === "block" ? 11 : 22, cx = n.x + n.w / 2;
      sides.forEach(function (side) {
        if (p && p.type === "series" && side === "left" && !first) return;
        if (p && p.type === "parallel" && side === "top" && !first) return;
        var t = { id: n.id, side: side };
        if (side === "left" || side === "right") {
          t.x = side === "left" ? n.x - d : n.x + n.w + d; t.y = n.cy;
          t.bar = [t.x, n.y + 3, t.x, n.y + n.h - 3];
          t.text = "szeregowo " + (side === "left" ? "przed " : "za ") + (n.type === "block" ? label(n) : "całą grupą");
        } else {
          t.y = side === "top" ? n.y - d : n.y + n.h + d; t.x = cx;
          t.bar = [n.x + 3, t.y, n.x + n.w - 3, t.y];
          t.text = "równolegle do " + label(n) + (side === "top" ? " (nad)" : " (pod)");
        }
        out.push(t);
      });
    });
    return out;
  }
  function nearest(targets, x, y, reach) {
    var best = null, bd = reach;
    targets.forEach(function (t) {
      var d = Math.hypot(t.x - x, t.y - y);
      if (d < bd) { bd = d; best = t; }
    });
    return best;
  }

  // Gotowe układy z wykładu.
  var presets = {
    mixed: function () {
      return group("series", [block("Sterownik C", 0.98),
        group("parallel", [block("Wentylator A", 0.92), block("Wentylator B", 0.95)])]);
    },
    series: function () {
      return group("series", [block("Wentylator", 0.92), block("Czujnik", 0.95), block("Zasilanie", 0.98)]);
    },
    parallel: function () { return group("parallel", [block("Wentylator A", 0.92), block("Wentylator B", 0.95)]); },
    lines: function () {
      return group("parallel", [
        group("series", [block("Sterownik 1", 0.98), block("Wentylator 1", 0.92)]),
        group("series", [block("Sterownik 2", 0.98), block("Wentylator 2", 0.92)])]);
    }
  };

  var MAX_BLOCKS = 8;
  root.lcS8Builder = {
    block: block, group: group, clone: clone, normalize: normalize, blocks: blocks, find: find,
    reliability: reliability, birnbaum: birnbaum, sets: sets, insert: insert, remove: remove, move: move,
    formula: formula, layout: layout, dropTargets: dropTargets, nearest: nearest, presets: presets,
    MAX_BLOCKS: MAX_BLOCKS
  };

  if (typeof document === "undefined") return;

  // ==========================================================================
  // PRZEGLĄDARKA
  // ==========================================================================

  function esc(s) {
    return String(s).replace(/[&<>"]/g, function (c) { return { "&": "&amp;", "<": "&lt;", ">": "&gt;", '"': "&quot;" }[c]; });
  }
  function fx(x, d) { return x.toFixed(d == null ? 4 : d); }
  function short(s) { return s.length > 15 ? s.slice(0, 14) + "…" : s; }

  function drawSvg(tree, sel, dragId) {
    var L = layout(tree), parts = [];
    L.wires.forEach(function (w) {
      parts.push('<line class="s8p-wire is-live" x1="' + w[0] + '" y1="' + w[1] + '" x2="' + w[2] + '" y2="' + w[3] + '"/>');
    });
    parts.push('<circle class="s8p-node is-live" cx="10" cy="' + L.cy + '" r="5"/>');
    blocks(tree).forEach(function (b) {
      var cls = "s8p-blk is-live s8b-blk" + (b.id === sel ? " is-sel" : "") + (b.id === dragId ? " is-moving" : "");
      parts.push('<g class="' + cls + '" data-s8b-id="' + b.id + '" role="button" tabindex="0" aria-pressed="' + (b.id === sel) +
        '" aria-label="' + esc(b.name) + ", niezawodność " + fx(b.r, 3) + '">' +
        '<rect x="' + b.x + '" y="' + b.y + '" width="' + b.w + '" height="' + b.h + '" rx="6"/>' +
        '<text class="s8p-blk-name" x="' + (b.x + b.w / 2) + '" y="' + (b.cy - 3) + '" font-size="15">' + esc(short(b.name)) + "</text>" +
        '<text class="s8p-blk-sub" x="' + (b.x + b.w / 2) + '" y="' + (b.cy + 15) + '" font-size="12.5">' + fx(b.r, 3) + "</text></g>");
    });
    parts.push('<circle class="s8p-halo" cx="' + L.lampX + '" cy="' + L.cy + '" r="19"/>' +
      '<circle class="s8p-lamp is-on" cx="' + L.lampX + '" cy="' + L.cy + '" r="11"/>');
    parts.push('<line class="s8b-drop" x1="0" y1="0" x2="0" y2="0" visibility="hidden"/>');
    return '<svg class="s8p-svg s8b-svg" viewBox="0 0 ' + L.w + " " + L.h + '" style="max-width:' + Math.round(L.w) +
      'px" role="group" aria-label="Schemat blokowy: ' + esc(formula(tree)) + '">' + parts.join("") + "</svg>";
  }

  function chips(list, names, sep) {
    var sorted = list.slice().sort(function (a, b) { return a.length - b.length; });
    var shown = sorted.slice(0, 6).map(function (s) {
      return '<span class="s8b-set">' + s.map(function (id) { return esc(names[id]); }).join(sep) + "</span>";
    }).join("");
    return shown + (sorted.length > 6 ? '<span class="s8b-more">i ' + (sorted.length - 6) + " kolejnych</span>" : "");
  }
  function read(label, value, accent) {
    return '<div class="lc-read"' + (accent ? ' style="--lc-read-color:var(--upwr-accent);"' : "") + '><span class="lc-read-label">' +
      (accent ? '<i class="lc-read-swatch" aria-hidden="true"></i>' : "") + label + '</span><span class="lc-read-value">' + value + "</span></div>";
  }
  function plural(n) { return n === 1 ? "1 element" : n < 5 ? n + " elementy" : n + " elementów"; }

  function drawResults(tree) {
    var bl = blocks(tree), r = reliability(tree), names = {};
    bl.forEach(function (b) { names[b.id] = b.name; });
    var ib = bl.map(function (b) { return birnbaum(tree, b.id); });
    var top = Math.max.apply(null, ib);
    var paths = sets(tree, "path"), cuts = sets(tree, "cut");
    var minCut = Math.min.apply(null, cuts.map(function (c) { return c.length; }));
    var rows = bl.map(function (b, i) {
      var best = ib[i] >= top - 1e-12;
      return "<tr" + (best ? ' class="is-top"' : "") + "><th scope=\"row\">" + esc(b.name) + "</th><td>" + fx(b.r, 3) + "</td>" +
        '<td><span class="s8b-meter"><i style="width:' + (100 * ib[i]).toFixed(1) + '%"></i></span><span class="s8b-num">' + fx(ib[i]) + "</span></td>" +
        '<td class="s8b-num">+' + fx(0.01 * ib[i], 5) + "</td></tr>";
    }).join("");
    return '<div class="lc-reads s8b-reads">' + read("R systemu", fx(r), true) + read("Ryzyko 1 − R", fx(1 - r)) +
        read("Drogi sukcesu", String(paths.length)) + read("Najkrótszy przekrój", plural(minCut)) + "</div>" +
      '<p class="s8b-formula"><strong>Struktura:</strong> ' + esc(formula(tree)) +
        ' <span class="s8b-legend">(· szeregowo, ∥ równolegle)</span></p>' +
      '<table class="s8b-table"><thead><tr><th scope="col">Element</th><th scope="col">R</th>' +
        '<th scope="col">Istotność Birnbauma</th><th scope="col">Wzrost R systemu po poprawie o 0.01</th></tr></thead><tbody>' + rows + "</tbody></table>" +
      '<p class="s8b-sets"><strong>Drogi sukcesu:</strong> zestawy elementów, które wystarczą, żeby system działał.<span class="s8b-sets-list">' + chips(paths, names, " + ") + "</span></p>" +
      '<p class="s8b-sets"><strong>Przekroje minimalne:</strong> zestawy awarii, które wyłączają system (temat następnego wykładu).<span class="s8b-sets-list">' + chips(cuts, names, " + ") + "</span></p>";
  }

  function drawEditor(st) {
    var hit = st.sel && find(st.tree, st.sel);
    if (!hit) {
      return '<p class="s8b-hint">Kliknij blok, żeby zmienić jego nazwę i niezawodność. Przeciągnij blok, żeby przenieść go w inne miejsce schematu.</p>';
    }
    var b = hit.node, one = blocks(st.tree).length <= 1, full = blocks(st.tree).length >= MAX_BLOCKS;
    return '<label class="s8b-field">Nazwa<input type="text" data-s8b-edit="name" maxlength="18" value="' + esc(b.name) + '"/></label>' +
      '<label class="s8b-field s8b-field-r">Niezawodność R <output data-s8b-out="r">' + fx(b.r, 3) + "</output>" +
        '<input type="range" data-s8b-edit="r" min="0.5" max="0.999" step="0.001" value="' + b.r + '"/></label>' +
      '<div class="s8b-actions">' +
        '<button type="button" class="lc-action is-outline" data-s8b-act="add-series"' + (full ? " disabled" : "") + ">Dodaj blok szeregowo</button>" +
        '<button type="button" class="lc-action is-outline" data-s8b-act="add-parallel"' + (full ? " disabled" : "") + ">Dodaj blok równolegle</button>" +
        '<button type="button" class="lc-action is-solid" data-s8b-act="remove"' + (one ? " disabled" : "") + ">Usuń blok</button></div>";
  }

  function init(el) {
    var st = { tree: presets.mixed(), sel: null, drag: null };
    var stage = el.querySelector("[data-s8b-stage]"), editor = el.querySelector("[data-s8b-editor]"),
      results = el.querySelector("[data-s8b-results]"), status = el.querySelector("[data-s8b-status]"),
      chip = el.querySelector("[data-s8b-new]");

    function nextName() {
      var used = {}, i = 1;
      blocks(st.tree).forEach(function (b) { used[b.name] = true; });
      while (used["E" + i]) i += 1;
      return "E" + i;
    }
    function count() { return blocks(st.tree).length; }
    function say(text) { status.textContent = text || ""; }
    function render(keepEditor) {
      stage.innerHTML = drawSvg(st.tree, st.sel, st.drag && st.drag.moving ? st.drag.id : null);
      results.innerHTML = drawResults(st.tree);
      if (!keepEditor) { editor.innerHTML = drawEditor(st); window.lcSliders.init(editor); }
      var full = count() >= MAX_BLOCKS;
      chip.classList.toggle("is-off", full);
      chip.setAttribute("aria-disabled", String(full));
    }
    function addNew(targetId, side) {
      if (count() >= MAX_BLOCKS) { say("Schemat ma już " + MAX_BLOCKS + " bloków. Usuń któryś, żeby dodać nowy."); return; }
      var b = block(nextName(), 0.9);
      st.tree = insert(st.tree, targetId, side, b);
      st.sel = b.id;
      say("");
      render();
    }

    // --- przeciąganie (mysz, dotyk, rysik) ---
    function svgPoint(ev) {
      var svg = stage.querySelector("svg"), m = svg.getScreenCTM();
      if (!m) return null;
      var p = svg.createSVGPoint();
      p.x = ev.clientX; p.y = ev.clientY;
      return p.matrixTransform(m.inverse());
    }
    function showDrop(t) {
      var line = stage.querySelector(".s8b-drop");
      if (!line) return;
      if (!t) { line.setAttribute("visibility", "hidden"); return; }
      line.setAttribute("x1", t.bar[0]); line.setAttribute("y1", t.bar[1]);
      line.setAttribute("x2", t.bar[2]); line.setAttribute("y2", t.bar[3]);
      line.setAttribute("visibility", "visible");
    }
    function onMove(ev) {
      var d = st.drag;
      if (!d) return;
      if (!d.moving) {
        if (Math.hypot(ev.clientX - d.x0, ev.clientY - d.y0) < 6) return;
        if (d.isNew && count() >= MAX_BLOCKS) { say("Schemat ma już " + MAX_BLOCKS + " bloków."); endDrag(); return; }
        d.moving = true;
        d.ghost = document.createElement("div");
        d.ghost.className = "s8b-ghost";
        d.ghost.textContent = d.isNew ? "Nowy blok" : find(st.tree, d.id).node.name;
        document.body.appendChild(d.ghost);
        el.classList.add("is-drag");
        render(true);
        d.targets = dropTargets(st.tree, d.isNew ? null : d.id);
      }
      ev.preventDefault();
      d.ghost.style.left = ev.clientX + "px";
      d.ghost.style.top = ev.clientY + "px";
      var p = svgPoint(ev);
      d.target = p ? nearest(d.targets, p.x, p.y, 80) : null;
      showDrop(d.target);
      say(d.target ? "Upuść tutaj: " + d.target.text + "." : "Przeciągnij nad krawędź bloku albo grupy.");
    }
    function endDrag() {
      var d = st.drag;
      st.drag = null;
      window.removeEventListener("pointermove", onMove);
      window.removeEventListener("pointerup", onUp);
      window.removeEventListener("pointercancel", onCancel);
      if (d && d.ghost) d.ghost.remove();
      el.classList.remove("is-drag");
      return d;
    }
    function onCancel() { endDrag(); say(""); render(); }
    function onUp() {
      var d = endDrag();
      if (!d) return;
      if (!d.moving) {
        // zwykłe kliknięcie: blok zaznacza się albo odznacza, żeton dodaje blok na końcu
        if (d.isNew) addNew(st.tree.id, "right");
        else { st.sel = st.sel === d.id ? null : d.id; render(); }
        return;
      }
      if (d.target) {
        if (d.isNew) { addNew(d.target.id, d.target.side); return; }
        st.tree = move(st.tree, d.id, d.target.id, d.target.side);
        st.sel = d.id;
      }
      say("");
      render();
    }
    function startDrag(ev, info) {
      if (ev.button != null && ev.button > 0) return;
      st.drag = { id: info.id, isNew: !!info.isNew, x0: ev.clientX, y0: ev.clientY, moving: false };
      window.addEventListener("pointermove", onMove, { passive: false });
      window.addEventListener("pointerup", onUp);
      window.addEventListener("pointercancel", onCancel);
    }
    stage.addEventListener("pointerdown", function (ev) {
      var g = ev.target.closest("[data-s8b-id]");
      if (g) startDrag(ev, { id: g.getAttribute("data-s8b-id") });
    });
    chip.addEventListener("pointerdown", function (ev) { startDrag(ev, { isNew: true }); });
    chip.addEventListener("keydown", function (ev) {
      if (ev.key === "Enter" || ev.key === " ") { ev.preventDefault(); addNew(st.tree.id, "right"); }
    });
    stage.addEventListener("keydown", function (ev) {
      var g = ev.target.closest("[data-s8b-id]");
      if (!g || (ev.key !== "Enter" && ev.key !== " ")) return;
      ev.preventDefault();
      var id = g.getAttribute("data-s8b-id");
      st.sel = st.sel === id ? null : id;
      render();
      var again = stage.querySelector('[data-s8b-id="' + id + '"]');
      if (again) again.focus();
    });

    // --- edycja zaznaczonego bloku i gotowe układy ---
    editor.addEventListener("input", function (ev) {
      var hit = st.sel && find(st.tree, st.sel), what = ev.target.getAttribute("data-s8b-edit");
      if (!hit || !what) return;
      if (what === "name") hit.node.name = ev.target.value.trim() || "blok";
      if (what === "r") {
        hit.node.r = Number(ev.target.value);
        editor.querySelector('[data-s8b-out="r"]').textContent = fx(hit.node.r, 3);
      }
      render(true);
    });
    el.addEventListener("click", function (ev) {
      var btn = ev.target.closest("[data-s8b-act]");
      if (!btn || btn.disabled) return;
      var act = btn.getAttribute("data-s8b-act");
      if (act === "add-series") addNew(st.sel, "right");
      else if (act === "add-parallel") addNew(st.sel, "bottom");
      else if (act === "remove") { st.tree = remove(st.tree, st.sel) || st.tree; st.sel = null; say(""); render(); }
      else if (presets[act]) { st.tree = presets[act](); st.sel = null; say(""); render(); }
    });

    render();
  }

  function boot() { Array.prototype.forEach.call(document.querySelectorAll("[data-s8b]"), init); }
  if (document.readyState === "loading") document.addEventListener("DOMContentLoaded", boot); else boot();
})();
