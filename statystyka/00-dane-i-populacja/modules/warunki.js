/* Pole do ćwiczenia warunków (rozdz. 7): składnia jak w formułach LOS-stat.
   Student wpisuje warunek, tabela pokazuje wynik w każdym wierszu, a błąd
   zapisu dostaje podpowiedź. Brak danych daje pusty wynik, jak w programie. */
(function (root) {
  'use strict';

  var COMPARE = ['==', '!=', '>=', '<=', '>', '<'];
  var WORDS = { i: 'and', oraz: 'and', lub: 'or', albo: 'or', nie: 'not' };

  function fail(msg) { throw new Error(msg); }

  function tokenize(src) {
    var out = [], i = 0, m;
    while (i < src.length) {
      var rest = src.slice(i);
      if ((m = /^\s+/.exec(rest))) { i += m[0].length; continue; }
      if (/^[„”“‘’]/.test(rest)) fail('Użyj prostego cudzysłowu: "tekst". Ten wygląda jak skopiowany z edytora tekstu.');
      if ((m = /^\d+,\d+/.exec(rest))) fail('Część dziesiętną oddziela kropka: ' + m[0].replace(',', '.') + ', a nie ' + m[0] + '.');
      if ((m = /^(\d+\.?\d*|\.\d+)/.exec(rest))) {
        if (/^[%\wąćęłńóśźż]/i.test(rest.slice(m[0].length))) fail('Po liczbie ' + m[0] + ' stoi zbędny znak. Jednostek i znaku % nie zapisujemy.');
        out.push({ t: 'num', v: parseFloat(m[0]) }); i += m[0].length; continue;
      }
      if ((m = /^"([^"]*)"|^'([^']*)'/.exec(rest))) {
        out.push({ t: 'str', v: m[1] !== undefined ? m[1] : m[2] }); i += m[0].length; continue;
      }
      if (/^["']/.test(rest)) fail('Brakuje cudzysłowu zamykającego tekst.');
      if ((m = /^`([^`]+)`/.exec(rest))) { out.push({ t: 'name', v: m[1] }); i += m[0].length; continue; }
      if ((m = /^(=>|=<|<>|=!)/.exec(rest))) {
        fail('Zamiast ' + m[0] + ' napisz ' + { '=>': '>=', '=<': '<=', '<>': '!=', '=!': '!=' }[m[0]] + '.');
      }
      if ((m = /^(==|!=|>=|<=|>|<)/.exec(rest))) { out.push({ t: 'op', v: m[0] }); i += m[0].length; continue; }
      if (/^=/.test(rest)) fail('Równość sprawdzają dwa znaki równości: ==.');
      if (/^[≥≤≠]/.test(rest)) fail('Zamiast ' + rest[0] + ' napisz ' + { '≥': '>=', '≤': '<=', '≠': '!=' }[rest[0]] + '.');
      if (/^[&|]/.test(rest)) fail('Warunki łączą słowa and (oba) i or (co najmniej jeden).');
      if (/^[-+*/^()]/.test(rest)) { out.push({ t: 'op', v: rest[0] }); i += 1; continue; }
      if ((m = /^[A-Za-ząćęłńóśźżĄĆĘŁŃÓŚŹŻ_][\wąćęłńóśźżĄĆĘŁŃÓŚŹŻ.]*/.exec(rest))) {
        var w = m[0];
        if (/^(and|or|not)$/.test(w)) out.push({ t: 'op', v: w });
        else if (/^(and|or|not)$/i.test(w)) fail('Słowo ' + w + ' zapisujemy małymi literami: ' + w.toLowerCase() + '.');
        else out.push({ t: 'name', v: w });
        i += w.length; continue;
      }
      fail('Nieznany znak: ' + rest[0]);
    }
    return out;
  }

  // vars: { nazwa: { type: 'num' | 'text', values: [...] } }
  function parse(src, vars) {
    var toks = tokenize(src), pos = 0, names = Object.keys(vars);
    if (!toks.length) fail('Wpisz warunek, na przykład dojazd > 30.');
    function peek(v) { return pos < toks.length && toks[pos].t === 'op' && (v === undefined || toks[pos].v === v); }
    function take(v) { if (peek(v)) { pos++; return true; } return false; }

    function binary(next, ops, kind) {
      return function () {
        var left = next();
        while (pos < toks.length && toks[pos].t === 'op' && ops.indexOf(toks[pos].v) >= 0) {
          var op = toks[pos++].v;
          left = { k: kind, op: op, a: left, b: next() };
          if (kind === 'math' && (typeOf(left.a) !== 'num' || typeOf(left.b) !== 'num')) fail('Działania ' + op + ' nie da się wykonać na tekście.');
        }
        return left;
      };
    }
    function typeOf(n) { return n.k === 'num' ? 'num' : n.k === 'str' ? 'text' : n.k === 'name' ? vars[n.v].type : n.k === 'math' ? 'num' : 'bool'; }

    function unknown(name) {
      var low = name.toLowerCase();
      if (WORDS[low]) fail('Zamiast „' + name + '” napisz ' + WORDS[low] + '.');
      if (toks[pos] && toks[pos].t === 'op' && toks[pos].v === '(') fail('To pole sprawdza same warunki. Funkcje, na przykład ' + name + '(), działają w programie.');
      names.forEach(function (v) {
        if (v.toLowerCase() === low) fail('Wielkość liter ma znaczenie: zmienna nazywa się ' + v + '.');
      });
      names.forEach(function (v) {
        if (vars[v].type === 'text') vars[v].values.forEach(function (x) {
          if (String(x).toLowerCase() === low) fail('Tekst zapisujemy w cudzysłowie: "' + x + '".');
        });
      });
      fail('W tabeli nie ma zmiennej ' + name + '. Dostępne: ' + names.join(', ') + '.');
    }

    function atom() {
      if (pos >= toks.length) fail('Warunek jest niedokończony: czegoś brakuje na końcu.');
      var tok = toks[pos++];
      if (tok.t === 'num') return { k: 'num', v: tok.v };
      if (tok.t === 'str') return { k: 'str', v: tok.v };
      if (tok.t === 'name') { if (!vars.hasOwnProperty(tok.v)) unknown(tok.v); return { k: 'name', v: tok.v }; }
      if (tok.v === '-') return { k: 'math', op: '-', a: { k: 'num', v: 0 }, b: atom() };
      if (tok.v === '(') {
        var inner = or();
        if (!take(')')) fail('Brakuje nawiasu zamykającego.');
        return inner;
      }
      if (COMPARE.indexOf(tok.v) >= 0) {
        fail(pos > 1 && toks[pos - 2].t === 'op' && /^(and|or|not)$/.test(toks[pos - 2].v)
          ? 'Po ' + toks[pos - 2].v + ' powtórz nazwę zmiennej, na przykład dojazd > 20 and dojazd < 40.'
          : 'Przed znakiem ' + tok.v + ' brakuje nazwy zmiennej.');
      }
      fail('W tym miejscu nie może stać ' + tok.v + '.');
    }
    var power = binary(atom, ['^'], 'math');
    var product = binary(power, ['*', '/'], 'math');
    var sum = binary(product, ['+', '-'], 'math');

    function compare() {
      var parts = [sum()], ops = [];
      while (pos < toks.length && toks[pos].t === 'op' && COMPARE.indexOf(toks[pos].v) >= 0) {
        ops.push(toks[pos++].v); parts.push(sum());
      }
      if (!ops.length) return parts[0];
      ops.forEach(function (op, i) {
        var a = parts[i], b = parts[i + 1], ta = typeOf(a), tb = typeOf(b);
        if (ta === tb) {
          if (ta === 'text' && op !== '==' && op !== '!=') fail('Tekst porównujemy tylko przez == albo !=.');
          return;
        }
        var text = ta === 'text' ? a : b, number = ta === 'text' ? b : a;
        if (text.k === 'str') fail('Zmienna ' + (number.v || '') + ' jest liczbowa, więc porównaj ją z liczbą bez cudzysłowu.');
        fail('Zmienna ' + text.v + ' zawiera tekst, więc porównaj ją z tekstem w cudzysłowie.');
      });
      return { k: 'cmp', parts: parts, ops: ops };
    }
    function not() { return take('not') ? { k: 'not', a: logical(not()) } : compare(); }
    function logical(n) {
      if (typeOf(n) === 'bool') return n;
      fail(n.k === 'name' ? 'Sama nazwa ' + n.v + ' to jeszcze nie warunek. Dopisz porównanie.'
        : 'Każda część warunku potrzebuje porównania, na przykład kierunek == "Biologia" or kierunek == "Ekonomia".');
    }
    function chain(next, op) {
      return function () {
        var left = next();
        while (take(op)) left = { k: op, a: logical(left), b: logical(next()) };
        return left;
      };
    }
    var and = chain(not, 'and');
    function or() { return orChain(); }
    var orChain = chain(and, 'or');

    var tree = or();
    if (pos < toks.length) {
      var tok = toks[pos];
      if (tok.t === 'name' && WORDS[tok.v.toLowerCase()]) unknown(tok.v);
      if (peek(')')) fail('Nawias zamykający nie ma pary.');
      if (tok.t === 'name' && toks[pos - 1].t === 'name') fail('Między ' + toks[pos - 1].v + ' a ' + tok.v + ' brakuje porównania albo słowa and lub or.');
      fail('Przed „' + tok.v + '” brakuje znaku porównania albo słowa and lub or.');
    }
    return logical(tree);
  }

  // Wynik w wierszu: true, false albo null (brak danych).
  function value(n, vars, i) {
    var a, b;
    switch (n.k) {
      case 'num': case 'str': return n.v;
      case 'name': a = vars[n.v].values[i]; return a === undefined ? null : a;
      case 'math':
        a = value(n.a, vars, i); b = value(n.b, vars, i);
        if (a === null || b === null) return null;
        a = n.op === '+' ? a + b : n.op === '-' ? a - b : n.op === '*' ? a * b : n.op === '/' ? a / b : Math.pow(a, b);
        return isFinite(a) ? a : null;
      case 'cmp':
        for (var j = 0; j < n.ops.length; j++) {
          a = value(n.parts[j], vars, i); b = value(n.parts[j + 1], vars, i);
          if (a === null || b === null) return null;
          var eq = typeof a === 'number' ? Math.abs(a - b) <= 1e-9 * Math.max(Math.abs(a), Math.abs(b)) : a === b;
          var ok = { '==': eq, '!=': !eq, '>': a > b, '<': a < b, '>=': a >= b, '<=': a <= b }[n.ops[j]];
          if (!ok) return false;
        }
        return true;
      case 'not': a = value(n.a, vars, i); return a === null ? null : !a;
      case 'and':
        a = value(n.a, vars, i); b = value(n.b, vars, i);
        return a === false || b === false ? false : a === null || b === null ? null : true;
      case 'or':
        a = value(n.a, vars, i); b = value(n.b, vars, i);
        return a === true || b === true ? true : a === null || b === null ? null : false;
    }
  }

  function evaluate(src, vars) {
    var tree = parse(src, vars), n = vars[Object.keys(vars)[0]].values.length, out = [];
    for (var i = 0; i < n; i++) out.push(value(tree, vars, i));
    return out;
  }

  root.lcConditions = { evaluate: evaluate };
  if (!root.document) return;

  function update(box) {
    var vars = JSON.parse(box.getAttribute('data-config'));
    var input = box.querySelector('input'), status = box.querySelector('[data-cond-status]');
    var rows = box.querySelectorAll('table.lc-tbl > tbody > tr'), res = null, msg;
    try {
      res = evaluate(input.value, vars);
      var hits = res.filter(function (x) { return x === true; }).length;
      var blanks = res.filter(function (x) { return x === null; }).length;
      msg = 'Warunek spełnia ' + hits + ' z ' + res.length + ' wierszy. Po filtrze zostałoby n = ' + hits + '.';
      if (!hits && /["']/.test(input.value)) msg += ' Sprawdź, czy tekst w cudzysłowie zgadza się z tabelą co do litery.';
      else if (blanks) msg += ' Pusty wynik oznacza, że w wierszu brakuje danych.';
    } catch (e) { msg = e.message; }
    box.classList.toggle('is-error', !res);
    input.setAttribute('aria-invalid', res ? 'false' : 'true');
    status.textContent = msg;
    rows.forEach(function (tr, i) {
      var r = res ? res[i] : null;
      tr.classList.toggle('is-out', !!res && r !== true);
      tr.lastElementChild.textContent = !res || r === null ? '' : String(r);
    });
    box.querySelectorAll('[data-cond]').forEach(function (b) {
      b.setAttribute('aria-pressed', String(b.getAttribute('data-cond') === input.value.trim()));
    });
  }

  document.addEventListener('input', function (e) {
    var box = e.target.closest && e.target.closest('.lc-cond');
    if (box) update(box);
  });
  document.addEventListener('click', function (e) {
    var b = e.target.closest && e.target.closest('.lc-cond [data-cond]');
    if (!b) return;
    var box = b.closest('.lc-cond');
    box.querySelector('input').value = b.getAttribute('data-cond');
    update(box);
  });
  function init() { document.querySelectorAll('.lc-cond').forEach(update); }
  if (document.readyState === 'loading') document.addEventListener('DOMContentLoaded', init); else init();
})(typeof window === 'undefined' ? globalThis : window);
