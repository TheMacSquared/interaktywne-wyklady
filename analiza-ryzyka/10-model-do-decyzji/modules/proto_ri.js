// Punkty stop wykładu 10, grupa ri. Liczby i teksty przychodzą z R (stop_proto_ri.R).
//
//   lancuch — P19, dwa kroki: wskazanie pola z nową informacją (config.cases[i].source,
//             odpowiedź od razu), potem zaznaczenie wyników zależnych (cases[i].need, „Sprawdź”).
//   prosba  — P20: student wskazuje kartę, na której odpowiedź nie pasuje do prośby.
(function () {
  "use strict";
  var Z = window.lcI10;
  if (!Z) return;
  var U = Z.util;

  Z.register({
    lancuch: function (cfg, ui) {
      var i = 0, found = false, miss = null, on = {}, done = false, root = ui.root;
      root.addEventListener("keydown", function (e) {
        var el = e.target.closest(".i10ri-node");
        if (!el || (e.key !== "Enter" && e.key !== " ")) return;
        e.preventDefault();
        el.dispatchEvent(new MouseEvent("click", { bubbles: true }));
      });
      function marked() { return Object.keys(on).filter(function (k) { return on[k]; }); }
      return {
        on: {
          "case": function (b) { i = Number(U.press(b)); found = false; miss = null; on = {}; done = false; },
          node: function (el) {
            var k = el.getAttribute("data-value");
            if (!found) { found = k === cfg.cases[i].source; miss = found ? null : k; }
            else if (!done && k !== cfg.cases[i].source) on[k] = !on[k];
          },
          check: function () { if (done) on = {}; done = !done; }
        },
        render: function () {
          var c = cfg.cases[i], ok = true, n = marked().length;
          function need(k) { return c.need.indexOf(k) >= 0; }
          root.classList.toggle("is-checked", done);
          root.classList.toggle("is-locating", !found);
          root.querySelectorAll(".i10ri-node").forEach(function (el) {
            var k = el.getAttribute("data-node"), src = found && k === c.source, hit = !!on[k] === need(k);
            if (!src && !hit) ok = false;
            el.classList.toggle("is-source", src);
            el.classList.toggle("is-on", !!on[k] && !done);
            el.classList.toggle("is-good", done && !src && hit && !!on[k]);
            el.classList.toggle("is-miss", (done && !src && !hit) || k === miss);
            el.setAttribute("aria-pressed", String(!!on[k]));
            el.setAttribute("aria-disabled", String(src || done));
            var v = (src || done) && c.old[k] !== c.new[k] ? c.old[k] + " → " + c.new[k] : c.old[k], num = el.querySelector(".num");
            num.textContent = v;
            num.classList.toggle("is-mid", v.length > 10 && v.length <= 17);
            num.classList.toggle("is-long", v.length > 17);
            el.querySelector(".sub").textContent = src ? "nowe dane" : k === miss ? "nie tutaj" : !done ? cfg.sym[k]
              : need(k) ? (on[k] ? "✓ liczymy od nowa" : "pominięte") : (on[k] ? "niepotrzebnie" : "bez zmian");
          });
          root.querySelectorAll(".i10ri-edge").forEach(function (el) {
            var a = el.getAttribute("data-from");
            el.classList.toggle("is-hot", done && (a === c.source || need(a)) && need(el.getAttribute("data-to")));
          });
          ui.set("what", "<strong>Co się zmieniło</strong><p>" + U.esc(c.what) + "</p>");
          ui.set("task", found
            ? "<p><strong>Krok 2 z 2:</strong> zaznacz wszystkie wyniki, które trzeba przez to policzyć od nowa. Jeśli nie ma takich wyników, od razu kliknij „Sprawdź”.</p>"
            : "<p><strong>Krok 1 z 2:</strong> kliknij pole, do którego wchodzi ta informacja.</p>");
          ui.set("say", done ? "<p><strong>" + (ok ? "Wszystko się zgadza." : "Sprawdź pola w czerwonych ramkach.") + "</strong> " + U.esc(c.why) + "</p>"
            : found ? "<p><strong>Tak, tutaj.</strong> " + U.esc(c.where) + "</p><p>Zaznaczono: " + n + "</p>"
            : miss ? "<p><strong>Nie tutaj.</strong> To pole mówi, " + U.esc(cfg.says[miss]) + ". Szukaj pola, które ta informacja zmienia bezpośrednio.</p>" : "");
          var b = root.querySelector('[data-i10p="check"]');
          b.textContent = done ? "Zaznacz jeszcze raz" : "Sprawdź";
          b.disabled = !found;
        }
      };
    },

    prosba: function (cfg, ui) {
      var i = 0, pick = null;
      return {
        on: {
          set: function (b) { i = Number(U.press(b)); pick = null; },
          card: function (b) { pick = Number(b.getAttribute("data-value")); }
        },
        render: function () {
          var s = cfg.sets[i], hit = pick === s.bad;
          ui.root.querySelectorAll(".i10ri-card").forEach(function (el, j) {
            var wrong = hit && j === pick, fine = !hit && j === pick;
            el.querySelector(".t").textContent = s.cards[j].t;
            el.querySelector("b").textContent = s.cards[j].p;
            el.querySelector("em").textContent = wrong ? "To nie ta liczba" : fine ? "Zgadza się z prośbą" : "";
            el.classList.toggle("is-wrong", wrong);
            el.classList.toggle("is-fine", fine);
          });
          ui.set("result", hit
            ? "<p><strong>Dobrze.</strong> " + U.esc(s.why) + '</p><div class="i10ri-out"><div>Ryzyko policzone z błędną liczbą<b>' + s.wrong +
              "</b></div><div>Ryzyko policzone poprawnie<b>" + cfg.top + "</b></div></div><p>Rachunek wykonał się bez problemu, a wynik jest " + s.ratio +
              " razy za duży. Sam wzór takiego błędu nie pokaże.</p>"
            : pick === null ? "" : "<p>Ta odpowiedź pasuje do prośby. Sprawdź pozostałe dwie.</p>");
        }
      };
    }
  });
})();
