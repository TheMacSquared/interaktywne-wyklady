// Punkty stop wykładu 10, grupa rh. Rysunek i wszystkie liczby przychodzą z R (stop_proto_rh.R).
//
//   szczegoly — Scena P9A: krok (data-step 0–2) i wybrana grupa (data-pick) sterują
//               widocznością warstw gotowego SVG; rachunek grupy jest w config.groups.
(function () {
  "use strict";
  var Z = window.lcI10;
  if (!Z) return;

  Z.register({
    szczegoly: function (cfg, ui) {
      var f = 0, n = cfg.steps.length, picked = null;
      ui.root.addEventListener("keydown", function (e) {
        var el = e.target.closest('.i10rh-person');
        if (!el || (e.key !== "Enter" && e.key !== " ")) return;
        e.preventDefault();
        el.dispatchEvent(new MouseEvent("click", { bubbles: true }));
      });
      return {
        on: {
          prev: function () { f = Math.max(0, f - 1); picked = null; },
          next: function () { f = Math.min(n - 1, f + 1); picked = null; },
          // Ponowne kliknięcie tej samej grupy pokazuje znów całość.
          group: function (el) { var v = el.getAttribute("data-value"); picked = picked === v ? null : v; }
        },
        render: function () {
          var step = cfg.steps[f], g = picked && cfg.groups[picked];
          ui.root.setAttribute("data-step", f);
          if (picked) ui.root.setAttribute("data-pick", picked); else ui.root.removeAttribute("data-pick");
          ui.root.querySelectorAll(".i10rh [data-i10p]").forEach(function (el) {
            el.classList.toggle("is-picked", el.getAttribute("data-value") === picked);
          });
          ui.set("head", Z.util.head(step.name, "Krok " + (f + 1) + " z " + n));
          ui.set("say", g ? "<p>" + g.name + ":</p><p class=\"i10p-read\">" + g.calc + " = " + g.r + "</p>" : "<p>" + step.say + "</p>");
          ui.ends(f, n);
        }
      };
    }
  });
})();
