/* Light/dark theme switch, shared by every page.
   Light is the default; dark is used only after a visitor picks it.
   Loaded in <head> (not deferred) so the saved theme applies before first paint. */
(function () {
  var root = document.documentElement;

  try {
    if (localStorage.getItem("theme") === "dark") {
      root.setAttribute("data-theme", "dark");
    }
  } catch (e) {}

  function isDark() {
    return root.getAttribute("data-theme") === "dark";
  }

  document.addEventListener("DOMContentLoaded", function () {
    var btn = document.getElementById("theme-toggle");
    if (!btn) return;

    function sync() {
      btn.setAttribute("aria-pressed", String(isDark()));
    }

    btn.addEventListener("click", function () {
      var next = isDark() ? "light" : "dark";
      if (next === "dark") {
        root.setAttribute("data-theme", "dark");
      } else {
        root.removeAttribute("data-theme");
      }
      try { localStorage.setItem("theme", next); } catch (e) {}
      sync();
    });

    sync();
  });
})();
