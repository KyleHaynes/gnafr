// gnafr geocoder: everything that is the browser's business. The light/dark
// and tooltip choices are remembered in localStorage, so they survive a
// restart. Nothing here talks to the server except the inspect requests.
(function () {
  var root = document.documentElement;
  var THEME = "gnafr-theme", TIPS = "gnafr-tips";
  function stored(key) { try { return localStorage.getItem(key); } catch (e) { return null; } }
  function store(key, value) { try { localStorage.setItem(key, value); } catch (e) {} }

  // ---- light / dark: applied before the page paints, so there is no flash.
  var mode = stored(THEME) === "dark" ? "dark" : "light";
  root.setAttribute("data-bs-theme", mode);
  document.addEventListener("DOMContentLoaded", function () {
    if (!window.customElements) return;
    customElements.whenDefined("bslib-input-dark-mode").then(function () {
      setTimeout(function () {
        root.setAttribute("data-bs-theme", mode);
        new MutationObserver(function () {
          store(THEME, root.getAttribute("data-bs-theme"));
        }).observe(root, { attributes: true, attributeFilter: ["data-bs-theme"] });
      }, 0);
    });
  });

  // ---- tooltips: one delegated Bootstrap tooltip for any [data-gnafr-tip].
  var tipsOn = stored(TIPS) !== "off";
  root.classList.toggle("gnafr-no-tips", !tipsOn);
  var active = null;
  function hideTip() { if (active) { active.dispose(); active = null; } }
  function showTip(event) {
    if (!tipsOn || !window.bootstrap) return;
    var el = event.target.closest ? event.target.closest("[data-gnafr-tip]") : null;
    if (!el || (event.relatedTarget && el.contains(event.relatedTarget))) return;
    if (el.closest(".g-info.open")) return;
    hideTip();
    active = new bootstrap.Tooltip(el, {
      title: el.getAttribute("data-gnafr-tip"), trigger: "manual", placement: "auto",
      container: document.body, html: false
    });
    active.show();
  }
  function leaveTip(event) {
    var el = event.target.closest ? event.target.closest("[data-gnafr-tip]") : null;
    if (el && !(event.relatedTarget && el.contains(event.relatedTarget))) hideTip();
  }
  document.addEventListener("mouseover", showTip);
  document.addEventListener("focusin", showTip);
  document.addEventListener("mouseout", leaveTip);
  document.addEventListener("focusout", leaveTip);
  document.addEventListener("click", hideTip, true);

  document.addEventListener("DOMContentLoaded", function () {
    var box = document.getElementById("gnafr-tips");
    if (!box) return;
    box.checked = tipsOn;
    box.addEventListener("change", function () {
      tipsOn = box.checked;
      store(TIPS, tipsOn ? "on" : "off");
      root.classList.toggle("gnafr-no-tips", !tipsOn);
      hideTip();
    });
  });

  // ---- "i" overlays: click or Enter opens, a click elsewhere or Escape closes.
  function closeInfo() {
    document.querySelectorAll(".g-info.open").forEach(function (x) { x.classList.remove("open"); });
  }
  function openInfo(btn) {
    var box = btn.closest(".g-info"), was = box.classList.contains("open");
    closeInfo();
    hideTip();
    if (was) return;
    box.classList.add("open");
    var pop = box.querySelector(".g-info-pop");
    pop.classList.remove("flip");
    if (pop.getBoundingClientRect().right > window.innerWidth - 8) pop.classList.add("flip");
  }
  document.addEventListener("click", function (e) {
    var btn = e.target.closest(".g-info-btn");
    if (btn) { e.preventDefault(); e.stopPropagation(); openInfo(btn); return; }
    if (e.target.closest(".g-info-pop")) {
      // A click inside a label must not tick its checkbox.
      if (!e.target.closest("a")) e.preventDefault();
      return;
    }
    closeInfo();
  });
  document.addEventListener("keydown", function (e) {
    var btn = e.target.closest ? e.target.closest(".g-info-btn") : null;
    if (btn && (e.key === "Enter" || e.key === " ")) { e.preventDefault(); openInfo(btn); }
    if (e.key === "Escape") { closeInfo(); hideTip(); }
  });

  // ---- moving between pages
  function showPanel(value) {
    var link = document.querySelector('.navbar [data-bs-toggle="tab"][data-value="' + value + '"], ' +
                                      '.navbar [data-bs-toggle="pill"][data-value="' + value + '"]');
    if (link && window.bootstrap) bootstrap.Tab.getOrCreateInstance(link).show();
    return link;
  }
  function goToTerm(id) {
    var link = showPanel("help");
    var jump = function () {
      var el = document.getElementById(id);
      if (!el) return;
      el.scrollIntoView({ behavior: "smooth", block: "start" });
      el.classList.remove("flash"); void el.offsetWidth; el.classList.add("flash");
    };
    setTimeout(jump, link ? 180 : 0);
  }
  // Leaving the Options panel by a link closes it.
  function closeOptions() {
    var open = document.querySelector(".offcanvas.show");
    if (open && window.bootstrap) bootstrap.Offcanvas.getOrCreateInstance(open).hide();
  }
  document.addEventListener("click", function (e) {
    var gl = e.target.closest('a.g-gl[href^="#gl-"], a[href^="#gl-"]');
    if (gl) { e.preventDefault(); closeInfo(); closeOptions(); goToTerm(gl.getAttribute("href").slice(1)); return; }
    var nav = e.target.closest("[data-gnafr-nav]");
    if (nav) { e.preventDefault(); closeInfo(); closeOptions(); showPanel(nav.getAttribute("data-gnafr-nav")); window.scrollTo(0, 0); }
  });

  // ---- copy to clipboard
  document.addEventListener("click", function (e) {
    var btn = e.target.closest("[data-gnafr-copy]");
    if (!btn) return;
    var src = document.getElementById(btn.getAttribute("data-gnafr-copy"));
    if (!src || !navigator.clipboard) return;
    navigator.clipboard.writeText(src.innerText).then(function () {
      var old = btn.innerHTML;
      btn.textContent = "Copied";
      setTimeout(function () { btn.innerHTML = old; }, 1200);
    });
  });

  // ---- single search: Enter searches, examples fill the box, "/" focuses it
  function runInspect() { var b = document.getElementById("inspect"); if (b && !b.disabled) b.click(); }
  document.addEventListener("keydown", function (e) {
    if (e.key === "Enter" && e.target && (e.target.id === "inspect_address" || e.target.id === "inspect_pid")) {
      e.preventDefault();
      if (window.jQuery) jQuery(e.target).trigger("change");
      setTimeout(runInspect, 60);
    }
    var typing = e.target && /^(INPUT|TEXTAREA|SELECT)$/.test(e.target.tagName);
    if (e.key === "/" && !typing && !e.ctrlKey && !e.metaKey && !e.altKey) {
      var box = document.getElementById("inspect_address");
      if (box) { e.preventDefault(); showPanel("search"); setTimeout(function () { box.focus(); box.select(); }, 150); }
    }
  });
  document.addEventListener("click", function (e) {
    var ex = e.target.closest("[data-gnafr-example]");
    if (ex) {
      e.preventDefault();
      var box = document.getElementById("inspect_address"), pid = document.getElementById("inspect_pid");
      if (!box) return;
      box.value = ex.getAttribute("data-gnafr-example");
      if (pid) pid.value = "";
      if (window.jQuery) { jQuery(box).trigger("change"); if (pid) jQuery(pid).trigger("change"); }
      setTimeout(runInspect, 80);
      return;
    }
    var ins = e.target.closest("[data-gnafr-inspect]");
    if (ins && window.Shiny) {
      e.preventDefault();
      e.stopPropagation();
      Shiny.setInputValue("inspect_request", {
        address: ins.getAttribute("data-gnafr-inspect") || "",
        pid: ins.getAttribute("data-gnafr-inspect-pid") || "",
        nonce: Date.now()
      }, { priority: "event" });
      showPanel("search");
      window.scrollTo(0, 0);
    }
  });

  // ---- busy: a batch is running, so nothing may change the database
  document.addEventListener("DOMContentLoaded", function () {
    if (!window.Shiny) return;
    Shiny.addCustomMessageHandler("gnafr-busy", function (running) {
      root.classList.toggle("gnafr-busy", !!running);
      document.querySelectorAll("[data-gnafr-lock]").forEach(function (el) {
        var target = el.matches("button, input") ? el : el.querySelector("button, input");
        if (target) target.disabled = !!running;
      });
      if (window.gnafrGo) window.gnafrGo.batch(!!running);
    });
    Shiny.addCustomMessageHandler("gnafr-panel", function (value) { showPanel(value); window.scrollTo(0, 0); });
  });
})();

// ---- R script: remove a step
document.addEventListener("click", function (e) {
  var x = e.target.closest("[data-gnafr-step-remove]");
  if (!x || !window.Shiny) return;
  Shiny.setInputValue("script_remove", x.getAttribute("data-gnafr-step-remove"), { priority: "event" });
});

// ---- Batch results: cells drawn in the browser -------------------------------
// The server sends plain values; these turn them into the same badges, bars
// and chips the R helpers make (.app_badge, .app_mini_meter, .app_code_chips),
// using the meanings in window.gnafrTerms. Drawing here keeps a page of 100
// rows quick however large the batch.
(function () {
  function esc(x) {
    return String(x).replace(/&/g, "&amp;").replace(/</g, "&lt;").replace(/>/g, "&gt;")
      .replace(/"/g, "&quot;").replace(/'/g, "&#39;");
  }
  function missing(v) {
    return v === null || v === undefined || v === "" || v === "\u2014" || v === "NA" || (typeof v === "number" && isNaN(v));
  }
  function anchor(kind, value) {
    return "gl-" + kind + "-" + String(value).toLowerCase().replace(/[^a-z0-9]+/g, "_");
  }
  function badge(kind, value) {
    if (missing(value)) return "";
    var T = window.gnafrTerms || {}, t = ((T.terms || {})[kind] || {})[value];
    if (!t) return '<span class="g-badge tone-muted">' + esc(value) + "</span>";
    return '<a class="g-badge g-gl tone-' + esc(t.tone) + '" href="#' + anchor(kind, value) +
      '" data-gnafr-tip="' + esc(t.short + " Click for the full explanation.") + '">' + esc(t.label) + "</a>";
  }
  function meter(v) {
    if (missing(v)) return "\u2014";
    var L = (window.gnafrTerms || {}).ladder || { accept: 95, change: 90 };
    var colour = v >= L.accept ? "var(--g-accent)" : v >= L.change ? "var(--g-blue)" :
                 v >= 70 ? "var(--g-amber)" : "var(--g-danger)";
    return '<div class="g-mini-meter"><b>' + esc(v) + '</b><span class="t"><span style="width:' +
      Math.max(0, Math.min(100, v)) + "%;background:" + colour + ';"></span></span></div>';
  }
  function chips(codes, hideAbsent) {
    if (missing(codes)) return "";
    var T = window.gnafrTerms || {}, out = [];
    String(codes).split(";").forEach(function (part) {
      var p = part.split(":");
      if (p.length < 2) return;
      var key = p[0], letter = p[1];
      if (hideAbsent && letter === "-") return;
      var field = (T.codeField || {})[key] || key, meaning = (T.codeMeaning || {})[letter];
      var tip = key + ":" + letter + ". " + field + " " + (meaning || "has an unknown code") + ".";
      out.push('<a class="g-chip tone-' + esc((T.codeTone || {})[letter] || "muted") + (letter === "-" ? " dim" : "") +
        '" href="#' + anchor("code", letter) + '" data-gnafr-tip="' + esc(tip) + '"><span class="k">' + esc(key) +
        '</span><span class="v">' + esc(letter) + "</span></a>");
    });
    return '<span class="g-chips">' + out.join("") + "</span>";
  }
  // The input goes beneath the match unless it has a column of its own.
  function address(cell, withInput) {
    var r = cell.row;
    var match = '<div class="g-addr">' + esc(r.matched ? (missing(cell.value) ? "\u2014" : cell.value) : "No match") + "</div>";
    if (!withInput) return match;
    return "<div>" + match + '<div class="g-addr-in">' + esc(missing(r.input_raw) ? "(address ID only)" : r.input_raw) + "</div></div>";
  }
  function action(cell) {
    var r = cell.row;
    if (!r.matched) return "<div>" + badge("action", "unmatched") + "<br>" + badge("match_status", r.match_status) + "</div>";
    return badge("action", cell.value);
  }
  function inspect(cell) {
    var r = cell.row, raw = missing(r.input_raw) ? "" : r.input_raw;
    var pid = raw === "" && !missing(r.address_detail_pid) ? r.address_detail_pid : "";
    return '<button type="button" class="btn btn-sm btn-outline-secondary" data-gnafr-inspect="' + esc(raw) +
      '" data-gnafr-inspect-pid="' + esc(pid) + '" data-gnafr-tip="Open this address in Single search, with every step shown.">Inspect</button>';
  }

  // Row details are built by the server (the same R code as everywhere else)
  // only when a row is opened, then kept for the rest of the batch.
  var cache = {}, asked = {};
  function details(run, row) {
    var key = run + ":" + row.input_id + ":" + (missing(row.match_rank) ? 0 : row.match_rank);
    if (cache[key]) return cache[key];
    if (!asked[key] && window.Shiny) {
      asked[key] = true;
      Shiny.setInputValue("batch_details", { run: run, input_id: row.input_id,
        match_rank: missing(row.match_rank) ? null : row.match_rank, key: key }, { priority: "event" });
    }
    return '<div class="g-details g-hint" data-gnafr-details="' + esc(key) + '">Reading this row\u2026</div>';
  }
  function fill(msg) {
    cache[msg.key] = msg.html;
    document.querySelectorAll('[data-gnafr-details="' + msg.key + '"]').forEach(function (el) {
      el.outerHTML = msg.html;
    });
  }
  function hook() {
    if (window.Shiny && Shiny.addCustomMessageHandler) Shiny.addCustomMessageHandler("gnafr-details", fill);
    else setTimeout(hook, 50);
  }
  hook();

  window.gnafrCells = { badge: badge, meter: meter, chips: chips, address: address, action: action,
                        inspect: inspect, details: details, esc: esc };
})();

// ---- slow buttons: say at once that the press registered -------------------
// A button inside [data-gnafr-go] shows that text with a spinner, and cannot be
// pressed again, until the server has answered. Nothing here waits for the
// server, which may be too busy to say anything for a while. Match addresses
// also stays that way while its batch runs.
(function () {
  var going = [];

  function spin(button, text) {
    button.innerHTML = '<span class="spinner-border spinner-border-sm me-2" aria-hidden="true"></span>';
    button.appendChild(document.createTextNode(text));
    button.disabled = true;
  }
  function note(text) {
    var el = document.getElementById("batch_now");
    if (el) el.textContent = text;
  }
  function reading() {
    var csv = document.querySelector('input[name="batch_mode"][value="csv"]');
    if (csv && csv.checked) {
      var file = document.getElementById("batch_file"), path = document.getElementById("batch_path");
      var name = file && file.files && file.files.length ? file.files[0].name :
                 path && path.value.trim() ? path.value.trim() : "";
      return name ? "Reading " + name + "\u2026" : "Checking the input\u2026";
    }
    var box = document.getElementById("addresses");
    var n = box ? box.value.split("\n").filter(function (x) { return x.trim(); }).length : 0;
    return n ? "Reading " + n.toLocaleString() + (n === 1 ? " pasted address\u2026" : " pasted addresses\u2026")
             : "Checking the input\u2026";
  }
  function restore(item) {
    going = going.filter(function (x) { return x !== item; });
    item.button.innerHTML = item.html;
    item.button.disabled = document.documentElement.classList.contains("gnafr-busy") &&
                           !!item.button.closest("[data-gnafr-lock]");
    if (item.button.id === "run_match") note("");
  }
  function start(button, text) {
    if (going.some(function (x) { return x.button === button; })) return;
    going.push({ button: button, html: button.innerHTML, answered: false, batch: false });
    spin(button, text);
    if (button.id === "run_match") {
      note(reading());
      // The last run's message; the server sends the new one.
      var last = document.getElementById("batch_status");
      if (last) last.textContent = "";
    }
  }

  document.addEventListener("click", function (e) {
    var button = e.target.closest ? e.target.closest("[data-gnafr-go] button") : null;
    if (!button || button.disabled || !window.Shiny) return;
    var text = button.closest("[data-gnafr-go]").getAttribute("data-gnafr-go");
    // After Shiny has seen the click.
    setTimeout(function () { start(button, text); }, 0);
  }, true);

  document.addEventListener("DOMContentLoaded", function () {
    if (!window.jQuery) return;
    // Idle only counts after the server has been busy since the press.
    jQuery(document).on("shiny:busy", function () {
      going.forEach(function (x) { x.answered = true; });
    });
    jQuery(document).on("shiny:idle", function () {
      going.slice().forEach(function (x) { if (x.answered && !x.batch) restore(x); });
    });
    jQuery(document).on("shiny:disconnected", function () { going.slice().forEach(restore); });
  });

  window.gnafrGo = {
    batch: function (running) {
      going.slice().forEach(function (x) {
        if (x.button.id !== "run_match") return;
        if (running) {
          x.batch = true;
          note("");
          spin(x.button, "Matching\u2026");
        } else if (x.batch) restore(x);
      });
    }
  };
})();

// ---- Browse for a lookup.
document.addEventListener("click", function (e) {
  var item = e.target.closest ? e.target.closest("[data-gnafr-browse-go], [data-gnafr-browse-pick]") : null;
  if (!item || !window.Shiny || !Shiny.setInputValue) return;
  e.preventDefault();
  var file = item.getAttribute("data-gnafr-browse-pick");
  if (file !== null) Shiny.setInputValue("browse_pick", file, { priority: "event" });
  else Shiny.setInputValue("browse_go", item.getAttribute("data-gnafr-browse-go"), { priority: "event" });
});

// ---- Review: the queue, candidates, recent projects and the keys.
(function () {
  function send(id, value) {
    if (window.Shiny && Shiny.setInputValue) Shiny.setInputValue(id, value, { priority: "event" });
  }
  document.addEventListener("click", function (e) {
    if (!e.target.closest) return;
    var row = e.target.closest("[data-gnafr-review-row]");
    if (row) { e.preventDefault(); if (row.blur) row.blur(); send("review_go", row.getAttribute("data-gnafr-review-row")); return; }
    var rank = e.target.closest("[data-gnafr-review-rank]");
    if (rank && !e.target.closest("a")) { send("review_pick", rank.getAttribute("data-gnafr-review-rank")); return; }
    var group = e.target.closest("[data-gnafr-review-group]");
    if (group) {
      e.preventDefault(); if (group.blur) group.blur();
      send("review_group_pick", { key: group.getAttribute("data-gnafr-review-group"), nonce: Date.now() }); return;
    }
    var quick = e.target.closest("[data-gnafr-review-quick]");
    if (quick) { e.preventDefault(); send("review_quick", { key: quick.getAttribute("data-gnafr-review-quick"), nonce: Date.now() }); return; }
    var open = e.target.closest("[data-gnafr-review-open]");
    if (open) {
      e.preventDefault();
      var box = document.getElementById("review_path");
      if (box) { box.value = open.getAttribute("data-gnafr-review-open"); if (window.jQuery) jQuery(box).trigger("change"); }
      send("review_recent_open", { path: open.getAttribute("data-gnafr-review-open"), nonce: Date.now() });
    }
  });
  // Keys work only while the review workspace is on screen and nothing is
  // being typed.
  var keys = { Enter: "accept", j: "next", ArrowRight: "next", k: "prev", ArrowLeft: "prev", n: "todo",
               x: "cant", f: "flag", e: "exclude", u: "undo" };
  document.addEventListener("keydown", function (e) {
    var ws = document.getElementById("review_workspace");
    if (!ws || ws.offsetParent === null || e.ctrlKey || e.metaKey || e.altKey) return;
    if (document.body.classList.contains("modal-open")) return;
    var t = e.target;
    if (t && (/^(INPUT|TEXTAREA|SELECT|BUTTON|A)$/.test(t.tagName) || t.isContentEditable ||
              (t.closest && t.closest(".leaflet-container, .selectize-control, .modal")))) return;
    if (/^[1-9]$/.test(e.key)) { e.preventDefault(); send("review_key", { key: "pick", rank: +e.key, nonce: Date.now() }); return; }
    var what = keys[e.key] || keys[e.key.toLowerCase && e.key.toLowerCase()];
    if (!what) return;
    e.preventDefault();
    send("review_key", { key: what, nonce: Date.now() });
  });
})();
