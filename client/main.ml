open App_shared

let now : unit -> float = [%mel.raw {|function () { return Date.now() / 1000 }|}]

let every : int -> (unit -> unit) -> unit -> unit =
  [%mel.raw {|function (ms, f) { var id = setInterval(function () { f() }, ms); return function () { clearInterval(id) } }|}]

let changed : string -> unit =
  [%mel.raw
    {|function (id) { setTimeout(function () { var e = document.getElementById(id); if (e) e.dispatchEvent(new Event("change", { bubbles: true })) }, 0) }|}]

(* The zone offset of the browser, in seconds east of UTC, for the server
   (Ui.offset), and the class "js" that hides the Save buttons of the
   autosaved forms. *)
let setup : unit -> unit =
  [%mel.raw
    {|function () {
  document.cookie = "traggo-offset=" + (-new Date().getTimezoneOffset() * 60) + "; path=/; max-age=31536000; samesite=lax";
  document.documentElement.classList.add("js");
}|}]

(* The forms with the class autosave (a time span card, the settings, a
   range of a dashboard) submit on each change, through their Yuka.Form
   (the Post_form island), with no page load. A GET form with the class
   autoget (the editable ranges of a dashboard) goes to its URL on each
   change. *)
let autosave : (string -> unit) -> unit =
  [%mel.raw
    {|function (go) {
  document.addEventListener("change", function (e) {
    var t = e.target;
    if (!t || !t.closest) return;
    var g = t.form && t.form.classList.contains("autoget") ? t.form : null;
    if (g) {
      var q = new URLSearchParams(new FormData(g)).toString();
      go(g.getAttribute("action") + (q ? "?" + q : ""));
      return;
    }
    var a = t.closest(".autosave"), f = a && a.closest("form");
    if (f) f.requestSubmit();
  });
}|}]

let clock_point : Yuka.Event.t -> float * float =
  [%mel.raw
    {|function (e) {
  var c = e.target && e.target.closest && e.target.closest(".picker-clock");
  if (!c) return [0, 0];
  var r = c.getBoundingClientRect();
  return [e.clientX - r.left, e.clientY - r.top];
}|}]

let capture : Yuka.Event.t -> unit =
  [%mel.raw {|function (e) { try { e.target.setPointerCapture(e.pointerId) } catch (_) {} }|}]

let submit : string -> unit =
  [%mel.raw {|function (id) { var e = document.getElementById(id), f = e && e.closest("form"); if (f) f.requestSubmit() }|}]

(* Show Notes of a time span's menu shows or hides the card's note field,
   with no navigation, as TimeSpan.tsx's toggleShowingNotes. *)
let notes_toggle : unit -> unit =
  [%mel.raw
    {|function () {
  if (!(window.CSS && CSS.supports("field-sizing", "content"))) {
    var fit = function (t) { t.style.height = "auto"; t.style.height = t.scrollHeight + "px" };
    var all = function () { document.querySelectorAll(".note-field textarea").forEach(fit) };
    document.addEventListener("input", function (e) { if (e.target.matches && e.target.matches(".note-field textarea")) fit(e.target) });
    new MutationObserver(all).observe(document.body, { childList: true, subtree: true, attributes: true, attributeFilter: ["hidden"] });
    all();
  }
  document.addEventListener("click", function (e) {
    var a = e.target && e.target.closest && e.target.closest("a.notes-toggle");
    var card = a && a.closest(".span-card"), field = card && card.querySelector(".note-field");
    if (!field || e.button !== 0 || e.ctrlKey || e.metaKey || e.shiftKey) return;
    e.preventDefault();
    field.hidden = !field.hidden;
  }, true);
}|}]

let pathname : unit -> string = [%mel.raw {|function () { return location.pathname }|}]

(* The card of a span on the calendar (.cal-popup, data-for its id) sits
   at its event, as Traggo's Popper: under it and centered on it, or above
   it when there is no room below, kept inside the calendar, and placed
   again when the grid scrolls or the window resizes. Without JavaScript
   the CSS centers it. *)
let calendar_popup : unit -> unit =
  [%mel.raw
    {|function () {
  var place = function () {
    var pop = document.querySelector(".cal-popup[data-for]"), cal = pop && pop.closest(".calendar");
    if (!cal) return;
    var ev = cal.querySelector('.cal-event[data-id="' + pop.dataset.for + '"]');
    if (!ev) return;
    var c = cal.getBoundingClientRect(), a = ev.getBoundingClientRect();
    var w = pop.offsetWidth, h = pop.offsetHeight, m = 5;
    var left = Math.max(m, Math.min(c.width - w - m, a.left - c.left + a.width / 2 - w / 2));
    var below = a.bottom - c.top, above = a.top - c.top - h;
    var top = below + h <= c.height - m || above < m ? below : above;
    top = Math.max(m, Math.min(c.height - h - m, top));
    pop.style.left = left + "px"; pop.style.top = top + "px"; pop.style.transform = "none";
  };
  new MutationObserver(place).observe(document.body, { childList: true, subtree: true });
  document.addEventListener("scroll", place, true);
  window.addEventListener("resize", place);
}|}]

(* The drag of the calendar (Calendar_drag): FullCalendar's select (at
   least 20px, as its selectMinDistance) posts a new span, a drag of an
   event that has ended moves it by slots of 15 minutes and days, a drag of
   its bottom edge resizes it. Each posts with back and goes where the
   server answers. A click that did not drag follows the event's link. The
   scroll of the grid is kept between pages, from 6:30 at first. *)
let calendar : string -> (string -> unit) -> unit -> unit =
  [%mel.raw
    {|function (url, go) {
  var scroll = document.getElementById("cal-scroll");
  if (!scroll) return function () {};
  var SLOT = 21, STEP = 900, KEY = "traggo-calendar-scroll";
  var saved = sessionStorage.getItem(KEY);
  scroll.scrollTop = saved !== null ? +saved : 26 * SLOT;
  var onScroll = function () { sessionStorage.setItem(KEY, String(scroll.scrollTop)) };
  scroll.addEventListener("scroll", onScroll);
  var cols = Array.prototype.slice.call(scroll.querySelectorAll(".cal-col"));
  var colAt = function (x) {
    for (var i = 0; i < cols.length; i++) { var r = cols[i].getBoundingClientRect(); if (x < r.right) return cols[i]; }
    return cols[cols.length - 1];
  };
  var slotAt = function (col, y) { return Math.max(0, Math.min(95, Math.floor((y - col.getBoundingClientRect().top) / SLOT))) };
  var local = function (t) { return new Date(t * 1000).toISOString().slice(0, 16) };
  var post = function (action, fields) {
    var body = new URLSearchParams(fields);
    body.set("back", url);
    fetch(action, { method: "POST", body: body, headers: { "yuka-autosave": "1" }, credentials: "same-origin" })
      .then(function (r) { return r.ok ? r.text() : Promise.reject(r.status) })
      .then(go, function () { location.reload() });
  };
  var drag = null;
  var down = function (e) {
    if (e.button !== 0 || drag) return;
    var t = e.target;
    if (t.closest(".cal-stop, .cal-start")) return;
    var col = t.closest(".cal-col");
    if (!col) return;
    var ev = t.closest(".cal-event");
    if (ev && ev.dataset.editable !== "true") return;
    drag = { ev: ev, col: col, x: e.clientX, y: e.clientY, slot: slotAt(col, e.clientY), moved: false,
             kind: !ev ? "select" : t.closest(".cal-resizer") ? "resize" : "move" };
    if (ev) { drag.start = +ev.dataset.start; drag.end = +ev.dataset.end; drag.height = ev.offsetHeight; }
  };
  // The change of the drag so far: [start, end] of the span, as wall-clock seconds.
  var range = function (drag, e) {
    var col = colAt(e.clientX);
    if (drag.kind === "select") {
      var a = drag.slot, b = slotAt(drag.col, e.clientY), day = +drag.col.dataset.day;
      return { start: day + Math.min(a, b) * STEP, end: day + (Math.max(a, b) + 1) * STEP, col: drag.col, a: Math.min(a, b), b: Math.max(a, b) + 1 };
    }
    var slots = Math.round((e.clientY - drag.y) / SLOT);
    if (drag.kind === "resize") return { start: drag.start, end: Math.max(drag.start + STEP, drag.end + slots * STEP), slots: slots };
    var days = Math.round((+col.dataset.day - +drag.col.dataset.day) / 86400);
    var d = days * 86400 + slots * STEP;
    return { start: drag.start + d, end: drag.end + d, slots: slots, dx: col.getBoundingClientRect().left - drag.col.getBoundingClientRect().left };
  };
  var move = function (e) {
    if (!drag) return;
    if (!drag.moved) {
      if (Math.abs(e.clientX - drag.x) + Math.abs(e.clientY - drag.y) < (drag.kind === "select" ? 20 : 5)) return;
      drag.moved = true;
      if (drag.kind === "select") { drag.mirror = document.createElement("div"); drag.mirror.className = "cal-mirror"; drag.col.appendChild(drag.mirror); }
      else drag.ev.classList.add("dragging");
    }
    e.preventDefault();
    var r = range(drag, e);
    if (drag.kind === "select") { drag.mirror.style.top = r.a * SLOT + "px"; drag.mirror.style.height = (r.b - r.a) * SLOT + "px"; }
    else if (drag.kind === "resize") drag.ev.style.height = Math.max(SLOT, drag.height + r.slots * SLOT) + "px";
    else drag.ev.style.transform = "translate(" + r.dx + "px," + r.slots * SLOT + "px)";
  };
  var swallow = function (e) { e.preventDefault(); e.stopPropagation() };
  var up = function (e) {
    if (!drag) return;
    var d = drag; drag = null;
    if (!d.moved) return;
    scroll.addEventListener("click", swallow, true);
    setTimeout(function () { scroll.removeEventListener("click", swallow, true) }, 0);
    var r = range(d, e);
    if (d.mirror) d.mirror.remove();
    if (d.kind === "select") post("/ui/timespans", { tags: "", start: local(r.start), end: local(r.end) });
    else post("/ui/timespans/" + d.ev.dataset.id, { start: local(r.start), end: local(r.end) });
  };
  var cancel = function () {
    if (!drag) return;
    if (drag.mirror) drag.mirror.remove();
    if (drag.ev) { drag.ev.style.transform = ""; drag.ev.style.height = ""; drag.ev.classList.remove("dragging"); }
    drag = null;
  };
  scroll.addEventListener("pointerdown", down);
  document.addEventListener("pointermove", move);
  document.addEventListener("pointerup", up);
  document.addEventListener("pointercancel", cancel);
  return function () {
    scroll.removeEventListener("scroll", onScroll);
    scroll.removeEventListener("pointerdown", down);
    document.removeEventListener("pointermove", move);
    document.removeEventListener("pointerup", up);
    document.removeEventListener("pointercancel", cancel);
  };
}|}]

(* The drag and resize of the entries of a dashboard in edit mode
   (react-grid-layout's): the card follows the pointer by whole cells of
   the grid, and the new place posts as the entry's position. *)
let dashboard_drag : (string -> unit) -> unit =
  [%mel.raw
    {|function (go) {
  var drag = null;
  var v = function (el, k) { return parseInt(el.style.getPropertyValue("--" + k), 10) };
  document.addEventListener("pointerdown", function (e) {
    var t = e.target, handle = t.closest && t.closest(".glass-drag, .glass-resize");
    if (!handle || e.button !== 0) return;
    var grid = handle.closest(".dash-grid"), card = handle.closest(".dash-card");
    if (!grid || !card) return;
    e.preventDefault();
    var mobile = getComputedStyle(grid).getPropertyValue("--cols").trim() === "4";
    var p = mobile ? "m" : "";
    var cols = mobile ? 4 : 20, r = grid.getBoundingClientRect(), gap = 10;
    var cw = (r.width - 20 - gap * (cols - 1)) / cols + gap;
    drag = { card: card, grid: grid, resize: handle.classList.contains("glass-resize"), x0: e.clientX, y0: e.clientY, cw: cw, rh: 60,
             p: p, cols: cols, start: { x: v(card, p + "x"), y: v(card, p + "y"), w: v(card, p + "w"), h: v(card, p + "h") }, now: null };
    card.classList.add("dragging");
  });
  document.addEventListener("pointermove", function (e) {
    if (!drag) return;
    var dx = Math.round((e.clientX - drag.x0) / drag.cw), dy = Math.round((e.clientY - drag.y0) / drag.rh), s = drag.start, n;
    if (drag.resize) n = { x: s.x, y: s.y, w: Math.max(1, Math.min(drag.cols - s.x + 1, s.w + dx)), h: Math.max(2, s.h + dy) };
    else n = { x: Math.max(1, Math.min(drag.cols - s.w + 1, s.x + dx)), y: Math.max(1, s.y + dy), w: s.w, h: s.h };
    ["x", "y", "w", "h"].forEach(function (k) { drag.card.style.setProperty("--" + drag.p + k, n[k]) });
    drag.now = n;
  });
  document.addEventListener("pointerup", function () {
    if (!drag) return;
    var d = drag; drag = null;
    d.card.classList.remove("dragging");
    if (!d.now) return;
    var body = new URLSearchParams({ view: d.p ? "mobile" : "desktop", x: d.now.x - 1, y: d.now.y - 1, w: d.now.w, h: d.now.h,
                                     back: location.pathname + location.search });
    fetch("/ui/entries/" + d.card.dataset.entry + "/pos", { method: "POST", body: body, headers: { "yuka-autosave": "1" }, credentials: "same-origin" })
      .then(function (r) { return r.ok ? r.text() : Promise.reject(r.status) })
      .then(go, function () { location.reload() });
  });
}|}]

let go url = Yuka.Browser.navigate ~replace:true ~keep_scroll:true ~transition:false url

let () =
  setup ();
  autosave go;
  dashboard_drag go;
  calendar_popup ();
  notes_toggle ();
  Platform.calendar := calendar;
  Platform.now := now;
  Platform.pathname := pathname;
  Platform.every := every;
  Platform.changed := changed;
  Platform.submit := submit;
  Platform.clock_point := clock_point;
  Platform.capture := capture;
  Yuka.render ~islands:Yuka_islands.registry ~transitions:true ()
