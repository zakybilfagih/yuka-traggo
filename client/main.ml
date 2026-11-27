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

(* The time span cards save on each change, as Traggo's: the form posts in
   the background with the header yuka-autosave, and the server answers the
   page to go to. Only an answer other than the list itself (an error, the
   page to create a tag, or the calendar, which shows the change) is
   followed, as a client navigation. *)
let autosave : (string -> unit) -> unit =
  [%mel.raw
    {|function (go) {
  document.addEventListener("change", function (e) {
    var t = e.target, f = t && (t.form || (t.closest && t.closest("form")));
    if (!f || !f.classList.contains("autosave")) return;
    var body = new URLSearchParams(new FormData(f));
    fetch(f.action, { method: "POST", body: body, headers: { "yuka-autosave": "1" }, credentials: "same-origin" })
      .then(function (r) { return r.ok ? r.text() : Promise.reject(r.status) })
      .then(function (to) { if (to !== location.pathname) go(to) }, function () { location.reload() });
  });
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

let go url = Yuka.Browser.navigate ~replace:true ~keep_scroll:true url

let () =
  setup ();
  autosave go;
  Platform.calendar := calendar;
  Platform.now := now;
  Platform.every := every;
  Platform.changed := changed;
  Yuka.render ~islands:Yuka_islands.registry ~transitions:true ()
