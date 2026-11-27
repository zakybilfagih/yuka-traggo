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
   page to go to. Only an answer other than the list itself (an error, or
   the page to create a tag) is followed. *)
let autosave : unit -> unit =
  [%mel.raw
    {|function () {
  document.addEventListener("change", function (e) {
    var t = e.target, f = t && (t.form || (t.closest && t.closest("form")));
    if (!f || !f.classList.contains("autosave")) return;
    var body = new URLSearchParams(new FormData(f));
    fetch(f.action, { method: "POST", body: body, headers: { "yuka-autosave": "1" }, credentials: "same-origin" })
      .then(function (r) { return r.ok ? r.text() : Promise.reject(r.status) })
      .then(function (to) { if (to !== location.pathname) location.assign(to) }, function () { location.reload() });
  });
}|}]

let () =
  setup ();
  autosave ();
  Platform.now := now;
  Platform.every := every;
  Platform.changed := changed;
  Yuka.render ~islands:Yuka_islands.registry ~transitions:true ()
