open Pages

let security =
  [
    ("x-content-type-options", "nosniff");
    ("x-frame-options", "DENY");
    ("referrer-policy", "same-origin");
  ]

(* Traggo's paths (ui/src/Router.tsx), without its #: the pages render on
   the server. *)
let routes =
  Router.make ~not_found ~error:error_page ~headers:security ~cache:no_store
    [
      Router.route Login ~path:"/user/login" ~page:login ~loader:Loaders.signed_out ~search:{ failed = optional bool };
      Router.post Login_post ~path:"/ui/login" ~handler:Handlers.login;
      Router.post Logout ~path:"/ui/logout" ~handler:Handlers.logout;
      Router.post Span_create ~path:"/ui/timespans" ~handler:Handlers.span_create;
      Router.post Span_update ~path:"/ui/timespans/:id<int>" ~handler:Handlers.span_update;
      Router.post Entry_pos ~path:"/ui/entries/:id<int>/pos" ~handler:Handlers.entry_pos;
      Router.redirect ~path:"/" ~to_:(Temporary "/timesheet/list");
      Router.group ~path:"/" ~loader:Loaders.session ~layout:shell ~search:{ alert = optional string }
        [
          Router.route Timesheet_list ~path:"/timesheet/list" ~page:timesheet_list ~loader:Loaders.timesheet
            ~search:{ pages = default int 1; manual = optional bool; notes = optional int; prefill = optional string };
          Router.route Timesheet_calendar ~path:"/timesheet/calendar" ~page:timesheet_calendar ~loader:Loaders.calendar
            ~search:{ view = optional string; date = optional string; span = optional int };
          Router.route Dashboards ~path:"/dashboards" ~page:Pages.dashboards ~loader:Loaders.dashboards ~search:{ edit = optional int };
          Router.route Dashboard_new ~path:"/dashboards/new" ~page:dashboard_new ?overlay:dashboard_new_dialog;
          Router.route Dashboard_remove ~path:"/dashboards/:id<int>/delete" ~page:dashboard_remove ?overlay:dashboard_remove_dialog
            ~loader:Loaders.dashboard_of;
          Router.route Dashboard ~path:"/dashboard/:id<int>" ~page:dashboard_page ~loader:Loaders.dashboard
            ~search:{ edit = optional bool; mobile = optional bool; confirm = optional int };
          Router.route Entry_new ~path:"/dashboard/:id<int>/entries/new" ~page:entry_new ?overlay:entry_new_dialog ~loader:Loaders.entry_form_new
            ~search:{ mobile = optional bool };
          Router.route Entry_edit ~path:"/dashboard/:id<int>/entries/:entry<int>" ~page:entry_edit ?overlay:entry_edit_dialog
            ~loader:Loaders.entry_form_edit ~search:{ mobile = optional bool };
          Router.route Tags ~path:"/user/tags" ~page:Pages.tags ~loader:Loaders.tags ~search:{ edit = optional string };
          Router.route Tag_new ~path:"/user/tags/new" ~page:tag_new ?overlay:tag_new_dialog
            ~search:{ key = optional string; back = optional string };
          Router.route Tag_remove ~path:"/user/tags/:key<string>/delete" ~page:tag_remove ?overlay:tag_remove_dialog
            ~loader:Loaders.tag;
          Router.route Devices ~path:"/user/devices" ~page:Pages.devices ~loader:Loaders.devices
            ~search:{ edit = optional int; reveal = optional string };
          Router.route Device_new ~path:"/user/devices/new" ~page:device_new ?overlay:device_new_dialog;
          Router.route Settings ~path:"/user/settings" ~page:settings_page ~search:{ changed = optional string };
          Router.group ~path:"/admin" ~guard:Loaders.admin
            [
              Router.route Users ~path:"/users" ~page:Pages.users ~loader:Loaders.users ~search:{ edit = optional int };
              Router.route User_new ~path:"/users/new" ~page:user_new ?overlay:user_new_dialog;
              Router.route User_remove ~path:"/users/:id<int>/delete" ~page:user_remove ?overlay:user_remove_dialog
                ~loader:Loaders.user;
            ];
        ];
    ]
