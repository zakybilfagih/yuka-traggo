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
      Router.post Device_create ~path:"/ui/devices" ~handler:Handlers.device_create;
      Router.post Device_update ~path:"/ui/devices/:id<int>" ~handler:Handlers.device_update;
      Router.post Device_delete ~path:"/ui/devices/:id<int>/delete" ~handler:Handlers.device_delete;
      Router.post User_create ~path:"/ui/users" ~handler:Handlers.user_create;
      Router.post User_update ~path:"/ui/users/:id<int>" ~handler:Handlers.user_update;
      Router.post User_delete ~path:"/ui/users/:id<int>/delete" ~handler:Handlers.user_delete;
      Router.redirect ~path:"/" ~to_:(Temporary "/timesheet/list");
      Router.group ~path:"/" ~loader:Loaders.session ~layout:shell ~search:{ alert = optional string }
        [
          Router.route Timesheet_list ~path:"/timesheet/list" ~page:timesheet_list;
          Router.route Timesheet_calendar ~path:"/timesheet/calendar" ~page:timesheet_calendar;
          Router.route Dashboards ~path:"/dashboards" ~page:dashboards;
          Router.route Tags ~path:"/user/tags" ~page:tags;
          Router.route Devices ~path:"/user/devices" ~page:Pages.devices ~loader:Loaders.devices
            ~search:{ edit = optional int; reveal = optional string };
          Router.route Device_new ~path:"/user/devices/new" ~page:device_new ?overlay:device_new_dialog;
          Router.route Settings ~path:"/user/settings" ~page:settings;
          Router.group ~path:"/admin" ~guard:Loaders.admin
            [
              Router.route Users ~path:"/users" ~page:Pages.users ~loader:Loaders.users ~search:{ edit = optional int };
              Router.route User_new ~path:"/users/new" ~page:user_new ?overlay:user_new_dialog;
              Router.route User_remove ~path:"/users/:id<int>/delete" ~page:user_remove ?overlay:user_remove_dialog
                ~loader:Loaders.user;
            ];
        ];
    ]
