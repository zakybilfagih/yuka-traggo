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
      Router.redirect ~path:"/" ~to_:(Temporary "/timesheet/list");
      Router.group ~path:"/" ~loader:Loaders.session ~layout:shell ~search:{ alert = optional string }
        [
          Router.route Timesheet_list ~path:"/timesheet/list" ~page:timesheet_list;
          Router.route Timesheet_calendar ~path:"/timesheet/calendar" ~page:timesheet_calendar;
          Router.route Dashboards ~path:"/dashboards" ~page:dashboards;
          Router.route Tags ~path:"/user/tags" ~page:tags;
          Router.route Devices ~path:"/user/devices" ~page:devices;
          Router.route Settings ~path:"/user/settings" ~page:settings;
          Router.route Users ~path:"/admin/users" ~page:users ~guard:Loaders.admin;
        ];
    ]
