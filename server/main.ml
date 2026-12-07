open Library_manager

let () =
  let open Cmdliner in
  let run config = Server.start ~assets:Assets.read config in
  let info =
    Cmd.info App.name ~version:App.version
      ~doc:"A lightweight, self-hosted ebook library server"
  in
  exit (Cmd.eval (Cmd.v info Term.(const run $ Config.term)))
