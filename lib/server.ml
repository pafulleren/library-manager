(* Startup: directories, session secret, migrations. *)

let ensure_dir path =
  let rec go path =
    if not (Sys.file_exists path) then (
      go (Filename.dirname path);
      Unix.mkdir path 0o750)
  in
  go path

(* A random secret used to encrypt session cookies. Persisted so that
   sessions survive restarts. *)
let load_or_create_secret path =
  if Sys.file_exists path then
    In_channel.with_open_bin path In_channel.input_all |> String.trim
  else
    let secret = Dream.to_base64url (Dream.random 32) in
    Out_channel.with_open_gen
      [ Open_wronly; Open_creat; Open_excl; Open_binary ]
      0o600 path
      (fun oc -> Out_channel.output_string oc secret);
    secret

let migrate database_path =
  Lwt_main.run
    (Db.with_connection database_path (fun db ->
         Lwt.map
           (fun applied ->
             List.iter
               (fun v -> Printf.printf "Applied database migration %d\n%!" v)
               applied)
           (Migrations.run db)))

let start ~assets (config : Config.t) =
  ensure_dir config.data_dir;
  ensure_dir config.library_dir;
  let covers_dir = Config.covers_dir config in
  ensure_dir covers_dir;
  let secret = load_or_create_secret (Config.secret_path config) in
  let database_path = Config.database_path config in
  migrate database_path;
  let coordinator = Library.Coordinator.create () in
  (* Kick off an initial background scan once the event loop starts. *)
  Lwt.async (fun () ->
      Lwt.catch
        (fun () ->
          let with_db f = Db.with_connection database_path f in
          Lwt.map ignore
            (Library.Coordinator.run coordinator ~with_db
               ~library_dir:config.library_dir ~covers_dir ()))
        (fun exn ->
          Printf.eprintf "Startup scan failed: %s\n%!" (Printexc.to_string exn);
          Lwt.return_unit));
  Dream.run ~interface:config.host ~port:config.port
    (Web.app ~library_dir:config.library_dir ~covers_dir ~coordinator
       ~staleness_seconds:config.scan_staleness ?hardcover_token:config.hardcover_token ~assets
       ~secret ~database_path)
