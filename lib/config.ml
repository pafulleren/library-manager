(* Runtime configuration: command-line flags, each with an environment
   variable fallback (handy for containers). *)

type t = {
  host : string;
  port : int;
  data_dir : string;
  library_dir : string;
  scan_staleness : int;
  hardcover_token : string option;
}

let absolute path =
  if Filename.is_relative path then Filename.concat (Sys.getcwd ()) path
  else path

let term =
  let open Cmdliner in
  let env name = Cmd.Env.info (App.env_prefix ^ name) in
  let host =
    Arg.(
      value
      & opt string "127.0.0.1"
      & info [ "host" ] ~env:(env "HOST") ~docv:"ADDRESS"
          ~doc:"Address to listen on. Use 0.0.0.0 to listen on all interfaces.")
  in
  let port =
    Arg.(
      value & opt int 8080
      & info [ "port" ] ~env:(env "PORT") ~docv:"PORT" ~doc:"Port to listen on.")
  in
  let data_dir =
    Arg.(
      value & opt string "data"
      & info [ "data-dir" ] ~env:(env "DATA_DIR") ~docv:"DIR"
          ~doc:"Directory for the database, covers and the session secret.")
  in
  let library_dir =
    Arg.(
      value & opt string "library"
      & info [ "library-dir" ] ~env:(env "LIBRARY_DIR") ~docv:"DIR"
          ~doc:"Directory containing your ebook files.")
  in
  let scan_staleness =
    Arg.(
      value & opt int 120
      & info [ "scan-staleness" ] ~env:(env "SCAN_STALENESS") ~docv:"SECONDS"
          ~doc:"Minimum seconds between automatic scans of the same folder.")
  in
  let hardcover_token =
    Arg.(
      value & opt (some string) None
      & info [ "hardcover-token" ] ~env:(env "HARDCOVER_TOKEN") ~docv:"TOKEN"
          ~doc:"Optional Hardcover API token for ISBN and title metadata lookups.")
  in
  let make host port data_dir library_dir scan_staleness hardcover_token =
    let hardcover_token =
      match hardcover_token with
      | Some s when String.trim s <> "" -> Some (String.trim s)
      | _ -> None
    in
    {
      host;
      port;
      data_dir = absolute data_dir;
      library_dir = absolute library_dir;
      scan_staleness = max 0 scan_staleness;
      hardcover_token;
    }
  in
  Term.(const make $ host $ port $ data_dir $ library_dir $ scan_staleness $ hardcover_token)

let database_path t = Filename.concat t.data_dir "library.db"
let secret_path t = Filename.concat t.data_dir "secret"
let covers_dir t = Filename.concat t.data_dir "covers"
