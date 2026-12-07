(* SQLite access helpers. *)

open Caqti_request.Infix

let uri path = Uri.make ~scheme:"sqlite3" ~path ()

(* Raise on Caqti errors. Database errors are bugs or broken installs, not
   something request handlers can recover from. *)
let or_fail promise = Lwt.bind promise Caqti_lwt.or_fail

let journal_mode = (Caqti_type.unit ->! Caqti_type.string) "PRAGMA journal_mode = WAL"
let foreign_keys = (Caqti_type.unit ->. Caqti_type.unit) "PRAGMA foreign_keys = ON"
let synchronous = (Caqti_type.unit ->. Caqti_type.unit) "PRAGMA synchronous = NORMAL"
let busy_timeout = (Caqti_type.unit ->? Caqti_type.int) "PRAGMA busy_timeout = 5000"

(* Per-connection settings. Run on every new connection. *)
let configure (module C : Caqti_lwt.CONNECTION) =
  let open Lwt.Syntax in
  let* _ = or_fail (C.find journal_mode ()) in
  let* () = or_fail (C.exec foreign_keys ()) in
  let* () = or_fail (C.exec synchronous ()) in
  let* _ = or_fail (C.find_opt busy_timeout ()) in
  Lwt.return_unit

let with_connection path f =
  let open Lwt.Syntax in
  let* db = or_fail (Caqti_lwt_unix.connect (uri path)) in
  let (module C : Caqti_lwt.CONNECTION) = db in
  Lwt.finalize
    (fun () ->
      let* () = configure db in
      f db)
    (fun () -> C.disconnect ())

let ping_query = (Caqti_type.unit ->! Caqti_type.int) "SELECT 1"

let ping (module C : Caqti_lwt.CONNECTION) =
  Lwt.map (function Ok 1 -> true | _ -> false) (C.find ping_query ())
