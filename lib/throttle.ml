(* In-memory login throttling, keyed by client IP: after [max_failures] failed
   attempts within [window] seconds, further attempts are refused until the
   window ends. Good enough for a single-admin server; resets on restart. *)

let max_failures = 5
let window = 15. *. 60.

(* Overridable for tests. *)
let clock = ref Unix.gettimeofday

type entry = { mutable failures : int; mutable started : float }

let table : (string, entry) Hashtbl.t = Hashtbl.create 16

let prune now =
  if Hashtbl.length table > 1024 then
    Hashtbl.filter_map_inplace
      (fun _ e -> if now -. e.started > window then None else Some e)
      table

let live key =
  let now = !clock () in
  match Hashtbl.find_opt table key with
  | Some e when now -. e.started > window ->
      Hashtbl.remove table key;
      None
  | e -> e

(* Seconds until the client may try again, if it's currently locked out. *)
let retry_after key =
  match live key with
  | Some e when e.failures >= max_failures ->
      Some (max 1 (int_of_float (ceil (e.started +. window -. !clock ()))))
  | _ -> None

let record_failure key =
  let now = !clock () in
  prune now;
  match live key with
  | Some e -> e.failures <- e.failures + 1
  | None -> Hashtbl.replace table key { failures = 1; started = now }

let reset key = Hashtbl.remove table key
let clear () = Hashtbl.reset table

(* Dream reports the client as "<address>:<port>". Throttle by address only:
   "203.0.113.7:51234" -> "203.0.113.7", "[2001:db8::1]:443" -> "[2001:db8::1]" *)
let client_key request =
  let client = Dream.client request in
  match String.rindex_opt client ':' with
  | Some i when i > 0 && i < String.length client - 1 ->
      let port = String.sub client (i + 1) (String.length client - i - 1) in
      if String.for_all (fun c -> c >= '0' && c <= '9') port then
        String.sub client 0 i
      else client
  | _ -> client
