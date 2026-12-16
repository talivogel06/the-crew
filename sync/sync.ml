open Rules

type request = { meth : string; url : string; body : string option }
type response = { status : int; body : string }
type http = request -> (response -> unit) -> unit
type server = { http : http; url : string }
type snapshot = { room : Game.room; version : string }

type failure =
  | Unreachable
  | Refused
  | Unreadable
  | Missing
  | Too_busy
  | Server_error of int

type outcome =
  | Saved of snapshot
  | Rejected of Game.error * snapshot
  | Failed of failure

(* Firestore documents. The room is stored as JSON text in a single field,
   because Firestore's own format cannot hold lists of lists. *)

let encode room =
  let text s = `Assoc [ ("stringValue", `String s) ] in
  let state = Yojson.Safe.to_string (Game.room_to_yojson room) in
  Yojson.Safe.to_string
    (`Assoc
      [
        ( "fields",
          `Assoc [ ("format", text "ocaml-4"); ("state", text state) ] );
      ])

let parse body = try Some (Yojson.Safe.from_string body) with _ -> None

let rec find path json =
  match (path, json) with
  | [], json -> Some json
  | key :: path, `Assoc fields ->
      Option.bind (List.assoc_opt key fields) (find path)
  | _ :: _, _ -> None

let find_string path json =
  match find path json with Some (`String s) -> Some s | _ -> None

let version body =
  Option.bind (parse body) (find_string [ "updateTime" ])

let decode body =
  let ( let* ) = Option.bind in
  let* json = parse body in
  let* version = find_string [ "updateTime" ] json in
  let* state = find_string [ "fields"; "state"; "stringValue" ] json in
  let* state = parse state in
  let* room = Result.to_option (Game.room_of_yojson state) in
  Some { room; version }

(* Requests *)

let document server code = server.url ^ "/" ^ code

(** Timestamps contain characters such as [:] and [+]. *)
let percent_encode s =
  let safe = function
    | 'A' .. 'Z' | 'a' .. 'z' | '0' .. '9' | '-' | '_' | '.' -> true
    | _ -> false
  in
  String.to_seq s
  |> Seq.map (fun ch ->
         if safe ch then String.make 1 ch
         else Printf.sprintf "%%%02X" (Char.code ch))
  |> List.of_seq |> String.concat ""

let failure_of_status = function
  | 0 -> Unreachable
  | 401 | 403 -> Refused
  | 404 -> Missing
  | status -> Server_error status

let load server code k =
  server.http
    { meth = "GET"; url = document server code; body = None }
    (fun { status; body } ->
      k
        (if status = 200 then Option.to_result ~none:Unreadable (decode body)
         else Error (failure_of_status status)))

type saved = New_version of string | Conflict | Not_saved of failure

let is_conflict { status; body } =
  match status with
  | 409 | 412 -> true
  | 400 ->
      Option.bind (parse body) (find_string [ "error"; "status" ])
      = Some "FAILED_PRECONDITION"
  | _ -> false

let save server code ~precondition room k =
  server.http
    {
      meth = "PATCH";
      url = document server code ^ "?currentDocument." ^ precondition;
      body = Some (encode room);
    }
    (fun response ->
      k
        (if response.status = 200 then
           match version response.body with
           | Some version -> New_version version
           | None -> Not_saved Unreadable
         else if is_conflict response then Conflict
         else Not_saved (failure_of_status response.status)))

let create server code room k =
  save server code ~precondition:"exists=false" room (function
    | New_version version -> k (Ok { room; version })
    | Conflict -> k (Error Too_busy)
    | Not_saved failure -> k (Error failure))

let submit server code snapshot action k =
  let rec attempt remaining snapshot =
    match Game.apply snapshot.room action with
    | Error error -> k (Rejected (error, snapshot))
    | Ok room ->
        let precondition = "updateTime=" ^ percent_encode snapshot.version in
        save server code ~precondition room (function
          | New_version version -> k (Saved { room; version })
          | Not_saved failure -> k (Failed failure)
          | Conflict when remaining = 0 -> k (Failed Too_busy)
          | Conflict ->
              load server code (function
                | Ok latest -> attempt (remaining - 1) latest
                | Error failure -> k (Failed failure)))
  in
  attempt 5 snapshot

let join server code ~rename player k =
  load server code (function
    | Error failure -> k (Failed failure)
    | Ok snapshot when List.mem player snapshot.room.crew -> k (Saved snapshot)
    | Ok snapshot when Game.seat_of snapshot.room player.Game.id <> None ->
        if rename then submit server code snapshot (Game.Rename player) k
        else k (Saved snapshot)
    | Ok snapshot -> submit server code snapshot (Game.Join player) k)
