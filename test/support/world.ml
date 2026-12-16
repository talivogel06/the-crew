(** Several players, a pretend Firestore, and a network between them that
    delivers messages in any order we like. *)

open App

type document = { body : string; updated : int }

type t = {
  rng : Random.State.t;
  documents : (string, document) Hashtbl.t;
  mutable clock : int;
  mutable in_flight : (unit -> unit) list;  (** Undelivered requests/replies. *)
  mutable refuse : bool;  (** Security rules say no. *)
}

type client = {
  world : t;
  mutable model : State.model;
  mutable timers : State.msg list;
  mutable online : bool;
  mutable lose_replies : bool;  (** Requests arrive, but replies don't. *)
}

let create seed =
  {
    rng = Random.State.make [| seed |];
    documents = Hashtbl.create 1;
    clock = 0;
    in_flight = [];
    refuse = false;
  }

(* The pretend Firestore *)

let version n = Printf.sprintf "2026-12-15T20:00:00.%06dZ" n

let reply status json : Sync.response =
  { status; body = Yojson.Safe.to_string json }

let error status name =
  reply status (`Assoc [ ("error", `Assoc [ ("status", `String name) ]) ])

let found { body; updated } =
  let fields =
    match Yojson.Safe.from_string body with `Assoc f -> f | _ -> []
  in
  reply 200 (`Assoc (("updateTime", `String (version updated)) :: fields))

let unescape = Str.global_replace (Str.regexp_string "%3A") ":"

let serve world (request : Sync.request) =
  let path, query =
    match String.split_on_char '?' request.url with
    | [ path; query ] -> (path, unescape query)
    | _ -> (request.url, "")
  in
  let existing = Hashtbl.find_opt world.documents path in
  let write body =
    world.clock <- world.clock + 1;
    let document = { body; updated = world.clock } in
    Hashtbl.replace world.documents path document;
    found document
  in
  match (request.meth, request.body, existing) with
  | _ when world.refuse -> error 403 "PERMISSION_DENIED"
  | "GET", _, Some document -> found document
  | "GET", _, None -> error 404 "NOT_FOUND"
  | "PATCH", Some body, None when query = "currentDocument.exists=false" ->
      write body
  | "PATCH", Some _, Some _ when query = "currentDocument.exists=false" ->
      error 409 "ALREADY_EXISTS"
  | "PATCH", Some body, Some { updated; _ } ->
      if query = "currentDocument.updateTime=" ^ version updated then write body
      else error 400 "FAILED_PRECONDITION"
  | "PATCH", Some _, None -> error 404 "NOT_FOUND"
  | _ -> error 400 "INVALID_ARGUMENT"

let later world f = world.in_flight <- f :: world.in_flight
let unreachable : Sync.response = { status = 0; body = "" }

let server client : Sync.server =
  let world = client.world in
  let http request k =
    later world (fun () ->
        if not client.online then k unreachable
        else
          let response = serve world request in
          let response = if client.lose_replies then unreachable else response in
          later world (fun () -> k response))
  in
  { http; url = "test/rooms" }

(* Clients *)

let rec send client msg =
  let model, cmd = State.update client.model msg in
  client.model <- model;
  run client cmd

and run client : State.msg Vdom.Cmd.t -> unit = function
  | Vdom.Cmd.Batch cmds -> List.iter (run client) cmds
  | Vdom.Cmd.Echo msg -> send client msg
  | State.With_server f -> f (server client) (send client)
  | State.After (_, msg) -> client.timers <- client.timers @ [ msg ]
  | State.Random f -> send client (f (Random.State.bits client.world.rng))
  | _ -> failwith "unknown command"

let client world id =
  let model, _ = State.init ~testing:true id in
  { world; model; timers = []; online = true; lose_replies = false }

let page client = View.view client.model

(* Time passing *)

(** Take a random item out of a list. *)
let draw rng list =
  let i = Random.State.int rng (List.length list) in
  (List.nth list i, List.filteri (fun j _ -> j <> i) list)

let deliver_one world =
  if world.in_flight <> [] then (
    let f, rest = draw world.rng world.in_flight in
    world.in_flight <- rest;
    f ())

let rec deliver_all world =
  if world.in_flight <> [] then (
    deliver_one world;
    deliver_all world)

let fire_timers client =
  let timers = client.timers in
  client.timers <- [];
  List.iter (send client) timers

(** Let everything finish and everyone catch up. *)
let settle world clients =
  for _ = 1 to 3 do
    deliver_all world;
    List.iter fire_timers clients
  done;
  deliver_all world
