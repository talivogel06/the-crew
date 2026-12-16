(** The browser side: network requests, timers, and the saved player id.
    Everything else is in [app], where it can be tested without a browser. *)

open Js_browser

let http (request : Sync.request) k =
  let xhr = XHR.create () in
  XHR.open_ xhr request.meth request.url;
  Ojs.set_prop_ascii (XHR.t_to_js xhr) "timeout" (Ojs.int_to_js 10_000);
  XHR.set_onreadystatechange xhr (fun () ->
      match XHR.ready_state xhr with
      | Done ->
          (* The status is 0 after a timeout or a lost connection. *)
          k { Sync.status = XHR.status xhr; body = XHR.response_text xhr }
      | _ -> ());
  match request.body with
  | None -> XHR.send xhr Ojs.null
  | Some body ->
      XHR.set_request_header xhr "Content-Type" "application/json";
      XHR.send xhr (Ojs.string_to_js body)

let handle server =
  let f : type msg. msg Vdom_blit.Cmd.ctx -> msg Vdom.Cmd.t -> bool =
   fun ctx cmd ->
    let send = Vdom_blit.Cmd.send_msg ctx in
    match cmd with
    | App.State.With_server f ->
        f server send;
        true
    | App.State.After (ms, msg) ->
        ignore (Window.set_timeout window (fun () -> send msg) ms);
        true
    | App.State.Random f ->
        send (f (Random.bits ()));
        true
    | _ -> false
  in
  Vdom_blit.cmd { f }

(** The same id on every visit, so that players can come back to a room. *)
let player_id () =
  let key = "crew_pid" in
  let storage = Window.local_storage window in
  let saved = Option.bind storage (fun s -> Storage.get_item s key) in
  match saved with
  | Some id -> id
  | None ->
      let id = Printf.sprintf "p_%08x%08x" (Random.bits ()) (Random.bits ()) in
      Option.iter (fun s -> Storage.set_item s key id) storage;
      id

(** Set in index.html. *)
let database_url () =
  let meta = Document.query_selector document "meta[name=crew-database]" in
  Element.get_attribute meta "content"

let () =
  Random.self_init ();
  let url = database_url () in
  let server = { Sync.http; url } in
  (* The test server swaps in an address of its own. *)
  let testing = not (String.starts_with ~prefix:"https://" url) in
  let app = App.View.app ~testing (player_id ()) in
  let running = Vdom_blit.run ~env:(handle server) app in
  Element.append_child (Document.body document) (Vdom_blit.dom running)
