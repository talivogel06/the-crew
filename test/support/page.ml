(** Reads and clicks on a page the way a player would, without a browser. *)

open Vdom

(** Runs an event decoder against a pretend event. [input] is what was typed or
    selected; details such as the mouse position are zero. *)
let rec decode : type a. input:string -> a Decoder.t -> a =
 fun ~input decoder ->
  match decoder with
  | Field (_, d) -> decode ~input d
  | Method (_, _, d) -> decode ~input d
  | Bind (f, d) -> decode ~input (f (decode ~input d))
  | Const x -> x
  | Factor f -> fun x -> Ok (decode ~input (f x))
  | String -> input
  | Int -> Option.value (int_of_string_opt input) ~default:0
  | Float -> 0.
  | Bool -> input = "true"
  | Object -> failwith "no object in a pretend event"
  | List _ -> []
  | Fail message -> failwith message
  | Try d -> ( try Some (decode ~input d) with Failure _ -> None)

let message event ~input attributes =
  List.find_map
    (function
      | Handler (Decoder { event_type; decoder; map }) when event_type = event
        ->
          map (decode ~input decoder).msg
      | _ -> None)
    attributes

type 'msg node = {
  tag : string;
  attributes : 'msg attribute list;
  text : string;  (** Including the text of everything inside. *)
}

(** Every element on the page, with parents before children. *)
let rec nodes : 'msg. 'msg vdom -> 'msg node list * string = function
  | Text { txt; _ } -> ([], txt)
  | Fragment { children; _ } -> all children
  | Element { tag; attributes; children; _ } ->
      let inside, text = all children in
      ({ tag; attributes; text } :: inside, text)
  | Map _ | Memo _ | Custom _ -> failwith "not used by this app"

and all : 'msg. 'msg vdom list -> 'msg node list * string =
 fun children ->
  let parts = List.map nodes children in
  (List.concat_map fst parts, String.concat "" (List.map snd parts))

let text page = snd (nodes page)

let has_class name node =
  List.exists
    (function
      | Property ("className", String classes) ->
          List.mem name (String.split_on_char ' ' classes)
      | _ -> false)
    node.attributes

let is_disabled node =
  List.exists
    (function Property ("disabled", Bool b) -> b | _ -> false)
    node.attributes

let click node = message "click" ~input:"" node.attributes

(** What clicking this button does, unless it is missing or greyed out. *)
let button page label =
  fst (nodes page)
  |> List.find_opt (fun n ->
         n.tag = "button" && n.text = label && not (is_disabled n))
  |> Fun.flip Option.bind click

let buttons_starting page prefix =
  fst (nodes page)
  |> List.filter (fun n ->
         n.tag = "button"
         && String.starts_with ~prefix n.text
         && not (is_disabled n))
  |> List.filter_map click

let cards page = List.filter (has_class "playing-card") (fst (nodes page))
let clickable_cards page = List.filter_map click (cards page)

let unselected_cards page =
  cards page
  |> List.filter (fun n -> not (has_class "selected" n))
  |> List.filter_map click

(** Answers to a question that aren't cards, such as numbers and colors. *)
let options page =
  fst (nodes page)
  |> List.filter (has_class "option")
  |> List.filter_map click

(** What typing this into the first text box does. *)
let typing page input =
  fst (nodes page)
  |> List.find (fun n -> n.tag = "input")
  |> fun n -> Option.get (message "input" ~input n.attributes)
