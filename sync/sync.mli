(** Sharing a room through Firestore.

    Every save says which version of the room it was based on, and Firestore
    refuses it if someone else saved first. {!submit} then loads their version
    and applies the action to that instead, so no one's move is overwritten. *)

open Rules

type request = { meth : string; url : string; body : string option }

type response = { status : int; body : string }
(** Status 0 means that the server could not be reached. *)

type http = request -> (response -> unit) -> unit
(** Performs a request and later calls back with the response. *)

type server = { http : http; url : string  (** The Firestore collection. *) }

type snapshot = { room : Game.room; version : string }
(** A room as the server has it. The version is Firestore's, and is opaque. *)

type failure =
  | Unreachable
  | Refused  (** The database's security rules said no. *)
  | Unreadable  (** Not a room that this version of the game can open. *)
  | Missing
  | Too_busy  (** Someone else kept saving first. *)
  | Server_error of int

type outcome =
  | Saved of snapshot
  | Rejected of Game.error * snapshot
      (** Not allowed by the rules, given the latest version of the room. *)
  | Failed of failure

val create :
  server -> string -> Game.room -> ((snapshot, failure) result -> unit) -> unit

val load : server -> string -> ((snapshot, failure) result -> unit) -> unit

val submit :
  server -> string -> snapshot -> Game.action -> (outcome -> unit) -> unit

val join :
  server -> string -> rename:bool -> Game.player -> (outcome -> unit) -> unit
(** Join a room, or return to it if this player is already in the crew. With
    [rename], a returning player gets the name given here. *)
