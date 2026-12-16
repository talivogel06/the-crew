(** The kinds of space on a stage's path. The one that the crew is standing on
    sets the special rule for the round. *)

type t =
  | Train  (** No special rule. *)
  | On_foot  (** Must take the easier task. *)
  | Paragliding
      (** Everyone sets a card aside for the final trick. No communication. *)
  | Skis  (** After a trick with Blue 7, everyone passes their hand left. *)
  | Scooter  (** The holder of Blue 1 swaps a card before the first trick. *)
  | Bicycle  (** No communicating while holding a bicycle card. *)
  | Helicopter  (** After a trick with a helicopter, pass one card left. *)
  | Fog of int  (** Deal this many each, then draw one after each trick. *)
  | Storm  (** Flip a token to find out whether you may communicate. *)
  | Donkey  (** The time marker moves two spaces. *)
  | Jeep  (** After trick 3, pool two cards each, shuffle, and redeal. *)
  | Machetes  (** Fails if a trick with a machete adds up to 15 or 16. *)
  | Dog_sled  (** One player steers, and may lead any trick. *)
  | Cable_car  (** If the task fails, back to the first cable car. *)
  | Ice  (** If the task fails, one space back. *)
  | Cracked_ice  (** If the task succeeds, backwards instead of forwards. *)
[@@deriving eq, show { with_path = false }, yojson]

let all ~fog =
  [
    Train; On_foot; Paragliding; Skis; Scooter; Bicycle; Helicopter; Fog fog;
    Storm; Donkey; Jeep; Machetes; Dog_sled; Cable_car; Ice; Cracked_ice;
  ]
