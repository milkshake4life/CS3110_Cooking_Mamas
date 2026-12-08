(** Text displayed by the terminal game. *)

val dollars : int -> string
(** [dollars n] is [n] as money: ["$45"], or ["-$50"] when negative. *)

val format_report : Simulation.day_report -> State.t -> string
(** [format_report report state] formats the completed day and the cash balance
    after applying its profit. *)

val format_shop : State.t -> string
(** [format_shop state] formats the catalog and the available upgrades and
    training options. *)

val format_status : State.t -> string
(** [format_status state] formats the current restaurant and its finances. *)

val format_game_over : State.t -> string
(** [format_game_over state] is the end-of-game summary: why the game ended
    (all days played, or bankruptcy), final cash, the value of items owned, the
    final score ([Shop.score]), and reputation. *)

val help : string
(** [help] lists the commands accepted at the shop prompt. *)
