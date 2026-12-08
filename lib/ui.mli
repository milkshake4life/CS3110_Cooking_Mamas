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
(** [format_game_over state] is the end-of-game summary: why the game ended (all
    days played, or bankruptcy), final cash, the value of items owned, the final
    score ([Shop.score]), and reputation. *)

val format_event : Events.event -> string
(** [format_event e] formats [e] for the start of a day: its name and
    description, then what happens, or a numbered list of choices (from 1) when
    the player must choose. *)

val difficulty_prompt : string
(** [difficulty_prompt] asks the player to pick a difficulty. *)

val choice_help : int -> string
(** [choice_help count] asks for a choice number again, e.g.
    ["Enter a number from 1 to 2."]. *)

val format_high_score : score:int -> previous:int option -> string
(** [format_high_score ~score ~previous] announces how this game's final [score]
    compares with the high score [previous] before it: a new high score if
    [High_score.is_new_best score previous], otherwise the standing high score.
*)

val help : string
(** [help] lists the commands accepted at the shop prompt. *)
