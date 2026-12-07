(** Text displayed by the terminal game. *)

val format_report : Simulation.day_report -> State.t -> string
(** [format_report report state] formats the completed day and the cash balance
    after applying its profit. *)

val format_shop : State.t -> string
(** [format_shop state] formats the catalog and the available upgrades and
    training options. *)

val format_status : State.t -> string
(** [format_status state] formats the current restaurant and its finances. *)

val help : string
(** [help] lists the commands accepted at the shop prompt. *)
