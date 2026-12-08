(** The best final score, kept in a file between games. *)

val file : string
(** The file the game keeps its high score in: ["cooking_mamas_high_score.txt"]
    in the folder the game is run from. *)

val read : string -> int option
(** [read path] is the high score saved in the file [path], or [None] if the
    file is missing or doesn't hold a single whole number (surrounding
    whitespace is ignored). *)

val write : string -> int -> (unit, string) result
(** [write path score] saves [score] as the high score in the file [path],
    replacing it. It is [Error msg] if the file can't be written. *)

val is_new_best : int -> int option -> bool
(** [is_new_best score previous] is whether [score] should replace the high
    score [previous]: always when there is none, otherwise only when [score] is
    strictly higher. *)

val record : string -> int -> (int option, string) result
(** [record path score] reads the high score in [path], saves [score] there if
    [is_new_best score previous], and returns [previous] (the high score before
    this game). It is [Error msg] if a new best can't be written. *)
