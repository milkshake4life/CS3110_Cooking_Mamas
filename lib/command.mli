(** Parsing what the player types at the shop prompt. *)

type t =
  | Buy of string  (** [buy <item>]: the item name, trimmed *)
  | Upgrade of string  (** [upgrade <recipe>]: the recipe name, trimmed *)
  | Train of int
      (** [train <number>]: the worker's 0-based index. The player types the
          1-based number shown in the shop, so [train 1] is [Train 0]. *)
  | Fire of int
      (** [fire <number>]: the worker's 0-based index, numbered like [Train] *)
  | Sell of string  (** [sell <room or perk>]: the name, trimmed *)
  | Price of string * int
      (** [price <dish> <amount>]: the dish's name, trimmed, and the new price.
          The amount is the last word, so dish names may contain spaces. *)
  | Status
  | Save  (** [save]: save the game to [save_file] *)
  | Load  (** [load]: replace the game with the one in [save_file] *)
  | Help
  | Next
  | Quit
  | Invalid of string  (** anything else, with a message for the player *)

val save_file : string
(** The file [save] writes and [load] reads: ["cooking_mamas_save.txt"] in the
    folder the game is run from. *)

val parse_choice : count:int -> string -> int option
(** [parse_choice ~count line] is the 0-based index of the choice the player
    typed in answer to an event with [count] numbered choices (shown from 1), or
    [None] if [line] isn't a number from 1 to [count]. Surrounding whitespace is
    ignored. Example: [parse_choice ~count:2 " 2 "] is [Some 1]. *)

val parse : string -> t
(** [parse line] is the command in [line]. The command word ignores case and
    surrounding whitespace, and the rest of the line is its argument. Examples:
    [parse "  BUY  Ramen "] is [Buy "Ramen"]; [parse "train 2"] is [Train 1];
    [parse "fire 1"] is [Fire 0]; [parse "train 0"], [parse "buy"], and
    [parse "dance"] are [Invalid _]. *)
