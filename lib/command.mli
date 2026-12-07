(** Parsing what the player types at the shop prompt. *)

type t =
  | Buy of string  (** [buy <item>]: the item name, trimmed *)
  | Upgrade of string  (** [upgrade <recipe>]: the recipe name, trimmed *)
  | Train of int
      (** [train <number>]: the worker's 0-based index. The player types the
          1-based number shown in the shop, so [train 1] is [Train 0]. *)
  | Status
  | Help
  | Next
  | Quit
  | Invalid of string  (** anything else, with a message for the player *)

val parse : string -> t
(** [parse line] is the command in [line]. The command word ignores case and
    surrounding whitespace, and the rest of the line is its argument. Examples:
    [parse "  BUY  Ramen "] is [Buy "Ramen"]; [parse "train 2"] is [Train 1];
    [parse "train 0"], [parse "buy"], and [parse "dance"] are [Invalid _]. *)
