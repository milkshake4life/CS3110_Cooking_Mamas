(** Core game types and the overall game state.

    The item types ([recipe], [worker], [room]) were drafted by Colin alongside
    the shop catalog; Ethan owns this module. The game state [t] is abstract so
    that other modules can only change it through the operations below, which
    keep it valid (see the invariants on [t]).

    Note on [name]: all four item records have a field called [name]. OCaml
    picks the last-defined type ([room]) when it can't tell which one you mean,
    so annotate the type when reading [name], e.g. [fun (r : recipe) -> r.name].
*)

(** {1 Items} *)

type recipe = {
  name : string;
  ingredient_cost : int;  (** cost to make one dish *)
  price : int;  (** sale price of one dish *)
  popularity : int;  (** 1-10; higher means ordered more often *)
  level : int;  (** upgrade level, starts at 1 *)
}
(** A dish on the menu. All money is whole dollars. *)

type worker = {
  name : string;
  speed : int;  (** customers this worker can serve per day *)
  skill : int;  (** 1-10; affects dish quality *)
  wage : int;  (** paid every day *)
}
(** A worker in the kitchen. *)

(** What a perk does while the restaurant owns it. *)
type perk_bonus =
  | Tip_bonus of int  (** every dish served earns this many dollars more *)
  | Speed_bonus of int
      (** the staff's total speed rises by this percent, rounded down *)
  | Price_bonus of string * int
      (** the named dish sells for this many dollars more *)

type perk = {
  name : string;
  bonus : perk_bonus;
  upkeep : int;  (** paid every day *)
}
(** A lasting improvement, such as decor or a specialist chef. [Simulation]
    applies its bonus every day while it is owned. *)

type room = {
  name : string;
  seats : int;  (** extra customer capacity per day *)
  upkeep : int;  (** paid every day *)
}
(** A restaurant expansion. *)

val max_popularity : int
(** Upper bound on [popularity]. *)

val max_skill : int
(** Upper bound on [skill]. *)

(** {1 Game state} *)

(** How hard the game is. Harder games start with less money and roll more
    random events, more of them bad (see [Shop] and [Events]). It is part of the
    game state so that save files remember it; [Shop] re-exports it as
    [Shop.difficulty]. *)
type difficulty =
  | Easy
  | Normal
  | Hard

type t
(** The state of one playthrough: the current day, the player's money, the
    restaurant's reputation, how long it has been in debt, and everything it
    owns.

    Invariants:
    - [1 <= day t <= total_days + 1]. The game is over when
      [day t = total_days + 1] or the restaurant is bankrupt (see [is_over]).
    - [0 <= reputation t <= max_reputation].
    - [0 <= days_in_debt t <= bankruptcy_days].
    - Menu recipes have unique names (compared ignoring case).
    - Rooms have unique names (compared ignoring case).
    - Perks have unique names (compared ignoring case).
    - Workers may repeat (you can hire two Line Cooks), so they are identified
      by their position in [workers t].
    - Money only goes down through [spend] (which refuses to overspend) or
      through [apply_profit] with a negative profit. So money can become
      negative only from a losing day, never from a purchase. *)

val total_days : int
(** Number of days in a game (15). *)

val initial_reputation : int
(** Reputation at the start of a game (50). *)

val max_reputation : int
(** Upper bound on reputation (100). Reputation never goes below 0. *)

val bankruptcy_days : int
(** Ending this many days in a row with negative money (3) bankrupts the
    restaurant and ends the game early. *)

type error =
  | Insufficient_funds of {
      cost : int;
      money : int;
    }  (** A purchase cost more than the player has. *)
  | Already_owned of string
      (** The named recipe or room is already on the menu / built. *)
  | Not_found of string
      (** No owned recipe has that name, or no worker is at that index. *)
  | Game_over  (** The action was attempted after the last day. *)
  | Invalid_price of {
      dish : string;
      low : int;
      high : int;
    }  (** A dish's price was set outside [low..high]. *)

val error_to_string : error -> string
(** [error_to_string e] is a short message for the player describing [e]. *)

val init :
  money:int -> recipes:recipe list -> workers:worker list -> base_seats:int -> t
(** [init ~money ~recipes ~workers ~base_seats] is a new [Normal] game on day 1
    with [initial_reputation] and no days in debt. The caller supplies the
    starting setup (normally from [Shop]), since [State] can't depend on [Shop].
    Raises: [Invalid_argument] if [money < 0], [base_seats < 0], or two recipes
    share a name. *)

(** {2 Reading the state} *)

val day : t -> int
(** [day t] is the current day, starting at 1. *)

val money : t -> int
(** [money t] is the player's current money (may be negative after a losing
    day). *)

val recipes : t -> recipe list
(** [recipes t] is the menu, in the order recipes were added. *)

val workers : t -> worker list
(** [workers t] is the staff, in the order they were hired. *)

val rooms : t -> room list
(** [rooms t] is the built rooms, in the order they were built. *)

val seats : t -> int
(** [seats t] is the base seats plus the seats from every room. *)

val daily_wages : t -> int
(** [daily_wages t] is the sum of every worker's wage. *)

val perks : t -> perk list
(** [perks t] is the owned perks, in the order they were bought. *)

val daily_upkeep : t -> int
(** [daily_upkeep t] is the sum of every room's and every perk's upkeep. *)

val daily_fixed_costs : t -> int
(** [daily_fixed_costs t] is [daily_wages t + daily_upkeep t]: what the
    restaurant pays each day before selling anything. *)

val has_recipe : string -> t -> bool
(** [has_recipe name t] is whether a recipe called [name] (ignoring case and
    surrounding whitespace) is on the menu. *)

val has_room : string -> t -> bool
(** [has_room name t] is whether a room called [name] (ignoring case and
    surrounding whitespace) is built. *)

val has_perk : string -> t -> bool
(** [has_perk name t] is whether a perk called [name] (ignoring case and
    surrounding whitespace) is owned. *)

val difficulty : t -> difficulty
(** [difficulty t] is the game's difficulty. *)

val reputation : t -> int
(** [reputation t] is the restaurant's reputation, from 0 to [max_reputation].
    It changes after every day (see [reputation_change]) and scales the next
    day's demand (see [apply_reputation]). *)

val days_in_debt : t -> int
(** [days_in_debt t] is how many days in a row have ended with negative money,
    up to [bankruptcy_days]. *)

val is_bankrupt : t -> bool
(** [is_bankrupt t] is whether [days_in_debt t = bankruptcy_days]. *)

val is_over : t -> bool
(** [is_over t] is whether all [total_days] days have been played or the
    restaurant is bankrupt. *)

val apply_reputation : int -> t -> int
(** [apply_reputation demand t] is [demand] scaled by reputation:
    [demand * (50 + reputation t) / 100], rounded down. At the starting
    reputation of 50 demand is unchanged; at 100 it is 1.5 times as high; at 0
    it is halved. Example: demand 18 at reputation 62 is [18 * 112 / 100 = 20].
*)

val reputation_change : served:int -> turned_away:int -> int
(** [reputation_change ~served ~turned_away] is how much one day moves
    reputation, before clamping to [0..max_reputation]: +5 if anyone was served,
    and -1 for every 2 customers turned away (rounded down). Examples: 10 served
    and 8 turned away is [5 - 4 = +1]; 10 served and 29 turned away is
    [5 - 14 = -9]. Requires: [served >= 0] and [turned_away >= 0]. *)

(** {2 Changing the state}

    Every function returns a new state; the input is never modified. Functions
    that can fail return [Error] and leave nothing changed. All of them return
    [Error Game_over] (or, for those that can't fail, raise nothing and return
    [t] unchanged) once [is_over t]. *)

val spend : int -> t -> (t, error) result
(** [spend cost t] is [t] with [cost] subtracted from its money, or
    [Error (Insufficient_funds _)] if [money t < cost]. Requires: [cost >= 0].
*)

val add_recipe : recipe -> t -> (t, error) result
(** [add_recipe r t] adds [r] to the end of the menu, or is
    [Error (Already_owned _)] if a recipe with the same name is already on it.
    Does not charge money; see [Shop.buy]. *)

val hire : worker -> t -> (t, error) result
(** [hire w t] adds [w] to the end of the staff. Does not charge money. *)

val add_room : room -> t -> (t, error) result
(** [add_room r t] adds [r] to the built rooms, or is [Error (Already_owned _)]
    if a room with the same name is already built. Does not charge money. *)

val add_perk : perk -> t -> (t, error) result
(** [add_perk p t] adds [p] to the owned perks, or is [Error (Already_owned _)]
    if a perk with the same name is already owned. Does not charge money. *)

val fire : int -> t -> (t, error) result
(** [fire i t] removes the [i]th worker (0-based), keeping the others in order,
    or is [Error (Not_found _)] if there is no such worker. *)

val remove_room : string -> t -> (t, error) result
(** [remove_room name t] removes the built room called [name] (ignoring case and
    surrounding whitespace), or is [Error (Not_found name)]. Does not refund
    money; see [Shop.sell]. *)

val remove_perk : string -> t -> (t, error) result
(** [remove_perk name t] removes the owned perk called [name] (ignoring case and
    surrounding whitespace), or is [Error (Not_found name)]. Does not refund
    money; see [Shop.sell]. *)

val set_difficulty : difficulty -> t -> t
(** [set_difficulty d t] is [t] with difficulty [d]. Meant for starting a game
    (see [Shop.new_game]); it changes nothing else, not even the money. *)

val update_recipe : string -> (recipe -> recipe) -> t -> (t, error) result
(** [update_recipe name f t] replaces the menu recipe called [name] with [f r],
    keeping its place on the menu, or is [Error (Not_found name)]. Requires: [f]
    keeps the recipe's name. *)

val update_worker : int -> (worker -> worker) -> t -> (t, error) result
(** [update_worker i f t] replaces the [i]th worker (0-based) with [f w], or is
    [Error (Not_found _)] if there is no such worker. *)

val update_reputation : served:int -> turned_away:int -> t -> t
(** [update_reputation ~served ~turned_away t] adds
    [reputation_change ~served ~turned_away] to the reputation, keeping it in
    [0..max_reputation]. Intended for the simulation's end-of-day result.
    Returns [t] unchanged once [is_over t]. *)

val adjust_reputation : int -> t -> t
(** [adjust_reputation n t] adds [n] (negative to lower it) to the reputation,
    keeping it in [0..max_reputation]. Used for food critics' verdicts. Returns
    [t] unchanged once [is_over t]. *)

val apply_profit : int -> t -> t
(** [apply_profit p t] adds the day's net profit [p] (negative for a loss) to
    the player's money. Intended for the simulation's end-of-day result. *)

val next_day : t -> t
(** [next_day t] ends the current day and moves to the following one. If money
    is negative, [days_in_debt] goes up by one (possibly bankrupting the
    restaurant); otherwise it resets to 0. Once [is_over t], it returns [t]
    unchanged. *)

(** {2 Saving and loading} *)

val to_string : t -> string
(** [to_string t] is [t] as text in the save-file format: a header line, one
    line per number ([day], [money], [reputation], [debt], [seats]), a
    [difficulty easy] or [difficulty hard] line unless the game is [Normal],
    then one line per recipe, worker, room, and perk in order. Names are quoted
    OCaml-style, so any name can be saved. Example lines:
    [recipe "Fried Rice" 2 8 6 1] and
    [perk "Ramen Specialist" price "Ramen" 4 15]. Saves from before perks
    existed still load, with no perks, and saves without a difficulty line load
    as [Normal]. *)

val of_string : string -> (t, string) result
(** [of_string s] is the game saved in [s] by [to_string], so
    [of_string (to_string t) = Ok t]. It is [Error msg] if [s] is not a valid
    save: a missing or wrong header, an unknown or malformed line (the message
    names its line number), a missing or repeated number, or values that break
    an invariant of [t]. Blank lines are ignored. *)

val save : string -> t -> (unit, string) result
(** [save path t] writes [to_string t] to the file [path], replacing it. It is
    [Error msg] if the file can't be written. *)

val load : string -> (t, string) result
(** [load path] reads the game saved in the file [path]. It is [Error msg] if
    the file can't be read or isn't a valid save (see [of_string]). *)
