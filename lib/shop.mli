(** The shop catalog: every recipe, worker, room, and perk in the game, plus the
    starting setup, difficulty levels, and the helpers the shop menu uses. *)

type item =
  | Recipe of State.recipe
  | Worker of State.worker
  | Room of State.room
  | Perk of State.perk  (** Something the player can buy between days. *)

(** {1 Starting setup} *)

(** How hard the game is. Harder games start with less money and roll more
    random events, more of them bad (see [Events]). This is [State.difficulty],
    so save files remember it. *)
type difficulty = State.difficulty =
  | Easy
  | Normal
  | Hard

val starting_money : int
(** Money the player has on day 1 on [Normal]. *)

val starting_money_for : difficulty -> int
(** [starting_money_for d] is the money the player has on day 1 on [d]: $250 on
    [Easy], [starting_money] on [Normal], and $40 on [Hard]. *)

val difficulty_of_string : string -> difficulty option
(** [difficulty_of_string s] reads a difficulty from its name, its first letter,
    or its number in the menu (1, 2, 3), ignoring case and surrounding
    whitespace. [None] if [s] is none of those. *)

val difficulty_to_string : difficulty -> string
(** [difficulty_to_string d] is the display name of [d], e.g. ["Hard"]. *)

val starting_recipes : State.recipe list
(** Recipes on the menu on day 1. *)

val starting_workers : State.worker list
(** Workers hired on day 1. *)

val base_seats : int
(** Seats in the restaurant before any room upgrades. *)

(** {1 Catalog} *)

val catalog : (item * int) list
(** Every purchasable item paired with its purchase cost. Names are unique. *)

val item_name : item -> string
(** [item_name i] is the display name of [i]. *)

val item_cost : item -> int option
(** [item_cost i] is the purchase cost of [i], or [None] if [i] is not sold in
    the shop. *)

val find_item : string -> item option
(** [find_item name] is the catalog item called [name] (ignoring case and
    surrounding whitespace), or [None] if there is none. *)

val can_afford : int -> int -> bool
(** [can_afford money cost] is whether [money] covers [cost]. *)

val describe : item -> string
(** [describe i] is a one-line summary of [i]'s stats for the shop menu. *)

(** {1 Upgrades} *)

val upgrade_cost : State.recipe -> int
(** [upgrade_cost r] is the cost to raise [r] to the next level. It grows with
    each level. *)

val upgrade_recipe : State.recipe -> State.recipe
(** [upgrade_recipe r] is [r] one level higher, with a higher price and
    popularity (popularity capped at [State.max_popularity]). *)

val train_cost : State.worker -> int
(** [train_cost w] is the cost to train [w] once. *)

val train_worker : State.worker -> State.worker
(** [train_worker w] is [w] after training: more skill (capped at
    [State.max_skill]), slightly faster, and a higher wage. *)

(** {1 Applying purchases to the game state}

    These connect the catalog to [State.t]. Each function checks everything
    first and charges money only if the whole action succeeds, so on [Error] the
    state is unchanged. *)

val new_game : ?difficulty:difficulty -> unit -> State.t
(** [new_game ?difficulty ()] is day 1 on [difficulty] with
    [starting_money_for difficulty], [starting_recipes], [starting_workers], and
    [base_seats]. [difficulty] defaults to [Normal]. *)

val buy : string -> State.t -> (State.t, State.error) result
(** [buy name t] buys the catalog item called [name] (ignoring case and
    surrounding whitespace): it pays the item's cost and adds the recipe to the
    menu, hires the worker, builds the room, or adds the perk. Errors:
    [Game_over] after the last day (checked first); [Not_found] if no catalog
    item has that name, or if it is a perk with a [Price_bonus] for a dish that
    is not on the menu; [Already_owned] if it is a recipe already on the menu or
    a room or perk already owned; [Insufficient_funds] if the player can't pay.
*)

val upgrade : string -> State.t -> (State.t, State.error) result
(** [upgrade name t] pays [upgrade_cost r] and replaces the menu recipe [r]
    called [name] with [upgrade_recipe r]. Errors: [Game_over] after the last
    day (checked first); [Not_found] if no menu recipe has that name;
    [Insufficient_funds]. *)

val train : int -> State.t -> (State.t, State.error) result
(** [train i t] pays [train_cost w] and replaces the [i]th worker [w] (0-based,
    in [State.workers t] order) with [train_worker w]. Errors: [Game_over] after
    the last day (checked first); [Not_found] if there is no [i]th worker;
    [Insufficient_funds]. *)

(** {1 End-of-game score} *)

val resale_value : item -> int
(** [resale_value item] is half of the catalog price of the catalog item with
    [item]'s name and kind (rounded down), or 0 if the catalog doesn't sell it
    (such as the starting Fried Rice). Upgrades and training don't add value.
    Example: the Patio costs $250, so it is worth $125. *)

val asset_value : State.t -> int
(** [asset_value t] is the total [resale_value] of every recipe, worker, room,
    and perk the restaurant owns. The starting game owns Fried Rice ($0) and one
    Line Cook (half of $100), so it is worth $50. *)

val score : State.t -> int
(** [score t] is [State.money t + asset_value t]: cash plus the value of what
    the restaurant owns. This is the final score shown when the game ends. *)

(** {1 Firing and selling} *)

val fire : int -> State.t -> (State.t, State.error) result
(** [fire i t] lets the [i]th worker go (0-based, in [State.workers t] order).
    Firing is free, but the hiring cost is not refunded. Errors: [Game_over]
    after the last day (checked first); [Not_found] if there is no [i]th worker.
*)

val sell : string -> State.t -> (State.t, State.error) result
(** [sell name t] sells back the owned room or perk called [name] (ignoring case
    and surrounding whitespace), removing it and refunding its [resale_value],
    the same amount it adds to [score]. Recipes and workers can't be sold; use
    [fire] for workers. Errors: [Game_over] after the last day (checked first);
    [Not_found] if no owned room or perk has that name. *)

(** {1 Setting prices} *)

val list_price : State.recipe -> int
(** [list_price r] is the normal price of [r] at its level: the price the shop
    sells it at, plus $2 for every upgrade since. Charging more than this makes
    the dish less popular, and charging less makes it more popular (see
    [Simulation.appeal]). For a recipe the shop doesn't know, it is [r.price].
    Example: Fried Rice at level 3 lists at [8 + 2 * 2 = 12]. *)

val price_range : State.recipe -> int * int
(** [price_range r] is [(low, high)], the prices [set_price] allows for [r]:
    from [r.ingredient_cost + 1] (never sell at a loss) up to
    [2 * list_price r]. *)

val set_price : string -> int -> State.t -> (State.t, State.error) result
(** [set_price name price t] sets the price of the menu recipe called [name]
    (ignoring case and surrounding whitespace) to [price]. Setting a price is
    free. Upgrading the recipe later raises it by $2, like its list price.
    Errors: [Game_over] after the last day (checked first); [Not_found] if no
    menu recipe has that name; [Invalid_price] if [price] is outside
    [price_range]. *)
