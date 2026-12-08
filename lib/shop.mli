(** The shop catalog: every recipe, worker, and room in the game, plus the
    starting setup and the helpers the shop menu uses. *)

type item =
  | Recipe of State.recipe
  | Worker of State.worker
  | Room of State.room  (** Something the player can buy between days. *)

(** {1 Starting setup} *)

val starting_money : int
(** Money the player has on day 1. *)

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
(** [item_cost i] is the purchase cost of [i], or [None] if [i] is not
    sold in the shop. *)

val find_item : string -> item option
(** [find_item name] is the catalog item called [name] (ignoring case and
    surrounding whitespace), or [None] if there is none. *)

val can_afford : int -> int -> bool
(** [can_afford money cost] is whether [money] covers [cost]. *)

val describe : item -> string
(** [describe i] is a one-line summary of [i]'s stats for the shop menu. *)

(** {1 Upgrades} *)

val upgrade_cost : State.recipe -> int
(** [upgrade_cost r] is the cost to raise [r] to the next level. It grows
    with each level. *)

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
    first and charges money only if the whole action succeeds,
    so on [Error] the state is unchanged. *)

val new_game : unit -> State.t
(** [new_game ()] is day 1 with [starting_money], [starting_recipes],
    [starting_workers], and [base_seats]. *)

val buy : string -> State.t -> (State.t, State.error) result
(** [buy name t] buys the catalog item called [name] (ignoring case and
    surrounding whitespace): it pays the item's cost and adds the recipe to the
    menu, hires the worker, or builds the room.
    Errors: [Game_over] after the last day (checked first); [Not_found] if no
    catalog item has that name; [Already_owned] if it
    is a recipe already on the menu or a room already built; [Insufficient_funds]
    if the player can't pay. *)

val upgrade : string -> State.t -> (State.t, State.error) result
(** [upgrade name t] pays [upgrade_cost r] and replaces the menu recipe [r]
    called [name] with [upgrade_recipe r].
    Errors: [Game_over] after the last day (checked first); [Not_found] if no
    menu recipe has that name; [Insufficient_funds]. *)

val train : int -> State.t -> (State.t, State.error) result
(** [train i t] pays [train_cost w] and replaces the [i]th worker [w] (0-based,
    in [State.workers t] order) with [train_worker w].
    Errors: [Game_over] after the last day (checked first); [Not_found] if there
    is no [i]th worker; [Insufficient_funds]. *)

(** {1 End-of-game score} *)

val resale_value : item -> int
(** [resale_value item] is half of the catalog price of the catalog item with
    [item]'s name and kind (rounded down), or 0 if the catalog doesn't sell it
    (such as the starting Fried Rice). Upgrades and training don't add value.
    Example: the Patio costs $250, so it is worth $125. *)

val asset_value : State.t -> int
(** [asset_value t] is the total [resale_value] of every recipe, worker, and
    room the restaurant owns. The starting game owns Fried Rice ($0) and one
    Line Cook (half of $100), so it is worth $50. *)

val score : State.t -> int
(** [score t] is [State.money t + asset_value t]: cash plus the value of what
    the restaurant owns. This is the final score shown when the game ends. *)
