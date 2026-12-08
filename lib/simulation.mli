(** Simulating one day of business. *)

open State

type day_report = {
  day : int;
  customers_arrived : int;
  customers_served : int;
  turned_away : int;
      (** customers who wanted to come but weren't served, for lack of seats or
          staff: demand minus served *)
  revenue : int;  (** sale prices of every dish served *)
  tips : int;  (** quality bonus from worker skill; see [tip_per_dish] *)
  ingredient_costs : int;
  wages : int;
  upkeep : int;
  net_profit : int;  (** [revenue + tips - ingredient_costs - wages - upkeep] *)
  reputation : int;  (** reputation at the end of the day *)
  reputation_change : int;
      (** how much reputation moved today, after clamping to its range *)
  budget_served : int;  (** budget customers served *)
  critics_served : int;  (** food critics served *)
}
(** Summary of what happened during a single simulated day. *)

type modifier = {
  customers_pct : int;
      (** percent change to today's demand and arriving customers, e.g. [40] or
          [-30] *)
  ingredient_pct : int;  (** percent change to today's ingredient costs *)
}
(** One-day changes from a random event (see [Events]). *)

val no_modifier : modifier
(** [no_modifier] changes nothing: both percents are 0. *)

(** {1 Prices and customers} *)

val appeal : recipe -> int
(** [appeal r] is how popular [r] is at its current price: its popularity scaled
    by [(2 * list - price) / list] where [list = Shop.list_price r], rounded
    down and at least 1. At the list price it is [r.popularity]; charging more
    lowers it in a straight line, down to 1 at twice the list price; a discount
    raises it. Example: Fried Rice (popularity 6, list $8) at $10 has appeal
    [6 * 6 / 8 = 4]. *)

val boosted_menu : State.t -> recipe list
(** [boosted_menu t] is the menu as it sells today: every dish's popularity is
    its [appeal], and each owned perk [Price_bonus (dish, n)] adds [n] to the
    price of the dish called [dish] (ignoring case). The specialist's bonus
    doesn't lower appeal: customers pay it for the better dish. *)

(** The kinds of customer. *)
type customer =
  | Budget
      (** orders the cheapest dish on the menu (the first, if tied) and never
          tips *)
  | Regular
      (** orders by popularity (see [simulate_day]) and tips the usual amount *)
  | Critic
      (** orders the most expensive dish (the first, if tied), tips double, and
          judges the kitchen: +1 reputation if the workers' average skill is at
          least [critic_skill], otherwise -1 *)

val critic_skill : int
(** The average worker skill food critics want to see (6). *)

val customer_of_roll : int -> customer
(** [customer_of_roll n] is the customer for a random roll [n] in [0..99]: 0-24
    is [Budget] (25%), 25-89 is [Regular] (65%), and 90-99 is [Critic] (10%).
    Requires: [0 <= n <= 99]. *)

val perk_tips : State.t -> int
(** [perk_tips t] is the extra tip on every dish served from owned perks: the
    sum of every [Tip_bonus]. *)

val service_capacity : State.t -> int
(** [service_capacity t] is how many customers the staff can serve in a day: the
    workers' total speed, raised by the sum of every owned [Speed_bonus] percent
    (rounded down). 0 with no workers. *)

val demand_per_popularity : int
(** Customers who want to come per point of total menu popularity (3). *)

val tip_per_dish : worker list -> int
(** [tip_per_dish workers] is the bonus earned on every dish served: the
    workers' average skill divided by 2, rounded down (0 with no workers).
    Examples: one skill-3 cook earns $1 a dish; skills 3, 3, and 6 average 4 and
    earn $2. *)

val simulate_day :
  ?seed:int ->
  ?modifier:modifier ->
  ?customers:(int -> customer) ->
  State.t ->
  State.t * day_report
(** [simulate_day ?seed ?modifier ?customers t] simulates one day of business in
    [t], adds the net profit with [State.apply_profit], advances to the next
    day, and returns the new state and the day's report.

    How a day works:
    - Demand is [demand_per_popularity] times the menu's total popularity (0
      with an empty menu), scaled by reputation with [State.apply_reputation].
      With [~seed], demand then varies randomly by up to 10% (rounded down)
      either way; without it there is no variance, so tests are exact.
    - Customers arriving is demand, capped by [State.seats t], then changed by
      [modifier.customers_pct] percent (rounded down, never below 0). So a busy
      day can fill the seats more than once, and a slow day leaves them empty.
    - Customers served is arrivals, capped by [service_capacity t].
    - Served customer [n] (counting from 0) is [customers n]. Without
      [~customers], with [~seed] each customer is [customer_of_roll] of a random
      roll (drawn after the demand variance), and without [~seed] every customer
      is [Regular], so tests are exact.
    - A [Regular] customer [n] orders from [boosted_menu t] by walking it in
      order, with each recipe taking [popularity] of every [total popularity]
      customers. [Budget] and [Critic] customers order as described on
      [customer].
    - The usual tip per dish is [tip_per_dish] of the workers plus
      [perk_tips t]: [Regular] customers pay it, [Critic]s double, and [Budget]
      customers nothing. Ingredient costs are changed by
      [modifier.ingredient_pct] percent (rounded down, never below 0).
    - Turned away is demand, changed by [modifier.customers_pct] percent like
      arrivals, minus customers served (never below 0).
    - [modifier] defaults to [no_modifier].
    - Afterwards, the profit is added with [State.apply_profit], reputation is
      updated with [State.update_reputation] (using the turned-away count above)
      and then by each critic's verdict with [State.adjust_reputation], and
      [State.next_day] ends the day, which may count a day in debt.

    Once [State.is_over t], it returns [t] unchanged and a report for day
    [State.day t] with every number 0 except [reputation]. *)
