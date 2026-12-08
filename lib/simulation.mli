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
  net_profit : int;
      (** [revenue + tips - ingredient_costs - wages - upkeep] *)
  reputation : int;  (** reputation at the end of the day *)
  reputation_change : int;
      (** how much reputation moved today, after clamping to its range *)
}
(** Summary of what happened during a single simulated day. *)

val demand_per_popularity : int
(** Customers who want to come per point of total menu popularity (3). *)

val tip_per_dish : worker list -> int
(** [tip_per_dish workers] is the bonus earned on every dish served: the
    workers' average skill divided by 2, rounded down (0 with no workers).
    Examples: one skill-3 cook earns $1 a dish; skills 3, 3, and 6 average 4
    and earn $2. *)

val simulate_day : ?seed:int -> State.t -> State.t * day_report
(** [simulate_day ?seed t] simulates one day of business in [t], adds the net
    profit with [State.apply_profit], advances to the next day, and returns the
    new state and the day's report.

    How a day works:
    - Demand is [demand_per_popularity] times the menu's total popularity
      (0 with an empty menu), scaled by reputation with [State.apply_reputation].
      With [~seed], demand then varies randomly by up to 10% (rounded down)
      either way; without it there is no variance, so tests are exact.
    - Customers arriving is demand, capped by [State.seats t].
    - Customers served is arrivals, capped by the workers' total speed.
    - Customer [n] (counting from 0) orders by walking the menu in order, with
      each recipe taking [popularity] of every [total popularity] customers.
    - Afterwards, the profit is added with [State.apply_profit], reputation is
      updated with [State.update_reputation] (everyone in demand who wasn't
      served counts as turned away), and [State.next_day] ends the day, which
      may count a day in debt.

    Once [State.is_over t], it returns [t] unchanged and a report for day
    [State.day t] with every number 0 except [reputation]. *)
