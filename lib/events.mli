(** Random events that can happen at the start of a business day.

    Some events just happen (a rush hour, a rainy day); others ask the player to
    choose how to respond (pay for a deep clean, or close for half the day). An
    event's impacts either change the restaurant for good (popularity, money) or
    change only that day's simulation (customers, ingredient costs), which
    [apply] returns as a [Simulation.modifier]. *)

type impact =
  | Pay of int
      (** pay this many dollars right away; refused if the player can't *)
  | Customers of int
      (** today's demand and arriving customers change by this percent *)
  | Ingredients of int  (** today's ingredient costs change by this percent *)
  | Popularity of int
      (** every dish's popularity changes by this much for good, staying between
          1 and [State.max_popularity] *)

type choice = {
  label : string;  (** what the player sees, e.g. "Pay $50 for a deep clean" *)
  effects : impact list;
}

type outcome =
  | Good of impact list
      (** happens automatically and usually helps the player; never [Pay] *)
  | Bad of impact list
      (** happens automatically and hurts the player; never [Pay] *)
  | Choose of choice list
      (** the player picks one choice. Every [Choose] has at least two choices
          and its last one never contains [Pay], so a player with no money can
          always answer. *)

type event = {
  name : string;
  description : string;
  outcome : outcome;
}

val all : event list
(** Every event in the game. Names are unique. *)

val find : string -> event option
(** [find name] is the event called [name] (ignoring case and surrounding
    whitespace), or [None]. *)

val chance : Shop.difficulty -> int
(** [chance d] is the percent chance that an event happens on a day after day 1:
    30 on [Easy], 40 on [Normal], 50 on [Hard]. *)

val weight : Shop.difficulty -> event -> int
(** [weight d e] is how likely [e] is to be picked, relative to the other
    events, once an event happens. [Choose] events always weigh 2. [Good] events
    weigh 3 on [Easy] and 2 otherwise; [Bad] events weigh 1 on [Easy], 2 on
    [Normal], and 3 on [Hard]. *)

val pick : Shop.difficulty -> int -> event
(** [pick d n] walks [all] in order, with each event [e] covering [weight d e]
    numbers, and returns the event covering [n mod (total weight)]. Requires:
    [n >= 0]. *)

val roll : Shop.difficulty -> day:int -> Random.State.t -> event option
(** [roll d ~day rng] randomly decides whether an event happens on [day] and
    which one, using [chance d] and [pick d]. It is always [None] on day 1, so
    the player sees a normal first day. The same [rng] state always gives the
    same answer, so tests can fix the seed. *)

val apply :
  impact list -> State.t -> (State.t * Simulation.modifier, State.error) result
(** [apply impacts t] applies [impacts] in order. [Pay] and [Popularity] change
    [t]; [Customers] and [Ingredients] add up into the returned modifier for
    today's [Simulation.simulate_day]. If the player can't afford a [Pay], the
    result is [Error (Insufficient_funds _)] and nothing is applied. *)

val describe_impact : impact -> string
(** [describe_impact i] is a short phrase for [i], e.g.
    ["customers +40% today"]. *)
