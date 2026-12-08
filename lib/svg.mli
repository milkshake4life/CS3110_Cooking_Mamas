(** SVG exports for the restaurant and its daily profits. *)

val restaurant : State.t -> string
(** [restaurant state] draws a restaurant summary from [state]. *)

val profit_chart : (int * int) list -> string
(** [profit_chart history] charts [(day, net_profit)] pairs in day order. *)

val day_scene : ?event:string -> Simulation.day_report -> State.t -> string
(** [day_scene ?event report state] draws the day in [report], with [state] the
    restaurant after it: a title with the day and the [event] (if any), the
    dining room with one circle per seat (up to 96), the kitchen staff, the
    customers turned away waiting outside (one figure each, up to 40), and the
    day's profit, cash, and reputation. Seat circles are green ([#3f8f5f]) for
    each customer served, orange ([#e0912f]) for each other customer who got a
    seat but wasn't served, and light gray ([#dcdcdc]) for empty seats; a legend
    below them shows one circle of each color. *)
