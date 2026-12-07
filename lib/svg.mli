(** SVG exports for the restaurant and its daily profits. *)

val restaurant : State.t -> string
(** [restaurant state] draws a restaurant summary from [state]. *)

val profit_chart : (int * int) list -> string
(** [profit_chart history] charts [(day, net_profit)] pairs in day order. *)
