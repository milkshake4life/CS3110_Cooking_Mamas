(* Day simulation & economy engine *)
open State

type day_report = {
  day : int;
  customers_arrived : int;
  customers_served : int;
  turned_away : int;
  revenue : int;
  tips : int;
  ingredient_costs : int;
  wages : int;
  upkeep : int;
  net_profit : int;
  reputation : int;
  reputation_change : int;
  budget_served : int;
  critics_served : int;
}

let total_worker_speed (workers : worker list) : int =
  List.fold_left (fun acc (w : worker) -> acc + w.speed) 0 workers

let average_skill (workers : worker list) : int =
  match workers with
  | [] -> 0
  | _ ->
      let sum =
        List.fold_left (fun acc (w : worker) -> acc + w.skill) 0 workers
      in
      sum / List.length workers

type modifier = {
  customers_pct : int;
  ingredient_pct : int;
}

let no_modifier = { customers_pct = 0; ingredient_pct = 0 }

(* [percent pct n] is [n] changed by [pct] percent, rounded down, never below
   0. *)
let percent pct n = max 0 (n * (100 + pct) / 100)

(* [sum_perks f t] adds up [f p] over every owned perk [p]. *)
let sum_perks f t = List.fold_left (fun acc p -> acc + f p) 0 (State.perks t)

let appeal (r : recipe) =
  let list = max 1 (Shop.list_price r) in
  max 1 (r.popularity * ((2 * list) - r.price) / list)

let boosted_menu t =
  let price_bonus (r : recipe) (p : perk) =
    match p.bonus with
    | Price_bonus (dish, n)
      when String.lowercase_ascii dish = String.lowercase_ascii r.name -> n
    | _ -> 0
  in
  List.map
    (fun (r : recipe) ->
      let price = r.price + sum_perks (price_bonus r) t in
      { r with popularity = appeal r; price })
    (State.recipes t)

let perk_tips t =
  sum_perks
    (fun (p : perk) ->
      match p.bonus with
      | Tip_bonus n -> n
      | _ -> 0)
    t

let service_capacity t =
  let speed_pct =
    sum_perks
      (fun (p : perk) ->
        match p.bonus with
        | Speed_bonus n -> n
        | _ -> 0)
      t
  in
  percent speed_pct (total_worker_speed (State.workers t))

type customer =
  | Budget
  | Regular
  | Critic

let critic_skill = 6

let customer_of_roll n =
  if n < 25 then Budget else if n < 90 then Regular else Critic

(* [extreme better recipes] is the first recipe that no later one is [better]
   than, e.g. the cheapest with [better = (<)] on prices. *)
let extreme better = function
  | [] -> None
  | r :: rest ->
      Some
        (List.fold_left
           (fun (best : recipe) (r : recipe) ->
             if better r.price best.price then r else best)
           r rest)

let demand_per_popularity = 3
let tip_per_dish (workers : worker list) : int = average_skill workers / 2

let pick_dish (recipes : recipe list) (index : int) : recipe option =
  match recipes with
  | [] -> None
  | _ ->
      let total_pop =
        List.fold_left
          (fun acc (r : recipe) -> acc + max 1 r.popularity)
          0 recipes
      in
      let target = index mod total_pop in
      let rec find remaining = function
        | [] -> None
        | [ last ] -> Some last
        | r :: rest ->
            let pop = max 1 r.popularity in
            if remaining < pop then Some r else find (remaining - pop) rest
      in
      find target recipes

let empty_report day =
  {
    day;
    customers_arrived = 0;
    customers_served = 0;
    turned_away = 0;
    revenue = 0;
    tips = 0;
    ingredient_costs = 0;
    wages = 0;
    upkeep = 0;
    net_profit = 0;
    reputation = 0;
    reputation_change = 0;
    budget_served = 0;
    critics_served = 0;
  }

let simulate_day ?seed ?(modifier = no_modifier) ?customers (t : State.t) :
    State.t * day_report =
  let day = State.day t in
  if State.is_over t then
    (t, { (empty_report day) with reputation = State.reputation t })
  else
    let capacity = State.seats t in
    let recipes = boosted_menu t in
    let workers = State.workers t in

    let max_service = service_capacity t in

    let menu_pop =
      List.fold_left (fun acc (r : recipe) -> acc + r.popularity) 0 recipes
    in
    (* Reputation scales demand: unchanged at 50, x1.5 at 100, halved at 0. *)
    let base_demand =
      if recipes = [] then 0
      else State.apply_reputation (menu_pop * demand_per_popularity) t
    in
    let rng = Option.map (fun s -> Random.State.make [| s |]) seed in
    (* Random swing of up to 10% of demand either way, only when seeded. *)
    let variance =
      match rng with
      | None -> 0
      | Some rng ->
          let spread = base_demand / 10 in
          if spread = 0 then 0
          else Random.State.int rng ((2 * spread) + 1) - spread
    in
    let raw_demand = max 0 (base_demand + variance) in
    let customers_arrived =
      percent modifier.customers_pct (min capacity raw_demand)
    in

    let customers_served =
      if recipes = [] then 0 else min customers_arrived max_service
    in

    (* Who each served customer is, drawn after the variance. *)
    let customer =
      match (customers, rng) with
      | Some f, _ -> f
      | None, None -> fun _ -> Regular
      | None, Some rng ->
          let drawn =
            Array.init customers_served (fun _ ->
                customer_of_roll (Random.State.int rng 100))
          in
          fun n -> drawn.(n)
    in
    let usual_tip = tip_per_dish workers + perk_tips t in
    let order n =
      match customer n with
      | Regular -> (pick_dish recipes n, usual_tip)
      | Budget -> (extreme ( < ) recipes, 0)
      | Critic -> (extreme ( > ) recipes, 2 * usual_tip)
    in
    let served_by kind =
      List.length
        (List.filter
           (fun n -> customer n = kind)
           (List.init customers_served Fun.id))
    in
    let rec serve_orders n rev cost tips =
      if n >= customers_served then (rev, cost, tips)
      else
        match order n with
        | None, _ -> (rev, cost, tips)
        | Some dish, tip ->
            let rev = rev + dish.price in
            let cost = cost + dish.ingredient_cost in
            serve_orders (n + 1) rev cost (tips + tip)
    in
    let revenue, base_ingredients, tips = serve_orders 0 0 0 0 in
    let ingredient_costs = percent modifier.ingredient_pct base_ingredients in
    let budget_served = served_by Budget in
    let critics_served = served_by Critic in

    let wages = State.daily_wages t in
    let upkeep = State.daily_upkeep t in
    let net_profit = revenue + tips - ingredient_costs - wages - upkeep in

    (* Everyone who wanted to come but wasn't served, for lack of seats or
       staff, was turned away. *)
    let turned_away =
      max 0 (percent modifier.customers_pct raw_demand - customers_served)
    in
    let t_with_profit = State.apply_profit net_profit t in
    let t_with_reputation =
      State.update_reputation ~served:customers_served ~turned_away
        t_with_profit
    in
    let verdict = if average_skill workers >= critic_skill then 1 else -1 in
    let t_with_reputation =
      State.adjust_reputation (verdict * critics_served) t_with_reputation
    in
    let reputation = State.reputation t_with_reputation in
    let t_final = State.next_day t_with_reputation in

    let report =
      {
        day;
        customers_arrived;
        customers_served;
        turned_away;
        revenue;
        tips;
        ingredient_costs;
        wages;
        upkeep;
        net_profit;
        reputation;
        reputation_change = reputation - State.reputation t;
        budget_served;
        critics_served;
      }
    in
    (t_final, report)
