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
  }

let simulate_day ?seed (t : State.t) : State.t * day_report =
  let day = State.day t in
  if State.is_over t then
    (t, { (empty_report day) with reputation = State.reputation t })
  else
    let capacity = State.seats t in
    let recipes = State.recipes t in
    let workers = State.workers t in

    let max_service = total_worker_speed workers in

    let menu_pop =
      List.fold_left (fun acc (r : recipe) -> acc + r.popularity) 0 recipes
    in
    (* Reputation scales demand: unchanged at 50, x1.5 at 100, halved at 0. *)
    let base_demand =
      if recipes = [] then 0
      else State.apply_reputation (menu_pop * demand_per_popularity) t
    in
    (* Random swing of up to 10% of demand either way, only when seeded. *)
    let variance =
      match seed with
      | None -> 0
      | Some s ->
          let spread = base_demand / 10 in
          if spread = 0 then 0
          else
            let rng = Random.State.make [| s |] in
            Random.State.int rng ((2 * spread) + 1) - spread
    in
    let raw_demand = max 0 (base_demand + variance) in
    let customers_arrived = min capacity raw_demand in

    let customers_served =
      if recipes = [] then 0 else min customers_arrived max_service
    in

    let rec serve_orders n rev cost =
      if n >= customers_served then (rev, cost)
      else
        match pick_dish recipes n with
        | None -> (rev, cost)
        | Some dish ->
            let rev = rev + dish.price in
            let cost = cost + dish.ingredient_cost in
            serve_orders (n + 1) rev cost
    in
    let revenue, ingredient_costs = serve_orders 0 0 0 in
    let tips = customers_served * tip_per_dish workers in

    let wages = State.daily_wages t in
    let upkeep = State.daily_upkeep t in
    let net_profit = revenue + tips - ingredient_costs - wages - upkeep in

    (* Everyone who wanted to come but wasn't served, for lack of seats or
       staff, was turned away. *)
    let turned_away = raw_demand - customers_served in
    let t_with_profit = State.apply_profit net_profit t in
    let t_with_reputation =
      State.update_reputation ~served:customers_served ~turned_away
        t_with_profit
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
      }
    in
    (t_final, report)
