let dollars n =
  if n < 0 then Printf.sprintf "-$%d" (-n) else Printf.sprintf "$%d" n

(* A warning line while the restaurant is in debt but not yet bankrupt. *)
let debt_warning state =
  let days = State.days_in_debt state in
  if days = 0 || State.is_bankrupt state then ""
  else
    Printf.sprintf
      "\n\
       In debt: day %d of %d. Get back above $0 or the restaurant goes \
       bankrupt."
      days State.bankruptcy_days

let format_report (report : Simulation.day_report) state =
  Printf.sprintf
    "\n\
     Day %d\n\
     Customers served: %d of %d\n\
     Turned away: %d\n\
     Revenue: $%d\n\
     Tips: $%d\n\
     Ingredients: $%d\n\
     Wages: $%d\n\
     Upkeep: $%d\n\
     Net profit: $%d\n\
     Cash: %s\n\
     Reputation: %d (%+d)%s"
    report.day report.customers_served report.customers_arrived
    report.turned_away report.revenue report.tips report.ingredient_costs
    report.wages report.upkeep report.net_profit
    (dollars (State.money state))
    report.reputation report.reputation_change (debt_warning state)

let format_shop state =
  let heading =
    Printf.sprintf "\nShop before day %d | Cash: %s" (State.day state)
      (dollars (State.money state))
  in
  let items =
    List.map
      (fun (item, cost) ->
        Printf.sprintf "  $%d - %s" cost (Shop.describe item))
      Shop.catalog
  in
  let upgrades =
    List.map
      (fun (recipe : State.recipe) ->
        Printf.sprintf "  %s: $%d" recipe.name (Shop.upgrade_cost recipe))
      (State.recipes state)
  in
  let training =
    List.mapi
      (fun i (worker : State.worker) ->
        Printf.sprintf "  %d. %s: $%d" (i + 1) worker.name
          (Shop.train_cost worker))
      (State.workers state)
  in
  String.concat "\n"
    ([ heading ] @ items @ [ "Recipe upgrades:" ] @ upgrades
   @ [ "Worker training:" ] @ training)

let format_status state =
  let menu =
    List.map
      (fun (recipe : State.recipe) ->
        Printf.sprintf "  %s: $%d" recipe.name recipe.price)
      (State.recipes state)
  in
  let staff =
    List.mapi
      (fun i (worker : State.worker) ->
        Printf.sprintf "  %d. %s ($%d/day)" (i + 1) worker.name worker.wage)
      (State.workers state)
  in
  String.concat "\n"
    ([
       Printf.sprintf "Day %d | Cash: %s | Seats: %d | Reputation: %d"
         (State.day state)
         (dollars (State.money state))
         (State.seats state) (State.reputation state);
       "Menu:";
     ]
    @ menu @ [ "Staff:" ] @ staff)

let format_game_over state =
  let ending =
    if State.is_bankrupt state then
      Printf.sprintf
        "Bankrupt! The restaurant ended %d days in a row in debt and closed \
         early."
        State.bankruptcy_days
    else Printf.sprintf "All %d days are done." State.total_days
  in
  Printf.sprintf
    "\n\
     Game over. %s\n\
     Final cash: %s\n\
     Items owned: worth $%d\n\
     Final score: %s\n\
     Reputation: %d"
    ending
    (dollars (State.money state))
    (Shop.asset_value state)
    (dollars (Shop.score state))
    (State.reputation state)

let help =
  "Commands: buy <item>, upgrade <recipe>, train <number>, status, save, load, \
   help, next, quit."
