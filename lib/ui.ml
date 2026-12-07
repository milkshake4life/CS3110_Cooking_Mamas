let format_report (report : Simulation.day_report) state =
  Printf.sprintf
    "\n\
     Day %d\n\
     Customers served: %d of %d\n\
     Revenue: $%d\n\
     Tips: $%d\n\
     Ingredients: $%d\n\
     Wages: $%d\n\
     Upkeep: $%d\n\
     Net profit: $%d\n\
     Cash: $%d"
    report.day report.customers_served report.customers_arrived report.revenue
    report.tips report.ingredient_costs report.wages report.upkeep
    report.net_profit
    (State.money state)

let format_shop state =
  let heading =
    Printf.sprintf "\nShop before day %d | Cash: $%d" (State.day state)
      (State.money state)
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
       Printf.sprintf "Day %d | Cash: $%d | Seats: %d" (State.day state)
         (State.money state) (State.seats state);
       "Menu:";
     ]
    @ menu @ [ "Staff:" ] @ staff)

let help =
  "Commands: buy <item>, upgrade <recipe>, train <number>, status, help, next, \
   quit."
