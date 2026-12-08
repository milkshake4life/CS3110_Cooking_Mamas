(* Random daily events and how they change the game. *)

type impact =
  | Pay of int
  | Customers of int
  | Ingredients of int
  | Popularity of int

type choice = {
  label : string;
  effects : impact list;
}

type outcome =
  | Good of impact list
  | Bad of impact list
  | Choose of choice list

type event = {
  name : string;
  description : string;
  outcome : outcome;
}

(* ---------- Catalog ---------- *)

let all =
  [
    {
      name = "Rush Hour";
      description = "A tour bus pulls up outside.";
      outcome = Good [ Customers 40 ];
    };
    {
      name = "Supplier Sale";
      description = "Your supplier is clearing out stock.";
      outcome = Good [ Ingredients (-50) ];
    };
    {
      name = "Viral Video";
      description = "A video of your kitchen goes viral.";
      outcome = Good [ Popularity 1 ];
    };
    {
      name = "Rainy Day";
      description = "It's pouring, and people are staying home.";
      outcome = Bad [ Customers (-30) ];
    };
    {
      name = "Bad Review";
      description = "Someone left a scathing review online.";
      outcome =
        Choose
          [
            { label = "Pay $60 for an apology campaign"; effects = [ Pay 60 ] };
            { label = "Ignore it"; effects = [ Popularity (-1) ] };
          ];
    };
    {
      name = "Food Critic";
      description = "A famous food critic has booked a table tonight.";
      outcome =
        Choose
          [
            {
              label = "Roll out the red carpet for $80";
              effects = [ Pay 80; Popularity 1 ];
            };
            { label = "Treat them like any other guest"; effects = [] };
          ];
    };
    {
      name = "Health Inspection";
      description = "An inspector is coming by this afternoon.";
      outcome =
        Choose
          [
            { label = "Pay $50 for a deep clean"; effects = [ Pay 50 ] };
            {
              label = "Close for half the day to clean";
              effects = [ Customers (-50) ];
            };
          ];
    };
    {
      name = "Ingredient Shortage";
      description = "A shortage has sent ingredient prices soaring.";
      outcome =
        Choose
          [
            { label = "Pay market prices"; effects = [ Ingredients 100 ] };
            { label = "Serve a smaller menu"; effects = [ Customers (-35) ] };
          ];
    };
    {
      name = "Food Festival";
      description = "There's a food festival downtown today.";
      outcome =
        Choose
          [
            {
              label = "Rent a booth for $100";
              effects = [ Pay 100; Customers 60 ];
            };
            { label = "Stay put"; effects = [] };
          ];
    };
  ]

let normalize s = String.lowercase_ascii (String.trim s)
let find name = List.find_opt (fun e -> normalize e.name = normalize name) all

(* ---------- Rolling ---------- *)

let chance : Shop.difficulty -> int = function
  | Easy -> 30
  | Normal -> 40
  | Hard -> 50

let weight (d : Shop.difficulty) e =
  match (e.outcome, d) with
  | Choose _, _ -> 2
  | Good _, Easy -> 3
  | Good _, (Normal | Hard) -> 2
  | Bad _, Easy -> 1
  | Bad _, Normal -> 2
  | Bad _, Hard -> 3

let pick d n =
  let total = List.fold_left (fun acc e -> acc + weight d e) 0 all in
  let rec go n = function
    | [] -> failwith "Events.pick: no events"
    | [ e ] -> e
    | e :: rest -> if n < weight d e then e else go (n - weight d e) rest
  in
  go (n mod total) all

let roll d ~day rng =
  if day <= 1 then None
  else if Random.State.int rng 100 >= chance d then None
  else Some (pick d (Random.State.bits rng))

(* ---------- Applying ---------- *)

let ( let* ) = Result.bind

let shift_popularity n (r : State.recipe) =
  { r with popularity = max 1 (min State.max_popularity (r.popularity + n)) }

let apply_one (t, (m : Simulation.modifier)) = function
  | Pay cost ->
      let* t = State.spend cost t in
      Ok (t, m)
  | Customers pct -> Ok (t, { m with customers_pct = m.customers_pct + pct })
  | Ingredients pct ->
      let ingredient_pct = m.ingredient_pct + pct in
      Ok (t, { m with ingredient_pct })
  | Popularity n ->
      let shift t (r : State.recipe) =
        (* Every name comes from the menu, so this never fails. *)
        Result.value
          (State.update_recipe r.name (shift_popularity n) t)
          ~default:t
      in
      Ok (List.fold_left shift t (State.recipes t), m)

let apply impacts t =
  List.fold_left
    (fun acc i -> Result.bind acc (fun acc -> apply_one acc i))
    (Ok (t, Simulation.no_modifier))
    impacts

let signed n = if n >= 0 then Printf.sprintf "+%d" n else string_of_int n

let describe_impact = function
  | Pay cost -> Printf.sprintf "pay $%d" cost
  | Customers pct -> Printf.sprintf "customers %s%% today" (signed pct)
  | Ingredients pct -> Printf.sprintf "ingredient costs %s%% today" (signed pct)
  | Popularity n -> Printf.sprintf "%s popularity on every dish" (signed n)
