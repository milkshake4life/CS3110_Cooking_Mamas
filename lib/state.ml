(* Types and Boundaries --> food, workers, rooms, and the overall game state *)

type recipe = {
  name : string;
  ingredient_cost : int;
  price : int;
  popularity : int;
  level : int;
}

type worker = {
  name : string;
  speed : int;
  skill : int;
  wage : int;
}

type perk_bonus =
  | Tip_bonus of int
  | Speed_bonus of int
  | Price_bonus of string * int

type perk = {
  name : string;
  bonus : perk_bonus;
  upkeep : int;
}

type room = {
  name : string;
  seats : int;
  upkeep : int;
}

let max_popularity = 10
let max_skill = 10

(* ---------- Game state ---------- *)

type difficulty =
  | Easy
  | Normal
  | Hard

(* AF: a record [{ day; money; reputation; days_in_debt; recipes; workers;
   rooms; perks; base_seats }] is the game on day [day], with the player holding
   [money] dollars, a restaurant with reputation [reputation] that has ended the
   last [days_in_debt] days in debt, the menu [recipes], staff [workers], built
   [rooms], and owned [perks] (each list in the order items were added), and
   [base_seats] seats before rooms, played on [difficulty].

   RI: [1 <= day <= total_days + 1]; [0 <= reputation <= max_reputation]; [0 <=
   days_in_debt <= bankruptcy_days]; [base_seats >= 0]; recipe names are unique
   ignoring case; room names are unique ignoring case; perk names are unique
   ignoring case. *)
type t = {
  day : int;
  money : int;
  reputation : int;
  days_in_debt : int;
  recipes : recipe list;
  workers : worker list;
  rooms : room list;
  perks : perk list;
  base_seats : int;
  difficulty : difficulty;
}

let total_days = 15
let initial_reputation = 50
let max_reputation = 100
let bankruptcy_days = 3

type error =
  | Insufficient_funds of {
      cost : int;
      money : int;
    }
  | Already_owned of string
  | Not_found of string
  | Game_over
  | Invalid_price of {
      dish : string;
      low : int;
      high : int;
    }

let error_to_string = function
  | Insufficient_funds { cost; money } ->
      Printf.sprintf "Not enough money: that costs $%d and you have $%d." cost
        money
  | Already_owned name -> Printf.sprintf "You already have %s." name
  | Not_found name -> Printf.sprintf "Couldn't find %s." name
  | Game_over -> "The game is over."
  | Invalid_price { dish; low; high } ->
      Printf.sprintf "%s must cost between $%d and $%d." dish low high

let normalize s = String.lowercase_ascii (String.trim s)
let recipe_name (r : recipe) = r.name
let room_name (r : room) = r.name
let perk_name (p : perk) = p.name
let same_name a b = normalize a = normalize b

let has_duplicate_names names =
  let sorted = List.sort compare (List.map normalize names) in
  let rec go = function
    | a :: (b :: _ as rest) -> a = b || go rest
    | _ -> false
  in
  go sorted

let init ~money ~recipes ~workers ~base_seats =
  if money < 0 then invalid_arg "State.init: negative money";
  if base_seats < 0 then invalid_arg "State.init: negative base_seats";
  if has_duplicate_names (List.map recipe_name recipes) then
    invalid_arg "State.init: duplicate recipe names";
  {
    day = 1;
    money;
    reputation = initial_reputation;
    days_in_debt = 0;
    recipes;
    workers;
    rooms = [];
    perks = [];
    base_seats;
    difficulty = Normal;
  }

(* ---------- Reading ---------- *)

let day t = t.day
let money t = t.money
let recipes t = t.recipes
let workers t = t.workers
let rooms t = t.rooms
let perks t = t.perks
let sum f l = List.fold_left (fun acc x -> acc + f x) 0 l
let seats t = t.base_seats + sum (fun (r : room) -> r.seats) t.rooms
let daily_wages t = sum (fun (w : worker) -> w.wage) t.workers

let daily_upkeep t =
  sum (fun (r : room) -> r.upkeep) t.rooms
  + sum (fun (p : perk) -> p.upkeep) t.perks

let daily_fixed_costs t = daily_wages t + daily_upkeep t

let has_recipe name t =
  List.exists (fun r -> same_name (recipe_name r) name) t.recipes

let has_room name t =
  List.exists (fun r -> same_name (room_name r) name) t.rooms

let has_perk name t =
  List.exists (fun p -> same_name (perk_name p) name) t.perks

let difficulty t = t.difficulty
let set_difficulty d t = { t with difficulty = d }
let reputation t = t.reputation
let days_in_debt t = t.days_in_debt
let is_bankrupt t = t.days_in_debt >= bankruptcy_days
let is_over t = t.day > total_days || is_bankrupt t
let apply_reputation demand t = demand * (50 + t.reputation) / 100

let reputation_change ~served ~turned_away =
  (if served > 0 then 5 else 0) - (turned_away / 2)

let clamp lo hi x = max lo (min hi x)

(* ---------- Changing ---------- *)

(* [unless_over t f] is [Error Game_over] if the game has ended, else [f ()]. *)
let unless_over t f = if is_over t then Error Game_over else f ()

let spend cost t =
  unless_over t (fun () ->
      if t.money < cost then
        Error (Insufficient_funds { cost; money = t.money })
      else Ok { t with money = t.money - cost })

let add_recipe (r : recipe) t =
  unless_over t (fun () ->
      if has_recipe r.name t then Error (Already_owned r.name)
      else Ok { t with recipes = t.recipes @ [ r ] })

let hire w t =
  unless_over t (fun () -> Ok { t with workers = t.workers @ [ w ] })

let add_room (r : room) t =
  unless_over t (fun () ->
      if has_room r.name t then Error (Already_owned r.name)
      else Ok { t with rooms = t.rooms @ [ r ] })

let add_perk (p : perk) t =
  unless_over t (fun () ->
      if has_perk p.name t then Error (Already_owned p.name)
      else Ok { t with perks = t.perks @ [ p ] })

let fire i t =
  unless_over t (fun () ->
      if i < 0 || i >= List.length t.workers then
        Error (Not_found (Printf.sprintf "worker #%d" (i + 1)))
      else Ok { t with workers = List.filteri (fun j _ -> j <> i) t.workers })

let remove_room name t =
  unless_over t (fun () ->
      if not (has_room name t) then Error (Not_found (String.trim name))
      else
        let keep r = not (same_name (room_name r) name) in
        Ok { t with rooms = List.filter keep t.rooms })

let remove_perk name t =
  unless_over t (fun () ->
      if not (has_perk name t) then Error (Not_found (String.trim name))
      else
        let keep p = not (same_name (perk_name p) name) in
        Ok { t with perks = List.filter keep t.perks })

let update_recipe name f t =
  unless_over t (fun () ->
      if not (has_recipe name t) then Error (Not_found name)
      else
        Ok
          {
            t with
            recipes =
              List.map
                (fun r -> if same_name (recipe_name r) name then f r else r)
                t.recipes;
          })

let update_worker i f t =
  unless_over t (fun () ->
      if i < 0 || i >= List.length t.workers then
        Error (Not_found (Printf.sprintf "worker #%d" (i + 1)))
      else
        Ok
          {
            t with
            workers = List.mapi (fun j w -> if j = i then f w else w) t.workers;
          })

let update_reputation ~served ~turned_away t =
  if is_over t then t
  else
    {
      t with
      reputation =
        clamp 0 max_reputation
          (t.reputation + reputation_change ~served ~turned_away);
    }

let adjust_reputation n t =
  if is_over t then t
  else { t with reputation = clamp 0 max_reputation (t.reputation + n) }

let apply_profit p t = if is_over t then t else { t with money = t.money + p }

let next_day t =
  if is_over t then t
  else
    {
      t with
      day = t.day + 1;
      days_in_debt = (if t.money < 0 then t.days_in_debt + 1 else 0);
    }

(* ---------- Saving and loading ---------- *)

let save_header = "cooking-mamas-save 1"

let to_string t =
  let lines =
    [
      save_header;
      Printf.sprintf "day %d" t.day;
      Printf.sprintf "money %d" t.money;
      Printf.sprintf "reputation %d" t.reputation;
      Printf.sprintf "debt %d" t.days_in_debt;
      Printf.sprintf "seats %d" t.base_seats;
    ]
    @ (match t.difficulty with
      | Normal -> []
      | Easy -> [ "difficulty easy" ]
      | Hard -> [ "difficulty hard" ])
    @ List.map
        (fun (r : recipe) ->
          Printf.sprintf "recipe %S %d %d %d %d" r.name r.ingredient_cost
            r.price r.popularity r.level)
        t.recipes
    @ List.map
        (fun (w : worker) ->
          Printf.sprintf "worker %S %d %d %d" w.name w.speed w.skill w.wage)
        t.workers
    @ List.map
        (fun (r : room) ->
          Printf.sprintf "room %S %d %d" r.name r.seats r.upkeep)
        t.rooms
    @ List.map
        (fun (p : perk) ->
          match p.bonus with
          | Tip_bonus n -> Printf.sprintf "perk %S tips %d %d" p.name n p.upkeep
          | Speed_bonus n ->
              Printf.sprintf "perk %S speed %d %d" p.name n p.upkeep
          | Price_bonus (dish, n) ->
              Printf.sprintf "perk %S price %S %d %d" p.name dish n p.upkeep)
        t.perks
  in
  String.concat "\n" lines ^ "\n"

(* One parsed save-file line. *)
type line =
  | Number of string * int
  | Recipe_line of recipe
  | Worker_line of worker
  | Room_line of room
  | Perk_line of perk
  | Difficulty_line of difficulty

let number_keys = [ "day"; "money"; "reputation"; "debt"; "seats" ]

(* [parse_line s] is the save-file line [s], or [None] if it is malformed. *)
let parse_line s =
  let try_scan fmt f = try Some (Scanf.sscanf s fmt f) with _ -> None in
  let first_word =
    match String.index_opt s ' ' with
    | Some i -> String.sub s 0 i
    | None -> s
  in
  match first_word with
  | "recipe" ->
      try_scan "recipe %S %d %d %d %d%!"
        (fun name ingredient_cost price popularity level ->
          Recipe_line { name; ingredient_cost; price; popularity; level })
  | "worker" ->
      try_scan "worker %S %d %d %d%!" (fun name speed skill wage ->
          Worker_line { name; speed; skill; wage })
  | "room" ->
      try_scan "room %S %d %d%!" (fun name seats upkeep ->
          Room_line { name; seats; upkeep })
  | "perk" ->
      let perk name bonus upkeep = Perk_line { name; bonus; upkeep } in
      List.find_map Fun.id
        [
          try_scan "perk %S tips %d %d%!" (fun name n upkeep ->
              perk name (Tip_bonus n) upkeep);
          try_scan "perk %S speed %d %d%!" (fun name n upkeep ->
              perk name (Speed_bonus n) upkeep);
          try_scan "perk %S price %S %d %d%!" (fun name dish n upkeep ->
              perk name (Price_bonus (dish, n)) upkeep);
        ]
  | "difficulty" -> (
      match s with
      | "difficulty easy" -> Some (Difficulty_line Easy)
      | "difficulty normal" -> Some (Difficulty_line Normal)
      | "difficulty hard" -> Some (Difficulty_line Hard)
      | _ -> None)
  | key when List.mem key number_keys ->
      try_scan "%s %d%!" (fun key n -> Number (key, n))
  | _ -> None

(* [check_invariants t] is [Ok t] if [t] satisfies the RI, else an error. *)
let check_invariants t =
  let fail msg = Error ("invalid save: " ^ msg) in
  if t.day < 1 || t.day > total_days + 1 then fail "day out of range"
  else if t.reputation < 0 || t.reputation > max_reputation then
    fail "reputation out of range"
  else if t.days_in_debt < 0 || t.days_in_debt > bankruptcy_days then
    fail "debt out of range"
  else if t.base_seats < 0 then fail "negative seats"
  else if has_duplicate_names (List.map recipe_name t.recipes) then
    fail "duplicate recipe names"
  else if has_duplicate_names (List.map room_name t.rooms) then
    fail "duplicate room names"
  else if has_duplicate_names (List.map perk_name t.perks) then
    fail "duplicate perk names"
  else Ok t

let of_string s =
  let lines =
    String.split_on_char '\n' s
    |> List.mapi (fun i l -> (i + 1, String.trim l))
    |> List.filter (fun (_, l) -> l <> "")
  in
  match lines with
  | [] -> Error "empty save file"
  | (_, header) :: rest when header = save_header -> (
      (* Fold every line into the numbers seen, the difficulty (if any), and the
         items in order. *)
      let rec go nums diff recipes workers rooms perks = function
        | [] ->
            Ok
              ( nums,
                diff,
                List.rev recipes,
                List.rev workers,
                List.rev rooms,
                List.rev perks )
        | (n, l) :: rest -> (
            match parse_line l with
            | None -> Error (Printf.sprintf "line %d: can't read %S" n l)
            | Some (Number (key, v)) ->
                if List.mem_assoc key nums then
                  Error (Printf.sprintf "line %d: %s appears twice" n key)
                else go ((key, v) :: nums) diff recipes workers rooms perks rest
            | Some (Difficulty_line d) ->
                if diff <> None then
                  Error (Printf.sprintf "line %d: difficulty appears twice" n)
                else go nums (Some d) recipes workers rooms perks rest
            | Some (Recipe_line r) ->
                go nums diff (r :: recipes) workers rooms perks rest
            | Some (Worker_line w) ->
                go nums diff recipes (w :: workers) rooms perks rest
            | Some (Room_line r) ->
                go nums diff recipes workers (r :: rooms) perks rest
            | Some (Perk_line p) ->
                go nums diff recipes workers rooms (p :: perks) rest)
      in
      match go [] None [] [] [] [] rest with
      | Error _ as e -> e
      | Ok (nums, diff, recipes, workers, rooms, perks) -> (
          match
            List.find_opt (fun k -> not (List.mem_assoc k nums)) number_keys
          with
          | Some missing -> Error ("missing " ^ missing)
          | None ->
              let get k = List.assoc k nums in
              check_invariants
                {
                  day = get "day";
                  money = get "money";
                  reputation = get "reputation";
                  days_in_debt = get "debt";
                  recipes;
                  workers;
                  rooms;
                  perks;
                  base_seats = get "seats";
                  difficulty = Option.value diff ~default:Normal;
                }))
  | _ -> Error "not a Cooking Mamas save file"

let save path t =
  try
    Out_channel.with_open_text path (fun oc -> output_string oc (to_string t));
    Ok ()
  with Sys_error msg -> Error msg

let load path =
  match In_channel.with_open_text path In_channel.input_all with
  | contents -> of_string contents
  | exception Sys_error msg -> Error msg
