(* Shop catalog & upgrade logic --> restaurant, expansion rooms, chefs, etc. *)

open State

type item =
  | Recipe of recipe
  | Worker of worker
  | Room of room

(* ---------- Recipes ---------- *)

let fried_rice : recipe =
  {
    name = "Fried Rice";
    ingredient_cost = 2;
    price = 8;
    popularity = 6;
    level = 1;
  }

let ramen : recipe =
  { name = "Ramen"; ingredient_cost = 4; price = 13; popularity = 7; level = 1 }

let omurice : recipe =
  {
    name = "Omurice";
    ingredient_cost = 4;
    price = 12;
    popularity = 8;
    level = 1;
  }

let wagyu_steak : recipe =
  {
    name = "Wagyu Steak";
    ingredient_cost = 14;
    price = 38;
    popularity = 5;
    level = 1;
  }

(* ---------- Workers ---------- *)

let line_cook : worker =
  { name = "Line Cook"; speed = 10; skill = 3; wage = 25 }

let sous_chef : worker =
  { name = "Sous Chef"; speed = 14; skill = 6; wage = 40 }

let head_chef : worker =
  { name = "Head Chef"; speed = 20; skill = 9; wage = 55 }

(* ---------- Rooms ---------- *)

let patio : room = { name = "Patio"; seats = 15; upkeep = 10 }

let second_location : room =
  { name = "Second Location"; seats = 40; upkeep = 40 }

(* ---------- Starting setup ---------- *)

let starting_money = 100
let starting_recipes = [ fried_rice ]
let starting_workers = [ line_cook ]
let base_seats = 20

(* ---------- Catalog ---------- *)

(* Prices were tuned by simulating many strategies over 15 days: never buying
   anything ends with $775, while strong play reaches about $4,000 using most of
   the catalog (cooks, upgrades, Wagyu Steak, Sous Chefs, the Patio, and the
   Second Location). *)

let catalog =
  [
    (Recipe ramen, 150);
    (Recipe omurice, 200);
    (Recipe wagyu_steak, 500);
    (Worker line_cook, 100);
    (Worker sous_chef, 200);
    (Worker head_chef, 400);
    (Room patio, 250);
    (Room second_location, 800);
  ]

let item_name = function
  | Recipe r -> r.name
  | Worker w -> w.name
  | Room r -> r.name

let normalize s = String.lowercase_ascii (String.trim s)

let item_cost i =
  List.find_map
    (fun (i', cost) -> if item_name i' = item_name i then Some cost else None)
    catalog

let find_item name =
  let key = normalize name in
  List.find_map
    (fun (i, _) -> if normalize (item_name i) = key then Some i else None)
    catalog

let can_afford money cost = money >= cost

let describe = function
  | Recipe r ->
      Printf.sprintf
        "%s (Lv %d): sells $%d, costs $%d to make, popularity %d/10" r.name
        r.level r.price r.ingredient_cost r.popularity
  | Worker w ->
      Printf.sprintf "%s: speed %d, skill %d/10, wage $%d/day" w.name w.speed
        w.skill w.wage
  | Room r ->
      Printf.sprintf "%s: +%d seats, upkeep $%d/day" r.name r.seats r.upkeep

(* ---------- Upgrades ---------- *)

let upgrade_cost (r : recipe) = 75 * r.level

let upgrade_recipe (r : recipe) =
  {
    r with
    level = r.level + 1;
    price = r.price + 2;
    popularity = min max_popularity (r.popularity + 1);
  }

let train_cost (w : worker) = 40 + (20 * w.skill)

let train_worker (w : worker) =
  {
    w with
    skill = min max_skill (w.skill + 1);
    speed = w.speed + 1;
    wage = w.wage + 5;
  }

(* ---------- Applying purchases to the game state ---------- *)

let new_game () =
  State.init ~money:starting_money ~recipes:starting_recipes
    ~workers:starting_workers ~base_seats

let ( let* ) = Result.bind

(* [if_playing t f] is [Error Game_over] once the game has ended, else [f ()].
   Checking this first means a finished game always reports [Game_over], rather
   than [Not_found] or [Already_owned]. *)
let if_playing t f = if State.is_over t then Error State.Game_over else f ()

let buy name t =
  if_playing t @@ fun () ->
  match find_item name with
  | None -> Error (State.Not_found (String.trim name))
  | Some item -> (
      (* Every catalog item has a cost, so this default is never used. *)
      let cost = Option.value (item_cost item) ~default:0 in
      (* Check ownership before paying, so a refused purchase costs nothing. *)
      match item with
      | Recipe r when State.has_recipe r.name t ->
          Error (State.Already_owned r.name)
      | Room r when State.has_room r.name t ->
          Error (State.Already_owned r.name)
      | _ -> (
          let* t = State.spend cost t in
          match item with
          | Recipe r -> State.add_recipe r t
          | Worker w -> State.hire w t
          | Room r -> State.add_room r t))

let upgrade name t =
  if_playing t @@ fun () ->
  match
    List.find_opt
      (fun (r : recipe) -> normalize r.name = normalize name)
      (State.recipes t)
  with
  | None -> Error (State.Not_found (String.trim name))
  | Some r ->
      let* t = State.spend (upgrade_cost r) t in
      State.update_recipe r.name upgrade_recipe t

let train i t =
  if_playing t @@ fun () ->
  (* [List.nth_opt] raises on a negative index, so check that first. *)
  match if i < 0 then None else List.nth_opt (State.workers t) i with
  | None -> Error (State.Not_found (Printf.sprintf "worker #%d" (i + 1)))
  | Some w ->
      let* t = State.spend (train_cost w) t in
      State.update_worker i train_worker t

(* ---------- End-of-game score ---------- *)

let same_kind a b =
  match (a, b) with
  | Recipe _, Recipe _ | Worker _, Worker _ | Room _, Room _ -> true
  | _ -> false

let resale_value item =
  let name = normalize (item_name item) in
  match
    List.find_opt
      (fun (i, _) -> same_kind i item && normalize (item_name i) = name)
      catalog
  with
  | Some (_, cost) -> cost / 2
  | None -> 0

let asset_value t =
  let sum f l = List.fold_left (fun acc x -> acc + resale_value (f x)) 0 l in
  sum (fun r -> Recipe r) (State.recipes t)
  + sum (fun w -> Worker w) (State.workers t)
  + sum (fun r -> Room r) (State.rooms t)

let score t = State.money t + asset_value t
