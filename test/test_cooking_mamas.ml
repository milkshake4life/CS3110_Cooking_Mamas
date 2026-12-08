open OUnit2
open Cooking_mamas
open State
open Shop

let ramen : recipe =
  { name = "Ramen"; ingredient_cost = 4; price = 13; popularity = 7; level = 1 }

let maxed : recipe = { ramen with popularity = max_popularity; level = 4 }
let cook : worker = { name = "Cook"; speed = 10; skill = 3; wage = 25 }
let expert : worker = { cook with skill = max_skill }

(* ---------- Catalog sanity ---------- *)

let all_items =
  List.map fst catalog
  @ List.map (fun r -> Recipe r) starting_recipes
  @ List.map (fun w -> Worker w) starting_workers

let valid_item = function
  | Recipe r ->
      r.ingredient_cost > 0
      && r.price > r.ingredient_cost
      && r.level >= 1 && r.popularity >= 1
      && r.popularity <= max_popularity
  | Worker w ->
      w.speed > 0 && w.wage > 0 && w.skill >= 1 && w.skill <= max_skill
  | Room r -> r.seats > 0 && r.upkeep > 0
  | Perk p -> (
      p.upkeep > 0
      &&
      match p.bonus with
      | Tip_bonus n | Speed_bonus n -> n > 0
      | Price_bonus (dish, n) ->
          (* The dish must be one the player can actually get. *)
          n > 0
          && (List.exists (fun (r : recipe) -> r.name = dish) starting_recipes
             || List.exists (fun (i, _) -> item_name i = dish) catalog))

let catalog_tests =
  [
    ( "every item has valid stats" >:: fun _ ->
      List.iter
        (fun i -> assert_bool (item_name i ^ " is invalid") (valid_item i))
        all_items );
    ( "every catalog cost is positive" >:: fun _ ->
      List.iter (fun (_, c) -> assert_bool "cost <= 0" (c > 0)) catalog );
    ( "catalog names are unique" >:: fun _ ->
      let names = List.map (fun (i, _) -> item_name i) catalog in
      assert_equal (List.length names)
        (List.length (List.sort_uniq compare names)) );
    ( "catalog sells every kind of item" >:: fun _ ->
      (* The shop needs at least one recipe, worker, and room so every kind of
         purchase is possible. Unlike a fixed count, this keeps passing as more
         items are added. *)
      let has p = List.exists (fun (i, _) -> p i) catalog in
      assert_bool "a recipe"
        (has (function
          | Recipe _ -> true
          | _ -> false));
      assert_bool "a worker"
        (has (function
          | Worker _ -> true
          | _ -> false));
      assert_bool "a room"
        (has (function
          | Room _ -> true
          | _ -> false)) );
    ( "starting setup is non-empty" >:: fun _ ->
      assert_bool "recipes" (starting_recipes <> []);
      assert_bool "workers" (starting_workers <> []);
      assert_bool "money" (starting_money > 0);
      assert_bool "seats" (base_seats > 0) );
    ( "starting day is profitable" >:: fun _ ->
      (* Rough check: if every worker serves at full speed (capped by seats)
         using the lowest-margin starter recipe, the day should still net a
         profit after wages. *)
      let st = Shop.new_game () in
      let next_st, report = Simulation.simulate_day st in
      assert_bool "net profit is positive on day 1" (report.net_profit > 0);
      assert_equal (State.money st + report.net_profit) (State.money next_st);
      assert_equal 2 (State.day next_st) );
  ]

(* ---------- Lookup ---------- *)

let lookup_tests =
  [
    ( "find_item exact name" >:: fun _ ->
      assert_equal (Some "Ramen") (Option.map item_name (find_item "Ramen")) );
    ( "find_item ignores case and whitespace" >:: fun _ ->
      assert_equal (Some "Head Chef")
        (Option.map item_name (find_item "  head CHEF ")) );
    ("find_item unknown" >:: fun _ -> assert_equal None (find_item "Pizza"));
    ("find_item empty" >:: fun _ -> assert_equal None (find_item ""));
    ( "item_cost of catalog item" >:: fun _ ->
      assert_equal (Some 250) (Option.bind (find_item "Patio") item_cost) );
    ( "item_cost of unsold item" >:: fun _ ->
      assert_equal None (item_cost (Worker cook)) );
    ( "describe starts with name" >:: fun _ ->
      List.iter
        (fun (i, _) ->
          let d = describe i and n = item_name i in
          assert_equal n (String.sub d 0 (String.length n)))
        catalog );
  ]

(* ---------- Affordability ---------- *)

let afford_tests =
  [
    ("exactly enough" >:: fun _ -> assert_bool "" (can_afford 150 150));
    ("one short" >:: fun _ -> assert_bool "" (not (can_afford 149 150)));
    ("plenty" >:: fun _ -> assert_bool "" (can_afford 1000 150));
    ("zero cost" >:: fun _ -> assert_bool "" (can_afford 0 0));
  ]

(* ---------- Upgrades ---------- *)

let upgrade_tests =
  [
    ( "upgrade raises level and price" >:: fun _ ->
      let r = upgrade_recipe ramen in
      assert_equal 2 r.level ~printer:string_of_int;
      assert_bool "price" (r.price > ramen.price);
      assert_equal ramen.name r.name;
      assert_equal ramen.ingredient_cost r.ingredient_cost );
    ( "upgrade raises popularity" >:: fun _ ->
      assert_equal 8 (upgrade_recipe ramen).popularity ~printer:string_of_int );
    ( "upgrade caps popularity" >:: fun _ ->
      assert_equal max_popularity (upgrade_recipe maxed).popularity
        ~printer:string_of_int );
    ( "upgrade cost grows with level" >:: fun _ ->
      assert_bool "" (upgrade_cost (upgrade_recipe ramen) > upgrade_cost ramen)
    );
    ( "train raises skill, speed, wage" >:: fun _ ->
      let w = train_worker cook in
      assert_equal 4 w.skill ~printer:string_of_int;
      assert_bool "speed" (w.speed > cook.speed);
      assert_bool "wage" (w.wage > cook.wage) );
    ( "train caps skill" >:: fun _ ->
      assert_equal max_skill (train_worker expert).skill ~printer:string_of_int
    );
    ( "train cost grows with skill" >:: fun _ ->
      assert_bool "" (train_cost (train_worker cook) > train_cost cook) );
  ]

(* ---------- Perks, firing, selling, and difficulty ----------

   Expected values are worked out by hand from the starting game: $100, Fried
   Rice ($2 to make, sells $8, popularity 6), one Line Cook (speed 10, skill 3,
   wage $25), 20 seats, and reputation 50 (which leaves demand unchanged). An
   unchanged day has 18 customers arrive and 10 served, for revenue 80, tips 10
   * (3 / 2) = 10, ingredients 20, and wages 25: net $45. [rich ()] is the
   starting game with $1100, so purchases always succeed. *)

let pi = string_of_int

let ok = function
  | Ok t -> t
  | Error e -> assert_failure ("unexpected error: " ^ error_to_string e)

let err = function
  | Ok _ -> assert_failure "expected an error"
  | Error e -> e

let rich () = State.apply_profit 1000 (Shop.new_game ())

let finished () =
  let rec go t = if State.is_over t then t else go (State.next_day t) in
  go (Shop.new_game ())

let worker_names t = List.map (fun (w : worker) -> w.name) (State.workers t)
let report t = snd (Simulation.simulate_day t)

let perk_tests =
  [
    ( "buying a perk pays for it and adds its upkeep" >:: fun _ ->
      let t = ok (buy "Cozy Decor" (rich ())) in
      assert_equal 800 (State.money t) ~printer:pi;
      assert_bool "owned" (State.has_perk "cozy decor" t);
      assert_equal 10 (State.daily_upkeep t) ~printer:pi );
    ( "a perk can't be bought twice" >:: fun _ ->
      let t = ok (buy "Big Kitchen" (rich ())) in
      assert_equal (Already_owned "Big Kitchen") (err (buy "big kitchen" t)) );
    ( "a perk the player can't afford is refused" >:: fun _ ->
      assert_equal
        (Insufficient_funds { cost = 300; money = 100 })
        (err (buy "Cozy Decor" (Shop.new_game ()))) );
    ( "a specialist needs their dish on the menu" >:: fun _ ->
      let t = rich () in
      assert_equal (Not_found "Ramen on your menu")
        (err (buy "Ramen Specialist" t)) );
    ( "a specialist can be hired once their dish is on the menu" >:: fun _ ->
      let t = ok (buy "Ramen" (rich ())) in
      let t = ok (buy "Ramen Specialist" t) in
      (* 1100 - 150 for Ramen - 200 for the specialist *)
      assert_equal 750 (State.money t) ~printer:pi );
    ( "Cozy Decor adds $2 in tips per dish" >:: fun _ ->
      let r = report (ok (buy "Cozy Decor" (rich ()))) in
      (* tips 10 * (1 + 2) = 30; upkeep 10; net 80 + 30 - 20 - 25 - 10 *)
      assert_equal 30 r.tips ~printer:pi;
      assert_equal 10 r.upkeep ~printer:pi;
      assert_equal 55 r.net_profit ~printer:pi );
    ( "the Big Kitchen makes the staff 30% faster" >:: fun _ ->
      let t = ok (buy "Big Kitchen" (rich ())) in
      (* speed 10 * 130 / 100 = 13 *)
      assert_equal 13 (Simulation.service_capacity t) ~printer:pi;
      let r = report t in
      (* 13 served: revenue 104, tips 13, ingredients 26, wages 25, upkeep 15 *)
      assert_equal 13 r.customers_served ~printer:pi;
      assert_equal 51 r.net_profit ~printer:pi;
      (* 18 wanted to come, 13 served *)
      assert_equal 5 r.turned_away ~printer:pi );
    ( "the Big Kitchen does nothing without staff" >:: fun _ ->
      let t = ok (fire 0 (ok (buy "Big Kitchen" (rich ())))) in
      assert_equal 0 (Simulation.service_capacity t) ~printer:pi );
    ( "a specialist raises only their dish's price" >:: fun _ ->
      let t = ok (buy "Ramen" (rich ())) in
      let t = ok (buy "Ramen Specialist" t) in
      let prices =
        List.map
          (fun (r : recipe) -> (r.name, r.price))
          (Simulation.boosted_menu t)
      in
      assert_equal [ ("Fried Rice", 8); ("Ramen", 17) ] prices;
      (* The menu itself keeps the base price. *)
      assert_equal [ 8; 13 ]
        (List.map (fun (r : recipe) -> r.price) (State.recipes t));
      (* Popularity 6 + 7 = 13, so customers 0-5 order Fried Rice and 6-9 Ramen:
         revenue 6 * 8 + 4 * 17 = 116; ingredients 6 * 2 + 4 * 4 = 28; tips 10;
         wages 25; upkeep 15. *)
      let r = report t in
      assert_equal 116 r.revenue ~printer:pi;
      assert_equal 58 r.net_profit ~printer:pi );
    ( "perks are described by what they do" >:: fun _ ->
      let d name = describe (Option.get (find_item name)) in
      assert_equal "Cozy Decor: +$2 tips on every dish, upkeep $10/day"
        (d "Cozy Decor") ~printer:Fun.id;
      assert_equal "Big Kitchen: staff work 30% faster, upkeep $15/day"
        (d "Big Kitchen") ~printer:Fun.id;
      assert_equal "Ramen Specialist: Ramen sells for $4 more, upkeep $15/day"
        (d "Ramen Specialist") ~printer:Fun.id );
    ( "perks count toward the score at half price" >:: fun _ ->
      let t = ok (buy "Cozy Decor" (rich ())) in
      (* the starting Line Cook is worth $50, Cozy Decor $150 *)
      assert_equal 200 (asset_value t) ~printer:pi;
      assert_equal 1000 (score t) ~printer:pi );
    ( "perks survive saving and loading" >:: fun _ ->
      let t = ok (buy "Ramen" (rich ())) in
      let t = ok (buy "Ramen Specialist" t) in
      let t = ok (buy "Cozy Decor" t) in
      let t = ok (buy "Big Kitchen" t) in
      let text = State.to_string t in
      assert_bool "price perk line"
        (List.mem "perk \"Ramen Specialist\" price \"Ramen\" 4 15"
           (String.split_on_char '\n' text));
      assert_equal (Ok t) (State.of_string text) );
    ( "a save with a repeated perk is rejected" >:: fun _ ->
      let t = ok (buy "Cozy Decor" (rich ())) in
      let text = State.to_string t ^ "perk \"cozy decor\" tips 1 1\n" in
      assert_equal (Error "invalid save: duplicate perk names")
        (State.of_string text) );
    ( "a malformed perk line is rejected" >:: fun _ ->
      let text = State.to_string (rich ()) ^ "perk \"Lamp\" glow 1 1\n" in
      assert_bool "loaded" (Result.is_error (State.of_string text)) );
  ]

let fire_tests =
  [
    ( "firing the only worker leaves no staff" >:: fun _ ->
      let t = ok (fire 0 (Shop.new_game ())) in
      assert_equal [] (worker_names t);
      assert_equal 0 (State.daily_wages t) ~printer:pi;
      (* firing is free *)
      assert_equal 100 (State.money t) ~printer:pi );
    ( "firing keeps the other workers in order" >:: fun _ ->
      let t = ok (buy "Sous Chef" (rich ())) in
      let t = ok (fire 1 (ok (buy "Head Chef" t))) in
      assert_equal [ "Line Cook"; "Head Chef" ] (worker_names t) );
    ( "firing a worker who isn't there" >:: fun _ ->
      assert_equal (Not_found "worker #2") (err (fire 1 (Shop.new_game ())));
      assert_equal (Not_found "worker #0") (err (fire (-1) (Shop.new_game ())))
    );
    ( "no firing after the game ends" >:: fun _ ->
      assert_equal Game_over (err (fire 0 (finished ()))) );
    ( "a fired worker no longer serves or gets paid" >:: fun _ ->
      let t = ok (fire 0 (ok (buy "Line Cook" (rich ())))) in
      (* back to one cook: the usual $45 day *)
      assert_equal 45 (report t).net_profit ~printer:pi );
  ]

let sell_tests =
  [
    ( "selling a room refunds half its cost" >:: fun _ ->
      let t = ok (sell "patio" (ok (buy "Patio" (rich ())))) in
      (* 1100 - 250 + 125 *)
      assert_equal 975 (State.money t) ~printer:pi;
      assert_bool "still owned" (not (State.has_room "Patio" t));
      assert_equal 20 (State.seats t) ~printer:pi );
    ( "selling a perk refunds half its cost" >:: fun _ ->
      let t = ok (sell " Cozy Decor " (ok (buy "Cozy Decor" (rich ())))) in
      assert_equal 950 (State.money t) ~printer:pi;
      assert_equal 0 (State.daily_upkeep t) ~printer:pi );
    ( "selling refunds exactly what the item adds to the score" >:: fun _ ->
      let t = ok (buy "Second Location" (rich ())) in
      assert_equal (score t) (score (ok (sell "Second Location" t))) ~printer:pi
    );
    ( "a sold room can be bought again" >:: fun _ ->
      let t = ok (sell "Patio" (ok (buy "Patio" (rich ())))) in
      assert_bool "owned" (State.has_room "Patio" (ok (buy "Patio" t))) );
    ( "only owned rooms and perks can be sold" >:: fun _ ->
      let t = rich () in
      assert_equal (Not_found "Patio") (err (sell "Patio" t));
      assert_equal (Not_found "Big Kitchen") (err (sell "Big Kitchen" t));
      assert_equal (Not_found "Fried Rice") (err (sell "Fried Rice" t));
      assert_equal (Not_found "Line Cook") (err (sell "Line Cook" t));
      assert_equal (Not_found "Pizza") (err (sell " Pizza " t)) );
    ( "no selling after the game ends" >:: fun _ ->
      assert_equal Game_over (err (sell "Patio" (finished ()))) );
  ]

let difficulty_tests =
  [
    ( "each difficulty starts with its own money" >:: fun _ ->
      let money d = State.money (new_game ~difficulty:d ()) in
      assert_equal 250 (money Easy) ~printer:pi;
      assert_equal 100 (money Normal) ~printer:pi;
      assert_equal 40 (money Hard) ~printer:pi );
    ( "the default difficulty is Normal" >:: fun _ ->
      assert_equal starting_money (State.money (new_game ())) ~printer:pi;
      assert_equal starting_money (starting_money_for Normal) ~printer:pi );
    ( "difficulty changes only the money" >:: fun _ ->
      let e = new_game ~difficulty:Easy () in
      let h = new_game ~difficulty:Hard () in
      assert_equal (State.recipes e) (State.recipes h);
      assert_equal (State.workers e) (State.workers h);
      assert_equal (State.seats e) (State.seats h) ~printer:pi;
      assert_equal (State.reputation e) (State.reputation h) ~printer:pi );
    ( "difficulty_of_string accepts names, letters, and numbers" >:: fun _ ->
      List.iter
        (fun (s, d) -> assert_equal (Some d) (difficulty_of_string s) ~msg:s)
        [
          ("easy", Easy);
          (" EASY ", Easy);
          ("e", Easy);
          ("1", Easy);
          ("Normal", Normal);
          ("n", Normal);
          ("2", Normal);
          ("hard", Hard);
          ("H", Hard);
          ("3", Hard);
        ] );
    ( "difficulty_of_string rejects anything else" >:: fun _ ->
      List.iter
        (fun s -> assert_equal None (difficulty_of_string s) ~msg:s)
        [ ""; "4"; "0"; "medium"; "easy mode" ] );
    ( "difficulty names round-trip" >:: fun _ ->
      List.iter
        (fun d ->
          assert_equal (Some d) (difficulty_of_string (difficulty_to_string d)))
        [ Easy; Normal; Hard ] );
  ]

let () =
  run_test_tt_main
    ("cooking_mamas"
    >::: [
           "catalog" >::: catalog_tests;
           "lookup" >::: lookup_tests;
           "afford" >::: afford_tests;
           "upgrades" >::: upgrade_tests;
           "perks" >::: perk_tests;
           "fire" >::: fire_tests;
           "sell" >::: sell_tests;
           "difficulty" >::: difficulty_tests;
         ])
