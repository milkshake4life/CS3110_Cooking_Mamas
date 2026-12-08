open OUnit2
open Cooking_mamas
open State
open Shop
open Simulation

(* ---------- Helpers ---------- *)

let pi = string_of_int

let ok = function
  | Ok t -> t
  | Error e -> assert_failure ("unexpected error: " ^ error_to_string e)

let rice : recipe =
  {
    name = "Fried Rice";
    ingredient_cost = 2;
    price = 8;
    popularity = 6;
    level = 1;
  }

let ramen : recipe =
  { name = "Ramen"; ingredient_cost = 4; price = 13; popularity = 7; level = 1 }

let cook : worker = { name = "Line Cook"; speed = 10; skill = 3; wage = 25 }
let chef : worker = { name = "Head Chef"; speed = 15; skill = 9; wage = 90 }
let patio : room = { name = "Patio"; seats = 10; upkeep = 15 }

(* ---------- Basic & Edge Case Simulation ---------- *)

let basic_tests =
  [
    ( "starting game day 1 matches intended math" >:: fun _ ->
      let start = Shop.new_game () in
      let t, report = simulate_day start in
      (* menu_pop = 6 -> demand = 3 * 6 = 18 -> arrived = 18 (20 seats) ->
         served = 10 (cook speed). revenue = 10 * 8 = 80; tips = 10 * (skill 3 /
         2 = 1) = 10; ingredients = 10 * 2 = 20; wages = 25; upkeep = 0.
         net_profit = 80 + 10 - 20 - 25 = 45 -> money = 145, day = 2 *)
      assert_equal 1 report.day ~printer:pi;
      assert_equal 18 report.customers_arrived ~printer:pi;
      assert_equal 10 report.customers_served ~printer:pi;
      assert_equal 80 report.revenue ~printer:pi;
      assert_equal 10 report.tips ~printer:pi;
      assert_equal 20 report.ingredient_costs ~printer:pi;
      assert_equal 25 report.wages ~printer:pi;
      assert_equal 0 report.upkeep ~printer:pi;
      assert_equal 45 report.net_profit ~printer:pi;
      assert_equal 145 (money t) ~printer:pi;
      assert_equal 2 (day t) ~printer:pi );
    ( "empty menu serves zero customers and loses fixed costs" >:: fun _ ->
      let st = init ~money:50 ~recipes:[] ~workers:[ cook ] ~base_seats:20 in
      let t, report = simulate_day st in
      assert_equal 0 report.customers_arrived ~printer:pi;
      assert_equal 0 report.customers_served ~printer:pi;
      assert_equal 0 report.revenue ~printer:pi;
      assert_equal 0 report.ingredient_costs ~printer:pi;
      assert_equal 25 report.wages ~printer:pi;
      assert_equal (-25) report.net_profit ~printer:pi;
      assert_equal 25 (money t) ~printer:pi );
    ( "zero workers serves zero customers even with high demand" >:: fun _ ->
      let st = init ~money:50 ~recipes:[ rice ] ~workers:[] ~base_seats:20 in
      let t, report = simulate_day st in
      (* demand 3 * 6 = 18 arrive, but nobody can serve them *)
      assert_equal 18 report.customers_arrived ~printer:pi;
      assert_equal 0 report.customers_served ~printer:pi;
      assert_equal 0 report.revenue ~printer:pi;
      assert_equal 0 report.tips ~printer:pi;
      assert_equal 0 report.net_profit ~printer:pi;
      assert_equal 50 (money t) ~printer:pi );
    ( "seeded simulation produces deterministic reproducible results"
    >:: fun _ ->
      let start1 = Shop.new_game () in
      let start2 = Shop.new_game () in
      let _, report1 = simulate_day ~seed:42 start1 in
      let _, report2 = simulate_day ~seed:42 start2 in
      assert_equal report1.customers_arrived report2.customers_arrived
        ~printer:pi;
      assert_equal report1.net_profit report2.net_profit ~printer:pi );
  ]

(* ---------- Capacity, Speed & Multi-Dish Tests ---------- *)

let scaling_tests =
  [
    ( "seating capacity caps customer arrivals" >:: fun _ ->
      (* Fried Rice (pop 6) + Ramen (pop 7) = 13 pop -> demand = 39, but
         base_seats = 20 caps arrivals at 20 *)
      let st =
        init ~money:100 ~recipes:[ rice; ramen ] ~workers:[ cook; chef ]
          ~base_seats:20
      in
      let _, report = simulate_day st in
      assert_equal 20 report.customers_arrived ~printer:pi;
      assert_equal 20 report.customers_served ~printer:pi );
    ( "rooms increase seating capacity and deduct daily upkeep" >:: fun _ ->
      let st =
        init ~money:500 ~recipes:[ rice; ramen ] ~workers:[ cook; chef ]
          ~base_seats:20
      in
      let st = ok (add_room patio st) in
      (* Seats = 30 caps demand 39 at 30 arrivals; worker speed = 25 caps
         served *)
      let _, report = simulate_day st in
      assert_equal 30 report.customers_arrived ~printer:pi;
      assert_equal 25 report.customers_served ~printer:pi;
      assert_equal 15 report.upkeep ~printer:pi;
      assert_equal 115 report.wages ~printer:pi );
    ( "multi-day simulation advances days and accumulates money" >:: fun _ ->
      let t0 = Shop.new_game () in
      let t1, _ = simulate_day t0 in
      let t2, _ = simulate_day t1 in
      assert_equal 3 (day t2) ~printer:pi;
      assert_equal 190 (money t2) ~printer:pi (* 100 + 45 + 45 *) );
  ]

(* ---------- Skill, randomness, and the end of the game ---------- *)

let other_tests =
  [
    ( "tip per dish is half the average skill, rounded down" >:: fun _ ->
      assert_equal 0 (tip_per_dish []) ~printer:pi;
      assert_equal 1 (tip_per_dish [ cook ]) ~printer:pi (* 3 / 2 *);
      assert_equal 4 (tip_per_dish [ chef ]) ~printer:pi (* 9 / 2 *);
      (* skills 3 and 9 average 6 -> 3 *)
      assert_equal 3 (tip_per_dish [ cook; chef ]) ~printer:pi );
    ( "skilled staff earn more tips" >:: fun _ ->
      (* Fried Rice only: demand 18 arrive, cook + chef (speed 25) serve all 18.
         revenue 18 * 8 = 144; tips 18 * 3 = 54; ingredients 36; wages 25 + 90 =
         115. net = 144 + 54 - 36 - 115 = 47 *)
      let st =
        init ~money:0 ~recipes:[ rice ] ~workers:[ cook; chef ] ~base_seats:20
      in
      let _, report = simulate_day st in
      assert_equal 18 report.customers_served ~printer:pi;
      assert_equal 54 report.tips ~printer:pi;
      assert_equal 47 report.net_profit ~printer:pi );
    ( "seeded demand stays within 10% and actually varies" >:: fun _ ->
      (* Fried Rice + Ramen with plenty of seats and staff: demand 39, so the
         swing is 39 / 10 = 3 either way: 36 to 42. *)
      let st =
        init ~money:0 ~recipes:[ rice; ramen ] ~workers:[ chef; chef; chef ]
          ~base_seats:100
      in
      let arrivals =
        List.init 200 (fun seed ->
            (snd (simulate_day ~seed st)).customers_arrived)
      in
      List.iter
        (fun a -> assert_bool (pi a ^ " is outside 36-42") (a >= 36 && a <= 42))
        arrivals;
      assert_bool "every seed gave the same demand"
        (List.length (List.sort_uniq compare arrivals) > 1) );
    ( "no seed means no variance" >:: fun _ ->
      let st = Shop.new_game () in
      assert_equal 18 (snd (simulate_day st)).customers_arrived ~printer:pi );
    ( "simulating after the game ends changes nothing" >:: fun _ ->
      let rec finish t = if is_over t then t else finish (next_day t) in
      let over = finish (Shop.new_game ()) in
      let t, report = simulate_day ~seed:7 over in
      assert_equal (money over) (money t) ~printer:pi;
      assert_equal 16 (day t) ~printer:pi;
      assert_equal 16 report.day ~printer:pi;
      assert_equal 0 report.customers_served ~printer:pi;
      assert_equal 0 report.net_profit ~printer:pi );
  ]

(* ---------- Reputation and bankruptcy ---------- *)

(* [with_reputation r t] is [t] with reputation [r], via a save file. *)
let with_reputation r t =
  let text =
    String.split_on_char '\n' (to_string t)
    |> List.map (fun l ->
        if String.starts_with ~prefix:"reputation " l then "reputation " ^ pi r
        else l)
    |> String.concat "\n"
  in
  match of_string text with
  | Ok t -> t
  | Error e -> assert_failure e

let reputation_tests =
  [
    ( "the report shows who was turned away and the new reputation" >:: fun _ ->
      (* demand 18, served 10: 8 turned away -> 5 - 8 / 2 = +1 -> 51 *)
      let t, report = simulate_day (Shop.new_game ()) in
      assert_equal 8 report.turned_away ~printer:pi;
      assert_equal 1 report.reputation_change ~printer:pi;
      assert_equal 51 report.reputation ~printer:pi;
      assert_equal 51 (reputation t) ~printer:pi );
    ( "turning many away loses reputation" >:: fun _ ->
      (* Fried Rice + Ramen: demand 3 * 13 = 39, 20 seats, cook serves 10: 29
         turned away -> 5 - 14 = -9 -> 41 *)
      let st =
        init ~money:0 ~recipes:[ rice; ramen ] ~workers:[ cook ] ~base_seats:20
      in
      let _, report = simulate_day st in
      assert_equal 29 report.turned_away ~printer:pi;
      assert_equal (-9) report.reputation_change ~printer:pi;
      assert_equal 41 report.reputation ~printer:pi );
    ( "high reputation brings more customers" >:: fun _ ->
      (* reputation 100: demand 18 * 150 / 100 = 27; 20 seats; cook serves 10.
         17 turned away -> 5 - 8 = -3 -> 97 *)
      let _, report = simulate_day (with_reputation 100 (Shop.new_game ())) in
      assert_equal 20 report.customers_arrived ~printer:pi;
      assert_equal 17 report.turned_away ~printer:pi;
      assert_equal 97 report.reputation ~printer:pi );
    ( "low reputation brings fewer customers" >:: fun _ ->
      (* reputation 0: demand 18 * 50 / 100 = 9; cook serves all 9, so nobody is
         turned away -> +5. Profit: revenue 72, tips 9, ingredients 18, wages 25
         -> 38 *)
      let _, report = simulate_day (with_reputation 0 (Shop.new_game ())) in
      assert_equal 9 report.customers_served ~printer:pi;
      assert_equal 0 report.turned_away ~printer:pi;
      assert_equal 5 report.reputation ~printer:pi;
      assert_equal 38 report.net_profit ~printer:pi );
    ( "reputation change in the report is after clamping" >:: fun _ ->
      (* reputation 100, demand 27, plenty of seats and staff: all 27 served, +5
         would pass 100, so the change is 0 *)
      let st =
        with_reputation 100
          (init ~money:0 ~recipes:[ rice ] ~workers:[ chef; chef ]
             ~base_seats:100)
      in
      let _, report = simulate_day st in
      assert_equal 27 report.customers_served ~printer:pi;
      assert_equal 0 report.reputation_change ~printer:pi;
      assert_equal 100 report.reputation ~printer:pi );
    ( "three losing days in a row end the game" >:: fun _ ->
      (* An empty menu earns nothing and pays the cook $25 a day: money 0 -> -25
         -> -50 -> -75, in debt after each day. *)
      let st = init ~money:0 ~recipes:[] ~workers:[ cook ] ~base_seats:20 in
      let t1, _ = simulate_day st in
      let t2, _ = simulate_day t1 in
      assert_equal 2 (days_in_debt t2) ~printer:pi;
      assert_bool "still playing after 2 days" (not (is_over t2));
      let t3, _ = simulate_day t2 in
      assert_equal (-75) (money t3) ~printer:pi;
      assert_bool "bankrupt" (is_bankrupt t3);
      assert_bool "game over" (is_over t3);
      assert_equal 4 (day t3) ~printer:pi;
      (* nothing more happens after bankruptcy *)
      let t4, report = simulate_day t3 in
      assert_equal (-75) (money t4) ~printer:pi;
      assert_equal 0 report.net_profit ~printer:pi );
  ]

(* ---------- Prices ----------

   The starting game sells Fried Rice (popularity 6) at its list price of $8.
   [appeal] scales popularity by (2 * list - price) / list, rounded down, at
   least 1. *)

let start () = Shop.new_game ()
let rich () = State.apply_profit 1000 (start ())
let priced p t = ok (Shop.set_price "Fried Rice" p t)

let rice_appeal t =
  match Simulation.boosted_menu t with
  | r :: _ -> r.popularity
  | [] -> assert_failure "empty menu"

let price_tests =
  [
    ( "list prices follow the catalog and upgrades" >:: fun _ ->
      assert_equal 8 (Shop.list_price rice) ~printer:pi;
      assert_equal 13 (Shop.list_price ramen) ~printer:pi;
      (* level 3: 8 + 2 * 2 *)
      assert_equal 12 (Shop.list_price { rice with level = 3 }) ~printer:pi;
      (* a price the player set doesn't change the list price *)
      assert_equal 8 (Shop.list_price { rice with price = 15 }) ~printer:pi );
    ( "a recipe the shop doesn't sell lists at its own price" >:: fun _ ->
      let toast = { rice with name = "Toast"; price = 5 } in
      assert_equal 5 (Shop.list_price toast) ~printer:pi;
      assert_equal 6 (appeal toast) ~printer:pi );
    ( "price range is ingredient cost + 1 to twice the list price" >:: fun _ ->
      assert_equal (3, 16) (Shop.price_range rice);
      assert_equal (5, 26) (Shop.price_range ramen) );
    ( "appeal at different prices" >:: fun _ ->
      List.iter
        (fun (price, expected) ->
          assert_equal expected
            (appeal { rice with price })
            ~printer:pi ~msg:(pi price))
        (* 6 * (16 - p) / 8 *)
        [ (8, 6); (10, 4); (12, 3); (15, 1); (16, 1); (4, 9); (3, 9) ] );
    ( "setting a price changes the menu" >:: fun _ ->
      let t = ok (Shop.set_price " fried RICE " 10 (start ())) in
      assert_equal [ 10 ]
        (List.map (fun (r : recipe) -> r.price) (State.recipes t));
      (* free *)
      assert_equal 100 (State.money t) ~printer:pi;
      assert_equal 4 (rice_appeal t) ~printer:pi );
    ( "prices at the edges of the range are allowed" >:: fun _ ->
      assert_equal 1 (rice_appeal (priced 16 (start ()))) ~printer:pi;
      assert_equal 9 (rice_appeal (priced 3 (start ()))) ~printer:pi );
    ( "prices outside the range are refused" >:: fun _ ->
      let refused = Invalid_price { dish = "Fried Rice"; low = 3; high = 16 } in
      assert_equal (Error refused) (Shop.set_price "Fried Rice" 2 (start ()));
      assert_equal (Error refused) (Shop.set_price "fried rice" 17 (start ()));
      assert_equal "Fried Rice must cost between $3 and $16."
        (error_to_string refused) ~printer:Fun.id );
    ( "only dishes on the menu can be priced" >:: fun _ ->
      assert_equal (Error (Not_found "Ramen"))
        (Shop.set_price "Ramen" 10 (start ())) );
    ( "no pricing after the game ends" >:: fun _ ->
      let rec finish t = if is_over t then t else finish (next_day t) in
      assert_equal (Error Game_over)
        (Shop.set_price "Fried Rice" 10 (finish (start ()))) );
    ( "upgrading keeps the markup in step with the list price" >:: fun _ ->
      let t = ok (Shop.upgrade "Fried Rice" (priced 10 (rich ()))) in
      (* price 10 + 2 = 12; list 8 + 2 = 10; popularity 7: 7 * 8 / 10 = 5 *)
      assert_equal [ 12 ]
        (List.map (fun (r : recipe) -> r.price) (State.recipes t));
      assert_equal 5 (rice_appeal t) ~printer:pi );
    ( "a set price is saved and loaded" >:: fun _ ->
      let t = priced 11 (start ()) in
      assert_equal (Ok t) (of_string (to_string t)) );
    ( "a higher price can earn more when the kitchen is full" >:: fun _ ->
      (* $12: appeal 3, demand 9, all 9 served: revenue 108, tips 9, ingredients
         18, wages 25. Nobody is turned away. *)
      let _, r = simulate_day (priced 12 (start ())) in
      assert_equal 9 r.customers_served ~printer:pi;
      assert_equal 108 r.revenue ~printer:pi;
      assert_equal 74 r.net_profit ~printer:pi;
      assert_equal 0 r.turned_away ~printer:pi;
      assert_equal 5 r.reputation_change ~printer:pi );
    ( "a small markup still fills the kitchen" >:: fun _ ->
      (* $10: appeal 4, demand 12, 10 served: revenue 100, tips 10, ingredients
         20, wages 25; 2 turned away: reputation 5 - 1 *)
      let _, r = simulate_day (priced 10 (start ())) in
      assert_equal 65 r.net_profit ~printer:pi;
      assert_equal 2 r.turned_away ~printer:pi;
      assert_equal 4 r.reputation_change ~printer:pi );
    ( "a discount brings crowds the kitchen can't serve" >:: fun _ ->
      (* $4: appeal 9, demand 27, 20 seats, 10 served: revenue 40, tips 10,
         ingredients 20, wages 25; 17 turned away: reputation 5 - 8 *)
      let _, r = simulate_day (priced 4 (start ())) in
      assert_equal 20 r.customers_arrived ~printer:pi;
      assert_equal 5 r.net_profit ~printer:pi;
      assert_equal (-3) r.reputation_change ~printer:pi );
    ( "a specialist's bonus doesn't scare customers off" >:: fun _ ->
      let t = ok (Shop.buy "Ramen" (rich ())) in
      let t = ok (Shop.buy "Ramen Specialist" t) in
      assert_equal [ 6; 7 ]
        (List.map (fun (r : recipe) -> r.popularity) (boosted_menu t)) );
  ]

(* ---------- Customer types ----------

   [two_dishes ()] is the starting game with Ramen added: popularity 6 + 7 = 13,
   demand 39, 20 seats, and one cook serving 10. Regular customer n orders Fried
   Rice ($8, $2 to make) for n mod 13 in 0-5 and Ramen ($13, $4 to make) for
   6-12. The usual tip is $1. *)

let two_dishes () = ok (Shop.buy "Ramen" (rich ()))
let all kind _ = kind

let customer_tests =
  [
    ( "rolls map to customer types" >:: fun _ ->
      assert_equal
        [ Budget; Budget; Regular; Regular; Critic; Critic ]
        (List.map customer_of_roll [ 0; 24; 25; 89; 90; 99 ]) );
    ( "unseeded days have only regulars" >:: fun _ ->
      let _, r = simulate_day (two_dishes ()) in
      assert_equal 0 r.budget_served ~printer:pi;
      assert_equal 0 r.critics_served ~printer:pi );
    ( "budget customers order the cheapest dish and don't tip" >:: fun _ ->
      (* 10 Fried Rice: revenue 80, ingredients 20, tips 0, wages 25 *)
      let _, r = simulate_day ~customers:(all Budget) (two_dishes ()) in
      assert_equal 80 r.revenue ~printer:pi;
      assert_equal 0 r.tips ~printer:pi;
      assert_equal 35 r.net_profit ~printer:pi;
      assert_equal 10 r.budget_served ~printer:pi );
    ( "critics order the priciest dish and tip double" >:: fun _ ->
      (* 10 Ramen: revenue 130, ingredients 40, tips 10 * 2, wages 25 *)
      let _, r = simulate_day ~customers:(all Critic) (two_dishes ()) in
      assert_equal 130 r.revenue ~printer:pi;
      assert_equal 20 r.tips ~printer:pi;
      assert_equal 85 r.net_profit ~printer:pi;
      assert_equal 10 r.critics_served ~printer:pi );
    ( "critics mark down an unskilled kitchen" >:: fun _ ->
      (* +5 for serving, -14 for 29 turned away, -10 for 10 critics who find an
         average skill of 3 *)
      let t, r = simulate_day ~customers:(all Critic) (two_dishes ()) in
      assert_equal (-19) r.reputation_change ~printer:pi;
      assert_equal 31 (reputation t) ~printer:pi );
    ( "critics reward a skilled kitchen" >:: fun _ ->
      (* one Head Chef (speed 15, skill 9, wage 90): demand 18, 15 served, all
         Fried Rice. Tips 2 * (9 / 2) = 8 each: revenue 120, tips 120,
         ingredients 30, wages 90. Reputation +5, -1 for 3 turned away, +15. *)
      let t =
        init ~money:100 ~recipes:[ rice ] ~workers:[ chef ] ~base_seats:20
      in
      let _, r = simulate_day ~customers:(all Critic) t in
      assert_equal 120 r.tips ~printer:pi;
      assert_equal 120 r.net_profit ~printer:pi;
      assert_equal 19 r.reputation_change ~printer:pi );
    ( "a mixed crowd" >:: fun _ ->
      (* customer 0 is budget (Fried Rice, no tip), 1 is a critic (Ramen, $2
         tip), and 2-9 are regulars: 2-5 Fried Rice and 6-9 Ramen. Revenue 8 +
         13 + 4 * 8 + 4 * 13 = 105; ingredients 2 + 4 + 4 * 2 + 4 * 4 = 30; tips
         0 + 2 + 8 = 10; wages 25. *)
      let customers = function
        | 0 -> Budget
        | 1 -> Critic
        | _ -> Regular
      in
      let _, r = simulate_day ~customers (two_dishes ()) in
      assert_equal 105 r.revenue ~printer:pi;
      assert_equal 30 r.ingredient_costs ~printer:pi;
      assert_equal 10 r.tips ~printer:pi;
      assert_equal 60 r.net_profit ~printer:pi;
      assert_equal 1 r.budget_served ~printer:pi;
      assert_equal 1 r.critics_served ~printer:pi );
    ( "ties go to the first dish on the menu" >:: fun _ ->
      (* Ramen priced at $8 too: budget and critic both pick Fried Rice, which
         costs $2 to make *)
      let t = ok (Shop.set_price "Ramen" 8 (two_dishes ())) in
      let ingredients kind =
        (snd (simulate_day ~customers:(all kind) t)).ingredient_costs
      in
      assert_equal 20 (ingredients Budget) ~printer:pi;
      assert_equal 20 (ingredients Critic) ~printer:pi );
    ( "seeded days mix customers in about the right proportions" >:: fun _ ->
      (* 300 starting days of 10 served each: 3000 customers *)
      let budget = ref 0 and critics = ref 0 in
      for seed = 1 to 300 do
        let _, r = simulate_day ~seed (start ()) in
        budget := !budget + r.budget_served;
        critics := !critics + r.critics_served
      done;
      assert_bool
        (Printf.sprintf "budget %d" !budget)
        (!budget > 600 && !budget < 900);
      assert_bool
        (Printf.sprintf "critics %d" !critics)
        (!critics > 210 && !critics < 390) );
    ( "the same seed brings the same customers" >:: fun _ ->
      let day () = snd (simulate_day ~seed:7 (two_dishes ())) in
      assert_equal (day ()) (day ()) );
  ]

let () =
  run_test_tt_main
    ("simulation"
    >::: [
           "basic" >::: basic_tests;
           "scaling" >::: scaling_tests;
           "other" >::: other_tests;
           "reputation" >::: reputation_tests;
           "prices" >::: price_tests;
           "customers" >::: customer_tests;
         ])
