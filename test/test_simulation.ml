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
         served = 10 (cook speed). revenue = 10 * 8 = 80; tips = 10 * (skill 3
         / 2 = 1) = 10; ingredients = 10 * 2 = 20; wages = 25; upkeep = 0.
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
      (* Fried Rice only: demand 18 arrive, cook + chef (speed 25) serve all
         18. revenue 18 * 8 = 144; tips 18 * 3 = 54; ingredients 36; wages
         25 + 90 = 115. net = 144 + 54 - 36 - 115 = 47 *)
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
        (fun a ->
          assert_bool (pi a ^ " is outside 36-42") (a >= 36 && a <= 42))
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

let () =
  run_test_tt_main
    ("simulation"
    >::: [
           "basic" >::: basic_tests;
           "scaling" >::: scaling_tests;
           "other" >::: other_tests;
         ])
