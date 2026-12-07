(* Integration tests: whole games played through State, Shop, and Simulation
   together, the same way bin/main.ml plays them, but without the terminal.

   Expected values are worked out by hand from Simulation.simulate_day with no
   seed (so no random variance):
   - customers arriving = min seats (2 * total menu popularity)
   - customers served = min arriving (total worker speed)
   - the nth customer (n = 0, 1, ...) orders by walking the menu in order,
     with each recipe covering [popularity] slots out of the menu's total
   - net profit = revenue - ingredients - wages - upkeep

   The starting game is $100, Fried Rice ($2 to make, sells $8, popularity 6),
   one Line Cook (speed 10, wage $25), and 20 seats. So an unchanged day has 12
   customers arrive, 10 served, revenue 10 * 8 = 80, ingredients 10 * 2 = 20,
   wages 25, net profit 80 - 20 - 25 = 35. *)

open OUnit2
open Cooking_mamas

let pi = string_of_int

let ok = function
  | Ok t -> t
  | Error e -> assert_failure ("unexpected error: " ^ State.error_to_string e)

(* [day t] simulates one day of [t] and returns the next state and the day's
   report. *)
let day t = Simulation.simulate_day t

(* [play n t] simulates [n] days with no shopping between them. It returns the
   final state and the reports in day order. *)
let play n t =
  let rec go n t acc =
    if n = 0 then (t, List.rev acc)
    else
      let t, r = day t in
      go (n - 1) t (r :: acc)
  in
  go n t []

let check_report ~arrived ~served ~revenue ~ingredients ~wages ~upkeep ~profit
    (r : Simulation.day_report) =
  assert_equal arrived r.customers_arrived ~printer:pi ~msg:"arrived";
  assert_equal served r.customers_served ~printer:pi ~msg:"served";
  assert_equal revenue r.revenue ~printer:pi ~msg:"revenue";
  assert_equal ingredients r.ingredient_costs ~printer:pi ~msg:"ingredients";
  assert_equal wages r.wages ~printer:pi ~msg:"wages";
  assert_equal upkeep r.upkeep ~printer:pi ~msg:"upkeep";
  assert_equal profit r.net_profit ~printer:pi ~msg:"net profit"

(* ---------- Whole games ---------- *)

let game_tests =
  [
    ( "a full game with no shopping" >:: fun _ ->
      (* Every day nets $35: 100 + 15 * 35 = 625. *)
      let t, reports = play State.total_days (Shop.new_game ()) in
      assert_equal 15 (List.length reports) ~printer:pi;
      assert_equal
        (List.init 15 (fun i -> i + 1))
        (List.map (fun (r : Simulation.day_report) -> r.day) reports);
      List.iter
        (fun (r : Simulation.day_report) ->
          assert_equal 35 r.net_profit ~printer:pi)
        reports;
      assert_equal 625 (State.money t) ~printer:pi;
      assert_bool "game is over" (State.is_over t);
      assert_equal State.Game_over
        (match Shop.buy "Ramen" t with
        | Error e -> e
        | Ok _ -> assert_failure "bought after the game ended") );
    ( "a full game that buys Ramen before day 3" >:: fun _ ->
      (* $100 -> 135 -> 170 after two days; Ramen costs 150, leaving 20. Each
         later day nets $47 (see the next test), and there are 13 of them:
         20 + 13 * 47 = 631. *)
      let t, _ = play 2 (Shop.new_game ()) in
      let t = ok (Shop.buy "Ramen" t) in
      assert_equal 20 (State.money t) ~printer:pi;
      let t, reports = play 13 t in
      assert_equal 13 (List.length reports) ~printer:pi;
      assert_equal 631 (State.money t) ~printer:pi;
      assert_bool "game is over" (State.is_over t) );
  ]

(* ---------- One purchase, then one day ---------- *)

let purchase_tests =
  [
    ( "a second recipe brings more customers and more profit" >:: fun _ ->
      (* Menu popularity 6 + 7 = 13 -> 26 want to come, seats cap it at 20,
         the one cook serves 10. Customers 0-5 order Fried Rice and 6-9 order
         Ramen: revenue 6 * 8 + 4 * 13 = 100, ingredients 6 * 2 + 4 * 4 = 28,
         net 100 - 28 - 25 = 47. Money 20 + 47 = 67. *)
      let t, _ = play 2 (Shop.new_game ()) in
      let t = ok (Shop.buy "Ramen" t) in
      let t, r = day t in
      check_report ~arrived:20 ~served:10 ~revenue:100 ~ingredients:28 ~wages:25
        ~upkeep:0 ~profit:47 r;
      assert_equal 67 (State.money t) ~printer:pi;
      assert_equal 4 (State.day t) ~printer:pi );
    ( "a second cook serves everyone but costs more than it earns" >:: fun _ ->
      (* $135 - 100 = 35. Still 12 customers; two cooks serve all 12: revenue
         96, ingredients 24, wages 50, net 22. Money 35 + 22 = 57. *)
      let t, _ = day (Shop.new_game ()) in
      let t = ok (Shop.buy "Line Cook" t) in
      let t, r = day t in
      check_report ~arrived:12 ~served:12 ~revenue:96 ~ingredients:24 ~wages:50
        ~upkeep:0 ~profit:22 r;
      assert_equal 57 (State.money t) ~printer:pi );
    ( "upgrading Fried Rice raises its price and demand" >:: fun _ ->
      (* $135 - 75 = 60. Fried Rice is now $10, popularity 7 -> 14 customers,
         10 served: revenue 100, ingredients 20, wages 25, net 55. Money 115. *)
      let t, _ = day (Shop.new_game ()) in
      let t = ok (Shop.upgrade "Fried Rice" t) in
      assert_equal 60 (State.money t) ~printer:pi;
      let t, r = day t in
      check_report ~arrived:14 ~served:10 ~revenue:100 ~ingredients:20 ~wages:25
        ~upkeep:0 ~profit:55 r;
      assert_equal 115 (State.money t) ~printer:pi );
    ( "training the cook makes them faster and raises their wage" >:: fun _ ->
      (* $135 - 100 = 35. Speed 10 -> 11, wage 25 -> 30. Still 12 customers;
         11 served: revenue 88, ingredients 22, wages 30, net 36. Money 71. *)
      let t, _ = day (Shop.new_game ()) in
      let t = ok (Shop.train 0 t) in
      let t, r = day t in
      check_report ~arrived:12 ~served:11 ~revenue:88 ~ingredients:22 ~wages:30
        ~upkeep:0 ~profit:36 r;
      assert_equal 71 (State.money t) ~printer:pi );
    ( "a patio adds upkeep but no customers when demand is low" >:: fun _ ->
      (* Give the player $300 for the Patio, leaving 0. Only 12 customers want
         to come, below the 20 base seats, so the extra 10 seats sit empty:
         revenue 80, ingredients 20, wages 25, upkeep 15, net 20. *)
      let t = State.apply_profit 200 (Shop.new_game ()) in
      let t = ok (Shop.buy "Patio" t) in
      let t, r = day t in
      check_report ~arrived:12 ~served:10 ~revenue:80 ~ingredients:20 ~wages:25
        ~upkeep:15 ~profit:20 r;
      assert_equal 20 (State.money t) ~printer:pi );
    ( "a refused purchase changes nothing mid-game" >:: fun _ ->
      (* After day 1 the player has $135, short of Ramen's $150. *)
      let t, _ = day (Shop.new_game ()) in
      (match Shop.buy "Ramen" t with
      | Error (State.Insufficient_funds { cost = 150; money = 135 }) -> ()
      | _ -> assert_failure "expected Insufficient_funds 150 / 135");
      assert_equal 135 (State.money t) ~printer:pi;
      assert_equal 2 (State.day t) ~printer:pi;
      assert_equal 1 (List.length (State.recipes t)) ~printer:pi );
  ]

let () =
  run_test_tt_main
    ("integration"
    >::: [ "games" >::: game_tests; "purchases" >::: purchase_tests ])
