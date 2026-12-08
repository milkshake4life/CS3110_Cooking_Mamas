(* Integration tests: whole games played through State, Shop, and Simulation
   together, the same way bin/main.ml plays them, but without the terminal.

   Expected values are worked out by hand from Simulation.simulate_day with no
   seed (so no random variance):
   - demand = 3 * total menu popularity; arriving = min seats demand
   - served = min arriving (total worker speed)
   - the nth customer (n = 0, 1, ...) orders by walking the menu in order,
     with each recipe covering [popularity] slots out of the menu's total
   - tips = served * (average worker skill / 2, rounded down)
   - net profit = revenue + tips - ingredients - wages - upkeep
   - reputation (starts at 50) scales demand by (50 + reputation) / 100, and
     after each day changes by +5 if anyone was served, minus 1 for every 2
     customers turned away (demand - served), kept between 0 and 100

   The starting game is $100, Fried Rice ($2 to make, sells $8, popularity 6),
   one Line Cook (speed 10, skill 3, wage $25), and 20 seats. So an unchanged
   day has 18 customers arrive and 10 served: revenue 10 * 8 = 80, tips
   10 * 1 = 10, ingredients 10 * 2 = 20, wages 25, net 80 + 10 - 20 - 25 = 45.

   Catalog prices used below: Ramen $150, Line Cook $100, Sous Chef $200
   (speed 14, skill 6, wage 40), Patio $250 (+15 seats, upkeep 10), Fried Rice
   upgrade $75, training a skill-3 worker $100. *)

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

let check_report ~arrived ~served ~revenue ~tips ~ingredients ~wages ~upkeep
    ~profit (r : Simulation.day_report) =
  assert_equal arrived r.customers_arrived ~printer:pi ~msg:"arrived";
  assert_equal served r.customers_served ~printer:pi ~msg:"served";
  assert_equal revenue r.revenue ~printer:pi ~msg:"revenue";
  assert_equal tips r.tips ~printer:pi ~msg:"tips";
  assert_equal ingredients r.ingredient_costs ~printer:pi ~msg:"ingredients";
  assert_equal wages r.wages ~printer:pi ~msg:"wages";
  assert_equal upkeep r.upkeep ~printer:pi ~msg:"upkeep";
  assert_equal profit r.net_profit ~printer:pi ~msg:"net profit"

(* ---------- Whole games ---------- *)

let game_tests =
  [
    ( "a full game with no shopping" >:: fun _ ->
      (* The one cook always serves 10, so every day nets $45:
         100 + 15 * 45 = 775. Reputation r gives demand 18 * (50 + r) / 100:
         18 for r = 50-55 and 19 for r = 56-61 (8 or 9 turned away, +1 a
         day), then 20 at r = 62 (10 turned away, +0). So it climbs by 1 a day
         for 12 days and stays at 62. Score: 775 + the Line Cook's $50. *)
      let t, reports = play State.total_days (Shop.new_game ()) in
      assert_equal 15 (List.length reports) ~printer:pi;
      assert_equal
        (List.init 15 (fun i -> i + 1))
        (List.map (fun (r : Simulation.day_report) -> r.day) reports);
      List.iter
        (fun (r : Simulation.day_report) ->
          assert_equal 45 r.net_profit ~printer:pi)
        reports;
      assert_equal 775 (State.money t) ~printer:pi;
      assert_equal 62 (State.reputation t) ~printer:pi;
      assert_equal 825 (Shop.score t) ~printer:pi;
      assert_bool "game is over" (State.is_over t);
      assert_bool "not bankrupt" (not (State.is_bankrupt t));
      assert_equal State.Game_over
        (match Shop.buy "Ramen" t with
        | Error e -> e
        | Ok _ -> assert_failure "bought after the game ended") );
    ( "hiring early beats never shopping" >:: fun _ ->
      (* $145 and reputation 51 after day 1; a second Line Cook leaves 45.
         Two cooks (speed 20) and 20 seats serve up to 20. With s served,
         profit is 8s + 1s - 2s - 50 = 7s - 50.
         - day 2, rep 51: demand 18, all served -> $76, rep +5 = 56
         - day 3, rep 56: demand 18 * 106 / 100 = 19 -> $83, rep 61
         - day 4, rep 61: demand 19 -> $83, rep 66
         - days 5-15: demand 18 * 116 / 100 = 20 or more, 20 served -> $90
           a day. Reputation keeps rising (fewer than 10 turned away each
           day) to 100.
         45 + 76 + 83 + 83 + 11 * 90 = 1277, well above 775 from never
         shopping. *)
      let t, _ = play 1 (Shop.new_game ()) in
      let t = ok (Shop.buy "Line Cook" t) in
      let t, reports = play 14 t in
      assert_equal [ 76; 83; 83; 90; 90 ]
        (List.filteri (fun i _ -> i < 5)
           (List.map (fun (r : Simulation.day_report) -> r.net_profit) reports));
      assert_equal 1277 (State.money t) ~printer:pi;
      assert_equal 100 (State.reputation t) ~printer:pi;
      assert_bool "game is over" (State.is_over t) );
    ( "saving and loading mid-game doesn't change the result" >:: fun _ ->
      (* Play 5 days, save to a file, load it, and play the other 10: the
         result must match the uninterrupted game above (775, reputation 62). *)
      let path = Filename.temp_file "cooking_mamas" ".txt" in
      let t, _ = play 5 (Shop.new_game ()) in
      (match State.save path t with
      | Ok () -> ()
      | Error e -> assert_failure e);
      let loaded =
        match State.load path with
        | Ok t -> t
        | Error e -> assert_failure e
      in
      Sys.remove path;
      assert_equal 6 (State.day loaded) ~printer:pi;
      let t, _ = play 10 loaded in
      assert_equal 775 (State.money t) ~printer:pi;
      assert_equal 62 (State.reputation t) ~printer:pi;
      assert_bool "game is over" (State.is_over t) );
  ]

(* ---------- One purchase, then one day ---------- *)

let purchase_tests =
  [
    ( "a second cook serves the waiting customers" >:: fun _ ->
      (* $145 - 100 = 45. 18 customers; two cooks (speed 20) serve all 18:
         revenue 18 * 8 = 144, tips 18 * 1 = 18, ingredients 36, wages 50, net
         144 + 18 - 36 - 50 = 76. Money 45 + 76 = 121. *)
      let t, _ = day (Shop.new_game ()) in
      let t = ok (Shop.buy "Line Cook" t) in
      let t, r = day t in
      check_report ~arrived:18 ~served:18 ~revenue:144 ~tips:18 ~ingredients:36
        ~wages:50 ~upkeep:0 ~profit:76 r;
      assert_equal 121 (State.money t) ~printer:pi );
    ( "a second recipe fills the seats but one cook can't serve them"
    >:: fun _ ->
      (* $190 and reputation 52 after two days; Ramen leaves 40. Popularity
         6 + 7 = 13 -> demand 39 * 102 / 100 = 39, seats cap it at 20, the one
         cook serves 10. Customers 0-5 order Fried
         Rice and 6-9 order Ramen: revenue 6 * 8 + 4 * 13 = 100, tips 10,
         ingredients 6 * 2 + 4 * 4 = 28, net 100 + 10 - 28 - 25 = 57. Money
         40 + 57 = 97. *)
      let t, _ = play 2 (Shop.new_game ()) in
      let t = ok (Shop.buy "Ramen" t) in
      let t, r = day t in
      check_report ~arrived:20 ~served:10 ~revenue:100 ~tips:10 ~ingredients:28
        ~wages:25 ~upkeep:0 ~profit:57 r;
      assert_equal 97 (State.money t) ~printer:pi;
      (* 39 - 10 = 29 turned away: 5 - 14 = -9 -> 43. A bigger menu without
         more staff hurts reputation. *)
      assert_equal 29 r.turned_away ~printer:pi;
      assert_equal 43 (State.reputation t) ~printer:pi;
      assert_equal 4 (State.day t) ~printer:pi );
    ( "upgrading Fried Rice raises its price and demand" >:: fun _ ->
      (* $145 - 75 = 70. Fried Rice is now $10, popularity 7 -> demand 21,
         capped at 20 seats; 10 served: revenue 100, tips 10, ingredients 20,
         wages 25, net 65. Money 135. *)
      let t, _ = day (Shop.new_game ()) in
      let t = ok (Shop.upgrade "Fried Rice" t) in
      assert_equal 70 (State.money t) ~printer:pi;
      let t, r = day t in
      check_report ~arrived:20 ~served:10 ~revenue:100 ~tips:10 ~ingredients:20
        ~wages:25 ~upkeep:0 ~profit:65 r;
      assert_equal 135 (State.money t) ~printer:pi );
    ( "training makes the cook faster and better tipped" >:: fun _ ->
      (* $145 - 100 = 45. Speed 10 -> 11, skill 3 -> 4 (tip 2), wage 25 -> 30.
         18 customers, 11 served: revenue 88, tips 22, ingredients 22, wages
         30, net 88 + 22 - 22 - 30 = 58. Money 103. *)
      let t, _ = day (Shop.new_game ()) in
      let t = ok (Shop.train 0 t) in
      let t, r = day t in
      check_report ~arrived:18 ~served:11 ~revenue:88 ~tips:22 ~ingredients:22
        ~wages:30 ~upkeep:0 ~profit:58 r;
      assert_equal 103 (State.money t) ~printer:pi );
    ( "a patio only adds upkeep when demand is below the seats" >:: fun _ ->
      (* Give the player $300; the Patio leaves 50. Only 18 customers want to
         come, below the 20 base seats, so the 15 new seats sit empty: revenue
         80, tips 10, ingredients 20, wages 25, upkeep 10, net 35. *)
      let t = State.apply_profit 200 (Shop.new_game ()) in
      let t = ok (Shop.buy "Patio" t) in
      let t, r = day t in
      check_report ~arrived:18 ~served:10 ~revenue:80 ~tips:10 ~ingredients:20
        ~wages:25 ~upkeep:10 ~profit:35 r;
      assert_equal 85 (State.money t) ~printer:pi );
    ( "a patio pays off once customers are turned away" >:: fun _ ->
      (* Give the player $700 and buy Ramen, a Line Cook, a Sous Chef, and the
         Patio: 700 - 150 - 100 - 200 - 250 = 0.
         Demand 3 * 13 = 39; seats 20 + 15 = 35 arrive; speed 10 + 10 + 14 = 34
         served. With 13 slots per cycle (Fried Rice 0-5, Ramen 6-12), 34
         customers are 2 full cycles (12 Fried Rice, 14 Ramen) plus 8 more
         (6 Fried Rice, 2 Ramen): 18 Fried Rice and 16 Ramen.
         revenue 18 * 8 + 16 * 13 = 352; ingredients 18 * 2 + 16 * 4 = 100;
         skills 3, 3, 6 average 4 -> tip 2, tips 34 * 2 = 68; wages 25 + 25 +
         40 = 90; upkeep 10. net 352 + 68 - 100 - 90 - 10 = 220.
         Without the Patio only 20 would get seats. *)
      let t = State.apply_profit 600 (Shop.new_game ()) in
      let t =
        List.fold_left
          (fun t name -> ok (Shop.buy name t))
          t
          [ "Ramen"; "Line Cook"; "Sous Chef"; "Patio" ]
      in
      assert_equal 0 (State.money t) ~printer:pi;
      let t, r = day t in
      check_report ~arrived:35 ~served:34 ~revenue:352 ~tips:68 ~ingredients:100
        ~wages:90 ~upkeep:10 ~profit:220 r;
      assert_equal 220 (State.money t) ~printer:pi );
    ( "a refused purchase changes nothing mid-game" >:: fun _ ->
      (* After day 1 the player has $145, short of Ramen's $150. *)
      let t, _ = day (Shop.new_game ()) in
      (match Shop.buy "Ramen" t with
      | Error (State.Insufficient_funds { cost = 150; money = 145 }) -> ()
      | _ -> assert_failure "expected Insufficient_funds 150 / 145");
      assert_equal 145 (State.money t) ~printer:pi;
      assert_equal 2 (State.day t) ~printer:pi;
      assert_equal 1 (List.length (State.recipes t)) ~printer:pi );
  ]

let () =
  run_test_tt_main
    ("integration"
    >::: [ "games" >::: game_tests; "purchases" >::: purchase_tests ])
