(* Tests for random events (Events) and how their one-day modifiers change a
   simulated day (Simulation.simulate_day ~modifier).

   Expected values are worked out by hand from the starting game: $100, Fried
   Rice ($2 to make, sells $8, popularity 6), one Line Cook (speed 10, skill 3,
   wage $25), 20 seats, and reputation 50 (which leaves demand unchanged). An
   unchanged day has demand 18, 18 arriving, 10 served, revenue 80, tips 10,
   ingredients 20, wages 25: net $45, with 8 turned away. *)

open OUnit2
open Cooking_mamas
open Events

let pi = string_of_int

let ok = function
  | Ok x -> x
  | Error e -> assert_failure ("unexpected error: " ^ State.error_to_string e)

let err = function
  | Ok _ -> assert_failure "expected an error"
  | Error e -> e

let event name =
  match find name with
  | Some e -> e
  | None -> assert_failure ("no event called " ^ name)

(* [auto name] is the impacts of the automatic event called [name]. *)
let auto name =
  match (event name).outcome with
  | Good l | Bad l -> l
  | Choose _ -> assert_failure (name ^ " is not automatic")

let has_pay =
  List.exists (function
    | Pay _ -> true
    | _ -> false)

let show_modifier (m : Simulation.modifier) =
  Printf.sprintf "{customers %d%%; ingredients %d%%}" m.customers_pct
    m.ingredient_pct

let popularities t =
  List.map (fun (r : State.recipe) -> r.popularity) (State.recipes t)

let rich () = State.apply_profit 1000 (Shop.new_game ())

let with_popularity p =
  let dish : State.recipe =
    {
      name = "Toast";
      ingredient_cost = 1;
      price = 3;
      popularity = p;
      level = 1;
    }
  in
  State.init ~money:0 ~recipes:[ dish ] ~workers:[] ~base_seats:0

(* ---------- Catalog ---------- *)

let catalog_tests =
  [
    ( "between 6 and 10 events" >:: fun _ ->
      let n = List.length all in
      assert_bool (pi n) (n >= 6 && n <= 10) );
    ( "event names are unique" >:: fun _ ->
      let names = List.map (fun e -> String.lowercase_ascii e.name) all in
      assert_equal (List.length names)
        (List.length (List.sort_uniq compare names))
        ~printer:pi );
    ( "there are good, bad, and choice events" >:: fun _ ->
      let has p = List.exists (fun e -> p e.outcome) all in
      assert_bool "good"
        (has (function
          | Good _ -> true
          | _ -> false));
      assert_bool "bad"
        (has (function
          | Bad _ -> true
          | _ -> false));
      assert_bool "choose"
        (has (function
          | Choose _ -> true
          | _ -> false)) );
    ( "automatic events never charge money" >:: fun _ ->
      (* bin/main.ml relies on this: it applies them without asking. *)
      List.iter
        (fun e ->
          match e.outcome with
          | Good l | Bad l -> assert_bool e.name (not (has_pay l))
          | Choose _ -> ())
        all );
    ( "every choice event can be answered for free" >:: fun _ ->
      List.iter
        (fun e ->
          match e.outcome with
          | Choose choices ->
              assert_bool
                (e.name ^ ": fewer than 2 choices")
                (List.length choices >= 2);
              let last = List.nth choices (List.length choices - 1) in
              assert_bool
                (e.name ^ ": last choice costs money")
                (not (has_pay last.effects))
          | Good _ | Bad _ -> ())
        all );
    ( "find ignores case and whitespace" >:: fun _ ->
      assert_equal (Some "Rush Hour")
        (Option.map (fun e -> e.name) (find "  rush HOUR ")) );
    ("find an unknown event" >:: fun _ -> assert_equal None (find "Alien"));
  ]

(* ---------- Rolling ----------

   [all] in order, with weights per difficulty: Normal: Rush Hour 0-1, Supplier
   Sale 2-3, Viral Video 4-5, Rainy Day 6-7, Bad Review 8-9, Food Critic 10-11,
   Health Inspection 12-13, Ingredient Shortage 14-15, Food Festival 16-17
   (total 18). Easy: good events weigh 3 and bad 1: Rush Hour 0-2, Supplier Sale
   3-5, Viral Video 6-8, Rainy Day 9, Bad Review 10-11, ... (total 20). Hard:
   good events weigh 2 and bad 3: ..., Viral Video 4-5, Rainy Day 6-8, Bad
   Review 9-10, ... (total 19). *)

let total d = List.fold_left (fun acc e -> acc + weight d e) 0 all

let roll_tests =
  let picks d n name =
    Printf.sprintf "%s pick %d is %s" (Shop.difficulty_to_string d) n name
    >:: fun _ -> assert_equal name (pick d n).name ~printer:Fun.id
  in
  [
    ( "chance rises with difficulty" >:: fun _ ->
      assert_equal [ 30; 40; 50 ]
        (List.map chance [ Shop.Easy; Shop.Normal; Shop.Hard ]) );
    ( "total weights" >:: fun _ ->
      assert_equal [ 20; 18; 19 ]
        (List.map total [ Shop.Easy; Shop.Normal; Shop.Hard ]) );
    ( "weights by difficulty" >:: fun _ ->
      let w d name = weight d (event name) in
      assert_equal [ 3; 2; 2 ]
        (List.map
           (fun d -> w d "Rush Hour")
           [ Shop.Easy; Shop.Normal; Shop.Hard ]);
      assert_equal [ 1; 2; 3 ]
        (List.map
           (fun d -> w d "Rainy Day")
           [ Shop.Easy; Shop.Normal; Shop.Hard ]);
      assert_equal [ 2; 2; 2 ]
        (List.map
           (fun d -> w d "Food Critic")
           [ Shop.Easy; Shop.Normal; Shop.Hard ]) );
    picks Shop.Normal 0 "Rush Hour";
    picks Shop.Normal 2 "Supplier Sale";
    picks Shop.Normal 7 "Rainy Day";
    picks Shop.Normal 17 "Food Festival";
    picks Shop.Normal 18 "Rush Hour";
    picks Shop.Easy 9 "Rainy Day";
    picks Shop.Easy 10 "Bad Review";
    picks Shop.Hard 8 "Rainy Day";
    picks Shop.Hard 9 "Bad Review";
    ( "no events on day 1" >:: fun _ ->
      for seed = 0 to 199 do
        assert_equal None (roll Shop.Hard ~day:1 (Random.State.make [| seed |]))
      done );
    ( "the same seed rolls the same event" >:: fun _ ->
      for seed = 0 to 99 do
        let name () =
          Option.map
            (fun e -> e.name)
            (roll Shop.Normal ~day:5 (Random.State.make [| seed |]))
        in
        assert_equal (name ()) (name ())
      done );
    ( "events happen about as often as chance says" >:: fun _ ->
      List.iter
        (fun d ->
          let hits = ref 0 in
          for seed = 0 to 9999 do
            if roll d ~day:2 (Random.State.make [| seed |]) <> None then
              incr hits
          done;
          (* within 3 percentage points of the chance, out of 10,000 days *)
          let pct = !hits / 100 in
          assert_bool
            (Printf.sprintf "%s: %d%%" (Shop.difficulty_to_string d) pct)
            (abs (pct - chance d) <= 3))
        [ Shop.Easy; Shop.Normal; Shop.Hard ] );
    ( "harder games roll more bad events" >:: fun _ ->
      let bad d =
        let n = ref 0 in
        for seed = 0 to 9999 do
          match roll d ~day:2 (Random.State.make [| seed |]) with
          | Some { outcome = Bad _; _ } -> incr n
          | _ -> ()
        done;
        !n
      in
      assert_bool "Normal > Easy" (bad Shop.Normal > bad Shop.Easy);
      assert_bool "Hard > Normal" (bad Shop.Hard > bad Shop.Normal) );
  ]

(* ---------- Applying ---------- *)

let apply_tests =
  [
    ( "no impacts change nothing" >:: fun _ ->
      let t = Shop.new_game () in
      let t', m = ok (apply [] t) in
      assert_equal t t';
      assert_equal Simulation.no_modifier m ~printer:show_modifier );
    ( "paying takes the money right away" >:: fun _ ->
      let t, m = ok (apply [ Pay 60 ] (Shop.new_game ())) in
      assert_equal 40 (State.money t) ~printer:pi;
      assert_equal Simulation.no_modifier m ~printer:show_modifier );
    ( "paying more than the player has is refused" >:: fun _ ->
      assert_equal
        (State.Insufficient_funds { cost = 60; money = 40 })
        (err (apply [ Pay 60 ] (Shop.new_game ~difficulty:Shop.Hard ()))) );
    ( "a refused payment applies nothing after it" >:: fun _ ->
      let t = State.apply_profit (-50) (Shop.new_game ()) in
      assert_equal
        (State.Insufficient_funds { cost = 80; money = 50 })
        (err (apply [ Pay 80; Popularity 1 ] t)) );
    ( "customer and ingredient changes add up into the modifier" >:: fun _ ->
      let t = Shop.new_game () in
      let t', m =
        ok (apply [ Customers 40; Customers (-10); Ingredients 100 ] t)
      in
      assert_equal t t';
      assert_equal
        { Simulation.customers_pct = 30; ingredient_pct = 100 }
        m ~printer:show_modifier );
    ( "popularity changes every dish for good" >:: fun _ ->
      let t = ok (Shop.buy "Ramen" (rich ())) in
      let t, _ = ok (apply [ Popularity 1 ] t) in
      assert_equal [ 7; 8 ] (popularities t) );
    ( "popularity never goes below 1" >:: fun _ ->
      let t, _ = ok (apply [ Popularity (-1) ] (with_popularity 1)) in
      assert_equal [ 1 ] (popularities t) );
    ( "popularity never goes above the maximum" >:: fun _ ->
      let t, _ =
        ok (apply [ Popularity 1 ] (with_popularity State.max_popularity))
      in
      assert_equal [ State.max_popularity ] (popularities t) );
    ( "paying after the game ends is refused" >:: fun _ ->
      let rec finish t =
        if State.is_over t then t else finish (State.next_day t)
      in
      assert_equal State.Game_over
        (err (apply [ Pay 1 ] (finish (Shop.new_game ())))) );
    ( "impacts are described for the player" >:: fun _ ->
      assert_equal
        [
          "pay $50";
          "customers +40% today";
          "customers -30% today";
          "ingredient costs -50% today";
          "+1 popularity on every dish";
          "-1 popularity on every dish";
        ]
        (List.map describe_impact
           [
             Pay 50;
             Customers 40;
             Customers (-30);
             Ingredients (-50);
             Popularity 1;
             Popularity (-1);
           ]) );
  ]

(* ---------- A simulated day with an event ---------- *)

let day ?(t = Shop.new_game ()) impacts =
  let t, modifier = ok (apply impacts t) in
  Simulation.simulate_day ~modifier t

let check ~arrived ~served ~ingredients ~profit ~turned_away
    (r : Simulation.day_report) =
  assert_equal arrived r.customers_arrived ~printer:pi ~msg:"arrived";
  assert_equal served r.customers_served ~printer:pi ~msg:"served";
  assert_equal ingredients r.ingredient_costs ~printer:pi ~msg:"ingredients";
  assert_equal profit r.net_profit ~printer:pi ~msg:"net profit";
  assert_equal turned_away r.turned_away ~printer:pi ~msg:"turned away"

let day_tests =
  [
    ( "no modifier is an ordinary day" >:: fun _ ->
      check ~arrived:18 ~served:10 ~ingredients:20 ~profit:45 ~turned_away:8
        (snd (day [])) );
    ( "a rush hour with one cook only turns more people away" >:: fun _ ->
      (* arrivals and demand 18 * 140 / 100 = 25; still 10 served *)
      let _, r = day (auto "Rush Hour") in
      check ~arrived:25 ~served:10 ~ingredients:20 ~profit:45 ~turned_away:15 r;
      (* reputation: +5 for serving, -7 for 15 turned away *)
      assert_equal (-2) r.reputation_change ~printer:pi );
    ( "a rush hour pays off with spare staff" >:: fun _ ->
      let t = ok (Shop.buy "Line Cook" (rich ())) in
      (* 25 arrive, 20 served: revenue 160, tips 20, ingredients 40, wages 50 *)
      check ~arrived:25 ~served:20 ~ingredients:40 ~profit:90 ~turned_away:5
        (snd (day ~t (auto "Rush Hour"))) );
    ( "a rush hour can't fill seats that aren't there" >:: fun _ ->
      (* With Ramen, demand is 3 * 13 = 39 but only 20 seats: 20 * 140 / 100 =
         28 arrive. 39 * 140 / 100 = 54 wanted to come; 10 served. *)
      let t = ok (Shop.buy "Ramen" (rich ())) in
      let _, r = day ~t [ Customers 40 ] in
      assert_equal 28 r.customers_arrived ~printer:pi;
      assert_equal 44 r.turned_away ~printer:pi );
    ( "closing for half the day" >:: fun _ ->
      (* 9 arrive and are served: revenue 72, tips 9, ingredients 18, wages 25;
         nobody is turned away *)
      let _, r = day [ Customers (-50) ] in
      check ~arrived:9 ~served:9 ~ingredients:18 ~profit:38 ~turned_away:0 r;
      assert_equal 5 r.reputation_change ~printer:pi );
    ( "a rainy day with two cooks" >:: fun _ ->
      let t = ok (Shop.buy "Line Cook" (rich ())) in
      (* 18 * 70 / 100 = 12 arrive and are served: revenue 96, tips 12,
         ingredients 24, wages 50 *)
      check ~arrived:12 ~served:12 ~ingredients:24 ~profit:34 ~turned_away:0
        (snd (day ~t (auto "Rainy Day"))) );
    ( "a supplier sale halves ingredient costs" >:: fun _ ->
      check ~arrived:18 ~served:10 ~ingredients:10 ~profit:55 ~turned_away:8
        (snd (day (auto "Supplier Sale"))) );
    ( "paying market prices doubles ingredient costs" >:: fun _ ->
      check ~arrived:18 ~served:10 ~ingredients:40 ~profit:25 ~turned_away:8
        (snd (day [ Ingredients 100 ])) );
    ( "paying for a deep clean comes out of cash, not the day's profit"
    >:: fun _ ->
      let t, r = day [ Pay 50 ] in
      assert_equal 45 r.net_profit ~printer:pi;
      (* 100 - 50 + 45 *)
      assert_equal 95 (State.money t) ~printer:pi );
    ( "a modifier lasts only one day" >:: fun _ ->
      let t, _ = day [ Customers (-50) ] in
      let _, r = Simulation.simulate_day t in
      assert_equal 10 r.customers_served ~printer:pi );
  ]

let () =
  run_test_tt_main
    ("events"
    >::: [
           "catalog" >::: catalog_tests;
           "roll" >::: roll_tests;
           "apply" >::: apply_tests;
           "day" >::: day_tests;
         ])
