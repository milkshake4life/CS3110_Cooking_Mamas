(* Tests for the terminal interface: parsing commands (Command), the text the
   game prints (Ui), and the SVG pictures it writes (Svg). *)

open OUnit2
open Cooking_mamas

let pi = string_of_int

let ok = function
  | Ok t -> t
  | Error e -> assert_failure ("unexpected error: " ^ State.error_to_string e)

let rich () = State.apply_profit 1000 (Shop.new_game ())

(* [contains s sub] is whether [sub] appears somewhere in [s]. *)
let contains s sub =
  let n = String.length s and m = String.length sub in
  let rec go i = i + m <= n && (String.sub s i m = sub || go (i + 1)) in
  go 0

(* [count s sub] is how many times [sub] appears in [s] (non-overlapping). *)
let count s sub =
  let n = String.length s and m = String.length sub in
  let rec go i acc =
    if i + m > n then acc
    else if String.sub s i m = sub then go (i + m) (acc + 1)
    else go (i + 1) acc
  in
  go 0 0

let assert_contains s sub =
  assert_bool
    (Printf.sprintf "expected to find %S in:\n%s" sub s)
    (contains s sub)

(* ---------- Command ---------- *)

let cmd = function
  | Command.Buy s -> "Buy " ^ s
  | Command.Upgrade s -> "Upgrade " ^ s
  | Command.Train i -> "Train " ^ pi i
  | Command.Fire i -> "Fire " ^ pi i
  | Command.Sell s -> "Sell " ^ s
  | Command.Price (s, n) -> Printf.sprintf "Price %s %d" s n
  | Command.Status -> "Status"
  | Command.Save -> "Save"
  | Command.Load -> "Load"
  | Command.Help -> "Help"
  | Command.Next -> "Next"
  | Command.Quit -> "Quit"
  | Command.Invalid s -> "Invalid " ^ s

let price_usage =
  Command.Invalid "Type a dish and a price, like: price Ramen 15."

let choice_tests =
  let case name count line expected =
    name >:: fun _ -> assert_equal expected (Command.parse_choice ~count line)
  in
  [
    case "first choice" 2 "1" (Some 0);
    case "last choice, with spaces" 2 " 2 " (Some 1);
    case "past the last choice" 2 "3" None;
    case "zero" 2 "0" None;
    case "negative" 2 "-1" None;
    case "a word" 2 "pay" None;
    case "empty" 2 "" None;
    ( "asking again" >:: fun _ ->
      assert_equal "Enter a number from 1 to 2." (Ui.choice_help 2)
        ~printer:Fun.id );
  ]

let parse_tests =
  let case name line expected =
    name >:: fun _ -> assert_equal expected (Command.parse line) ~printer:cmd
  in
  [
    case "buy with a name" "buy Ramen" (Command.Buy "Ramen");
    case "command word ignores case and spaces" "  BUY   Line Cook  "
      (Command.Buy "Line Cook");
    case "buy without a name" "buy" (Command.Invalid "Type a name after buy.");
    case "upgrade with a name" "upgrade fried rice"
      (Command.Upgrade "fried rice");
    case "upgrade without a name" "upgrade   "
      (Command.Invalid "Type a name after upgrade.");
    case "train converts to a 0-based index" "train 1" (Command.Train 0);
    case "train 3" "train 3" (Command.Train 2);
    case "train 0 is rejected" "train 0"
      (Command.Invalid "Enter a positive worker number.");
    case "train a negative number" "train -2"
      (Command.Invalid "Enter a positive worker number.");
    case "train a word" "train bob"
      (Command.Invalid "Enter a positive worker number.");
    case "fire converts to a 0-based index" "fire 2" (Command.Fire 1);
    case "fire 0 is rejected" "fire 0"
      (Command.Invalid "Enter a positive worker number.");
    case "fire without a number" "fire"
      (Command.Invalid "Enter a positive worker number.");
    case "sell with a name" "SELL  Big Kitchen " (Command.Sell "Big Kitchen");
    case "sell without a name" "sell"
      (Command.Invalid "Type a name after sell.");
    case "price a dish" "price Ramen 15" (Command.Price ("Ramen", 15));
    case "price a dish with spaces in its name" "PRICE  Wagyu Steak  40 "
      (Command.Price ("Wagyu Steak", 40));
    case "price without an amount" "price Ramen" price_usage;
    case "price without a dish" "price 15" price_usage;
    case "price that isn't a number" "price Ramen cheap" price_usage;
    case "price of 0" "price Ramen 0" price_usage;
    case "status" "status" Command.Status;
    case "save" " SAVE " Command.Save;
    case "load" "load" Command.Load;
    case "save with extra words" "save game"
      (Command.Invalid "Unknown command. Type help to see the commands.");
    case "help" "Help" Command.Help;
    case "next" "next" Command.Next;
    case "quit" " quit " Command.Quit;
    case "next with extra words" "next please"
      (Command.Invalid "Unknown command. Type help to see the commands.");
    case "unknown word" "dance"
      (Command.Invalid "Unknown command. Type help to see the commands.");
    case "empty line" ""
      (Command.Invalid "Unknown command. Type help to see the commands.");
  ]

(* ---------- Ui ---------- *)

let report : Simulation.day_report =
  {
    day = 3;
    customers_arrived = 20;
    customers_served = 10;
    turned_away = 10;
    revenue = 100;
    tips = 10;
    ingredient_costs = 28;
    wages = 25;
    upkeep = 0;
    net_profit = 57;
    reputation = 43;
    reputation_change = -9;
    budget_served = 0;
    critics_served = 0;
  }

let ui_tests =
  [
    ( "day report shows every number" >:: fun _ ->
      let t = State.apply_profit (-3) (Shop.new_game ()) in
      assert_equal
        "\n\
         Day 3\n\
         Customers served: 10 of 20\n\
         Turned away: 10\n\
         Revenue: $100\n\
         Tips: $10\n\
         Ingredients: $28\n\
         Wages: $25\n\
         Upkeep: $0\n\
         Net profit: $57\n\
         Cash: $97\n\
         Reputation: 43 (-9)"
        (Ui.format_report report t)
        ~printer:Fun.id );
    ( "day report shows a gain with a plus sign" >:: fun _ ->
      let text =
        Ui.format_report
          { report with reputation = 51; reputation_change = 1 }
          (Shop.new_game ())
      in
      assert_contains text "Reputation: 51 (+1)" );
    ( "day report warns about debt" >:: fun _ ->
      (* $100 - 150 = -$50 at the end of a day: 1 of 3 days in debt *)
      let t = State.next_day (State.apply_profit (-150) (Shop.new_game ())) in
      let text = Ui.format_report report t in
      assert_contains text "Cash: -$50";
      assert_contains text
        "In debt: day 1 of 3. Get back above $0 or the restaurant goes \
         bankrupt." );
    ( "no debt warning once bankrupt" >:: fun _ ->
      (* the game is over, so "get back above $0" no longer applies *)
      let t = State.apply_profit (-150) (Shop.new_game ()) in
      let t = State.next_day (State.next_day (State.next_day t)) in
      assert_bool "bankrupt" (State.is_bankrupt t);
      assert_bool "warned"
        (not (contains (Ui.format_report report t) "In debt")) );
    ( "no debt warning when out of debt" >:: fun _ ->
      assert_bool "warned"
        (not (contains (Ui.format_report report (Shop.new_game ())) "In debt"))
    );
    ( "dollars" >:: fun _ ->
      assert_equal "$45" (Ui.dollars 45) ~printer:Fun.id;
      assert_equal "$0" (Ui.dollars 0) ~printer:Fun.id;
      assert_equal "-$50" (Ui.dollars (-50)) ~printer:Fun.id );
    ( "game over after all 15 days" >:: fun _ ->
      (* the no-shopping game: $775, reputation 62, Line Cook worth $50 *)
      let rec finish t =
        if State.is_over t then t else finish (fst (Simulation.simulate_day t))
      in
      assert_equal
        "\n\
         Game over. All 15 days are done.\n\
         Final cash: $775\n\
         Items owned: worth $50\n\
         Final score: $825\n\
         Reputation: 62"
        (Ui.format_game_over (finish (Shop.new_game ())))
        ~printer:Fun.id );
    ( "game over after bankruptcy" >:: fun _ ->
      (* empty menu, $25 wages: 0 -> -25 -> -50 -> -75 *)
      let cook : State.worker =
        { name = "Line Cook"; speed = 10; skill = 3; wage = 25 }
      in
      let t =
        State.init ~money:0 ~recipes:[] ~workers:[ cook ] ~base_seats:20
      in
      let t = fst (Simulation.simulate_day t) in
      let t = fst (Simulation.simulate_day t) in
      let t = fst (Simulation.simulate_day t) in
      assert_equal
        "\n\
         Game over. Bankrupt! The restaurant ended 3 days in a row in debt and \
         closed early.\n\
         Final cash: -$75\n\
         Items owned: worth $50\n\
         Final score: -$25\n\
         Reputation: 50"
        (Ui.format_game_over t) ~printer:Fun.id );
    ( "shop lists every catalog item with its cost" >:: fun _ ->
      let text = Ui.format_shop (Shop.new_game ()) in
      assert_contains text "Shop before day 1 | Cash: $100";
      List.iter
        (fun (item, cost) ->
          assert_contains text
            (Printf.sprintf "$%d - %s" cost (Shop.describe item)))
        Shop.catalog;
      assert_contains text "$250 - Patio: +15 seats, upkeep $10/day" );
    ( "shop lists upgrades and numbered training" >:: fun _ ->
      let t = State.apply_profit 1000 (Shop.new_game ()) in
      let t =
        match Shop.buy "Sous Chef" t with
        | Ok t -> t
        | Error _ -> assert_failure "buy failed"
      in
      let text = Ui.format_shop t in
      assert_contains text "Recipe upgrades:\n  Fried Rice: $75";
      (* training costs 40 + 20 * skill: 100 for skill 3, 160 for skill 6 *)
      assert_contains text
        "Worker training:\n  1. Line Cook: $100\n  2. Sous Chef: $160" );
    ( "status shows the menu, staff, and seats" >:: fun _ ->
      assert_equal
        "Day 1 | Cash: $100 | Seats: 20 | Reputation: 50\n\
         Menu:\n\
        \  Fried Rice: $8\n\
         Staff:\n\
        \  1. Line Cook ($25/day)"
        (Ui.format_status (Shop.new_game ()))
        ~printer:Fun.id );
    ( "help names every command" >:: fun _ ->
      List.iter (assert_contains Ui.help)
        [
          "buy";
          "upgrade";
          "train";
          "fire";
          "sell";
          "price";
          "status";
          "save";
          "load";
          "help";
          "next";
          "quit";
        ] );
    ( "day report breaks down budget customers and critics" >:: fun _ ->
      let t = Shop.new_game () in
      let r = { report with budget_served = 2; critics_served = 1 } in
      assert_contains (Ui.format_report r t)
        "Turned away: 10\nGuests: 2 budget, 7 regular, 1 food critic\n";
      let r = { report with critics_served = 2 } in
      assert_contains (Ui.format_report r t)
        "Guests: 0 budget, 8 regular, 2 food critics" );
    ( "shop lists every dish's price and range" >:: fun _ ->
      let t = ok (Shop.set_price "Fried Rice" 10 (Shop.new_game ())) in
      assert_contains (Ui.format_shop t)
        "Prices (price <dish> <amount>):\n\
        \  Fried Rice: $10 (normally $8, can be $3-$16)" );
    ( "shop offers nothing to sell back in a new game" >:: fun _ ->
      assert_bool "Sell back shown"
        (not (contains (Ui.format_shop (Shop.new_game ())) "Sell back")) );
    ( "shop lists owned rooms and perks with their refunds" >:: fun _ ->
      let t = ok (Shop.buy "Patio" (rich ())) in
      let t = ok (Shop.buy "Cozy Decor" t) in
      (* the Patio cost $250 and Cozy Decor $300 *)
      assert_contains (Ui.format_shop t)
        "Sell back:\n  Patio: +$125\n  Cozy Decor: +$150" );
    ( "status lists rooms and perks once owned" >:: fun _ ->
      let t = ok (Shop.buy "Big Kitchen" (rich ())) in
      let t = ok (Shop.buy "Patio" t) in
      assert_contains (Ui.format_status t)
        "Rooms and perks:\n  Patio\n  Big Kitchen" );
    ( "an automatic event says what happens" >:: fun _ ->
      assert_equal
        "\n\
         Event: Rush Hour! A tour bus pulls up outside.\n\
         Customers +40% today."
        (Ui.format_event (Option.get (Events.find "Rush Hour")))
        ~printer:Fun.id );
    ( "a choice event numbers its choices from 1" >:: fun _ ->
      assert_equal
        "\n\
         Event: Health Inspection! An inspector is coming by this afternoon.\n\
         What do you do?\n\
        \  1. Pay $50 for a deep clean (pay $50)\n\
        \  2. Close for half the day to clean (customers -50% today)"
        (Ui.format_event (Option.get (Events.find "Health Inspection")))
        ~printer:Fun.id );
    ( "a choice with no impacts says nothing happens" >:: fun _ ->
      assert_contains
        (Ui.format_event (Option.get (Events.find "Food Critic")))
        "2. Treat them like any other guest (nothing happens)" );
    ( "difficulty prompt shows each starting amount" >:: fun _ ->
      List.iter
        (assert_contains Ui.difficulty_prompt)
        [ "1. Easy ($250"; "2. Normal ($100"; "3. Hard ($40" ] );
  ]

(* ---------- Svg ---------- *)

let svg_tests =
  [
    ( "restaurant picture is a complete SVG with the restaurant's details"
    >:: fun _ ->
      let svg = Svg.restaurant (Shop.new_game ()) in
      assert_bool "starts with <svg" (String.starts_with ~prefix:"<svg" svg);
      assert_bool "ends with </svg>" (String.ends_with ~suffix:"</svg>\n" svg);
      List.iter (assert_contains svg)
        [ "Cash: $100 | Seats: 20"; "Fried Rice ($8)"; "1. Line Cook" ] );
    ( "restaurant picture lists owned perks" >:: fun _ ->
      let t = ok (Shop.buy "Cozy Decor" (rich ())) in
      assert_contains (Svg.restaurant t) "Cozy Decor" );
    ( "restaurant picture escapes special characters" >:: fun _ ->
      let mac : State.recipe =
        {
          name = "Mac & <Cheese>";
          ingredient_cost = 1;
          price = 5;
          popularity = 1;
          level = 1;
        }
      in
      let t = State.init ~money:0 ~recipes:[ mac ] ~workers:[] ~base_seats:0 in
      let svg = Svg.restaurant t in
      assert_contains svg "Mac &amp; &lt;Cheese&gt;";
      assert_bool "raw & left in the SVG" (not (contains svg "Mac & ")) );
    ( "profit chart draws one bar per day" >:: fun _ ->
      let svg = Svg.profit_chart [ (1, 45); (2, -20); (3, 76) ] in
      (* one background rectangle plus three bars *)
      assert_equal 4 (count svg "<rect") ~printer:pi;
      List.iter (assert_contains svg) [ "+45"; "-20"; "+76" ] );
    ( "profit chart colors only losing days red" >:: fun _ ->
      (* A $0 day is not a loss, so only day 2 is red. *)
      let svg = Svg.profit_chart [ (1, 45); (2, -20); (3, 76); (4, 0) ] in
      assert_equal 1 (count svg "#b7493f") ~printer:pi;
      assert_equal 3 (count svg "#367559") ~printer:pi );
    ( "profit chart with no days is still a valid SVG" >:: fun _ ->
      let svg = Svg.profit_chart [] in
      assert_bool "ends with </svg>" (String.ends_with ~suffix:"</svg>\n" svg);
      assert_equal 1 (count svg "<rect") ~printer:pi );
  ]

(* ---------- Day scene ---------- *)

let day_report : Simulation.day_report =
  { report with customers_arrived = 18; customers_served = 10; turned_away = 8 }

let day_scene_tests =
  [
    ( "a day scene is a complete SVG with the day's details" >:: fun _ ->
      let svg = Svg.day_scene day_report (Shop.new_game ()) in
      assert_bool "starts with <svg" (String.starts_with ~prefix:"<svg" svg);
      assert_bool "ends with </svg>" (String.ends_with ~suffix:"</svg>\n" svg);
      List.iter (assert_contains svg)
        [
          ">Day 3<";
          "10 of 18 customers served";
          "Turned away: 8";
          "Line Cook (skill 3)";
          "Profit: $57";
          "Cash: $100";
          "Reputation: 43";
        ] );
    ( "seats are colored by who sat in them" >:: fun _ ->
      (* 20 seats: 10 served, 8 seated but not served, 2 empty; plus one of each
         color in the legend *)
      let svg = Svg.day_scene day_report (Shop.new_game ()) in
      assert_equal 11 (count svg "#3f8f5f") ~printer:pi;
      assert_equal 9 (count svg "#e0912f") ~printer:pi;
      assert_equal 3 (count svg "#dcdcdc") ~printer:pi;
      List.iter (assert_contains svg) [ "served"; "not served"; "empty" ] );
    ( "a huge dining room draws at most 96 seats" >:: fun _ ->
      let t = State.init ~money:0 ~recipes:[] ~workers:[] ~base_seats:200 in
      let svg = Svg.day_scene day_report t in
      (* 10 served, 8 not served, 78 empty drawn, plus the legend *)
      assert_equal 79 (count svg "#dcdcdc") ~printer:pi;
      assert_contains svg "(+104 seats)" );
    ( "more customers than seats fill every seat" >:: fun _ ->
      (* a rush hour: 25 arrive for 20 seats and 10 are served *)
      let r = { day_report with customers_arrived = 25 } in
      let svg = Svg.day_scene r (Shop.new_game ()) in
      assert_equal 11 (count svg "#e0912f") ~printer:pi;
      assert_equal 1 (count svg "#dcdcdc") ~printer:pi );
    ( "one figure outside for each customer turned away" >:: fun _ ->
      let svg = Svg.day_scene day_report (Shop.new_game ()) in
      assert_equal 8 (count svg "fill=\"#9a9a9a\"") ~printer:pi;
      let crowd = { day_report with turned_away = 500 } in
      let svg = Svg.day_scene crowd (Shop.new_game ()) in
      assert_equal 40 (count svg "fill=\"#9a9a9a\"") ~printer:pi );
    ( "the day's event is in the title" >:: fun _ ->
      let svg =
        Svg.day_scene ~event:"Rush Hour" day_report (Shop.new_game ())
      in
      assert_contains svg "Event: Rush Hour";
      let quiet = Svg.day_scene day_report (Shop.new_game ()) in
      assert_bool "event shown" (not (contains quiet "Event:")) );
    ( "guests are broken down only on a mixed day" >:: fun _ ->
      let svg = Svg.day_scene day_report (Shop.new_game ()) in
      assert_bool "guests shown" (not (contains svg "Guests:"));
      let r = { day_report with budget_served = 3; critics_served = 1 } in
      assert_contains
        (Svg.day_scene r (Shop.new_game ()))
        "Guests: 3 budget, 1 critic" );
    ( "a day in debt shows negative cash" >:: fun _ ->
      let t = State.apply_profit (-150) (Shop.new_game ()) in
      assert_contains (Svg.day_scene day_report t) "Cash: -$50" );
  ]

(* ---------- High score ---------- *)

(* [with_file f] runs [f] on a fresh path that doesn't exist yet. *)
let with_file f =
  let path = Filename.temp_file "cooking_mamas" ".txt" in
  Sys.remove path;
  Fun.protect
    ~finally:(fun () -> if Sys.file_exists path then Sys.remove path)
    (fun () -> f path)

let high_score_tests =
  [
    ( "no file means no high score" >:: fun _ ->
      with_file (fun path -> assert_equal None (High_score.read path)) );
    ( "write then read" >:: fun _ ->
      with_file (fun path ->
          assert_equal (Ok ()) (High_score.write path 1234);
          assert_equal (Some 1234) (High_score.read path)) );
    ( "a file that isn't a number is ignored" >:: fun _ ->
      with_file (fun path ->
          Out_channel.with_open_text path (fun oc -> output_string oc "lots\n");
          assert_equal None (High_score.read path)) );
    ( "is_new_best" >:: fun _ ->
      assert_bool "first game" (High_score.is_new_best (-20) None);
      assert_bool "higher" (High_score.is_new_best 501 (Some 500));
      assert_bool "tie" (not (High_score.is_new_best 500 (Some 500)));
      assert_bool "lower" (not (High_score.is_new_best 499 (Some 500))) );
    ( "record keeps the best score" >:: fun _ ->
      with_file (fun path ->
          assert_equal (Ok None) (High_score.record path 800);
          assert_equal (Ok (Some 800)) (High_score.record path 600);
          assert_equal (Some 800) (High_score.read path);
          assert_equal (Ok (Some 800)) (High_score.record path 950);
          assert_equal (Some 950) (High_score.read path)) );
    ( "record reports a file it can't write" >:: fun _ ->
      let path = Filename.concat "no_such_folder_here" "high.txt" in
      assert_bool "wrote" (Result.is_error (High_score.record path 10)) );
    ( "announcing a first high score" >:: fun _ ->
      assert_equal "New high score: $800!"
        (Ui.format_high_score ~score:800 ~previous:None)
        ~printer:Fun.id );
    ( "announcing a beaten high score" >:: fun _ ->
      assert_equal "New high score: $950! (the old one was $800)"
        (Ui.format_high_score ~score:950 ~previous:(Some 800))
        ~printer:Fun.id );
    ( "announcing a standing high score" >:: fun _ ->
      assert_equal "High score: $800 (this game: -$40)"
        (Ui.format_high_score ~score:(-40) ~previous:(Some 800))
        ~printer:Fun.id );
  ]

let () =
  run_test_tt_main
    ("interface"
    >::: [
           "command" >::: parse_tests;
           "choice" >::: choice_tests;
           "day scene" >::: day_scene_tests;
           "high score" >::: high_score_tests;
           "ui" >::: ui_tests;
           "svg" >::: svg_tests;
         ])
