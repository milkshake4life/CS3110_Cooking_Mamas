(* Tests for the terminal interface: parsing commands (Command), the text the
   game prints (Ui), and the SVG pictures it writes (Svg). *)

open OUnit2
open Cooking_mamas

let pi = string_of_int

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
  | Command.Status -> "Status"
  | Command.Save -> "Save"
  | Command.Load -> "Load"
  | Command.Help -> "Help"
  | Command.Next -> "Next"
  | Command.Quit -> "Quit"
  | Command.Invalid s -> "Invalid " ^ s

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
        (Ui.format_report report t) ~printer:Fun.id );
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
        "Worker training:\n  1. Line Cook: $100\n  2. Sous Chef: $160"
    );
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
          "status";
          "save";
          "load";
          "help";
          "next";
          "quit";
        ] );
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

let () =
  run_test_tt_main
    ("interface"
    >::: [
           "command" >::: parse_tests;
           "ui" >::: ui_tests;
           "svg" >::: svg_tests;
         ])
