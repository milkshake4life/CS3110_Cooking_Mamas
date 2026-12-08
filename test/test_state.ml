(* Tests for the game state (State) and for applying shop purchases to it
   (Shop.new_game / buy / upgrade / train).

   Expected values are worked out by hand from Colin's starting setup: $100,
   Fried Rice ($2 to make, sells $8, popularity 6), one Line Cook (speed 10,
   skill 3, wage $25), and 20 base seats. *)

open OUnit2
open Cooking_mamas
open State

(* ---------- Helpers ---------- *)

let ok = function
  | Ok t -> t
  | Error e -> assert_failure ("unexpected error: " ^ error_to_string e)

let err = function
  | Ok _ -> assert_failure "expected an error"
  | Error e -> e

let pi = string_of_int
let recipe_names t = List.map (fun (r : recipe) -> r.name) (recipes t)
let worker_names t = List.map (fun (w : worker) -> w.name) (workers t)
let pl = String.concat "; "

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
let start = init ~money:100 ~recipes:[ rice ] ~workers:[ cook ] ~base_seats:20

(* [play_all t] is [t] after advancing through every day. *)
let rec play_all t = if is_over t then t else play_all (next_day t)

(* ---------- State: creating and reading ---------- *)

let init_tests =
  [
    ( "new game values" >:: fun _ ->
      assert_equal 1 (day start) ~printer:pi;
      assert_equal 100 (money start) ~printer:pi;
      assert_equal 20 (seats start) ~printer:pi;
      assert_equal 25 (daily_wages start) ~printer:pi;
      assert_equal 0 (daily_upkeep start) ~printer:pi;
      assert_equal 25 (daily_fixed_costs start) ~printer:pi;
      assert_equal [] (rooms start);
      assert_bool "not over" (not (is_over start)) );
    ( "init rejects negative money" >:: fun _ ->
      assert_raises (Invalid_argument "State.init: negative money") (fun () ->
          init ~money:(-1) ~recipes:[] ~workers:[] ~base_seats:0) );
    ( "init rejects duplicate recipes, ignoring case" >:: fun _ ->
      assert_raises (Invalid_argument "State.init: duplicate recipe names")
        (fun () ->
          init ~money:0
            ~recipes:[ rice; { rice with name = "fried RICE" } ]
            ~workers:[] ~base_seats:0) );
    ( "init rejects negative seats" >:: fun _ ->
      assert_raises (Invalid_argument "State.init: negative base_seats")
        (fun () -> init ~money:0 ~recipes:[] ~workers:[] ~base_seats:(-1)) );
    ( "has_recipe ignores case and whitespace" >:: fun _ ->
      assert_bool "" (has_recipe "  fried rice " start);
      assert_bool "" (not (has_recipe "Ramen" start)) );
    ( "has_room ignores case and whitespace" >:: fun _ ->
      let t = ok (add_room patio start) in
      assert_bool "" (has_room " PATIO" t);
      assert_bool "" (not (has_room "Patio" start)) );
  ]

(* ---------- State: error messages ---------- *)

(* These are the exact messages the player sees in the shop, so check the
   wording and the numbers that get filled in. *)
let message_tests =
  [
    ( "insufficient funds message" >:: fun _ ->
      assert_equal "Not enough money: that costs $150 and you have $57."
        (error_to_string (Insufficient_funds { cost = 150; money = 57 }))
        ~printer:Fun.id );
    ( "already owned message" >:: fun _ ->
      assert_equal "You already have Patio."
        (error_to_string (Already_owned "Patio"))
        ~printer:Fun.id );
    ( "not found message" >:: fun _ ->
      assert_equal "Couldn't find Pizza."
        (error_to_string (Not_found "Pizza"))
        ~printer:Fun.id );
    ( "game over message" >:: fun _ ->
      assert_equal "The game is over."
        (error_to_string Game_over)
        ~printer:Fun.id );
  ]

(* ---------- State: changing ---------- *)

let spend_tests =
  [
    ( "spend exactly all money" >:: fun _ ->
      assert_equal 0 (money (ok (spend 100 start))) ~printer:pi );
    ( "spend one dollar too much" >:: fun _ ->
      assert_equal
        (Insufficient_funds { cost = 101; money = 100 })
        (err (spend 101 start)) );
    ( "spend leaves the original unchanged" >:: fun _ ->
      ignore (ok (spend 60 start));
      assert_equal 100 (money start) ~printer:pi );
  ]

let item_tests =
  [
    ( "add_recipe appends to the menu" >:: fun _ ->
      assert_equal "Fried Rice; Ramen"
        (pl (recipe_names (ok (add_recipe ramen start))))
        ~printer:Fun.id );
    ( "add_recipe refuses a duplicate, ignoring case" >:: fun _ ->
      assert_equal (Already_owned "FRIED RICE")
        (err (add_recipe { rice with name = "FRIED RICE" } start)) );
    ( "hiring the same worker twice is allowed" >:: fun _ ->
      let t = ok (hire cook start) in
      assert_equal 2 (List.length (workers t)) ~printer:pi;
      assert_equal 50 (daily_wages t) ~printer:pi );
    ( "add_room adds seats and upkeep" >:: fun _ ->
      let t = ok (add_room patio start) in
      assert_equal 30 (seats t) ~printer:pi;
      assert_equal 15 (daily_upkeep t) ~printer:pi;
      assert_equal 40 (daily_fixed_costs t) ~printer:pi );
    ( "add_room refuses a duplicate" >:: fun _ ->
      let t = ok (add_room patio start) in
      assert_equal (Already_owned "Patio") (err (add_room patio t)) );
    ( "update_recipe changes only that recipe and keeps the order" >:: fun _ ->
      let t = ok (add_recipe ramen start) in
      let t =
        ok (update_recipe "fried rice" (fun r -> { r with price = 99 }) t)
      in
      assert_equal "Fried Rice; Ramen" (pl (recipe_names t)) ~printer:Fun.id;
      assert_equal [ 99; 13 ]
        (List.map (fun (r : recipe) -> r.price) (recipes t)) );
    ( "update_recipe of a missing recipe" >:: fun _ ->
      assert_equal (Not_found "Ramen")
        (err (update_recipe "Ramen" Fun.id start)) );
    ( "update_worker changes only that index" >:: fun _ ->
      let t = ok (hire cook start) in
      let t = ok (update_worker 1 (fun w -> { w with wage = 0 }) t) in
      assert_equal [ 25; 0 ] (List.map (fun (w : worker) -> w.wage) (workers t))
    );
    ( "update_worker out of range" >:: fun _ ->
      assert_equal (Not_found "worker #2") (err (update_worker 1 Fun.id start));
      assert_equal (Not_found "worker #0")
        (err (update_worker (-1) Fun.id start)) );
  ]

let day_tests =
  [
    ( "apply_profit can go negative" >:: fun _ ->
      assert_equal (-50) (money (apply_profit (-150) start)) ~printer:pi );
    ( "next_day advances" >:: fun _ ->
      assert_equal 2 (day (next_day start)) ~printer:pi );
    ( "day 15 is still playable" >:: fun _ ->
      let rec go n t = if n = 0 then t else go (n - 1) (next_day t) in
      let t = go (total_days - 1) start in
      assert_equal 15 (day t) ~printer:pi;
      assert_bool "not over yet" (not (is_over t)) );
    ( "game ends after the last day" >:: fun _ ->
      let t = play_all start in
      assert_equal 16 (day t) ~printer:pi;
      assert_bool "over" (is_over t) );
    ( "nothing changes after the game ends" >:: fun _ ->
      let t = play_all start in
      assert_equal 16 (day (next_day t)) ~printer:pi;
      assert_equal 100 (money (apply_profit 500 t)) ~printer:pi;
      assert_equal Game_over (err (spend 1 t));
      assert_equal Game_over (err (hire chef t)) );
  ]

(* ---------- Shop: applying purchases ---------- *)

let shop_tests =
  [
    ( "new_game uses the shop's starting setup" >:: fun _ ->
      let t = Shop.new_game () in
      assert_equal Shop.starting_money (money t) ~printer:pi;
      assert_equal Shop.base_seats (seats t) ~printer:pi;
      assert_equal 1 (day t) ~printer:pi;
      assert_equal "Fried Rice" (pl (recipe_names t)) ~printer:Fun.id;
      assert_equal "Line Cook" (pl (worker_names t)) ~printer:Fun.id );
    ( "buy a recipe" >:: fun _ ->
      (* Ramen costs $150: start with $100, earn $100, pay $150 -> $50. *)
      let t = ok (Shop.buy "  RAMEN " (apply_profit 100 start)) in
      assert_equal 50 (money t) ~printer:pi;
      assert_equal "Fried Rice; Ramen" (pl (recipe_names t)) ~printer:Fun.id );
    ( "can't afford a recipe" >:: fun _ ->
      assert_equal
        (Insufficient_funds { cost = 150; money = 100 })
        (err (Shop.buy "Ramen" start)) );
    ( "buying an owned recipe costs nothing" >:: fun _ ->
      (* Fried Rice isn't sold, so use Ramen: own it, then try again rich. *)
      let t = ok (Shop.buy "Ramen" (apply_profit 1000 start)) in
      assert_equal (Already_owned "Ramen") (err (Shop.buy "Ramen" t));
      assert_equal 950 (money t) ~printer:pi );
    ( "buy an unknown item" >:: fun _ ->
      assert_equal (Not_found "Pizza") (err (Shop.buy " Pizza " start)) );
    ( "buy a worker" >:: fun _ ->
      (* Line Cook costs $100. *)
      let t = ok (Shop.buy "line cook" start) in
      assert_equal 0 (money t) ~printer:pi;
      assert_equal "Line Cook; Line Cook" (pl (worker_names t)) ~printer:Fun.id;
      assert_equal 50 (daily_wages t) ~printer:pi );
    ( "buy a room, then refuse a second" >:: fun _ ->
      (* Patio costs $250 and adds 15 seats: 1100 - 250 = 850, 20 + 15 = 35. *)
      let t = ok (Shop.buy "Patio" (apply_profit 1000 start)) in
      assert_equal 850 (money t) ~printer:pi;
      assert_equal 35 (seats t) ~printer:pi;
      assert_equal (Already_owned "Patio") (err (Shop.buy "Patio" t)) );
    ( "upgrade a menu recipe" >:: fun _ ->
      (* Level 1 upgrade costs 75 * 1 = $75; price 8 -> 10, popularity 6 ->
         7. *)
      let t = ok (Shop.upgrade "fried rice" start) in
      assert_equal 25 (money t) ~printer:pi;
      match recipes t with
      | [ r ] ->
          assert_equal 2 r.level ~printer:pi;
          assert_equal 10 r.price ~printer:pi;
          assert_equal 7 r.popularity ~printer:pi
      | _ -> assert_failure "menu should still have one recipe" );
    ( "upgrade a recipe not on the menu" >:: fun _ ->
      assert_equal (Not_found "Ramen") (err (Shop.upgrade "Ramen" start)) );
    ( "train a worker" >:: fun _ ->
      (* Skill 3 costs 40 + 20 * 3 = $100; skill 3 -> 4, speed 10 -> 11, wage 25
         -> 30. *)
      let t = ok (Shop.train 0 start) in
      assert_equal 0 (money t) ~printer:pi;
      match workers t with
      | [ w ] ->
          assert_equal 4 w.skill ~printer:pi;
          assert_equal 11 w.speed ~printer:pi;
          assert_equal 30 w.wage ~printer:pi
      | _ -> assert_failure "should still have one worker" );
    ( "train a missing worker" >:: fun _ ->
      assert_equal (Not_found "worker #2") (err (Shop.train 1 start));
      assert_equal (Not_found "worker #0") (err (Shop.train (-1) start)) );
    ( "can't afford training leaves the worker unchanged" >:: fun _ ->
      let t = ok (spend 1 start) in
      assert_equal
        (Insufficient_funds { cost = 100; money = 99 })
        (err (Shop.train 0 t));
      assert_equal 3 (List.hd (workers t)).skill ~printer:pi );
    ( "no shopping after the game ends" >:: fun _ ->
      assert_equal Game_over
        (err (Shop.buy "Line Cook" (play_all (apply_profit 1000 start)))) );
    ( "game over is reported before other errors" >:: fun _ ->
      (* Each of these would be a different error mid-game. *)
      let t = play_all (ok (Shop.buy "Patio" (apply_profit 1000 start))) in
      assert_equal Game_over (err (Shop.buy "Pizza" t));
      assert_equal Game_over (err (Shop.buy "Patio" t));
      assert_equal Game_over (err (Shop.upgrade "Ramen" t));
      assert_equal Game_over (err (Shop.train 5 t)) );
  ]

(* ---------- Reputation ---------- *)

(* [ok_load s] is the game saved in [s], failing the test if it is invalid. *)
let ok_load s =
  match of_string s with
  | Ok t -> t
  | Error e -> assert_failure ("unexpected load error: " ^ e)

(* [with_reputation r] is the starting game with reputation [r], built from a
   save file since reputation can only change by playing days. *)
let with_reputation r =
  ok_load
    (Printf.sprintf
       "cooking-mamas-save 1\n\
        day 1\n\
        money 100\n\
        reputation %d\n\
        debt 0\n\
        seats 20\n\
        recipe \"Fried Rice\" 2 8 6 1\n\
        worker \"Line Cook\" 10 3 25\n"
       r)

let reputation_tests =
  [
    ( "a new game starts at reputation 50" >:: fun _ ->
      assert_equal 50 (reputation start) ~printer:pi );
    ( "reputation change: +5 for serving, -1 per 2 turned away" >:: fun _ ->
      assert_equal 1 (reputation_change ~served:10 ~turned_away:8) ~printer:pi;
      assert_equal (-9)
        (reputation_change ~served:10 ~turned_away:29)
        ~printer:pi;
      assert_equal 5 (reputation_change ~served:12 ~turned_away:0) ~printer:pi;
      (* 1 / 2 rounds down to 0 *)
      assert_equal 5 (reputation_change ~served:12 ~turned_away:1) ~printer:pi;
      (* nobody served: no +5 *)
      let nobody_served = reputation_change ~served:0 ~turned_away:5 in
      assert_equal (-2) nobody_served ~printer:pi;
      assert_equal 0 (reputation_change ~served:0 ~turned_away:0) ~printer:pi );
    ( "update_reputation adds the change" >:: fun _ ->
      assert_equal 51
        (reputation (update_reputation ~served:10 ~turned_away:8 start))
        ~printer:pi );
    ( "reputation stops at 100" >:: fun _ ->
      let t =
        update_reputation ~served:10 ~turned_away:0 (with_reputation 98)
      in
      assert_equal 100 (reputation t) ~printer:pi );
    ( "reputation stops at 0" >:: fun _ ->
      (* 3 - 10 would be -7 *)
      let t = update_reputation ~served:0 ~turned_away:20 (with_reputation 3) in
      assert_equal 0 (reputation t) ~printer:pi );
    ( "reputation scales demand" >:: fun _ ->
      (* demand * (50 + reputation) / 100, rounded down *)
      assert_equal 18 (apply_reputation 18 start) ~printer:pi;
      assert_equal 20 (apply_reputation 18 (with_reputation 62)) ~printer:pi;
      assert_equal 27 (apply_reputation 18 (with_reputation 100)) ~printer:pi;
      assert_equal 9 (apply_reputation 18 (with_reputation 0)) ~printer:pi;
      (* 39 * 102 / 100 = 39.78 -> 39 *)
      assert_equal 39 (apply_reputation 39 (with_reputation 52)) ~printer:pi );
    ( "reputation doesn't change after the game ends" >:: fun _ ->
      let t = play_all start in
      assert_equal 50
        (reputation (update_reputation ~served:10 ~turned_away:0 t))
        ~printer:pi );
  ]

(* ---------- Debt and bankruptcy ---------- *)

let debt_tests =
  [
    ( "ending a day in debt counts one day" >:: fun _ ->
      let t = next_day (apply_profit (-150) start) in
      assert_equal (-50) (money t) ~printer:pi;
      assert_equal 1 (days_in_debt t) ~printer:pi;
      assert_bool "not bankrupt yet" (not (is_bankrupt t));
      assert_bool "not over" (not (is_over t)) );
    ( "ending a day at exactly $0 is not debt" >:: fun _ ->
      let t = next_day (apply_profit (-100) start) in
      assert_equal 0 (days_in_debt t) ~printer:pi );
    ( "three days in a row in debt is bankruptcy" >:: fun _ ->
      let t = apply_profit (-150) start in
      let t = next_day (next_day (next_day t)) in
      assert_equal 3 (days_in_debt t) ~printer:pi;
      assert_bool "bankrupt" (is_bankrupt t);
      assert_bool "game over" (is_over t);
      (* bankruptcy ends the game early, on day 4 of 15 *)
      assert_equal 4 (day t) ~printer:pi;
      assert_equal 4 (day (next_day t)) ~printer:pi;
      assert_equal Game_over (err (spend 0 t)) );
    ( "getting out of debt resets the count" >:: fun _ ->
      let t = next_day (next_day (apply_profit (-150) start)) in
      assert_equal 2 (days_in_debt t) ~printer:pi;
      (* earn $60: -50 + 60 = 10 *)
      let t = next_day (apply_profit 60 t) in
      assert_equal 0 (days_in_debt t) ~printer:pi;
      assert_bool "still playing" (not (is_over t)) );
  ]

(* ---------- Saving and loading ---------- *)

(* A game with every kind of item, an upgraded recipe, a trained worker, a
   changed reputation, and a day in debt. *)
let busy_game () =
  let t = apply_profit 1000 start in
  let t = ok (add_recipe ramen t) in
  let t =
    ok (add_recipe { rice with name = "Mac \"n\" Cheese"; level = 3 } t)
  in
  let t = ok (hire chef t) in
  let t = ok (hire cook t) in
  let t = ok (update_worker 2 (fun w -> { w with skill = 4 }) t) in
  let t = ok (add_room patio t) in
  let t = update_reputation ~served:5 ~turned_away:30 t in
  let t = next_day (next_day t) in
  next_day (apply_profit (-1200) t)

let save_tests =
  [
    ( "save text for a new game" >:: fun _ ->
      assert_equal
        "cooking-mamas-save 1\n\
         day 1\n\
         money 100\n\
         reputation 50\n\
         debt 0\n\
         seats 20\n\
         recipe \"Fried Rice\" 2 8 6 1\n\
         worker \"Line Cook\" 10 3 25\n"
        (to_string start) ~printer:Fun.id );
    ( "a new game survives saving and loading" >:: fun _ ->
      assert_equal start (ok_load (to_string start)) );
    ( "a busy game survives saving and loading" >:: fun _ ->
      let t = busy_game () in
      (* check the setup really is busy: day 4, 1 day in debt, reputation 50 + 5
         - 15 = 40, three recipes, three workers, one room *)
      assert_equal 4 (day t) ~printer:pi;
      assert_equal 1 (days_in_debt t) ~printer:pi;
      assert_equal 40 (reputation t) ~printer:pi;
      assert_equal t (ok_load (to_string t)) );
    ( "save and load through a file" >:: fun _ ->
      let path = Filename.temp_file "cooking_mamas" ".txt" in
      let t = busy_game () in
      (match save path t with
      | Ok () -> ()
      | Error e -> assert_failure ("save failed: " ^ e));
      assert_equal (Ok t) (load path);
      Sys.remove path );
    ( "blank lines are ignored" >:: fun _ ->
      let text =
        String.concat "\n\n" (String.split_on_char '\n' (to_string start))
      in
      assert_equal start (ok_load text) );
  ]

(* [load_error s] is the error from loading [s], failing if it loads. *)
let load_error s =
  match of_string s with
  | Ok _ -> assert_failure "expected the save to be rejected"
  | Error e -> e

(* [replace_line key line] is the new game's save with the line starting with
   [key] replaced by [line]. *)
let replace_line key line =
  String.split_on_char '\n' (to_string start)
  |> List.map (fun l ->
      if String.starts_with ~prefix:(key ^ " ") l then line else l)
  |> String.concat "\n"

let bad_save_tests =
  let case name text expected =
    name >:: fun _ -> assert_equal expected (load_error text) ~printer:Fun.id
  in
  [
    case "empty file" "" "empty save file";
    case "wrong header" "hello\nday 1\n" "not a Cooking Mamas save file";
    (* the header is line 1, so "money" is line 3 *)
    case "malformed number"
      (replace_line "money" "money lots")
      "line 3: can't read \"money lots\"";
    case "unknown line"
      (to_string start ^ "dog \"Rex\"\n")
      "line 9: can't read \"dog \\\"Rex\\\"\"";
    case "recipe missing a number"
      (to_string start ^ "recipe \"Ramen\" 4 13 7\n")
      "line 9: can't read \"recipe \\\"Ramen\\\" 4 13 7\"";
    case "repeated number"
      (to_string start ^ "day 2\n")
      "line 9: day appears twice";
    case "missing number" (replace_line "debt" "") "missing debt";
    case "day out of range"
      (replace_line "day" "day 17")
      "invalid save: day out of range";
    case "day below 1"
      (replace_line "day" "day 0")
      "invalid save: day out of range";
    case "negative reputation"
      (replace_line "reputation" "reputation -1")
      "invalid save: reputation out of range";
    case "negative debt"
      (replace_line "debt" "debt -1")
      "invalid save: debt out of range";
    case "a word with no number"
      (replace_line "money" "money")
      "line 3: can't read \"money\"";
    case "reputation out of range"
      (replace_line "reputation" "reputation 101")
      "invalid save: reputation out of range";
    case "debt out of range"
      (replace_line "debt" "debt 4")
      "invalid save: debt out of range";
    case "negative seats"
      (replace_line "seats" "seats -1")
      "invalid save: negative seats";
    case "duplicate recipes"
      (to_string start ^ "recipe \"fried rice\" 2 8 6 1\n")
      "invalid save: duplicate recipe names";
    case "duplicate rooms"
      (to_string start ^ "room \"Patio\" 10 15\nroom \"PATIO\" 10 15\n")
      "invalid save: duplicate room names";
    ( "missing file" >:: fun _ ->
      match load "/no/such/folder/save.txt" with
      | Ok _ -> assert_failure "loaded a missing file"
      | Error _ -> () );
    ( "unwritable file" >:: fun _ ->
      match save "/no/such/folder/save.txt" start with
      | Ok () -> assert_failure "saved to a missing folder"
      | Error _ -> () );
  ]

(* ---------- Shop: score ---------- *)

let score_tests =
  [
    ( "resale value is half the catalog price" >:: fun _ ->
      let value name =
        match Shop.find_item name with
        | Some item -> Shop.resale_value item
        | None -> assert_failure ("no catalog item " ^ name)
      in
      assert_equal 75 (value "Ramen") ~printer:pi;
      assert_equal 125 (value "Patio") ~printer:pi;
      assert_equal 50 (value "Line Cook") ~printer:pi );
    ( "items the shop doesn't sell are worth nothing" >:: fun _ ->
      assert_equal 0 (Shop.resale_value (Shop.Recipe rice)) ~printer:pi );
    ( "upgrades don't change resale value" >:: fun _ ->
      let upgraded = Shop.upgrade_recipe ramen in
      assert_equal 75 (Shop.resale_value (Shop.Recipe upgraded)) ~printer:pi );
    ( "a new game scores cash plus a Line Cook" >:: fun _ ->
      (* Fried Rice $0 + Line Cook 100 / 2 = 50; score 100 + 50 = 150 *)
      let t = Shop.new_game () in
      assert_equal 50 (Shop.asset_value t) ~printer:pi;
      assert_equal 150 (Shop.score t) ~printer:pi );
    ( "buying keeps half the price in the score" >:: fun _ ->
      (* 1100 - 250 = 850 cash; items 50 + 125 = 175; score 1025 *)
      let t = ok (Shop.buy "Patio" (apply_profit 1000 (Shop.new_game ()))) in
      assert_equal 175 (Shop.asset_value t) ~printer:pi;
      assert_equal 1025 (Shop.score t) ~printer:pi );
  ]

(* ---------- Perks, firing, and removing (State level) ---------- *)

let lamp : perk = { name = "Lamp"; bonus = Tip_bonus 1; upkeep = 5 }
let fan : perk = { name = "Fan"; bonus = Speed_bonus 10; upkeep = 3 }

let removal_tests =
  [
    ( "add_perk adds upkeep" >:: fun _ ->
      let t = ok (add_perk fan (ok (add_perk lamp start))) in
      assert_equal [ "Lamp"; "Fan" ]
        (List.map (fun (p : perk) -> p.name) (perks t));
      assert_equal 8 (daily_upkeep t) ~printer:pi;
      (* wages 25 + upkeep 8 *)
      assert_equal 33 (daily_fixed_costs t) ~printer:pi );
    ( "add_perk refuses a duplicate, ignoring case" >:: fun _ ->
      let t = ok (add_perk lamp start) in
      assert_equal (Already_owned "LAMP")
        (err (add_perk { lamp with name = "LAMP" } t)) );
    ( "remove_perk removes only that perk" >:: fun _ ->
      let t = ok (add_perk fan (ok (add_perk lamp start))) in
      let t = ok (remove_perk " lamp " t) in
      assert_bool "lamp gone" (not (has_perk "Lamp" t));
      assert_bool "fan kept" (has_perk "Fan" t);
      assert_equal 3 (daily_upkeep t) ~printer:pi );
    ( "remove_perk of a perk not owned" >:: fun _ ->
      assert_equal (Not_found "Lamp") (err (remove_perk " Lamp " start)) );
    ( "remove_room removes the room and its seats" >:: fun _ ->
      let t = ok (remove_room "PATIO" (ok (add_room patio start))) in
      assert_equal [] (rooms t);
      assert_equal 20 (seats t) ~printer:pi );
    ( "remove_room of a room not built" >:: fun _ ->
      assert_equal (Not_found "Patio") (err (remove_room "Patio " start)) );
    ( "fire removes one worker and keeps the order" >:: fun _ ->
      let t = ok (hire cook (ok (hire chef start))) in
      (* staff: Line Cook, Head Chef, Line Cook -> fire #2 *)
      let t = ok (fire 1 t) in
      assert_equal "Line Cook; Line Cook" (pl (worker_names t)) ~printer:Fun.id;
      assert_equal 50 (daily_wages t) ~printer:pi );
    ( "fire out of range" >:: fun _ ->
      assert_equal (Not_found "worker #2") (err (fire 1 start));
      assert_equal (Not_found "worker #0") (err (fire (-1) start)) );
    ( "nothing can be removed after the game ends" >:: fun _ ->
      let t = play_all (ok (add_perk lamp (ok (add_room patio start)))) in
      assert_equal Game_over (err (remove_perk "Lamp" t));
      assert_equal Game_over (err (remove_room "Patio" t));
      assert_equal Game_over (err (fire 0 t));
      assert_equal Game_over (err (add_perk fan t)) );
    ( "adjust_reputation moves reputation both ways" >:: fun _ ->
      assert_equal 51 (reputation (adjust_reputation 1 start)) ~printer:pi;
      assert_equal 49 (reputation (adjust_reputation (-1) start)) ~printer:pi );
    ( "adjust_reputation stays between 0 and 100" >:: fun _ ->
      assert_equal 100
        (reputation (adjust_reputation 5 (with_reputation 98)))
        ~printer:pi;
      assert_equal 0
        (reputation (adjust_reputation (-5) (with_reputation 2)))
        ~printer:pi );
    ( "adjust_reputation does nothing after the game ends" >:: fun _ ->
      assert_equal 50
        (reputation (adjust_reputation 10 (play_all start)))
        ~printer:pi );
  ]

(* ---------- Difficulty in save files ---------- *)

let difficulty_tests =
  [
    ("new game is Normal" >:: fun _ -> assert_equal Normal (difficulty start));
    ( "set_difficulty changes only the difficulty" >:: fun _ ->
      let t = set_difficulty Hard start in
      assert_equal Hard (difficulty t);
      assert_equal (money start) (money t) ~printer:pi;
      assert_equal
        (to_string start ^ "")
        (to_string (set_difficulty Normal t))
        ~printer:Fun.id );
    ( "Shop.new_game records the difficulty" >:: fun _ ->
      assert_equal Hard (difficulty (Shop.new_game ~difficulty:Hard ()));
      assert_equal Easy (difficulty (Shop.new_game ~difficulty:Easy ()));
      assert_equal Normal (difficulty (Shop.new_game ())) );
    ( "a Normal save has no difficulty line" >:: fun _ ->
      assert_bool "difficulty line written"
        (not
           (List.exists
              (String.starts_with ~prefix:"difficulty")
              (String.split_on_char '\n' (to_string start)))) );
    ( "Easy and Hard saves name their difficulty after the numbers" >:: fun _ ->
      let lines t = String.split_on_char '\n' (to_string t) in
      (* header, day, money, reputation, debt, seats, then difficulty *)
      assert_equal "difficulty hard"
        (List.nth (lines (set_difficulty Hard start)) 6)
        ~printer:Fun.id;
      assert_equal "difficulty easy"
        (List.nth (lines (set_difficulty Easy start)) 6)
        ~printer:Fun.id );
    ( "difficulty survives saving and loading" >:: fun _ ->
      List.iter
        (fun d ->
          let t = set_difficulty d (busy_game ()) in
          assert_equal t (ok_load (to_string t)))
        [ Easy; Normal; Hard ] );
    ( "difficulty survives a save file" >:: fun _ ->
      let path = Filename.temp_file "cooking_mamas" ".txt" in
      let t = Shop.new_game ~difficulty:Hard () in
      (match save path t with
      | Ok () -> ()
      | Error e -> assert_failure e);
      let loaded =
        match load path with
        | Ok t -> t
        | Error e -> assert_failure e
      in
      Sys.remove path;
      assert_equal Hard (difficulty loaded);
      assert_equal 40 (money loaded) ~printer:pi );
    ( "an explicit normal line also loads" >:: fun _ ->
      assert_equal Normal
        (difficulty (ok_load (to_string start ^ "difficulty normal\n"))) );
    ( "an older save without a difficulty line loads as Normal" >:: fun _ ->
      (* the exact text a save had before difficulty was added *)
      let old =
        "cooking-mamas-save 1\n\
         day 3\n\
         money 70\n\
         reputation 52\n\
         debt 0\n\
         seats 20\n\
         recipe \"Fried Rice\" 2 8 6 1\n\
         worker \"Line Cook\" 10 3 25\n"
      in
      let t = ok_load old in
      assert_equal Normal (difficulty t);
      assert_equal 3 (day t) ~printer:pi );
    ( "a repeated difficulty is rejected" >:: fun _ ->
      let text = to_string (set_difficulty Hard start) ^ "difficulty easy\n" in
      assert_equal "line 10: difficulty appears twice" (load_error text)
        ~printer:Fun.id );
    ( "an unknown difficulty is rejected" >:: fun _ ->
      assert_equal "line 9: can't read \"difficulty impossible\""
        (load_error (to_string start ^ "difficulty impossible\n"))
        ~printer:Fun.id );
  ]

let () =
  run_test_tt_main
    ("state"
    >::: [
           "init" >::: init_tests;
           "messages" >::: message_tests;
           "spend" >::: spend_tests;
           "items" >::: item_tests;
           "days" >::: day_tests;
           "shop" >::: shop_tests;
           "reputation" >::: reputation_tests;
           "debt" >::: debt_tests;
           "save" >::: save_tests;
           "bad saves" >::: bad_save_tests;
           "score" >::: score_tests;
           "removing" >::: removal_tests;
           "difficulty" >::: difficulty_tests;
         ])
