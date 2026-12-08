(* 15-day game loop and terminal UI. *)
open Cooking_mamas

let write_svg path contents =
  try
    Out_channel.with_open_text path (fun channel ->
        output_string channel contents);
    Printf.printf "Wrote %s\n" path
  with Sys_error message ->
    Printf.eprintf "Could not write %s: %s\n" path message

let rec shop state =
  print_endline (Ui.format_shop state);
  print_endline Ui.help;
  Printf.printf "> %!";
  match read_line () with
  | exception End_of_file -> None
  | line -> (
      let apply = function
        | Ok updated -> shop updated
        | Error error ->
            print_endline (State.error_to_string error);
            shop state
      in
      match Command.parse line with
      | Command.Next -> Some state
      | Command.Quit -> None
      | Command.Buy name -> apply (Shop.buy name state)
      | Command.Upgrade name -> apply (Shop.upgrade name state)
      | Command.Train i -> apply (Shop.train i state)
      | Command.Fire i -> apply (Shop.fire i state)
      | Command.Sell name -> apply (Shop.sell name state)
      | Command.Price (name, price) -> apply (Shop.set_price name price state)
      | Command.Help ->
          print_endline Ui.help;
          shop state
      | Command.Save ->
          (match State.save Command.save_file state with
          | Ok () -> Printf.printf "Saved to %s\n" Command.save_file
          | Error message -> Printf.printf "Could not save: %s\n" message);
          shop state
      | Command.Load -> (
          match State.load Command.save_file with
          | Ok loaded ->
              Printf.printf "Loaded %s (%s)\n" Command.save_file
                (Shop.difficulty_to_string (State.difficulty loaded));
              shop loaded
          | Error message ->
              Printf.printf "Could not load: %s\n" message;
              shop state)
      | Command.Status ->
          print_endline (Ui.format_status state);
          write_svg "restaurant.svg" (Svg.restaurant state);
          shop state
      | Command.Invalid message ->
          print_endline message;
          shop state)

(* [choose choices state] asks the player to pick one of [choices] until they
   pick one they can afford, and applies it. [None] if input ends. *)
let rec choose (choices : Events.choice list) state =
  Printf.printf "> %!";
  match read_line () with
  | exception End_of_file -> None
  | line -> (
      match Command.parse_choice ~count:(List.length choices) line with
      | Some i -> (
          let choice = List.nth choices i in
          match Events.apply choice.effects state with
          | Ok result -> Some result
          | Error error ->
              print_endline (State.error_to_string error);
              choose choices state)
      | None ->
          print_endline (Ui.choice_help (List.length choices));
          choose choices state)

(* [start_day state] rolls today's random event, if any, for the game's
   difficulty (which a loaded save may have changed), and resolves it. It is
   the state, the modifier for today's simulation, and the event's name, or
   [None] if input ends. *)
let start_day state =
  let day = State.day state in
  match Events.roll (State.difficulty state) ~day (Random.get_state ()) with
  | None -> Some (state, Simulation.no_modifier, None)
  | Some event -> (
      print_endline (Ui.format_event event);
      let named = Option.map (fun (t, m) -> (t, m, Some event.name)) in
      match event.outcome with
      | Events.Choose choices -> named (choose choices state)
      | Events.Good impacts | Events.Bad impacts ->
          (* Automatic events never charge money, so this always succeeds. *)
          named
            (Some
               (Result.value
                  (Events.apply impacts state)
                  ~default:(state, Simulation.no_modifier))))

(* [finish state] shows the final score and records it as the high score. *)
let finish state =
  print_endline (Ui.format_game_over state);
  let score = Shop.score state in
  match High_score.record High_score.file score with
  | Ok previous -> print_endline (Ui.format_high_score ~score ~previous)
  | Error message -> Printf.printf "Could not save the high score: %s\n" message

let rec play history state =
  match start_day state with
  | None -> print_endline "End of game"
  | Some (state, modifier, event) -> run_day history state modifier event

and run_day history state modifier event =
  (* A fresh seed each day, so customer demand varies between days and games. *)
  let seed = Random.bits () in
  let updated, report = Simulation.simulate_day ~seed ~modifier state in
  let history = (report.day, report.net_profit) :: history in
  print_endline (Ui.format_report report updated);
  write_svg "today.svg" (Svg.day_scene ?event report updated);
  if State.is_over updated then (
    finish updated;
    write_svg "restaurant.svg" (Svg.restaurant updated);
    write_svg "profit.svg" (Svg.profit_chart (List.rev history)))
  else
    match shop updated with
    | Some next_state -> play history next_state
    | None -> print_endline "End of game"

let rec pick_difficulty () =
  print_endline Ui.difficulty_prompt;
  Printf.printf "> %!";
  match read_line () with
  | exception End_of_file -> None
  | line -> (
      match Shop.difficulty_of_string line with
      | Some d -> Some d
      | None ->
          print_endline "Enter 1, 2, or 3.";
          pick_difficulty ())

let () =
  Random.self_init ();
  print_endline "Cooking Mamas";
  match pick_difficulty () with
  | None -> print_endline "End of game"
  | Some difficulty ->
      Printf.printf "Playing on %s.\n" (Shop.difficulty_to_string difficulty);
      play [] (Shop.new_game ~difficulty ())
