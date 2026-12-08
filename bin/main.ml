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
              Printf.printf "Loaded %s\n" Command.save_file;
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

let rec play history state =
  (* A fresh seed each day, so customer demand varies between days and games. *)
  let updated, report =
    Simulation.simulate_day ~seed:(Random.bits ()) state
  in
  let history = (report.day, report.net_profit) :: history in
  print_endline (Ui.format_report report updated);
  if State.is_over updated then (
    print_endline (Ui.format_game_over updated);
    write_svg "restaurant.svg" (Svg.restaurant updated);
    write_svg "profit.svg" (Svg.profit_chart (List.rev history)))
  else
    match shop updated with
    | Some next_state -> play history next_state
    | None -> print_endline "End of game"

let () =
  Random.self_init ();
  print_endline "Cooking Mamas";
  play [] (Shop.new_game ())
