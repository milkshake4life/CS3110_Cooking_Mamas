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
      let line = String.trim line in
      let command, argument =
        match String.index_opt line ' ' with
        | None -> (line, "")
        | Some i ->
            ( String.sub line 0 i,
              String.trim (String.sub line (i + 1) (String.length line - i - 1))
            )
      in
      let apply = function
        | Ok updated -> shop updated
        | Error error ->
            print_endline (State.error_to_string error);
            shop state
      in
      match String.lowercase_ascii command with
      | "next" -> Some state
      | "quit" -> None
      | "buy" -> apply (Shop.buy argument state)
      | "upgrade" -> apply (Shop.upgrade argument state)
      | "train" -> (
          match int_of_string_opt argument with
          | Some n when n > 0 -> apply (Shop.train (n - 1) state)
          | _ ->
              print_endline "Enter a positive worker number.";
              shop state)
      | "help" ->
          print_endline Ui.help;
          shop state
      | "status" ->
          print_endline (Ui.format_status state);
          write_svg "restaurant.svg" (Svg.restaurant state);
          shop state
      | _ ->
          print_endline "Unknown command.";
          shop state)

let rec play history state =
  let updated, report = Simulation.simulate_day state in
  let history = (report.day, report.net_profit) :: history in
  print_endline (Ui.format_report report updated);
  if State.is_over updated then (
    Printf.printf "\nGame over. Final cash: $%d\n" (State.money updated);
    write_svg "restaurant.svg" (Svg.restaurant updated);
    write_svg "profit.svg" (Svg.profit_chart (List.rev history)))
  else
    match shop updated with
    | Some next_state -> play history next_state
    | None -> print_endline "End of game"

let () =
  print_endline "Cooking Mamas";
  play [] (Shop.new_game ())
