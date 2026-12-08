(* The best final score, kept in a one-line file. *)

let file = "cooking_mamas_high_score.txt"

let read path =
  match In_channel.with_open_text path In_channel.input_all with
  | contents -> int_of_string_opt (String.trim contents)
  | exception Sys_error _ -> None

let write path score =
  try
    Out_channel.with_open_text path (fun oc ->
        output_string oc (string_of_int score ^ "\n"));
    Ok ()
  with Sys_error msg -> Error msg

let is_new_best score = function
  | None -> true
  | Some best -> score > best

let record path score =
  let previous = read path in
  if is_new_best score previous then
    Result.map (fun () -> previous) (write path score)
  else Ok previous
