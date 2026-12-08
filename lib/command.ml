type t =
  | Buy of string
  | Upgrade of string
  | Train of int
  | Status
  | Save
  | Load
  | Help
  | Next
  | Quit
  | Invalid of string

(* [split line] is the first word of [line] in lowercase and the trimmed rest of
   the line. *)
let split line =
  let line = String.trim line in
  match String.index_opt line ' ' with
  | None -> (String.lowercase_ascii line, "")
  | Some i ->
      ( String.lowercase_ascii (String.sub line 0 i),
        String.trim (String.sub line (i + 1) (String.length line - i - 1)) )

let save_file = "cooking_mamas_save.txt"
let needs_name word = Invalid (Printf.sprintf "Type a name after %s." word)

let parse line =
  match split line with
  | "buy", "" -> needs_name "buy"
  | "buy", name -> Buy name
  | "upgrade", "" -> needs_name "upgrade"
  | "upgrade", name -> Upgrade name
  | "train", arg -> (
      match int_of_string_opt arg with
      | Some n when n > 0 -> Train (n - 1)
      | _ -> Invalid "Enter a positive worker number.")
  | "status", "" -> Status
  | "save", "" -> Save
  | "load", "" -> Load
  | "help", "" -> Help
  | "next", "" -> Next
  | "quit", "" -> Quit
  | _ -> Invalid "Unknown command. Type help to see the commands."
