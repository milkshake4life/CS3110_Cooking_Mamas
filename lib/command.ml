type t =
  | Buy of string
  | Upgrade of string
  | Train of int
  | Fire of int
  | Sell of string
  | Price of string * int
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

let parse_choice ~count line =
  match int_of_string_opt (String.trim line) with
  | Some n when n >= 1 && n <= count -> Some (n - 1)
  | _ -> None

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
  | "fire", arg -> (
      match int_of_string_opt arg with
      | Some n when n > 0 -> Fire (n - 1)
      | _ -> Invalid "Enter a positive worker number.")
  | "sell", "" -> needs_name "sell"
  | "sell", name -> Sell name
  | "price", arg -> (
      let usage = Invalid "Type a dish and a price, like: price Ramen 15." in
      match String.rindex_opt arg ' ' with
      | None -> usage
      | Some i -> (
          let name = String.trim (String.sub arg 0 i) in
          let amount = String.sub arg (i + 1) (String.length arg - i - 1) in
          match int_of_string_opt amount with
          | Some n when n > 0 && name <> "" -> Price (name, n)
          | _ -> usage))
  | "status", "" -> Status
  | "save", "" -> Save
  | "load", "" -> Load
  | "help", "" -> Help
  | "next", "" -> Next
  | "quit", "" -> Quit
  | _ -> Invalid "Unknown command. Type help to see the commands."
