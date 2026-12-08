let escape text =
  let buffer = Buffer.create (String.length text) in
  String.iter
    (function
      | '&' -> Buffer.add_string buffer "&amp;"
      | '<' -> Buffer.add_string buffer "&lt;"
      | '>' -> Buffer.add_string buffer "&gt;"
      | c -> Buffer.add_char buffer c)
    text;
  Buffer.contents buffer

let document width height body =
  Printf.sprintf
    "<svg xmlns=\"http://www.w3.org/2000/svg\" viewBox=\"0 0 %d %d\">\n\
     <rect width=\"100%%\" height=\"100%%\" fill=\"#ffffff\"/>\n\
     <g font-family=\"sans-serif\" font-size=\"16\" fill=\"#000000\">\n\
     %s\n\
     </g>\n\
     </svg>\n"
    width height body

let label x y text =
  Printf.sprintf "<text x=\"%d\" y=\"%d\">%s</text>" x y (escape text)

let restaurant state =
  let recipes =
    List.map
      (fun (recipe : State.recipe) ->
        Printf.sprintf "  %s ($%d)" recipe.name recipe.price)
      (State.recipes state)
  in
  let workers =
    List.mapi
      (fun i (worker : State.worker) ->
        Printf.sprintf "  %d. %s" (i + 1) worker.name)
      (State.workers state)
  in
  let rooms =
    List.map (fun (room : State.room) -> "  " ^ room.name) (State.rooms state)
  in
  let rows =
    [
      "Cooking Mamas";
      Printf.sprintf "Cash: $%d | Seats: %d" (State.money state)
        (State.seats state);
      "Menu";
    ]
    @ recipes @ [ "Staff" ] @ workers @ [ "Expansions" ] @ rooms
  in
  let body =
    List.mapi (fun i row -> label 20 (32 + (i * 26)) row) rows
    |> String.concat "\n"
  in
  document 480 (32 + (List.length rows * 26)) body

let profit_chart history =
  let low, high =
    List.fold_left
      (fun (low, high) (_, profit) -> (min low profit, max high profit))
      (0, 0) history
  in
  let range = max 1 (high - low) in
  let y profit = 48 + ((high - profit) * 170 / range) in
  let baseline = y 0 in
  let width = max 360 (50 + (List.length history * 62)) in
  let bars =
    List.mapi
      (fun i (day, profit) ->
        let x = 40 + (i * 62) in
        let tip = y profit in
        let top = min baseline tip in
        let height = max 1 (abs (tip - baseline)) in
        let color = if profit < 0 then "#b7493f" else "#367559" in
        Printf.sprintf
          "<rect x=\"%d\" y=\"%d\" width=\"30\" height=\"%d\" fill=\"%s\"/>\n\
           %s\n\
           %s"
          x top height color
          (label x 244 (string_of_int day))
          (label x
             (if profit < 0 then tip + 16 else tip - 5)
             (Printf.sprintf "%+d" profit)))
      history
  in
  let axis =
    Printf.sprintf
      "<line x1=\"36\" x2=\"%d\" y1=\"%d\" y2=\"%d\" stroke=\"#444\"/>"
      (width - 12) baseline baseline
  in
  let labels =
    [ label 20 24 "Daily net profit ($)"; axis; label 20 269 "Day" ]
  in
  document width 282 (String.concat "\n" (labels @ bars))
