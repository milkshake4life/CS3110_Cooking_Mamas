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
    @ List.map (fun (perk : State.perk) -> "  " ^ perk.name) (State.perks state)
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

(* ---------- Day scene ---------- *)

let served_color = "#3f8f5f"
let unserved_color = "#e0912f"
let empty_color = "#dcdcdc"
let away_color = "#9a9a9a"
let max_seats_drawn = 96
let max_away_drawn = 40

let circle x y r fill =
  Printf.sprintf "<circle cx=\"%d\" cy=\"%d\" r=\"%d\" fill=\"%s\"/>" x y r fill

let rect ?(stroke = "none") x y w h fill =
  Printf.sprintf
    "<rect x=\"%d\" y=\"%d\" width=\"%d\" height=\"%d\" fill=\"%s\" \
     stroke=\"%s\" rx=\"6\"/>"
    x y w h fill stroke

let money n =
  if n < 0 then Printf.sprintf "-$%d" (-n) else Printf.sprintf "$%d" n

(* Seats in rows of 12, inside the dining room box. *)
let seats ~total ~served ~unserved =
  List.init (min total max_seats_drawn) (fun i ->
      let fill =
        if i < served then served_color
        else if i < served + unserved then unserved_color
        else empty_color
      in
      circle (44 + (i mod 12 * 30)) (122 + (i / 12 * 30)) 10 fill)

(* A small person: a head and a body. *)
let person x y fill =
  Printf.sprintf
    "<g fill=\"%s\"><circle cx=\"%d\" cy=\"%d\" r=\"5\"/><rect x=\"%d\" \
     y=\"%d\" width=\"10\" height=\"12\" rx=\"3\"/></g>"
    fill x y (x - 5) (y + 6)

(* One circle of each seat color, with what it means. *)
let legend =
  List.concat_map
    (fun (x, fill, text) -> [ circle x 362 6 fill; label (x + 10) 368 text ])
    [
      (40, served_color, "served");
      (120, unserved_color, "not served");
      (220, empty_color, "empty");
    ]

let day_scene ?event (report : Simulation.day_report) state =
  let total = State.seats state in
  let served = report.customers_served in
  let unserved = max 0 (min total report.customers_arrived - served) in
  let away =
    List.init (min report.turned_away max_away_drawn) (fun i ->
        person (34 + (i mod 20 * 20)) (452 + (i / 20 * 26)) away_color)
  in
  let workers = State.workers state in
  let shown = List.filteri (fun i _ -> i < 9) workers in
  let staff =
    List.mapi
      (fun i (w : State.worker) ->
        let y = 116 + (i * 28) in
        person 486 (y - 14) "#555555"
        ^ "\n"
        ^ label 504 y (Printf.sprintf "%s (skill %d)" w.name w.skill))
      shown
  in
  let more =
    let extra = List.length workers - List.length shown in
    if extra > 0 then [ label 504 368 (Printf.sprintf "+%d more" extra) ]
    else []
  in
  let guests =
    if report.budget_served = 0 && report.critics_served = 0 then []
    else
      [
        label 470 448
          (Printf.sprintf "Guests: %d budget, %d critic%s" report.budget_served
             report.critics_served
             (if report.critics_served = 1 then "" else "s"));
      ]
  in
  let rep = max 0 (min State.max_reputation report.reputation) in
  let header =
    [
      Printf.sprintf "<text x=\"20\" y=\"40\" font-size=\"28\">Day %d</text>"
        report.day;
    ]
    @
    match event with
    | None -> []
    | Some name -> [ label 140 38 ("Event: " ^ name) ]
  in
  let body =
    header
    @ [
        rect ~stroke:"#999" 20 64 420 316 "#fbf7ef";
        label 32 90
          (Printf.sprintf "Dining room: %d of %d customers served" served
             report.customers_arrived);
      ]
    @ seats ~total ~served ~unserved
    @ legend
    @ (if total > max_seats_drawn then
         [
           label 300 368
             (Printf.sprintf "(+%d seats)" (total - max_seats_drawn));
         ]
       else [])
    @ [ rect ~stroke:"#999" 460 64 260 316 "#eef3f8"; label 472 90 "Kitchen" ]
    @ staff @ more
    @ [ label 20 424 (Printf.sprintf "Turned away: %d" report.turned_away) ]
    @ away
    @ [
        label 470 400
          (Printf.sprintf "Profit: %s  Cash: %s" (money report.net_profit)
             (money (State.money state)));
        label 470 424 (Printf.sprintf "Reputation: %d" rep);
        rect 600 412 100 14 "#dddddd";
        rect 600 412 rep 14 "#4a78b5";
      ]
    @ guests
  in
  document 740 520 (String.concat "\n" body)
