open Types

let gap (t : desk_trade) (p : print) = abs (t.time - p.time)

(* Two prints are one trade if the sizes add up and the average price matches.
   avg = (q1*p1 + q2*p2) / (q1+q2), so multiply out instead of dividing.
   The slack is half a cent per share, because the desk rounds its price. *)
let is_split rules (t : desk_trade) (a : print) (b : print) =
  a.qty + b.qty = t.qty
  && abs (a.price - b.price) <= rules.split_spread
  && 2 * abs ((a.qty * a.price) + (b.qty * b.price) - (t.qty * t.price))
     <= t.qty

let rec pairs = function
  | [] -> []
  | x :: rest -> List.map (fun y -> (x, y)) rest @ pairs rest

(* Each pass lists every possible (cost, trade, verdict, prints used), then
   takes the cheapest first. A trade or print that is already taken is skipped,
   so one print can never explain two trades. *)
let run rules (desk : desk_trade list) (tape : print list) =
  let by_symbol = Hashtbl.create 64 in
  List.iter (fun (p : print) -> Hashtbl.add by_symbol p.symbol p) tape;
  let used = Hashtbl.create 1024 and result = Hashtbl.create 1024 in
  let desk = List.mapi (fun i t -> (i, t)) desk in
  let free (p : print) = not (Hashtbl.mem used p) in
  let pass candidates =
    desk
    |> List.filter (fun (i, _) -> not (Hashtbl.mem result i))
    |> List.concat_map (fun (i, (t : desk_trade)) ->
           Hashtbl.find_all by_symbol t.symbol
           |> List.filter (fun p -> free p && gap t p <= rules.late)
           |> candidates t
           |> List.map (fun (cost, verdict, prints) ->
                  (cost, i, verdict, prints)))
    |> List.stable_sort (fun (a, _, _, _) (b, _, _, _) -> compare a b)
    |> List.iter (fun (_, i, verdict, prints) ->
           if (not (Hashtbl.mem result i)) && List.for_all free prints then (
             Hashtbl.replace result i verdict;
             List.iter (fun p -> Hashtbl.replace used p ()) prints))
  in
  let on_time t = List.filter (fun p -> gap t p <= rules.window) in
  let singles keep verdict cost t prints =
    List.filter (keep t) prints
    |> List.map (fun p -> (cost t p, verdict p, [ p ]))
  in
  let same_qty (t : desk_trade) (p : print) = t.qty = p.qty in
  let same_price (t : desk_trade) (p : print) = t.price = p.price in
  let exact t p = same_qty t p && same_price t p in
  let price_gap (t : desk_trade) (p : print) = abs (t.price - p.price) in
  (* Strongest evidence first. *)
  pass (fun t ps -> singles exact (fun p -> Matched p) gap t (on_time t ps));
  pass (fun t ps ->
      on_time t ps
      |> List.filter (fun (p : print) -> p.qty < t.qty)
      |> pairs
      |> List.filter (fun (a, b) -> is_split rules t a b)
      |> List.map (fun (a, b) ->
             (max (gap t a) (gap t b), Split (a, b), [ a; b ])));
  pass (fun t ps ->
      singles
        (fun t p -> same_qty t p && price_gap t p <= rules.near_price)
        (fun p -> Price_off p)
        gap t (on_time t ps));
  pass (fun t ps -> singles same_price (fun p -> Qty_off p) gap t (on_time t ps));
  pass (fun t ps -> singles exact (fun p -> Late p) gap t ps);
  List.map
    (fun (i, t) ->
      (t, Option.value (Hashtbl.find_opt result i) ~default:Missing))
    desk

let flagged = function
  | Matched _ | Split _ -> false
  | Price_off _ | Qty_off _ | Late _ | Missing -> true

let explain rules (t : desk_trade) verdict =
  let more a b = if a > b then "higher" else "lower" in
  match verdict with
  | Matched p -> Printf.sprintf "matches print %s" p.seq
  | Split (a, b) -> Printf.sprintf "split across prints %s and %s" a.seq b.seq
  | Price_off p ->
      Printf.sprintf "PRICE OFF: desk is $%s %s than print %s"
        (Parse.show_price (abs (t.price - p.price)))
        (more t.price p.price) p.seq
  | Qty_off p ->
      Printf.sprintf "SIZE OFF: desk has %d, print %s has %d" t.qty p.seq p.qty
  | Late p ->
      Printf.sprintf "TIME OFF: print %s is %d seconds away" p.seq
        (gap t p / 1000)
  | Missing ->
      Printf.sprintf "MISSING: no similar print within %d seconds"
        (rules.late / 1000)
