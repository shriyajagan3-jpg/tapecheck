open Types

let fail line what = failwith (Printf.sprintf "line %d: bad %s" line what)

let digits line what s =
  if s <> "" && String.for_all (fun c -> c >= '0' && c <= '9') s then
    int_of_string s
  else fail line what

(* "101.5" -> 10150, without ever going through a float *)
let price line s =
  match String.split_on_char '.' s with
  | [ d ] -> digits line "price" d * 100
  | [ d; c ] when String.length c = 1 ->
      (digits line "price" d * 100) + (digits line "price" c * 10)
  | [ d; c ] when String.length c = 2 ->
      (digits line "price" d * 100) + digits line "price" c
  | _ -> fail line "price"

(* "09:30:05" or "09:30:05.250" -> milliseconds since midnight *)
let time line s =
  let num = digits line "time" in
  let hms, ms =
    match String.split_on_char '.' s with
    | [ hms ] -> (hms, 0)
    | [ hms; f ] when String.length f = 3 -> (hms, num f)
    | _ -> fail line "time"
  in
  match List.map num (String.split_on_char ':' hms) with
  | [ h; m; s ] when h < 24 && m < 60 && s < 60 ->
      (((((h * 60) + m) * 60) + s) * 1000) + ms
  | _ -> fail line "time"

let show_price c = Printf.sprintf "%d.%02d" (c / 100) (c mod 100)

let show_time t =
  let s = t / 1000 in
  Printf.sprintf "%02d:%02d:%02d.%03d" (s / 3600) (s / 60 mod 60) (s mod 60)
    (t mod 1000)

(* Both files use the same columns: id,time,symbol,qty,price *)
let row line s =
  match List.map String.trim (String.split_on_char ',' s) with
  | [ id; t; symbol; q; p ] when id <> "" && symbol <> "" ->
      let qty = digits line "qty" q in
      if qty = 0 then fail line "qty";
      (id, time line t, symbol, qty, price line p)
  | _ -> fail line "row (want id,time,symbol,qty,price)"

let read_lines path =
  let ic = open_in path in
  let rec go acc =
    match input_line ic with
    | l -> go (l :: acc)
    | exception End_of_file -> List.rev acc
  in
  Fun.protect ~finally:(fun () -> close_in ic) (fun () -> go [])

let rows path =
  try
    match read_lines path with
    | [] -> failwith "file is empty"
    | _header :: body ->
        List.mapi (fun i l -> (i + 2, l)) body
        |> List.filter (fun (_, l) -> String.trim l <> "")
        |> List.map (fun (n, l) -> row n l)
  with Failure m -> failwith (path ^ ": " ^ m)

let desk path =
  List.map
    (fun (id, time, symbol, qty, price) ->
      ({ id; time; symbol; qty; price } : desk_trade))
    (rows path)

let tape path =
  List.map
    (fun (seq, time, symbol, qty, price) -> { seq; time; symbol; qty; price })
    (rows path)
