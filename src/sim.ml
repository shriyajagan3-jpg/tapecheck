open Types

(* Fake trades where the right answer is known, so the matcher can be graded. *)

type truth = Clean | Was_split | Bad_price | Bad_qty | Was_late | Not_printed

let is_error = function
  | Clean | Was_split -> false
  | Bad_price | Bad_qty | Was_late | Not_printed -> true

let name = function
  | Clean -> "clean"
  | Was_split -> "split"
  | Bad_price -> "wrong price"
  | Bad_qty -> "wrong size"
  | Was_late -> "late print"
  | Not_printed -> "missing print"

let symbols = [| "AAA"; "BBB"; "CCC"; "DDD"; "EEE"; "FFF"; "GGG"; "HHH" |]
let sizes = [| 100; 200; 300; 400; 500; 1000 |]
let open_ = 34_200_000 (* 09:30 *)
let day = 23_400_000 (* 6.5 hours *)

(* [trades] desk trades hidden among [noise] prints by other people. *)
let make ~seed ~trades ~noise =
  let rng = Random.State.make [| seed |] in
  let int n = Random.State.int rng n in
  let pick a = a.(int (Array.length a)) in
  (* Each symbol's price takes a random step every minute. *)
  let paths =
    Array.map
      (fun _ ->
        let p = ref (5_000 + int 20_000) in
        Array.init 400 (fun _ ->
            p := !p + int 7 - 3;
            !p))
      symbols
  in
  let market s t = paths.(s).((t - open_) / 60_000) + int 7 - 3 in
  (* Most prints land within a few seconds; a few take much longer. *)
  let delay () =
    int_of_float (-4_000. *. log (1. -. Random.State.float rng 1.))
  in
  let prints = ref [] in
  let print symbol time qty price = prints := (symbol, time, qty, price) :: !prints in
  let desk =
    List.init trades (fun i ->
        let s = int (Array.length symbols) in
        let time = open_ + int (day - 600_000) in
        let qty = pick sizes and price = market s time in
        let truth =
          match int 100 with
          | n when n < 80 -> Clean
          | n when n < 88 -> Was_split
          | n when n < 91 -> Bad_price
          | n when n < 94 -> Bad_qty
          | n when n < 97 -> Was_late
          | _ -> Not_printed
        in
        let sym = symbols.(s) in
        let at = time + delay () in
        let dqty, dprice =
          match truth with
          | Clean -> print sym at qty price; (qty, price)
          | Was_split ->
              let d = 1 + int 10 in
              print sym at (qty / 2) (price - d);
              print sym (at + int 500) (qty / 2) (price + d);
              (qty, price)
          | Bad_price ->
              print sym at qty price;
              (qty, price + ((1 + int 50) * if int 2 = 0 then 1 else -1))
          | Bad_qty -> print sym at qty price; (qty * 10, price)
          | Was_late -> print sym (time + 60_000 + int 200_000) qty price; (qty, price)
          | Not_printed -> (qty, price)
        in
        ( ({ id = Printf.sprintf "D%03d" (i + 1); symbol = sym; time;
             qty = dqty; price = dprice } : desk_trade),
          truth ))
  in
  for _ = 1 to noise do
    let s = int (Array.length symbols) in
    let time = open_ + int (day - 1) in
    print symbols.(s) time (pick sizes) (market s time)
  done;
  let tape =
    List.sort (fun (_, a, _, _) (_, b, _, _) -> compare a b) !prints
    |> List.mapi (fun i (symbol, time, qty, price) ->
           { seq = Printf.sprintf "T%05d" (i + 1); symbol; time; qty; price })
  in
  (desk, tape)
