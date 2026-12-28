(* Prices are whole cents and times are whole milliseconds since midnight.
   Using ints means 0.1 + 0.2 style float errors can't cause a false flag. *)

type desk_trade = {
  id : string;
  symbol : string;
  time : int;
  qty : int;
  price : int;
}

(* The public tape is anonymous: a print never says whose trade it was.
   [seq] is only its position on the tape. *)
type print = {
  seq : string;
  symbol : string;
  time : int;
  qty : int;
  price : int;
}

type rules = {
  window : int;  (* a print this close in time counts as on time *)
  late : int;  (* beyond [window] but within this, it counts as late *)
  near_price : int;  (* a price this far off is probably a typo, in cents *)
  split_spread : int;  (* max price gap between the two halves of a split *)
}

type verdict =
  | Matched of print
  | Split of print * print
  | Price_off of print
  | Qty_off of print
  | Late of print
  | Missing
